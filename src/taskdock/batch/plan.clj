(ns taskdock.batch.plan
  "Offline planning, validation, and preview (`agent run draft`) for agent runs: item selection,
  grant and gate checks, multi-checkout / :no-repo resolution, effective lock derivation,
  branch-per-item naming and base validation, and git-host MR config validation."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.quota :as bquota]
            [taskdock.batch.review-history :as history]
            [taskdock.batch.review-summary :as reviews]
            [taskdock.batch.review-tests :as tests]
            [taskdock.batch.skills :as skills]
            [taskdock.batch.store :as bstore]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.gates :as gates]
            [taskdock.githost.core :as githost]
            [taskdock.githost.review-groups :as groups]
            [taskdock.githost.review-ref :as review-ref]
            [taskdock.githost.write :as mr-write]
            [taskdock.item :as item]
            [taskdock.quota :as quota]
            [taskdock.store.files :as files]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]
            [taskdock.worker :as worker])
  (:import [java.net URI]
           [java.nio.file Files]))

;; ------------------------------------------------------------- item selection & grants

(defn- select-items
  "Select ordered open items from --items or --where, verifying open state, readiness
  (reporting all selected items with unanswered questions together), resources, and
  that all unmet waits appear earlier in the batch."
  [{:keys [ws opts] :as ctx}]
  (policy/check! (not= (boolean (:items opts)) (boolean (:where opts))) "use exactly one of --items or --where")
  (let [all (files/load-all ws)
        lookup (cmd/lookup ctx ws all)
        local (cmd/lookup-fn all)
        fl (cmd/filters ws opts)
        now (u/now)
        selected (if (:items opts)
                   (cmd/id-list ws (u/split-lists (:items opts)))
                   (mapv :id (deps/run-order
                              (filter #(and (= :open (:state %))
                                            (not (policy/follow-up-blocker ws %))
                                            (not (deps/deferred? % now))
                                            (not (deps/skip-reason % fl (cmd/versions-cfg ws)))) all)
                              lookup)))]
    (policy/check! (seq selected) "no items selected")
    (let [items (mapv local selected)]
      (doseq [[id it] (map vector selected items)]
        (policy/check! (= :open (:state it)) (str id " is not open in this workspace")))
      (policy/check-questions! items)
      (reduce (fn [earlier {:keys [id] :as it}]
                (policy/check-ready! ws it)
                (config/check-resources! ws (:resources it))
                (doseq [wait (deps/unmet-waits it lookup)]
                  (policy/check! (earlier (:id wait)) (str id " needs " (:id wait) " earlier in the batch")))
                (conj earlier id))
              #{}
              items))
    selected))

(defn- parse-grant-value!
  "Parse one GATES value (comma/space list or `none`) into {:none? bool :gates #{...}}."
  [raw]
  (let [gs (gates/parse-gates raw)]
    (policy/check! (seq gs) "empty --grant value; give gate names or none")
    (let [none? (= [:none] gs)]
      (policy/check! (or none? (not (some #{:none} gs))) "none cannot be combined with other gates")
      {:none? none? :gates (if none? #{} (set gs))})))

(defn resolve-grants!
  "Parse repeatable --grant SPEC flags (bare GATES run-wide default and IDS=GATES per-item
  overrides) and return a map of {item-id #{gate-keywords...}} covering every id in order."
  [ws order raw-specs]
  (policy/check! (seq raw-specs) "missing required --grant")
  (let [order-set (set order)
        {:keys [has-default? default-gates per-item]}
        (reduce (fn [{:keys [has-default? default-none? default-gates per-item] :as acc} spec]
                  (if (str/includes? (str spec) "=")
                    (let [[raw-ids raw-gates] (str/split (str spec) #"=" 2)
                          _ (policy/check! (not (str/blank? raw-ids)) (str "bad --grant override: " spec))
                          ids (cmd/id-list ws (u/split-lists raw-ids))
                          _ (policy/check! (seq ids) (str "bad --grant override: " spec))
                          unknown (sort (remove order-set ids))
                          _ (policy/check! (empty? unknown)
                                           (str "--grant names item not in batch: " (str/join ", " unknown)))
                          {:keys [gates]} (parse-grant-value! raw-gates)
                          updated-per-item
                          (reduce (fn [m id]
                                    (when (and (contains? m id) (not= (get m id) gates))
                                      (u/fail! u/exit-error (str "conflicting --grant overrides for " id)))
                                    (assoc m id gates))
                                  per-item ids)]
                      (assoc acc :per-item updated-per-item))
                    (let [{:keys [none? gates]} (parse-grant-value! spec)]
                      (when has-default?
                        (when (or (and default-none? (not none?))
                                  (and (not default-none?) none?))
                          (u/fail! u/exit-error "cannot combine --grant none with other gates")))
                      (assoc acc
                             :has-default? true
                             :default-none? (if has-default? (and default-none? none?) none?)
                             :default-gates (set/union default-gates gates)))))
                {:has-default? false :default-none? false :default-gates #{} :per-item {}}
                raw-specs)]
    (into {}
          (map (fn [id]
                 (cond
                   (contains? per-item id) [id (get per-item id)]
                   has-default? [id default-gates]
                   :else (u/fail! u/exit-error (str "no --grant specified for " id)))))
          order)))

(defn check-gates!
  "Verify every gate in grant-set is allowed in agent run and permitted by live workspace
  :gates (:approval, :grantable, and never :forbidden)."
  [ws grant-set]
  (let [{:keys [approval forbidden grantable]} (policy/effective-gate-sets ws)]
    (doseq [g (sort grant-set)]
      (policy/check! (not (policy/unconditionally-refused-gates g))
                     (str "not allowed in agent run: " (name g)))
      (policy/check! (not (forbidden g))
                     (str "forbidden gate: " (name g)))
      (policy/check! (and (grantable g) (approval g))
                     (str "not grantable: " (name g))))))

(defn check-item-grants!
  "Verify an item's resolved grant set against live workspace gates and execution mode
  compatibility (no silent gate dropping)."
  [ws {:keys [id mode grants shared-mr publish-review? draft-review? review-only? live-tests? existing-mr] :as facts} no-mr?]
  (when publish-review? (check-gates! ws #{:mr-comment}))
  (check-gates! ws grants)
  (policy/check! (= (or live-tests? false) (contains? grants :review-test))
                 "--live-tests and --grant review-test require each other")
  (when live-tests?
    (if existing-mr (tests/check-policy! ws facts) (tests/settings! ws)))
  (cond
    (or draft-review? live-tests? (contains? grants :mr-review-draft))
    (policy/check! (and draft-review? (= :existing-mr mode) review-only? (not publish-review?)
                        (set/subset? grants #{:mr-review-draft :review-test}))
                   (str id ": private reviews require --draft-review --review-only --existing-mr and allow only mr-review-draft and review-test grants or none"))

    (= :review-only mode)
    (policy/check! (empty? grants) (str id ": local --review-only requires --grant none"))

    (= :existing-mr mode)
    (do
      (policy/check! (set/subset? grants #{:commit :push :mr-comment})
                     (str id ": --existing-mr accepts only commit,push,mr-comment or none"))
      (policy/check! (= (contains? grants :commit) (contains? grants :push))
                     (str id ": conflict resolution requires both commit and push")))

    (= :no-repo mode)
    (when-let [bad (seq (sort (set/intersection grants policy/repo-only-gates)))]
      (u/fail! u/exit-error
               (str id ": repo-only gate(s) not allowed in no-repo mode: "
                    (str/join ", " (map name bad)))))
    :else (do
            (policy/check! (contains? grants :commit) (str id ": repo items require commit in --grant"))
            (when (contains? grants :open-mr)
              (policy/check! (or (= :own-branch mode) shared-mr) (str id ": open-mr requires --branch-per-item or --shared-mr"))
              (policy/check! (contains? grants :push) (str id ": open-mr requires push in --grant"))
              (policy/check! (not no-mr?) "cannot combine --no-mr with open-mr in --grant")))))

(defn check-shared-branch-push-policy!
  "Ensure every item sharing a :shared-branch cursor agrees on whether :push is granted.
  Returns a map of {checkout-id push?}."
  [items shared-branches]
  (into {}
        (map (fn [[checkout-id {:keys [branch order]}]]
               (let [push-flags (set (map #(contains? (:grants (get items %)) :push) order))]
                 (policy/check! (<= (count push-flags) 1)
                                (str "mixed push grants on shared branch " branch
                                     ": all items on a shared branch must either grant push or omit it"))
                 [checkout-id (boolean (first push-flags))])))
        shared-branches))

;; ------------------------------------------------------------- checkouts, locks & branch naming

(defn- matching-repo-name
  "The configured repo resource name in repo-dirs whose canonical path equals
  canonical-repo, or nil."
  [repos canonical-repo]
  (some (fn [[n p]]
          (when (and (fs/exists? p) (= canonical-repo (str (fs/canonicalize p)))) n))
        repos))

(defn resolve-checkout-overrides!
  "Parse repeatable --checkout SPEC flags (IDS=REPO or IDS=none) and return {id target}
  where target is \"none\" or a validated repo resource name in config/repo-dirs."
  [ws order raw-specs]
  (let [order-set (set order)]
    (reduce (fn [acc spec]
              (let [s (str spec)]
                (policy/check! (str/includes? s "=")
                               (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                (let [[raw-ids raw-target] (str/split s #"=" 2)
                      _ (policy/check! (not (str/blank? raw-ids))
                                       (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                      ids (cmd/id-list ws (u/split-lists raw-ids))
                      _ (policy/check! (seq ids) (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                      unknown (sort (remove order-set ids))
                      _ (policy/check! (empty? unknown)
                                       (str "--checkout names item not in batch: " (str/join ", " unknown)))
                      target (config/check-checkout! ws raw-target)]
                  (reduce (fn [m id]
                            (when (and (contains? m id) (not= (get m id) target))
                              (u/fail! u/exit-error (str "conflicting --checkout overrides for " id)))
                            (assoc m id target))
                          acc ids))))
            {} raw-specs)))

(defn derive-effective-locks!
  "Compute validated effective resource locks for an item from its planned :mode, :checkout
  and private-worktree flag (:worktrees? or :worktree) plus its live :resources. Never strips
  declared Resources. Private worktrees omit the
  Checkout: repo resource lock while preserving every declared resource in Resources verbatim."
  [ws {:keys [mode checkout worktree worktrees? test-resources]} live-resources]
  (let [private-worktree? (and (#{:review-only :existing-mr :own-branch} mode) (or (boolean worktrees?) (some? worktree)))]
    (if (or (= :no-repo mode) private-worktree?)
      (vec (distinct (config/check-resources! ws (concat live-resources test-resources))))
      (cmd/effective-locks! ws {:resources live-resources :checkout checkout}))))

(def ^:private max-generated-branch-len 60)

(defn related-ticket-refs
  "Extract distinct ticket refs from an item's Related: field using workspace :tickets config
  (which falls back to all standard tracker patterns when :adapter is :none)."
  [ws it]
  (let [entries (item/related-entries (:related it))
        tcfg (get-in ws [:config :tickets])]
    (->> entries
         (mapcat #(tickets/refs tcfg %))
         distinct
         vec)))

(defn- trim-branch-end [s]
  (str/replace (str s) #"[-/]+$" ""))

(defn- truncate-branch [s limit]
  (let [s (str s)]
    (trim-branch-end (if (> (count s) limit) (subs s 0 limit) s))))

(defn- derive-own-branch-raw!
  "Derive the un-truncated generated branch name for an :own-branch item without an explicit
  Branch: field. Never falls back to the taskdock item ID and never emits a bare prefix."
  [ws branch-prefix it]
  (let [id (:id it)
        trefs (related-ticket-refs ws it)
        title-slug (policy/slugify (policy/strip-title-tags (:title it)))
        ticket-slug (when (= 1 (count trefs)) (policy/slugify (first trefs)))
        body (cond
               (and (seq ticket-slug) (seq title-slug)) (str ticket-slug "-" title-slug)
               (seq ticket-slug) ticket-slug
               :else title-slug)]
    (policy/check! (seq body)
                   (str "cannot derive branch name for " id
                        " (empty title slug); set an explicit Branch: field on " id))
    (str (or branch-prefix "") body)))

(defn- resolve-own-branches!
  "Resolve, deduplicate and validate branch names for every :own-branch item in order.
  - Explicit Branch: names are validated with git check-ref-format --branch and rejected on
    duplicate within any shared Git metadata identity (--git-common-dir) or shared publication
    identity destination (canonical :git-host project when :open-mr is granted, else normalized
    push URL when :push is granted).
  - Generated branch names are truncated to 60 chars (reserving room for -2, -3, ... suffixes
    before truncation), deduplicated across shared Git metadata and publication identities
    (also avoiding explicit Branch: names in the same groups), and validated.
  - Verifies locally (refs/heads/<branch>) that no planned branch already exists."
  [ws order raw-items items branch-prefix host-kind]
  (let [own-ids (vec (filter #(= :own-branch (:mode (get items %))) order))
        prefix-min-len (if (seq branch-prefix) (count (trim-branch-end branch-prefix)) 0)
        ;; Compute Git metadata identity (always) and publication identity (when :push/:open-mr).
        identities
        (into {}
              (map (fn [id]
                     (let [{:keys [repo grants mr-config]} (get items id)
                           git-key [:git-common (bgit/git-common-dir repo)]
                           pub-url-key (when (or (contains? grants :push)
                                                 (contains? grants :open-mr))
                                         [:pub (bgit/normalize-push-url repo (bgit/single-push-url! repo))])
                           pub-mr-key (when (contains? grants :open-mr)
                                        [:pub-mr host-kind (str/lower-case (:repo mr-config))])]
                       [id (cond-> [git-key]
                             pub-url-key (conj pub-url-key)
                             pub-mr-key (conj pub-mr-key))])))
              own-ids)
        ;; Pass 1: validate and reserve explicit Branch: names across their identity keys.
        [explicit-branches used-by-key]
        (reduce (fn [[chosen used] id]
                  (if-let [explicit (:branch (get raw-items id))]
                    (let [repo (get-in items [id :repo])
                          keys-for-id (get identities id)]
                      (policy/check! (bgit/valid-branch-name? repo explicit)
                                     (str id ": invalid Branch name: " explicit))
                      (doseq [k keys-for-id]
                        (when-let [other (get-in used [k explicit])]
                          (u/fail! u/exit-error
                                   (str "duplicate Branch name " explicit
                                        " on items " other " and " id
                                        " sharing a repository or push destination"))))
                      [(assoc chosen id explicit)
                       (reduce (fn [u k] (assoc-in u [k explicit] id)) used keys-for-id)])
                    [chosen used]))
                [{} {}]
                own-ids)
        taken? (fn [used keys-for-id cand]
                 (boolean (some #(contains? (get used %) cand) keys-for-id)))
        ;; Pass 2: derive, truncate, deduplicate and validate generated branch names.
        [all-branches _]
        (reduce (fn [[chosen used] id]
                  (if (contains? chosen id)
                    [chosen used]
                    (let [raw-it (get raw-items id)
                          repo (get-in items [id :repo])
                          keys-for-id (get identities id)
                          raw (derive-own-branch-raw! ws branch-prefix raw-it)
                          cand0 (truncate-branch raw max-generated-branch-len)
                          _ (policy/check! (and (seq cand0) (> (count cand0) prefix-min-len))
                                           (str "cannot derive branch name for " id
                                                " with --branch-prefix " branch-prefix
                                                "; set an explicit Branch: field on " id))
                          final (if-not (taken? used keys-for-id cand0)
                                  cand0
                                  (loop [n 2]
                                    (let [suffix (str "-" n)
                                          limit (- max-generated-branch-len (count suffix))
                                          head (when (pos? limit) (truncate-branch raw limit))]
                                      (policy/check! (and (seq head) (> (count head) prefix-min-len))
                                                     (str "cannot derive unique branch name for " id
                                                          "; set an explicit Branch: field on " id))
                                      (let [cand (str head suffix)]
                                        (if-not (taken? used keys-for-id cand)
                                          cand
                                          (recur (inc n)))))))]
                      (policy/check! (bgit/valid-branch-name? repo final)
                                     (str id ": derived invalid branch name: " final
                                          "; set an explicit Branch: field on " id))
                      [(assoc chosen id final)
                       (reduce (fn [u k] (assoc-in u [k final] id)) used keys-for-id)])))
                [explicit-branches used-by-key]
                own-ids)]
    ;; Pass 3: verify no planned branch already exists locally in its Git metadata store.
    (doseq [id own-ids
            :let [repo (get-in items [id :repo])
                  b (get all-branches id)]]
      (policy/check! (not (bgit/local-branch-exists? repo b))
                     (str id ": local branch already exists: " b " in " repo)))
    all-branches))

;; ------------------------------------------------------------- git host & MR config validation

(defn parse-git-host-config!
  "Normalize workspace :git-host config into {:kind :host :port :path-prefix} for same-project
  URL checks. Defaults GitHub :base-url to github.com when omitted, and maps api.github.com
  to github.com."
  [hcfg]
  (let [kind (:adapter hcfg)]
    (policy/check! (#{:github :gitlab} kind)
                   "open-mr requires :git-host :adapter (:github or :gitlab) in config.edn")
    (when (= :gitlab kind)
      (policy/check! (and (string? (:base-url hcfg)) (not (str/blank? (:base-url hcfg))))
                     ":git-host needs :base-url"))
    (let [raw-url (or (:base-url hcfg) (when (= :github kind) "https://github.com"))
          uri (try (URI. (str/trim raw-url))
                   (catch Exception _ nil))
          scheme (some-> uri .getScheme str/lower-case)
          raw-host (some-> uri .getHost str/lower-case)
          raw-port (when uri (.getPort uri))]
      (policy/check! (and (#{"http" "https"} scheme) (seq raw-host))
                     ":git-host :base-url must be a valid http(s) URL")
      (let [default-port (case scheme "http" 80 "https" 443 nil)
            port (when (and (some? raw-port) (not= -1 raw-port) (not= raw-port default-port))
                   (str raw-port))
            host (if (and (= :github kind) (nil? port) (= "api.github.com" raw-host))
                   "github.com"
                   raw-host)
            raw-path (some-> uri .getPath (str/replace #"/+$" ""))
            path-prefix (when (seq raw-path)
                          (not-empty (str/replace raw-path (if (= :gitlab kind) #"/api/v4$" #"/api/v3$") "")))]
        {:kind kind :host host :port port :path-prefix path-prefix}))))

(defn- match-git-host-project!
  "Verify raw-url matches configured git-host {:kind :host :port :path-prefix} and extract
  the canonical host project path (owner/repo for GitHub, group/project... for GitLab).
  Never echoes raw-url in error messages."
  [{:keys [kind host port path-prefix]} label raw-url]
  (let [parsed (bgit/parse-git-remote-url raw-url)]
    (policy/check! (some? parsed)
                   (str label " does not match configured :git-host (" (name kind) ")"))
    (let [http? (#{"http" "https"} (:scheme parsed))
          host-ok? (= host (:host parsed))
          port-ok? (if http? (= port (:port parsed)) true)
          raw-project (:project parsed)
          prefix-clean (when path-prefix (str/replace path-prefix #"^/+" ""))
          prefix-ok? (if (and http? prefix-clean)
                       (str/starts-with? raw-project (str prefix-clean "/"))
                       true)
          project (if (and http? prefix-clean prefix-ok?)
                    (subs raw-project (inc (count prefix-clean)))
                    raw-project)
          project-re (case kind
                       :github #"^[\w.-]+/[\w.-]+$"
                       :gitlab #"^[\w.-]+(?:/[\w.-]+)+$")]
      (policy/check! (and host-ok? port-ok? prefix-ok?)
                     (str label " host does not match configured :git-host (" (name kind) ")"))
      (policy/check! (boolean (re-matches project-re project))
                     (str label " does not resolve to a valid " (name kind) " project path"))
      project)))

(defn mr-remote-urls!
  "Read origin's single push URL and (when base-remote is non-nil) base-remote's fetch URL."
  [repo base-remote]
  {:push-url (bgit/single-push-url! repo)
   :fetch-url (when base-remote (bgit/git repo "remote" "get-url" base-remote))})

(defn origin-project!
  "Lower-case project path when both sides of origin match the configured host
  and project. Review discovery and existing-MR runs require the same checkout."
  [info repo]
  (let [{:keys [push-url fetch-url]} (mr-remote-urls! repo "origin")
        push (str/lower-case (match-git-host-project! info "origin push URL" push-url))
        fetch (str/lower-case (match-git-host-project! info "origin fetch URL" fetch-url))]
    (policy/check! (= push fetch) "MR does not match origin")
    push))

(defn- resolve-mr-target-branch!
  "Derive the MR target branch for an :own-branch item with :open-mr:
  1. Explicit --target BRANCH overrides everything.
  2. Otherwise derive from remote-tracking base ref (<remote>/<branch>, resolving <remote>/HEAD).
  3. Otherwise (tag, raw SHA, local branch) fail fast requiring --target BRANCH."
  [id repo base target-opt]
  (if target-opt
    target-opt
    (if-let [{:keys [remote branch]} (bgit/remote-tracking-ref repo base)]
      (if (= "HEAD" branch)
        (let [sym (bgit/symbolic-ref repo (str "refs/remotes/" remote "/HEAD"))
              prefix (str "refs/remotes/" remote "/")]
          (policy/check! (and (seq sym) (str/starts-with? sym prefix))
                         (str id ": cannot derive MR target branch from " base "; pass --target BRANCH"))
          (subs sym (count prefix)))
        branch)
      (u/fail! u/exit-error
               (str id ": cannot derive MR target branch from non-tracking base " base
                    "; pass --target BRANCH")))))

(defn- resolve-mr-config!
  "Validate same-project remote URLs against :git-host and build the per-item :mr-config map."
  [host-info id repo base {:keys [target-opt mr-draft? reviewers assignees]}]
  (let [tracking (when base (bgit/remote-tracking-ref repo base))
        target (resolve-mr-target-branch! id repo base target-opt)
        base-remote (:remote tracking)
        {:keys [push-url fetch-url]} (mr-remote-urls! repo base-remote)
        push-project (match-git-host-project! host-info (str id ": origin push URL") push-url)]
    (when base-remote
      (let [fetch-project (match-git-host-project! host-info
                                                   (str id ": " base-remote " fetch URL")
                                                   fetch-url)]
        (policy/check! (= (str/lower-case fetch-project) (str/lower-case push-project))
                       (str id ": " base-remote " fetch project (" fetch-project
                            ") and origin push project (" push-project
                            ") differ; open-mr requires same-project remotes"))))
    {:repo push-project
     :target target
     :draft? (boolean mr-draft?)
     :reviewers (vec reviewers)
     :assignees (vec assignees)}))

(defn host-adapter!
  "Build the configured git-host adapter for ws, failing if not configured."
  [ws]
  (let [hcfg (get-in ws [:config :git-host])]
    (parse-git-host-config! hcfg)
    (or (githost/adapter hcfg)
        (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))))

(defn- resolve-existing-mr!
  "Resolve exactly one linked MR and require a same-project origin and matching Git heads.
  Keep only public identity and immutable revision facts in the checkpoint."
  [ws {:keys [id repo grants draft-review? existing-mr index]} live]
  (let [member (when index (get (history/members live) index))
        live (if index
               (do (policy/check! (and member (some #{(:link member)} (item/related-entries (:related live))))
                                  "missing group member")
                   (assoc live :member member :related (:link member)))
               live)
        host (host-adapter! ws)
        info (parse-git-host-config! (get-in ws [:config :git-host]))
        refs (distinct (mapcat (:refs host) (item/related-entries (:related live))))
        _ (policy/check! (= 1 (count refs)) (str id ": expected exactly one linked MR"))
        ref (githost/pin-ref! host (first refs) false)
        _ (when (re-find #"^https?://" ref)
            (let [uri (try (URI. ref) (catch Exception _ nil))]
              (policy/check! (and uri (nil? (.getUserInfo uri))
                                  (= (:host info) (some-> uri .getHost str/lower-case))
                                  (= (:port info) (when (pos? (.getPort uri)) (str (.getPort uri)))))
                             (str id ": wrong MR host"))))
        key ((:ref-key host) ref)
        [project number] (str/split (or key "") #"[!#]")
        _ (policy/check! (and (seq number) (re-matches #"[1-9][0-9]*" number)
                              (= (str/lower-case project) (origin-project! info repo)))
                         (str id ": MR does not match origin"))
        {:keys [state same-project? source target sha] :as mr} ((:mr-fields host) key)
        _ (policy/check! (and (= :opened state) same-project?
                              (= (str/lower-case key) (some-> (:ref mr) str/lower-case)))
                         (str id ": expected an open same-project MR (forks unsupported)"))
        _ (policy/check! (and (not= source target)
                              (every? #(and (string? %) (bgit/valid-branch-name? repo %)
                                            (zero? (:exit (bgit/git-sh repo ["check-ref-format" (str "refs/heads/" %)]))))
                                      [source target]))
                         (str id ": invalid MR branches"))
        tip #(bgit/live-target-sha repo {:remote "origin" :branch % :mr? true})
        target-sha (tip target)]
    (when (and member
               (not= [sha target-sha source target]
                     (mapv (or existing-mr member) [:sha :target-sha :source :target])))
      (u/fail! u/exit-error "review pins changed" {::pin-drift true ::policy/safe-reason "MR source, target or reviewer changed"}))
    (policy/check! (and (every? #(re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str %)) [sha target-sha])
                        (= sha (tip source)))
                   (str id ": MR and Git heads disagree or branch missing"))
    (let [pins {:host info :ref key :repo project :source source :sha sha :target target :target-sha target-sha}
          imported? (history/item-key live)
          ;; Older checkpoints pinned only the branch tip. Preserve their
          ;; original checks when resuming instead of inventing new evidence.
          pin-diff? (and (= :gitlab (:kind info)) (or imported? draft-review?)
                         (or (nil? existing-mr) (:diff-refs existing-mr)))
          pins (cond-> pins pin-diff? (assoc :diff-refs (:diff-refs mr)))]
      (when (and pin-diff? draft-review?)
        (let [{:keys [head_sha start_sha base_sha]} (:diff-refs mr)]
          (policy/check! (and (= sha head_sha) (seq start_sha) (seq base_sha))
                         "MR diff is not ready for the pinned head")))
      ;; An imported snapshot cannot follow a runner-created merge commit.
      (when imported?
        (policy/check! (not (contains? grants :push))
                       "imported reviews cannot resolve conflicts, use --review-only without commit,push"))
      [(if (or imported? (contains? grants :mr-review-draft) (contains? grants :review-test))
        ;; A changed token can select a different user's empty draft list. Pin
        ;; the account before launching and compare it on every live check.
         (let [reviewer-id (:id ((:viewer host)))]
           (policy/check! (pos-int? reviewer-id) "cannot identify the authenticated reviewer")
           (when-not pin-diff?
             (policy/check! (= target-sha (or (:target-sha mr) (get-in mr [:diff-refs :start_sha])))
                            "MR diff does not match the pinned target"))
           (let [pins (assoc pins :reviewer-id reviewer-id)]
             (if imported? (history/pin-review! host pins live) pins)))
         pins)
       (or (review-ref/safe-url info key (:url mr))
           (when imported? (review-ref/safe-url info key (or (:url member) (item/field (:doc live) "Review URL")))))])))

(defn existing-mr!
  "Recheck the live pins. A browser link is display data and can disappear
  or change without invalidating the revision or older checkpoints."
  [ws facts live]
  (first (resolve-existing-mr! ws facts live)))

(defn- plan-single [facts ws live]
  (let [[mr url] (resolve-existing-mr! ws facts live)]
    ;; The publication grant never enters worker permissions or worker retry policy.
    (cond-> (-> facts
                (assoc :existing-mr mr :review-url url :branch (:source mr) :base (:sha mr)
                       :publish-review? (contains? (:grants facts) :mr-comment))
                (update :grants disj :mr-comment))
      (:live-tests? facts) (tests/pin-policy ws))))

(defn- plan-member [ws live facts i {:keys [checkout context review-key ref url] :as member}]
  (let [host (host-adapter! ws)
        info (parse-git-host-config! (get-in ws [:config :git-host]))
        {:keys [repo project num iid]} ((:parse-ref host) ref)
        reviewer (parse-long (nth review-key 2))
        project (or repo project)
        _ (policy/check! (and (pos-int? reviewer) (pos-int? (or num iid)) project
                              (= review-key (review-ref/review-key info reviewer project (or num iid)))
                              (= ref ((:ref-key host) (:link member)))
                              (review-ref/safe-url info ref url)
                              (every? #(re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str %))
                                      [(:sha member) (:target-sha member)]))
                         "invalid review group identity")
        repo (bgit/git-toplevel! (get (config/repo-dirs ws) (config/check-checkout! ws checkout)) checkout)
        child (assoc facts :index i :checkout checkout :repo repo :context context
                     :review-base (:review-base member))
        ;; A push between import and planning must not lose the other
        ;; reviews. Preserve the imported identity for reporting only.
        planned (try (plan-single child ws live)
                     (catch Exception e
                       (when-not (::pin-drift (ex-data e)) (throw e))))]
    (or planned
        (assoc child :plan-error true :review-url url :base (:sha member)
               :existing-mr (merge (history/snapshot member)
                                   {:ref ref :repo project :host info :reviewer-id reviewer
                                    :review-key review-key :source (:source member)})))))

(defn- plan-review [facts ws live]
  (if-let [members (history/members live)]
    (let [[size] (groups/limits (get-in ws [:config :git-host]))
          _ (policy/check! (and (= (:checkout facts) (:checkout (first members)))
                                (<= (count members) size) (some (complement :context) members))
                           "check the imported review group and its checkouts")
          children (mapv (partial plan-member ws live facts) (range) members)
          resources (vec (distinct (mapcat :test-resources children)))]
      (assoc facts :reviews children :test-resources resources
             :locks (vec (distinct (concat (:locks facts) resources)))
             :group-digest (u/text-digest (item/field (:doc live) "Review members"))))
    (let [planned (plan-single facts ws live)
          base (item/field (:doc live) "Review base")]
      (cond-> planned
        (and (:draft-review? facts) (history/item-key live) base)
        (assoc :review-base base)))))

;; ------------------------------------------------------------- post-MR ticket note config & targeting

(def ^:private github-default-api-base "https://api.github.com")

(defn- normalize-tracker-url
  "Normalize an HTTP(S) tracker base URL for identity comparison: lowercase scheme and host,
  omit default ports (80/443), and strip trailing slashes."
  [raw-url]
  (let [uri (try (URI. (str/trim (str raw-url))) (catch Exception _ nil))
        scheme (some-> uri .getScheme str/lower-case)
        host (some-> uri .getHost str/lower-case)]
    (policy/check! (and (#{"http" "https"} scheme) (seq host))
                   ":tickets :base-url must be a valid http(s) URL")
    (let [port (.getPort uri)
          default-port? (or (neg? port)
                            (and (= "http" scheme) (= 80 port))
                            (and (= "https" scheme) (= 443 port)))
          path (str/replace (or (.getRawPath uri) "") #"/+$" "")]
      (str scheme "://" host (when-not default-port? (str ":" port)) path))))

(defn parse-tickets-config!
  "Offline-validate workspace :tickets config for runner-owned post-MR ticket notes and return
  the normalized tracker identity `{:adapter kind :base-url url}`.
  Requires a supported ticket adapter (:jira, :redmine, :github or :gitlab) and a valid
  http(s) :base-url (optional for :github, which defaults to https://api.github.com)."
  [tcfg]
  (let [kind (:adapter tcfg)]
    (policy/check! (#{:jira :redmine :github :gitlab} kind)
                   "post-MR ticket-note requires :tickets :adapter (:jira, :redmine, :github or :gitlab) in config.edn")
    (when (not= :github kind)
      (policy/check! (and (string? (:base-url tcfg)) (not (str/blank? (:base-url tcfg))))
                     ":tickets needs :base-url"))
    (let [base-url (if-let [raw-url (:base-url tcfg)]
                     (normalize-tracker-url raw-url)
                     (normalize-tracker-url github-default-api-base))]
      {:adapter kind :base-url base-url})))

(defn check-ticket-tracker!
  "Verify live :tickets config matches the planned :ticket-tracker identity ({:adapter :base-url}).
  Fails with exit 4 if the checkpoint is missing :ticket-tracker or the workspace tracker changed."
  [expected tcfg]
  (let [live (parse-tickets-config! tcfg)]
    (when-not (and (map? expected) (= expected live))
      (u/fail! u/exit-manual
               (if (map? expected)
                 (str "workspace :tickets configuration changed since this run was planned "
                      "(expected " (name (:adapter expected)) " " (:base-url expected)
                      ", got " (name (:adapter live)) " " (:base-url live)
                      "). Restore :tickets config or skip affected items with --skip-item")
                 "run checkpoint is missing planned :ticket-tracker identity; cannot resume post-MR ticket note")
               {::policy/safe-reason "ticket tracker configuration changed"}))
    live))

(defn check-planned-ticket-target!
  "Verify a checkpointed :ticket-note-target is valid for tcfg and fully qualified on
  GitHub/GitLab (never a bare #N that could redirect when the default :repo/:project changes)."
  [tcfg id target]
  (when (str/blank? target)
    (u/fail! u/exit-manual
             (str id ": missing post-MR ticket note target")
             {::policy/safe-reason "missing ticket note target"}))
  (when (and (#{:github :gitlab} (:adapter tcfg))
             (re-matches #"#\d+" (str/trim (str target))))
    (u/fail! u/exit-manual
             (str id ": ticket note target " target
                  " is not fully qualified for " (name (:adapter tcfg))
                  "; cannot safely resume without a qualified repository/project target")
             {::policy/safe-reason "unqualified ticket note target"}))
  (when-not (tickets/valid-ref? tcfg target)
    (u/fail! u/exit-manual
             (str id ": planned ticket note target " target
                  " is incompatible with the workspace :tickets configuration")
             {::policy/safe-reason "incompatible ticket note target"}))
  target)

(defn ticket-adapter!
  "Build the configured ticket adapter for ws, failing if not configured or if it cannot post notes."
  [ws]
  (let [tcfg (get-in ws [:config :tickets])]
    (parse-tickets-config! tcfg)
    (let [a (or (tickets/adapter tcfg)
                (u/fail! u/exit-error "no ticket system configured: set :tickets :adapter in config.edn"))]
      (policy/check! (and (every? #(fn? (get a %)) [:plan-write :apply-write :verify-write])
                          (contains? (:ops a #{:create :note :status :assign}) :note))
                     "the configured ticket adapter does not support ticket notes")
      a)))

(defn- check-ticket-ref-offline!
  "Validate a ticket ref offline against workspace :tickets config and resolve bare #N refs
  to fully qualified targets on GitHub/GitLab so checkpoints never depend on a mutable default
  :repo/:project."
  [tcfg raw-ref]
  (let [ref (tickets/check-ref! tcfg (str/trim (str raw-ref)))]
    (cond
      (and (#{:github :gitlab} (:adapter tcfg))
           (re-matches #"#\d+" ref))
      (if-let [dp (tickets/default-project tcfg)]
        (let [qualified (str dp ref)]
          (when-not (tickets/valid-ref? tcfg qualified)
            (u/fail! u/exit-error
                     (str "qualified ticket ref " qualified
                          " does not match :tickets :ref-regex; allow qualified refs for post-MR ticket notes")))
          qualified)
        (u/fail! u/exit-error
                 (str "bare ticket ref " ref " requires :tickets :"
                      (if (= :github (:adapter tcfg)) "repo" "project")
                      " in config.edn or a qualified ref")))

      (= :redmine (:adapter tcfg))
      (if-let [[_ n] (re-matches #"#0*(\d+)" ref)]
        (str "#" n)
        ref)

      :else
      ref)))

(defn- canonical-ticket-key-offline
  "Offline canonical comparison key for deduplicating ticket refs within one tracker config."
  [tcfg ref]
  (let [s (str/trim (str ref))]
    (case (:adapter tcfg)
      :jira (str/upper-case s)
      :redmine (if-let [[_ n] (re-matches #"#0*(\d+)" s)] (str "#" n) s)
      (:github :gitlab)
      (if (re-matches #"#\d+" s)
        (if-let [dp (tickets/default-project tcfg)]
          (str (str/lower-case dp) s)
          s)
        (str/lower-case s))
      s)))

(defn resolve-ticket-overrides!
  "Parse repeatable --ticket SPEC flags (IDS=REF) and return {id ref}.
  Requires every named item to be in order and have both :open-mr and :ticket-note granted."
  [ws order resolved-grants raw-specs]
  (let [order-set (set order)
        tcfg (get-in ws [:config :tickets])]
    (reduce (fn [acc spec]
              (let [s (str spec)]
                (policy/check! (str/includes? s "=")
                               (str "bad --ticket " spec ": use IDS=REF"))
                (let [[raw-ids raw-ref] (str/split s #"=" 2)
                      _ (policy/check! (and (not (str/blank? raw-ids)) (not (str/blank? raw-ref)))
                                       (str "bad --ticket " spec ": use IDS=REF"))
                      ids (cmd/id-list ws (u/split-lists raw-ids))
                      _ (policy/check! (seq ids) (str "bad --ticket " spec ": use IDS=REF"))
                      unknown (sort (remove order-set ids))
                      _ (policy/check! (empty? unknown)
                                       (str "--ticket names item not in batch: " (str/join ", " unknown)))
                      _ (doseq [id ids]
                          (policy/check! (policy/post-mr-ticket-note? (get resolved-grants id))
                                         (str id ": --ticket requires both open-mr and ticket-note in --grant")))
                      ref (check-ticket-ref-offline! tcfg raw-ref)
                      ref-key (canonical-ticket-key-offline tcfg ref)]
                  (reduce (fn [m id]
                            (when (and (contains? m id)
                                       (not= (canonical-ticket-key-offline tcfg (get m id)) ref-key))
                              (u/fail! u/exit-error (str "conflicting --ticket overrides for " id)))
                            (assoc m id ref))
                          acc ids))))
            {} raw-specs)))

(defn- resolve-ticket-note-target!
  "Resolve the post-MR ticket note target ref for one item that grants both :open-mr and
  :ticket-note. Uses --ticket override when provided; otherwise scans only Related: (never
  the title or other fields) and requires exactly one distinct ticket."
  [ws it override]
  (let [tcfg (get-in ws [:config :tickets])
        id (:id it)]
    (if (some? override)
      override
      (let [raw-refs (related-ticket-refs ws it)
            distinct-refs (reduce (fn [[seen acc] r]
                                    (let [k (canonical-ticket-key-offline tcfg r)]
                                      (if (contains? seen k)
                                        [seen acc]
                                        [(conj seen k) (conj acc r)])))
                                  [#{} []]
                                  raw-refs)
            refs (second distinct-refs)]
        (cond
          (empty? refs)
          (u/fail! u/exit-error
                   (str id ": post-MR ticket-note requires a ticket target; add one ticket to Related: or pass --ticket "
                        id "=REF"))

          (> (count refs) 1)
          (u/fail! u/exit-error
                   (str id ": Related: names multiple tickets (" (str/join ", " refs)
                        "); pass --ticket " id "=REF to pick one"))

          :else
          (check-ticket-ref-offline! tcfg (first refs)))))))

;; ------------------------------------------------------------- checkout resolution & planning

(defn- resolve-item-target!
  "Run the 4-layer directory-independent checkout & mode resolution for one item:
  1. CLI override (--no-repo or --checkout IDS=REPO|none)
  2. Built-in Checkout: item field
  3. Unique repo resource fallback in Resources: ∩ config/repo-dirs
  4. Invoking cwd fallback (only when --branch or --branch-per-item is given; never silently assumes :no-repo)
  Returns {:mode (:repo | :no-repo | :repo-unassigned) :checkout name-or-nil
           :repo canonical-path-or-nil :warning string-or-nil}."
  [ws repos it {:keys [no-repo? override has-branch-strategy? cwd-repo-delay]}]
  (let [id (:id it)
        resources (config/check-resources! ws (:resources it))
        item-checkout (:checkout it)]
    (cond
      ;; Layer 1: --no-repo or --checkout ID=none
      (or no-repo? (= "none" override))
      {:mode :no-repo :checkout nil :repo nil :warning nil}

      ;; Layer 1: --checkout ID=REPO
      override
      (let [repo-path (bgit/git-toplevel! (get repos override) (str "checkout " override))
            ;; Legacy warning: item had no Checkout: field and still lists another repo in Resources:.
            legacy-repos (when (nil? item-checkout)
                           (vec (distinct (filter #(and (contains? repos %) (not= % override))
                                                  resources))))
            warning (when (seq legacy-repos)
                      (str "warning: " id " overrides checkout to " override ", but "
                           (str/join ", " legacy-repos)
                           " is in Resources and stays locked; move it to Checkout: if it should be substituted"))]
        {:mode :repo :checkout override :repo repo-path :warning warning})

      ;; Layer 2: Built-in Checkout: field
      (some? item-checkout)
      (let [co (config/check-checkout! ws item-checkout)]
        (if (= "none" co)
          {:mode :no-repo :checkout nil :repo nil :warning nil}
          {:mode :repo :checkout co
           :repo (bgit/git-toplevel! (get repos co) (str "checkout " co))
           :warning nil}))

      ;; Layer 3: Unique repo resource in Resources: ∩ config/repo-dirs
      :else
      (let [repo-res (vec (distinct (filter #(contains? repos %) resources)))]
        (cond
          (= 1 (count repo-res))
          (let [rname (first repo-res)]
            {:mode :repo :checkout rname
             :repo (bgit/git-toplevel! (get repos rname) (str "checkout " rname))
             :warning nil})

          (> (count repo-res) 1)
          (u/fail! u/exit-error
                   (str id " lists multiple repo resources (" (str/join ", " repo-res)
                        "); set Checkout: or pass --checkout " id "=REPO (or " id "=none)"))

          ;; Layer 4: Invoking checkout (cwd) fallback when --branch or --branch-per-item is given.
          ;; Never silently assume :no-repo when Resources is none.
          has-branch-strategy?
          (let [repo-path @cwd-repo-delay
                co (matching-repo-name repos repo-path)]
            {:mode :repo :checkout co :repo repo-path :warning nil})

          :else
          {:mode :repo-unassigned :checkout nil :repo nil :warning nil})))))

(defn- initial-item-facts
  "Construct the initial persistent fact map for one selected item."
  [ws it {:keys [mode checkout repo branch base grants mr-config ticket-note-target worktrees?]}]
  (let [facts (cond-> {:id (:id it)
                       :mode mode
                       :checkout checkout
                       :repo repo
                       :worktree nil
                       :branch (when (not= :no-repo mode) branch)
                       :base (when (= :own-branch mode) base)
                       :grants grants
                       :title (:title it)
                       :execution {:stage :pending
                                   :by nil
                                   :worker-proc nil
                                   :worker-exited? nil
                                   :writes-log-offset nil
                                   :base-sha nil
                                   :before-sha nil
                                   :ready nil}
                       :publication {:stage :pending
                                     :pushed-sha nil}
                       :completion {:stage :pending
                                    :target-state nil}
                       :history []}
                mr-config (assoc :mr-config mr-config)
                ticket-note-target (assoc :ticket-note-target ticket-note-target))]
    (assoc facts :locks (derive-effective-locks! ws (assoc facts :worktrees? worktrees?) (:resources it)))))

(defmulti select-agent
  "Choose a pool member before lock acquisition. Selection must be repeatable while
  waiting. A quota policy can use the same inputs and a read-only quota snapshot."
  :agent-strategy)

(defmethod select-agent "most-quota" [{:keys [pool scores]}]
  (first (sort-by scores pool)))

(defmethod select-agent "ordered" [{:keys [pool]}]
  (first pool))

(defmethod select-agent "round-robin" [{:keys [pool turn]}]
  (nth pool (mod turn (count pool))))

(defmethod select-agent "least-busy" [{:keys [pool busy]}]
  ;; Stable sort breaks ties in the user's order.
  (first (sort-by #(get busy % 0) pool)))

(defn assignment
  "Choose from eligible agents, keeping the rotation cursor in the original pool."
  [pool {:keys [agent-strategy] :as admission} turn]
  (if (and (next pool) (= "round-robin" agent-strategy))
    (let [eligible (set (:pool admission))
          offset (first (filter #(eligible (nth pool (mod (+ turn %) (count pool))))
                                (range (count pool))))]
      {:agent (select-agent (assoc admission :pool pool :turn (+ turn offset)))
       :turn-step (inc offset)})
    {:agent (select-agent (assoc admission :turn turn))}))

(defn agent-settings!
  "Parse both the positional pool and legacy single-agent checkpoints. Validate
  every member before checking executables so bad options fail consistently."
  [agent strategy reasoning reserve]
  (let [pool (mapv str/trim (str/split agent #"," -1))
        strategy (or strategy (if (next pool) "most-quota" "round-robin"))]
    (policy/check! (or (nil? reserve) (and (integer? reserve) (<= 0 reserve 100)))
                   "--quota-reserve must be an integer from 0 to 100")
    (policy/check! (get-method select-agent strategy)
                   "--agent-strategy must be most-quota, ordered, round-robin or least-busy")
    (policy/check! (every? seq pool) "empty agent name")
    (policy/check! (apply distinct? pool) "duplicate agent name")
    (doseq [member pool]
      (worker/validate! {:agent member :reasoning reasoning}))
    {:pool pool :agent-strategy strategy :reasoning reasoning :quota-reserve (or reserve 0)}))

(defn validate-limits!
  "Validate saved limits against the original pool, even on a single-agent resume."
  [pool limits]
  (policy/check! (map? limits) "invalid agent limits")
  (doseq [[agent n] limits]
    (policy/check! (some #{agent} pool) (str "--agent-limit: not in agent pool: " agent))
    (policy/check! (pos-int? n) "--agent-limit requires NAME=N with a positive integer"))
  limits)

(defn- parse-limits! [pool specs]
  (validate-limits!
   pool
   (reduce (fn [limits spec]
             (let [[agent value] (str/split spec #"=" 2)]
               (policy/check! (not (contains? limits agent)) (str "duplicate --agent-limit for " agent))
               (assoc limits agent (when value (parse-long value)))))
           {} (mapcat #(map str/trim (str/split % #"," -1)) specs))))

(defn with-capacity
  "Keep eligible agents with room for another worker, in pool order."
  [{:keys [busy agent-limits] :as admission}]
  (update admission :pool
          (fn [pool]
            (filterv #(or (nil? (get agent-limits %))
                          (< (get busy % 0) (get agent-limits %))) pool))))

(defn- parse-plan-opts!
  "Validate CLI flags and cross-flag combinations for `agent run` / `agent run draft`."
  [ws {:keys [opts] :as ctx}]
  (let [agent (cmd/arg! ctx 0 "AGENT")
        effort (:reasoning opts)
        base-settings (agent-settings! agent (:agent-strategy opts) effort (:quota-reserve opts))
        settings (assoc base-settings :agent-limits (parse-limits! (:pool base-settings) (:agent-limit opts)))
        no-mr? (boolean (:no-mr opts))
        no-repo? (boolean (:no-repo opts))
        parallel (if (contains? opts :parallel) (:parallel opts) 1)
        branch (when (contains? opts :branch) (cmd/opt! ctx :branch))
        branch-per-item? (boolean (:branch-per-item opts))
        existing? (boolean (:existing-mr opts))
        review? (boolean (:review-only opts))
        worktrees? (or review? existing? (boolean (:worktrees opts)))
        has-worktree-dir? (contains? opts :worktree-dir)
        has-prefix-opt? (contains? opts :branch-prefix)
        has-base-opt? (contains? opts :base)
        has-target-opt? (contains? opts :target)
        mr-draft? (boolean (:mr-draft opts))
        has-reviewer-opt? (contains? opts :reviewer)
        has-assignee-opt? (contains? opts :assignee)
        has-ticket-opt? (contains? opts :ticket)
        has-any-mr-opt? (or has-target-opt? mr-draft? has-reviewer-opt? has-assignee-opt?)]
    (policy/check! (and (integer? parallel) (<= 1 parallel 20))
                   "--parallel must be an integer from 1 to 20")
    (when (:review-import-file opts)
      (policy/check! (and existing? review? (:draft-review opts))
                     "--review-import-file requires --review-only --existing-mr --draft-review"))
    (doseq [flag [:mr-title :mr-text :mr-text-file] :when (contains? opts flag)]
      (policy/check! (:shared-mr opts) (str "--" (name flag) " requires --shared-mr")))
    (policy/check! (not (and (:mr-text opts) (:mr-text-file opts)))
                   "cannot combine --mr-text and --mr-text-file")
    (when review?
      (policy/check! (not (or branch branch-per-item? (:shared-mr opts))) "--review-only cannot change branches"))
    (when existing?
      (policy/check! (not (or branch branch-per-item? no-mr? (:shared-mr opts) (:q opts)))
                     "--existing-mr requires online access and cannot combine with another branch or MR strategy"))
    (when no-repo?
      (policy/check! (not (or branch branch-per-item? worktrees? has-worktree-dir?
                              has-prefix-opt? has-base-opt? has-any-mr-opt? has-ticket-opt?))
                     "cannot combine --no-repo with Git branch, MR or worktree flags"))
    (policy/check! (not (and branch branch-per-item?))
                   "cannot combine --branch and --branch-per-item")
    (when worktrees?
      (policy/check! (or review? existing? branch-per-item?) "--worktrees requires --branch-per-item"))
    (when has-worktree-dir?
      (policy/check! worktrees? "--worktree-dir requires --worktrees"))
    (when has-prefix-opt?
      (policy/check! branch-per-item? "--branch-prefix requires --branch-per-item"))
    (when has-base-opt?
      (policy/check! branch-per-item? "--base requires --branch-per-item"))
    (when has-target-opt?
      (policy/check! (or branch-per-item? (:shared-mr opts)) "--target requires --branch-per-item or --shared-mr"))
    (when mr-draft?
      (policy/check! branch-per-item? "--mr-draft requires --branch-per-item"))
    (when has-reviewer-opt?
      (policy/check! branch-per-item? "--reviewer requires --branch-per-item"))
    (when has-assignee-opt?
      (policy/check! branch-per-item? "--assignee requires --branch-per-item"))
    (when has-ticket-opt?
      (policy/check! branch-per-item? "--ticket requires --branch-per-item"))
    (let [worktree-dir (when worktrees?
                         (let [resolved (if has-worktree-dir?
                                          (let [raw (cmd/opt! ctx :worktree-dir)]
                                            (policy/check! (not (re-find #"[\r\n]" raw))
                                                           "--worktree-dir must be a single line")
                                            (fsx/resolve-path (or config/*cwd* (fs/cwd)) raw))
                                          (fs/path (config/state-dir) "worktrees"))]
                           (policy/check! (or (not (fs/exists? resolved)) (fs/directory? resolved))
                                          (str "--worktree-dir is not a directory: " resolved))
                           (bgit/canonicalize-existing-prefix resolved)))
          branch-prefix (when has-prefix-opt? (cmd/opt! ctx :branch-prefix))
          base-opt (when has-base-opt? (cmd/opt! ctx :base))
          target-opt (when has-target-opt? (cmd/opt! ctx :target))
          raw-reviewers (when has-reviewer-opt?
                          (let [xs (u/split-lists (:reviewer opts))]
                            (policy/check! (seq xs) "--reviewer needs at least one username")
                            xs))
          raw-assignees (when has-assignee-opt?
                          (let [xs (u/split-lists (:assignee opts))]
                            (policy/check! (seq xs) "--assignee needs at least one username")
                            xs))]
      (when branch-prefix
        (policy/check! (bgit/valid-branch-name? (:root ws) (str branch-prefix "sample"))
                       (str "invalid --branch-prefix: " branch-prefix)))
      (when target-opt
        (policy/check! (and (not (re-find #"[\r\n]" target-opt))
                            (bgit/valid-branch-name? (:root ws) target-opt))
                       (str "invalid --target branch: " target-opt)))
      {:settings settings :no-mr? no-mr? :no-repo? no-repo? :parallel parallel
       :branch branch :review? review? :existing? existing? :branch-per-item? branch-per-item? :worktrees? worktrees?
       :worktree-dir worktree-dir :branch-prefix branch-prefix :base-opt base-opt
       :target-opt target-opt :mr-draft? mr-draft? :has-any-mr-opt? has-any-mr-opt?
       :has-ticket-opt? has-ticket-opt?
       :raw-reviewers raw-reviewers :raw-assignees raw-assignees})))

(defn- validate-item-strategies!
  "Refuse Branch:/Base: fields on :no-repo items or without --branch-per-item, and require
  an explicit branch strategy whenever any selected item targets a repository."
  [order raw-items resolved {:keys [branch branch-per-item? existing? review?]}]
  (doseq [id order
          :let [it (get raw-items id)
                mode (:mode (get resolved id))]]
    (when (or existing? review?)
      (policy/check! (= :repo mode) (str id ": review requires a repository")))
    (when (or (:branch it) (:base it))
      (let [field (if (:branch it) "Branch" "Base")]
        (cond
          (= :no-repo mode)
          (u/fail! u/exit-error (str id " is repo-free and cannot set " field))

          (not branch-per-item?)
          (u/fail! u/exit-error
                   (str id " sets " field " which requires --branch-per-item"
                        (when branch (str " (cannot be used with --branch " branch ")"))))))))
  (let [repo-ids (vec (filter #(not= :no-repo (:mode (get resolved %))) order))]
    (when (and (nil? branch) (not review?) (not existing?) (not branch-per-item?) (seq repo-ids))
      (u/fail! u/exit-error
               (str "repository items (" (str/join ", " repo-ids)
                    ") require --branch NAME or --branch-per-item (or pass --no-repo / --checkout ID=none / set Checkout: none for repo-free execution)")))))

(defn- build-shared-branch-cursors!
  "Build one :shared-branches cursor per distinct canonical checkout in batch order, verifying
  the required branch is checked out, push grants agree per cursor, and no two checkouts push
  to the same remote branch."
  [order items branch]
  (let [raw-branches (reduce (fn [acc id]
                               (let [{:keys [mode repo]} (get items id)]
                                 (if (= :shared-branch mode)
                                   (update acc repo
                                           (fn [cur]
                                             (if cur
                                               (update cur :order conj id)
                                               {:repo repo
                                                :branch branch
                                                :push? false
                                                :order [id]
                                                :head nil
                                                :upstream nil})))
                                   acc)))
                             (array-map) order)]
    (bgit/with-local-reads
      #(doseq [repo (keys raw-branches)]
         (bgit/check-shared-branch! repo branch)))
    (let [push-by-branch (check-shared-branch-push-policy! items raw-branches)
          shared-branches (into {}
                                (map (fn [[k cursor]]
                                       [k (assoc cursor :push? (get push-by-branch k false))]))
                                raw-branches)]
      (bgit/check-shared-branch-push-collisions! shared-branches)
      shared-branches)))

(defn- collect-plan-warnings
  "Collect checkout-override and --worktrees Resources-locking warnings in batch order."
  [order raw-items resolved items worktrees?]
  (let [worktree-warnings
        (when worktrees?
          (vec (keep (fn [id]
                       (let [raw-it (get raw-items id)
                             {:keys [mode checkout]} (get items id)]
                         (when (and (= :own-branch mode)
                                    (nil? (:checkout raw-it))
                                    checkout
                                    (contains? (set (:resources raw-it)) checkout))
                           (str "warning: " id " uses --worktrees, but " checkout
                                " is in Resources and stays locked, preventing parallel worktrees; move it to Checkout: " checkout))))
                     order)))]
    (vec (concat (keep #(:warning (get resolved %)) order)
                 worktree-warnings))))

(defn validate-scratch!
  "Check scratch placement and CLI access before planning or retrying repository workers."
  [agent items]
  ;; A custom state path (or a symlink to it) can put even ignored drafts in a checkout.
  (let [runs (fs/canonicalize (bstore/folder))]
    (doseq [{:keys [repo worktree]} (mapcat #(cons % (:reviews %)) items)
            checkout [repo worktree]
            :when checkout]
      (policy/check! (not (fs/starts-with? runs checkout))
                     (str "scratch directories must be outside the checkout " checkout
                          ". Set TASKDOCK_STATE_DIR outside the checkout"))))
  (worker/validate-scratch! agent items))

(defn- read-run-file! [ctx flag]
  ;; Read once before any claims. The checkpoint must stand on its own even if
  ;; the file changes between workers or disappears before a resume.
  (let [file (cmd/opt! ctx flag)
        text (try
               (let [path (fsx/resolve-path (or config/*cwd* (fs/cwd)) file)]
                 (when (fs/regular-file? path)
                   (Files/readString path)))
               (catch java.io.IOException _ nil))]
    (policy/check! text (str "cannot read --" (name flag) " as a UTF-8 file: " file))
    (policy/check! (not (str/blank? text)) (str "--" (name flag) " is blank"))
    text))

(defn- read-review-import! [ctx order items]
  (let [raw (if (= "-" (cmd/opt! ctx :review-import-file))
              (slurp *in*)
              (read-run-file! ctx :review-import-file))
        ;; Parser diagnostics can quote arbitrary parts of the input.
        data (try (json/parse-string raw true) (catch Exception _ nil))]
    (policy/check! (map? data) "expected mr import-reviews JSON in --review-import-file")
    (reviews/import-rows order items data)))

(defn- shared-mr-inputs! [ws {:keys [opts] :as ctx}]
  (let [title (when (:mr-title opts) (cmd/opt! ctx :mr-title))
        text (cond
               (:mr-text opts) (cmd/opt! ctx :mr-text)
               (:mr-text-file opts) (read-run-file! ctx :mr-text-file))
        ;; Run the host's local checks (including GitLab quick actions) before
        ;; any worker commits or the runner pushes the branch.
        host (when (or title text) (host-adapter! ws))]
    (when title
      (policy/check! (not (re-find #"[\r\n]" title)) "--mr-title must be a single line")
      (when-let [validate (:validate-title host)] (validate title)))
    (when text
      (when-let [validate (:validate-text host)] (validate text)))
    (cond-> {}
      title (assoc :title title)
      text (assoc :text text))))

(defn- build-plan
  "Build and validate the execution plan for `agent run` and `agent run draft`."
  [{:keys [opts] :as ctx}]
  (let [ws (cmd/ws! ctx)
        {:keys [settings no-mr? no-repo? parallel branch branch-per-item? existing? review? worktrees?
                worktree-dir branch-prefix base-opt target-opt mr-draft? has-any-mr-opt?
                has-ticket-opt? raw-reviewers raw-assignees] :as popts} (parse-plan-opts! ws ctx)
        {:keys [pool agent-strategy reasoning]} settings
        skills-dir (skills/resolve-dir! ws opts pool)
        instructions (when (contains? opts :instructions-file)
                       (read-run-file! ctx :instructions-file))
        order (select-items ctx)
        checkout-overrides (resolve-checkout-overrides! ws order (:checkout opts))
        _ (when (and no-repo? (some #(not= "none" %) (vals checkout-overrides)))
            (u/fail! u/exit-error "cannot combine --no-repo with --checkout targeting a repo"))
        repos (config/repo-dirs ws)
        cwd-repo-delay (delay (bgit/git-toplevel! (str (or config/*cwd* (fs/cwd))) "working directory"))
        raw-items (into {} (map (fn [id] [id (files/get-item! ws id)])) order)
        _ (when (some history/members (vals raw-items))
            (policy/check! (and existing? review? (:draft-review opts))
                           "review groups require --review-only --existing-mr --draft-review"))
        resolved (into {}
                       (map (fn [id]
                              [id (resolve-item-target! ws repos (get raw-items id)
                                                        {:no-repo? no-repo?
                                                         :override (get checkout-overrides id)
                                                         :has-branch-strategy? (boolean (or branch branch-per-item? existing? review?))
                                                         :cwd-repo-delay cwd-repo-delay})]))
                       order)
        _ (validate-item-strategies! order raw-items resolved popts)
        strategy (cond
                   existing? :existing-mr
                   review? :review-only
                   branch-per-item? :own-branch
                   branch :shared-branch
                   :else :no-repo)
        resolved-grants (resolve-grants! ws order (:grant opts))
        shared? (:shared-mr opts)
        _ (when shared?
            (policy/check! (and branch target-opt (not= branch target-opt))
                           "--shared-mr requires --branch and a distinct --target")
            (policy/check! (and (every? :repo (vals resolved))
                                (= 1 (count (set (map :repo (vals resolved))))))
                           "--shared-mr requires one checkout for all items")
            (doseq [[id grants] resolved-grants]
              (policy/check! (contains? grants :open-mr) (str id ": --shared-mr requires open-mr"))
              (policy/check! (not (contains? grants :ticket-note)) "--shared-mr does not support ticket-note")))
        final-mode-for (fn [id]
                         (cond
                           (= :no-repo (:mode (get resolved id))) :no-repo
                           existing? :existing-mr
                           review? :review-only
                           branch-per-item? :own-branch
                           :else :shared-branch))
        ;; Validate every item's grants and mode compatibility before checking :git-host
        ;; or MR flags so mode/grant errors report directly even without :git-host configured.
        _ (doseq [id order]
            (when review?
              (policy/check! (set/subset? (get resolved-grants id) #{:mr-comment :mr-review-draft :review-test})
                             (str id ": --review-only forbids implementation grants")))
            (check-item-grants! ws {:id id :mode (final-mode-for id) :shared-mr shared? :grants (get resolved-grants id)
                                    :review-only? review? :draft-review? (:draft-review opts)
                                    :live-tests? (:live-tests opts)} no-mr?))
        any-open-mr? (boolean (some #(contains? % :open-mr) (vals resolved-grants)))
        any-ticket-note? (boolean (some policy/post-mr-ticket-note? (vals resolved-grants)))
        _ (when (and has-any-mr-opt? (not any-open-mr?))
            (u/fail! u/exit-error
                     "--target, --mr-draft, --reviewer and --assignee require open-mr in --grant"))
        _ (when (and has-ticket-opt? (not any-ticket-note?))
            (u/fail! u/exit-error
                     "--ticket requires open-mr and ticket-note in --grant"))
        host-info (when any-open-mr?
                    (parse-git-host-config! (get-in ws [:config :git-host])))
        ticket-tracker (when any-ticket-note?
                         (parse-tickets-config! (get-in ws [:config :tickets])))
        ticket-overrides (if has-ticket-opt?
                           (resolve-ticket-overrides! ws order resolved-grants (:ticket opts))
                           {})
        ;; Validate reviewer and assignee syntax strictly offline in draft and start.
        reviewers (if (seq raw-reviewers)
                    (mr-write/validate-usernames! (:kind host-info) :reviewer raw-reviewers)
                    [])
        assignees (if (seq raw-assignees)
                    (mr-write/validate-usernames! (:kind host-info) :assignee raw-assignees)
                    [])
        mr-opts {:target-opt target-opt :mr-draft? mr-draft?
                 :reviewers reviewers :assignees assignees}
        ;; Resolve and offline-validate base refs for :own-branch items.
        ;; Pin checkout-relative refs (HEAD, HEAD~1, @, etc.) to their concrete commit SHA
        ;; upfront before any in-place branch switch moves HEAD.
        own-bases (into {}
                        (keep (fn [id]
                                (let [{:keys [mode repo]} (get resolved id)]
                                  (when (and branch-per-item? (not= :no-repo mode))
                                    (let [b (or base-opt
                                                (:base (get raw-items id))
                                                (bgit/resolve-default-base! id repo))]
                                      (bgit/validate-base-offline! id repo b)
                                      [id (bgit/pin-checkout-relative-base repo b)])))))
                        order)
        pre-items (into {}
                        (map (fn [id]
                               (let [it (get raw-items id)
                                     {:keys [checkout repo]} (get resolved id)
                                     final-mode (final-mode-for id)
                                     grants (get resolved-grants id)
                                     base (get own-bases id)
                                     mr-cfg (when (contains? grants :open-mr)
                                              (resolve-mr-config! host-info id repo base mr-opts))
                                     ticket-target (when (policy/post-mr-ticket-note? grants)
                                                     (resolve-ticket-note-target! ws it (get ticket-overrides id)))]
                                 [id (cond-> (initial-item-facts ws it {:mode final-mode
                                                                        :checkout checkout
                                                                        :repo repo
                                                                        :branch (when (= :shared-branch final-mode) branch)
                                                                        :base base
                                                                        :grants grants
                                                                        :mr-config mr-cfg
                                                                        :ticket-note-target ticket-target
                                                                        :worktrees? worktrees?})
                                       shared? (assoc :shared-mr true)
                                       review? (assoc :review-only? true)
                                       (:draft-review opts) (assoc :draft-review? true)
                                       (:live-tests opts) (assoc :live-tests? true)
                                       (= :review-only final-mode) (assoc :base (bgit/git repo "rev-parse" "--verify" "HEAD^{commit}"))
                                       existing? (plan-review ws it))])))
                        order)
        own-branches (if branch-per-item?
                       (resolve-own-branches! ws order raw-items pre-items branch-prefix (:kind host-info))
                       {})
        items (reduce-kv (fn [acc id b] (assoc-in acc [id :branch] b)) pre-items own-branches)
        _ (when existing?
            (let [sources (for [it (vals items) {:keys [existing-mr context]} (or (:reviews it) [it]) :when (not context)]
                            [(str/lower-case (:repo existing-mr)) (:source existing-mr)])]
              (policy/check! (= (count sources) (count (set sources))) "duplicate MR source branch in batch")))
        shared-branches (build-shared-branch-cursors! order items branch)
        warnings (collect-plan-warnings order raw-items resolved items worktrees?)
        external (skills/plan! ws pool {:skills-dir skills-dir :worktree-dir worktree-dir :items items})]
    (doseq [agent pool]
      (validate-scratch! agent (vals items)))
    {:settings settings :raw-items raw-items
     :planned (cond-> {:workspace (str (:root ws))
                       :agent (str/join "," pool)
                       :reasoning reasoning
                       :strategy strategy
                       :parallel parallel
                       :worktrees worktrees?
                       :worktree-dir worktree-dir
                       :mr any-open-mr?
                       :no-mr no-mr?
                       :order order
                       :items items
                       :shared-branches shared-branches
                       :warnings warnings}
                (or (next pool) (:agent-strategy opts)) (assoc :agent-strategy agent-strategy)
                (:quota-reserve opts) (assoc :quota-reserve (:quota-reserve opts))
                (seq (:agent-limits settings)) (assoc :agent-limits (:agent-limits settings))
                shared? (assoc :shared-mr true)
                external (merge external)
                instructions (assoc :instructions instructions)
                (:review-import-file opts) (assoc :import-results (read-review-import! ctx order items))
                branch-prefix (assoc :branch-prefix branch-prefix)
                any-open-mr? (assoc :mr-options (cond-> {:draft? mr-draft?}
                                                  shared? (merge (shared-mr-inputs! ws ctx))
                                                  target-opt (assoc :target target-opt)
                                                  (seq reviewers) (assoc :reviewers reviewers)
                                                  (seq assignees) (assoc :assignees assignees)))
                ticket-tracker (assoc :ticket-tracker ticket-tracker))}))

(defn plan
  "Validate every pool executable before starting a run."
  [ctx]
  (let [{:keys [planned settings]} (build-plan ctx)
        pool (:pool settings)]
    (when (next pool)
      (doseq [agent pool] (worker/check-available! agent)))
    planned))

;; ------------------------------------------------------------- draft formatting & warnings

(def ^:private decision-request
  ;; Match direct instructions at sentence or list boundaries, not mentions
  ;; like "should we ask the user?" or "do not ask the user".
  #"(?imx)(?:^\h{0,3}(?:(?:[-*+]|\d+[.)])\h+)?|[.!?]\h+)
          (?:please\s+)?
          (?:ask\s+(?:the\s+user|me)\s+
             (?:which|whether|what|when|where|who|how|if|for|before|to\s+(?:choose|decide|confirm|approve))
            |(?:consult|check\s+with|confirm\s+with)\s+(?:the\s+user|me))\b")

(defn- prompt-needs-decision? [doc]
  (let [{:keys [prompt answers]} (item/content doc)]
    ;; Answers are free text. Avoid second-guessing a recorded decision here.
    ;; Structured needs have already been checked independently by select-items.
    (and prompt
         (every? #(str/blank? (:text %)) answers)
         (re-find decision-request
                  (-> prompt
                      ;; item/content removed the item's own quote layer.
                      (str/replace #"(?ms)^\h*(```+|~~~+).*?(?:^\h*\1\h*$|\z)" "")
                      (str/replace #"(?m)^\h*>.*$" "")
                      (str/replace #"`[^`\n]*`|\"[^\"\n]*\"|“[^”\n]*”|'[^'\n]*'|‘[^’\n]*’" "…"))))))

(defn warn-done-at-policy!
  "Print any :done-at policy mismatch warning to stderr."
  [ws {:keys [order items]}]
  (let [live-items (cmd/lookup-fn (files/load-all ws))]
    (when-let [w (policy/done-at-warning (policy/live-done-at ws) order items live-items)]
      (u/warn! w))))

(defn- mode-checkout-col [{:keys [mode checkout]}]
  (if checkout
    (str (name mode) "/" checkout)
    (name mode)))

(defn- grants-col [grants]
  (if (seq grants)
    (str/join "," (sort (map name grants)))
    "none"))

(defn- mr-col [{:keys [mr-config existing-mr reviews]}]
  (cond
    reviews (str/join "," (map #(str (mr-col %) (cond (:plan-error %) "(unavailable)" (:context %) "(context)")) reviews))
    existing-mr (str (:ref existing-mr) "->" (:target existing-mr) "@" (:target-sha existing-mr))
    mr-config (str (if (:draft? mr-config) "draft" "yes") "->" (:target mr-config))
    :else "no"))

(defn- draft-mr-header [{:keys [mr mr-options]}]
  (if-not mr
    "no MR"
    (let [{:keys [draft? target reviewers assignees]} mr-options]
      (str/join " "
                (keep identity
                      [(if draft? "MR(draft)" "MR")
                       (when target (str "target=" target))
                       (when (seq reviewers) (str "reviewers=" (str/join "," reviewers)))
                       (when (seq assignees) (str "assignees=" (str/join "," assignees)))])))))

(defn- next-wave [{:keys [items worktrees parallel]} raw-items pending]
  ;; Assume each wave finishes together and external locks are free. Skip
  ;; dependencies and conflicts without consuming a slot or a rotation turn.
  (let [unfinished (set pending)]
    (loop [[id & more] pending wave [] locks #{} dirs #{}]
      (if (or (nil? id) (= parallel (count wave)))
        wave
        (let [it (items id)
              dir (when-not worktrees (:repo it))]
          (if (or (some unfinished (:waits (raw-items id)))
                  (some locks (:locks it)) (and dir (dirs dir)))
            (recur more wave locks dirs)
            (recur more (conj wave id) (into locks (:locks it)) (conj dirs dir))))))))

(defn- tied-agents [{:keys [agent-strategy pool busy scores]} agent]
  ;; Only the ranked policies fall back to pool order on equal scores.
  (when-let [rank (case agent-strategy
                    "most-quota" scores
                    "least-busy" #(get busy % 0)
                    nil)]
    (let [tied (filterv #(= (rank agent) (rank %)) pool)]
      (when (next tied) tied))))

(defn- estimates [{:keys [planned settings raw-items]} reports eligible]
  (loop [pending (:order planned) wave 1 state {:turn 0 :rows []}]
    (if (empty? pending)
      (:rows state)
      (let [parallel (:parallel planned)
            slots (reduce + (map #(min parallel (get (:agent-limits settings) % parallel)) eligible))
            ids (next-wave (assoc planned :parallel (min parallel slots)) raw-items pending)
            assign (fn [{:keys [turn busy] :as acc} id]
                     (let [inputs (assoc settings :busy busy)
                           admission (with-capacity (if reports (bquota/candidates inputs reports) inputs))
                           {:keys [agent turn-step]} (assignment (:pool settings) admission turn)
                           tied (tied-agents admission agent)]
                       (-> acc
                           (update :turn + (or turn-step 0))
                           (update-in [:busy agent] (fnil inc 0))
                           (update :rows conj (cond-> {:item id :agent agent :wave wave}
                                                tied (assoc :tied tied))))))]
        (policy/check! (seq ids) "dependencies changed during draft")
        (recur (into [] (remove (set ids)) pending) (inc wave)
               (reduce assign (assoc state :busy {}) ids))))))

(defn- missing-cli [agent]
  (try (worker/check-available! agent) nil
       (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- scheduling [{:keys [settings planned] :as plan} opts]
  (let [{:keys [pool agent-strategy quota-reserve]} settings
        missing (into {} (keep #(when-let [error (missing-cli %)] [% error])) pool)
        reports (when (bquota/quota-policy? settings)
                  (bquota/snapshot (remove missing pool) (select-keys opts [:q])))
        admission (if reports (bquota/candidates settings reports) settings)
        status (cond (seq missing) :missing-cli
                     (empty? (:pool admission)) :paused
                     :else :estimated)]
    {:status status :pool pool :strategy agent-strategy :reserve-percent quota-reserve
     :parallel (:parallel planned) :offline (boolean (:q opts))
     :policy (case agent-strategy
               "most-quota" "Highest headroom per worker, unknown or stale quota last. Ties favor fewer active workers, then pool order."
               "least-busy" "Fewest active workers, ties follow pool order."
               "ordered" "First eligible agent in pool order."
               "round-robin" "Rotate in pool order, skipping excluded agents.")
     :note "Estimates assume equal worker durations and free external locks. Dispatch rechecks availability."
     :agents (mapv (fn [a]
                     (let [{:keys [exclusion known]} (get-in admission [:decisions a])
                           reason (or (missing a) exclusion)]
                       (cond-> {:agent a :eligible (nil? reason) :limits (get reports a [])}
                         (get-in settings [:agent-limits a]) (assoc :worker-limit (get-in settings [:agent-limits a]))
                         reason (assoc :exclusion reason)
                         (false? known) (assoc :quota "unknown")))) pool)
     :assignments (if (= status :estimated) (estimates plan reports (:pool admission)) [])}))

(defn- schedule-lines [{:keys [status strategy reserve-percent policy note agents assignments]}]
  (concat [(str "Scheduling  " (name status) "  " strategy "  reserve=" reserve-percent "%")
           policy note]
          (mapcat (fn [{:keys [agent exclusion limits quota worker-limit]}]
                    (cons (str agent "  " (if exclusion (str "excluded: " exclusion) "eligible")
                               (when worker-limit (str "  worker-limit=" worker-limit))
                               (cond quota "  unknown quota"
                                     (and (empty? limits) (not exclusion)) "  quota not checked"))
                          (map quota/line limits))) agents)
          (for [{:keys [item agent wave tied]} assignments]
            (str "Estimate  " item "  " agent "  wave=" wave
                 (when tied (str "  tied in pool order=" (str/join "," tied)))))))

(defn draft
  "Validate and display the planned run without claiming, launching or pushing."
  [ctx]
  (let [ws (cmd/ws! ctx)
        done-at (policy/live-done-at ws)
        {:keys [planned settings raw-items] :as built} (build-plan ctx)
        {:keys [agent strategy parallel worktrees worktree-dir reasoning order items shared-branches warnings]} planned
        schedule (when (or (next (:pool settings)) (:agent-limits planned) (:agent-strategy planned) (:quota-reserve planned))
                   (scheduling built (:opts ctx)))
        _ (doseq [w warnings] (u/warn! w))
        _ (doseq [id order :when (prompt-needs-decision? (:doc (raw-items id)))]
            (u/warn! (str "warning: " id " prompt requests a user decision. Review it before running unattended.")))
        _ (warn-done-at-policy! ws planned)
        has-ticket-note? (boolean (some :ticket-note-target (vals items)))
        {:keys [title text]} (:mr-options planned)
        shared-lines (when (:shared-mr planned)
                       [(str "Shared MR title  " (or title "(from batch commit subjects)"))
                        (str "Shared MR description  " (or text "(list of all commit subjects)"))])
        header (str agent (when-let [s (:agent-strategy planned)] (str "  " s)) "  " (name strategy)
                    (when (:shared-mr planned) "  push once, open one MR after all succeed")
                    (when worktrees (str "  worktrees=" worktree-dir))
                    (when-let [dir (:skills-dir planned)] (str "  skills-dir=" dir))
                    (when-let [r (:quota-reserve planned)] (str "  reserve=" r "%"))
                    "  parallel=" parallel
                    (when (:instructions planned) "  shared-instructions=yes")
                    "  " (case strategy
                           :review-only "review checkout HEAD"
                           :existing-mr (cond
                                          (some policy/stage-review? (vals items)) "private line findings, runner stages drafts where granted, no submission"
                                          (:draft-review? (items (first order))) "private line findings, local only"
                                          (:review-only? (items (first order))) "review only, no conflict resolution"
                                          :else "review existing MRs")
                           (draft-mr-header planned)) "  " (or reasoning "default") "  " (count order) " items")
        cols (if has-ticket-note?
               "ITEM  MODE/CHECKOUT  LOCKS  GRANTS  BRANCH  BASE  MR  TICKET-NOTE  END-STATE  TITLE"
               "ITEM  MODE/CHECKOUT  LOCKS  GRANTS  BRANCH  BASE  MR  END-STATE  TITLE")
        rows (for [id order
                   :let [{:keys [locks grants branch base title ticket-note-target] :as it} (get items id)
                         grants (cond-> grants (:publish-review? it) (conj :mr-comment))
                         end-state (policy/target-completion-state done-at it)]]
               (str/join "  " (if has-ticket-note?
                                [id
                                 (mode-checkout-col it)
                                 (if (seq locks) (str/join "," locks) "-")
                                 (grants-col grants)
                                 (or branch "-")
                                 (or base "-")
                                 (mr-col it)
                                 (or ticket-note-target "-")
                                 (name end-state)
                                 title]
                                [id
                                 (mode-checkout-col it)
                                 (if (seq locks) (str/join "," locks) "-")
                                 (grants-col grants)
                                 (or branch "-")
                                 (or base "-")
                                 (mr-col it)
                                 (name end-state)
                                 title])))]
    (doseq [a (:agents schedule) :when (and (:exclusion a) (empty? (:limits a)))]
      (u/warn! (:exclusion a)))
    {:exit (when (= :missing-cli (:status schedule)) u/exit-error)
     :data (-> planned
               (cond-> schedule (assoc :scheduling schedule))
               (cond-> (:shared-mr planned)
                 (update :mr-options assoc
                         :title-source (if title :custom :commit-subjects)
                         :text-source (if text :custom :commit-subjects)))
               (dissoc :warnings :instructions :skills-digest)
               (cond-> (:instructions planned) (assoc :shared-instructions true))
               (assoc :items (into {} (map (fn [[id it]]
                                             [id (cond-> (-> it
                                                             (select-keys [:id :mode :checkout :repo :worktree
                                                                           :branch :base :grants :locks :title :reviews :existing-mr :review-only? :publish-review? :draft-review?
                                                                           :live-tests? :test-resources :test-checks])
                                                             (update :grants #(vec (sort (map name (cond-> % (:publish-review? it) (conj :mr-comment))))))
                                                             (assoc :mr (boolean (or (:mr-config it) (:existing-mr it) (:reviews it)))
                                                                    :end-state (policy/target-completion-state done-at it)))
                                                   (:mr-config it) (assoc :mr-config (:mr-config it))
                                                   (:ticket-note-target it) (assoc :ticket-note-target (:ticket-note-target it)))])
                                           items))
                      :shared-branches shared-branches))
     :text (str/join "\n" (concat [header] shared-lines [cols] rows (when schedule (schedule-lines schedule))))}))
