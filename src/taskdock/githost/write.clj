(ns taskdock.githost.write
  "Merge-request writes: read the target, show a draft or check gates and apply, then verify."
  (:require [cheshire.core :as json]
            [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.githost.core :as host]
            [taskdock.githost.diff :as diff]
            [taskdock.item :as item]
            [taskdock.lookups :as lookups]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

;; ------------------------------------------------------------- host & field helpers

(defn- live!
  "Read fresh adapter data and report a missing or invalid MR."
  [adapter operation ref & args]
  (let [result (apply (operation adapter) ref args)]
    (cond
      (:error result) (u/fail! u/exit-error (:error result))
      (:missing result) (u/fail! u/exit-error (str "merge request not found: " ref))
      :else result)))

(defn- find-thread
  "Find the thread within the MR, comparing IDs as displayed by the CLI."
  [threads thread]
  (some #(when (= thread (str (:id %))) %) threads))

(defn- username-set
  "Lower-cased set of usernames for order- and case-insensitive comparison."
  [names]
  (into #{} (map str/lower-case) names))

(defn- normalized-text [adapter text]
  ((or (:normalize-text adapter) #(str/replace % #"\r\n?" "\n")) (or text "")))

(defn checkpoint-fields
  "Keep MR comparison and audit keys without saving the commit prose sent to the host.
  Normalize descriptions exactly as for read-back before computing their digests."
  [adapter fields]
  (cond-> fields
    (contains? fields :title) (assoc :title {::digest (u/text-digest (:title fields))})
    (contains? fields :text) (assoc :text {::digest (u/text-digest (normalized-text adapter (:text fields)))})))

(defn- same-field?
  "Compare descriptions as hosts store them and compare usernames without regard to order or case."
  [adapter field a b]
  ;; CLI plans and older checkpoints still hold the original strings.
  (if (and (#{:title :text} field) (map? a) (::digest a))
    (= a (get (checkpoint-fields adapter {field b}) field))
    (case field
      :text (= (normalized-text adapter a) (normalized-text adapter b))
      (:assignees :reviewers) (= (username-set a) (username-set b))
      (= a b))))

;; ------------------------------------------------------------- username & people resolution

(def ^:private github-user-re #"^[A-Za-z0-9](?:[A-Za-z0-9_-]{0,37}[A-Za-z0-9])?$")
(def ^:private gitlab-user-re #"^[A-Za-z0-9_][A-Za-z0-9_.-]*$")

(defn valid-username?
  "True when username is syntactically valid for host kind (:github, :gitlab, or nil)."
  [kind username]
  (and (string? username)
       (not (str/blank? username))
       (case kind
         :github (and (boolean (re-matches github-user-re username))
                      (not (str/includes? username "--")))
         (and (boolean (re-matches gitlab-user-re username))
              (not (str/ends-with? username "."))
              (not (str/includes? username ".."))))))

(defn validate-usernames!
  "Validate reviewer or assignee usernames strictly offline without contacting the host.
  `flag` names the option in error messages (e.g. :reviewer or \"--reviewer\").
  Returns a vector of distinct trimmed usernames, or fails with exit 1 on invalid syntax."
  [kind flag names]
  (let [flag-str (if (keyword? flag) (str "--" (name flag)) (str flag))
        cleaned (mapv #(str/trim (str %)) names)]
    (doseq [u cleaned]
      (when-not (valid-username? kind u)
        (u/fail! u/exit-error
                 (str "invalid " (when kind (str (name kind) " "))
                      "username for " flag-str ": " (pr-str u)))))
    (vec (distinct cleaned))))

(defn- resolve-people
  "Validate username syntax offline and resolve every requested username via the host
  adapter, sharing lookups across both roles."
  [adapter roles]
  (let [kind (:kind adapter)
        lookup (memoize (fn [username]
                          (or ((:lookup-user adapter) username)
                              (u/fail! u/exit-error (str "unknown " (name kind)
                                                         " user: " username)))))]
    (into {}
          (for [[flag field names] roles
                :when (seq names)]
            (let [valid (validate-usernames! kind flag names)]
              [field (vec (distinct (map lookup valid)))])))))

(defn- read-people-flag!
  "Read a comma-list username flag from opts when present, failing on an empty list."
  [opts flag]
  (when (contains? opts flag)
    (let [names (u/split-lists (get opts flag))]
      (when (empty? names)
        (u/fail! u/exit-error (str "--" (name flag) " needs at least one username")))
      names)))

(defn- people-plan
  "Resolve every requested username before applying any write, sharing lookups across both roles."
  [adapter opts]
  (let [roles (for [[flag field] [[:assignee :assignees] [:reviewer :reviewers]]
                    :let [names (read-people-flag! opts flag)]
                    :when names]
                [flag field names])]
    (resolve-people adapter roles)))

;; ------------------------------------------------------------- open planning

(defn plan-open
  "Validate fields, resolve users and target branch, and check for an existing open MR
  for `source` -> `target` in `repo`. Returns the open plan map:
  `{:op :open :repo ... :source ... :target ... :fields ... :people ...}` (plus `:sha`
  when supplied). Fails with exit 1 if validation fails or an open MR already exists."
  [host {:keys [repo source target title text draft assignees reviewers sha]}]
  (when (or (not (string? repo)) (str/blank? repo))
    (u/fail! u/exit-error "--repo is required"))
  (when (or (not (string? source)) (str/blank? source))
    (u/fail! u/exit-error "--source is required"))
  (when (or (not (string? title)) (str/blank? title))
    (u/fail! u/exit-error "--title is required"))
  (when (and (some? sha) (or (not (string? sha)) (str/blank? sha)))
    (u/fail! u/exit-error "invalid head SHA for MR open plan"))
  (when-let [validate (:validate-title host)] (validate title))
  (when (and (some? text) (:validate-text host)) ((:validate-text host) text))
  (let [people (resolve-people host [[:assignee :assignees assignees]
                                     [:reviewer :reviewers reviewers]])
        fields (cond-> (update-vals people #(mapv :username %))
                 true (assoc :title title :draft (boolean draft))
                 (some? text) (assoc :text text))
        {:keys [repo target existing]} ((:open-target host) repo source target)]
    (when existing
      (u/fail! u/exit-error (str "an open merge request already exists for these branches: " existing)))
    (cond-> {:op :open :repo repo :source source :target target :fields fields :people people}
      sha (assoc :sha sha))))

;; ------------------------------------------------------------- CLI write planning

(defn- target-ref!
  "Resolve once so the draft, item grant, write, audit and read-back use the same project."
  [adapter ctx]
  (host/pin-ref! adapter (str/trim (cmd/arg! ctx 0 "REF")) false))

(defn- field-plan!
  "Plan creation or keep only the fields that differ from the live MR."
  [adapter op {:keys [opts] :as ctx}]
  (let [opening? (= :open op)
        {:keys [draft ready]} opts
        _ (when (and draft ready)
            (u/fail! u/exit-error "give either --draft or --ready"))]
    (if opening?
      (let [title (cmd/opt! ctx :title)
            text (when (or (contains? opts :text) (contains? opts :text-file))
                   (writes/text-input! ctx))
            assignees (read-people-flag! opts :assignee)
            reviewers (read-people-flag! opts :reviewer)
            repo (cmd/opt! ctx :repo)
            source (cmd/opt! ctx :source)
            target (when (contains? opts :target) (cmd/opt! ctx :target))]
        (plan-open adapter (cond-> {:repo repo :source source :target target
                                    :title title :draft (boolean draft)}
                             (some? text) (assoc :text text)
                             assignees (assoc :assignees assignees)
                             reviewers (assoc :reviewers reviewers))))
      (let [title (when (contains? opts :title) (cmd/opt! ctx :title))
            _ (when-let [validate (and title (:validate-title adapter))] (validate title))
            people (people-plan adapter opts)
            fields (cond-> (update-vals people #(mapv :username %))
                     title (assoc :title title)
                     (or (contains? opts :text) (contains? opts :text-file))
                     (assoc :text (writes/text-input! ctx))
                     (or draft ready) (assoc :draft (boolean draft)))
            ref (target-ref! adapter ctx)
            current (live! adapter :mr-fields ref)
            fields (into {} (remove (fn [[k v]] (same-field? adapter k v (get current k)))) fields)]
        (when-not (host/same-host? ref (:url current))
          (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        {:op op :ref ref :url (:url current) :title (:title current)
         :current current :fields fields :people (select-keys people (keys fields))
         :noop? (empty? fields)}))))

(defn- state-plan!
  "A repeated transition leaves both state and conversation alone."
  [adapter op {:keys [opts] :as ctx}]
  (let [ref (target-ref! adapter ctx)
        {:keys [state title url]} (live! adapter :mr-info ref)
        after (if (= op :close) :closed :opened)
        text (when (or (:text opts) (:text-file opts)) (writes/text-input! ctx))]
    (when-not (host/same-host? ref url)
      (u/fail! u/exit-error "the MR URL does not match the configured git host"))
    (when-not (#{:opened :closed} state)
      (u/fail! u/exit-error (str "cannot " (name op) " " ref " in state " (name state))))
    (when (and text (str/blank? text))
      (u/fail! u/exit-error "give nonblank comment text or omit it"))
    (cond-> {:op op :ref ref :title title :url url :before state :after after :noop? (= state after)}
      text (assoc :text text))))

(defn- resolution-plan!
  "Check every ID against one live MR snapshot before authorizing any writes."
  [adapter ref ctx]
  (let [ids (distinct (u/split-lists (rest (:args ctx))))
        _ (when-not (seq ids) (u/fail! u/exit-error "missing THREAD"))
        threads (live! adapter :mr-threads ref)
        after (not (get-in ctx [:opts :unresolve]))
        rows (mapv (fn [id]
                     (let [{:keys [resolved file line notes] :as target} (find-thread threads id)]
                       (when-not target
                         (u/fail! u/exit-error (str "thread " id " not found on " ref)))
                       (when (nil? resolved)
                         (u/fail! u/exit-error (str "thread " id " cannot be resolved")))
                       {:thread id :before resolved :file file :line line
                        :summary (some->> notes (remove :system) first :text str/split-lines first)}))
                   ids)]
    (cond-> {:resolutions rows :after after :noop? (every? #(= after (:before %)) rows)}
      ;; Keep the original single-thread JSON fields.
      (= 1 (count rows)) (merge (select-keys (first rows) [:thread :before])))))

(defn- comment-plan!
  "Read the MR and check thread membership before building the draft or sending a write."
  [adapter op ctx]
  (let [ref (target-ref! adapter ctx)
        thread (when (= :reply op) (cmd/arg! ctx 1 "THREAD"))
        text (when (#{:note :reply} op) (writes/text-input! ctx))
        {:keys [url title] :as mr} (live! adapter :mr-info ref)
        _ (when-not (host/same-host? ref url)
            (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        ;; A GitHub mutation takes a global thread ID, so verify membership on the selected PR.
        target (when thread (find-thread (live! adapter :mr-threads ref) thread))]
    (when (and thread (nil? target))
      (u/fail! u/exit-error (str "thread " thread " not found on " ref)))
    (when (= :reply op)
      ;; GitLab turns a single comment into a thread on reply. System events can
      ;; also appear alongside comments in a thread that accepts replies.
      (when (and (= :gitlab (:kind adapter)) (every? :system (:notes target)))
        (u/fail! u/exit-error "cannot reply to a GitLab system note"))
      (when (and (= :github (:kind adapter)) (nil? (:resolved target)))
        (u/fail! u/exit-error "GitHub only supports replies to review threads. Use mr note for a general comment.")))
    (cond-> (with-meta {:op op :ref ref :title title :url url} (meta mr))
      thread (assoc :thread thread)
      (some? text) (assoc :text text)
      (= :resolve op) (merge (resolution-plan! adapter ref ctx)))))

(defn- named-by-item?
  "Compare canonical MR refs, including project aliases and full URLs on the target host.
  short is the item's unaliased short ref that resolved to the target, or nil."
  [env it {:keys [ref url]} short]
  (let [key (lookups/mr-key env ref)]
    (when it
      (some #(and (host/same-host? % url) (or (= short %) (= key (lookups/mr-key env %))))
            (lookups/mr-refs env (lookups/item-text it))))))

(defn- resolve-short-ref!
  "The item's unaliased short ref (`widget!12`) that a live search resolves to the plan's MR,
  or nil. Searches only when a recorded grant depends on it, and only for the target's own
  project name and MR number. A failed or ambiguous search warns and leaves the gate closed."
  [{:keys [ws] adapter :host :as env} it {:keys [ref] :as plan} required]
  (when (and it
             (not (named-by-item? env it plan nil))
             (some #(= :grant (:basis %)) (writes/gate-checks ws it true required nil)))
    (let [key (lookups/mr-key env ref)
          ;; No offline key means that no alias pins the name. An alias takes precedence.
          candidate? #(and (nil? ((:ref-key adapter) %)) (str/ends-with? key (str "/" %)))]
      (when-let [short (first (filter candidate? (lookups/mr-refs env (lookups/item-text it))))]
        (try
          (when (= key (host/pin-ref! adapter short false)) short)
          (catch Exception e
            (u/warn! (str (:id it) " names " short ", but its grant does not cover " key ": "
                          (ex-message e) ". If the item means this merge request, link the full ref: "
                          "taskdock link " (:id it) " --mr " (u/shell-quote key)))
            nil))))))

(defn- open-thread-ids
  "List unresolved review threads, skipping conversation notes without a resolution state."
  [adapter ref]
  (into [] (comp (filter #(false? (:resolved %))) (map (comp str :id)))
        (live! adapter :mr-threads ref)))

(defn- require-reviewed-head!
  "Match the reviewed prefix locally. Keep the full live SHA in the plan for the host."
  [expected sha action]
  (when (or (not (string? sha)) (str/blank? sha))
    (u/fail! u/exit-error "the merge request head SHA is unavailable"))
  (when (and expected (not (str/starts-with? (str/lower-case sha) (str/lower-case expected))))
    (u/fail! u/exit-conflict (str "the merge request head changed; review the new head before " action)))
  (when-not (and (#{40 64} (count sha)) (re-matches #"(?i)[0-9a-f]+" sha))
    (u/fail! u/exit-error "the host did not return the full merge request head SHA")))

(defn- line-number!
  "Accept a positive integer from a flag or JSON."
  [value field]
  (let [n (if (string? value) (parse-long value) value)]
    (when-not (and (integer? n) (pos? n) (<= n Long/MAX_VALUE))
      (u/fail! u/exit-error (str (name field) " must be a positive integer")))
    n))

(defn- inline-input!
  "Check one inline comment before consulting the host's diff."
  [{:keys [file text] :as comment}]
  (when-not (and (map? comment) (every? #{:file :text :line :old-line} (keys comment))
                 (string? file) (not (str/blank? file))
                 (string? text) (not (str/blank? text))
                 (some #(contains? comment %) [:line :old-line]))
    (u/fail! u/exit-error "each line comment needs a file, line and/or old-line, and nonblank text"))
  (reduce (fn [m field]
            (if (contains? m field) (update m field line-number! field) m))
          comment [:line :old-line]))

(defn- review-comment!
  "Accept either JSON spelling without silently overwriting a pin or its text."
  [comment]
  (when-not (map? comment)
    (u/fail! u/exit-error "each line comment must be a JSON object"))
  (let [aliases {:body :text :old_line :old-line}]
    (doseq [[alias field] aliases]
      (when (and (contains? comment alias) (contains? comment field))
        (u/fail! u/exit-error (str "give only one of " (name alias) " and " (name field)))))
    (inline-input! (set/rename-keys comment aliases))))

(defn- review-comments!
  "Read all line comments from a review file, without echoing invalid input."
  [{:keys [opts] :as ctx}]
  (when (contains? opts :comments-file)
    (let [raw (writes/text-input! (assoc ctx :opts {:text-file (cmd/opt! ctx :comments-file)}))
          ;; Reject trailing values too. A valid array followed by another action
          ;; is not a single list of new comments.
          comments (try (let [values (json/parsed-seq (java.io.StringReader. raw) true)]
                          (when-not (next values) (first values)))
                        (catch Exception _ (u/fail! u/exit-error "--comments-file is not valid JSON")))]
      (when-not (and (vector? comments) (seq comments))
        (u/fail! u/exit-error "--comments-file must contain a nonempty JSON array"))
      (mapv review-comment! comments))))

(defn- inline-plan!
  "Pin a note or a batch of review comments to the current head and the actual diff lines."
  [adapter op apply? {:keys [opts] :as ctx} {:keys [ref text] :as plan}]
  (let [position (select-keys opts [:file :line :old-line])
        comments (case op
                   :note (when (seq position) [(inline-input! (assoc position :text text))])
                   (:review :stage-review) (review-comments! ctx)
                   nil)
        expected (:sha opts)
        sha (:sha (meta plan))]
    (when (= :review op)
      (cond
        (and (nil? text) (= :github (:kind adapter)))
        (u/fail! u/exit-error "GitHub requires overall review text; give --text or --text-file")
        (and (nil? text) (empty? comments) (= "COMMENT" (:event plan)))
        (u/fail! u/exit-error "--comment requires text or line comments")
        (and (some? text) (str/blank? text))
        (u/fail! u/exit-error "overall review text must not be blank")))
    (when (and expected (empty? comments))
      (u/fail! u/exit-error "--sha requires a line comment or --comments-file"))
    (if (seq comments)
      (do
        (when (and apply? (nil? expected))
          (u/fail! u/exit-error (str "give --sha with the reviewed head shown by mr draft " (name op))))
        (require-reviewed-head! expected sha "commenting")
        (merge (cond-> (assoc plan :sha sha) (= :note op) (dissoc :text))
               (live! adapter :line-plan ref sha comments)))
      plan)))

(defn- stage-review-plan!
  "Resolve only new line comments. The token owner determines whose private
  drafts will be visible in the host UI."
  [adapter apply? ctx]
  (cmd/opt! ctx :comments-file)
  (let [plan (inline-plan! adapter :stage-review apply? ctx (comment-plan! adapter :stage-review ctx))
        {:keys [id username]} ((:viewer adapter))]
    (when-not (pos-int? id)
      (u/fail! u/exit-error "the git host did not identify the authenticated reviewer"))
    (let [plan (assoc plan :reviewer-id id :reviewer username)]
      ;; The adapter checks on every HTTP write attempt. Check explicitly
      ;; for a preview so existing drafts surface without entering the write path.
      (when-not apply? ((:check-inline-review! adapter) plan))
      plan)))

(defn- approval-plan!
  "Plan approval and resolution independently, using the authenticated reviewer's state."
  [adapter {:keys [ref sha] :as plan} {:keys [unapprove resolve]}]
  (let [{:keys [approved? approved-head?]} (live! adapter :own-approval ref sha)]
    (if unapprove
      (assoc (dissoc plan :sha) :unapprove true :noop? (not approved?))
      (let [threads (when resolve (open-thread-ids adapter ref))]
        (cond-> (assoc plan :unapprove false :already-approved approved-head?
                       :noop? (and approved-head? (empty? threads)))
          (some? threads) (assoc :threads threads))))))

(def ^:private gitlab-reviewer-limit
  "GitLab Community Edition keeps only one reviewer per merge request.")

(defn- require-gitlab-reviewer!
  "Check the token owner before posting comments. GitLab checks only on the later status mutation."
  [adapter {:keys [ref] :as plan}]
  (let [{:keys [id username]} ((:viewer adapter))
        reviewers (:reviewers (meta plan))]
    (when-not id
      (u/fail! u/exit-error "GitLab did not identify the authenticated user"))
    (when-not (vector? reviewers)
      (u/fail! u/exit-error (str "GitLab did not report the reviewers on " ref)))
    (when-not (some #(= id (:id %)) reviewers)
      (u/fail! u/exit-error
               (str (or username "The authenticated GitLab user") " is not a reviewer on " ref
                    ". Current reviewers: " (if (seq reviewers) (str/join ", " (map :username reviewers)) "none")
                    ". Use taskdock mr edit " (u/shell-quote ref) " --reviewer " (u/shell-quote (or username "USER"))
                    ". " gitlab-reviewer-limit)))))

(defn- review-plan!
  "Select the review event or host fallback."
  [adapter {:keys [opts] :as ctx}]
  (let [{:keys [comment request-changes]} opts]
    (when (or (and comment request-changes)
              (not (or comment request-changes (:comments-file opts))))
      (u/fail! u/exit-error "give exactly one of --comment and --request-changes"))
    (when (= "-" (:comments-file opts) (:text-file opts))
      (u/fail! u/exit-error "only one of --text-file and --comments-file may read stdin"))
    (let [plan (comment-plan! adapter :review ctx)
          text (when (or (:text opts) (:text-file opts))
                 (writes/text-input! ctx))
          supported? (:request-changes-supported? adapter)]
      (when (and request-changes (= :gitlab (:kind adapter)))
        (require-gitlab-reviewer! adapter plan))
      (let [note-only (boolean (and request-changes supported? (not (supported?))))
            state-only (and request-changes (= :gitlab (:kind adapter))
                            (nil? text) (nil? (:comments-file opts)))]
        (when (and state-only note-only)
          (u/fail! u/exit-error "Requesting changes is unavailable on this GitLab instance"))
        (cond-> (assoc plan :text text :event (if request-changes "REQUEST_CHANGES" "COMMENT")
                       :note-only note-only)
          state-only (assoc :state-only true))))))

(defn- resolution
  "Render the boolean resolution state."
  [resolved]
  (if resolved "resolved" "unresolved"))

(defn- merge-plan!
  "Require an approved, conflict-free head with passing checks or an explicit no-checks choice."
  [adapter apply? {:keys [opts] :as ctx}]
  (let [ref (target-ref! adapter ctx)
        expected (:sha opts)
        _ (when (and apply? (nil? expected))
            (u/fail! u/exit-error "give --sha with the reviewed head shown by mr draft merge"))
        {:keys [url title state draft target checks mergeability mergeability-hint] :as detail}
        (live! adapter :mr-detail ref :merge)
        {:keys [sha approved? approval-basis ready? readiness-status no-checks?]} (:merge (meta detail))]
    (cond
      (not (host/same-host? ref url)) (u/fail! u/exit-error "the MR URL does not match the configured git host")
      (or draft (= :draft state)) (u/fail! u/exit-error "cannot merge a draft merge request")
      (not= :opened state) (u/fail! u/exit-error "the merge request must be open")
      (= "conflicts" mergeability) (u/fail! u/exit-error "the merge request has conflicts")
      mergeability-hint (u/fail! u/exit-error (str "the host has not confirmed merge readiness: "
                                                   mergeability ". " mergeability-hint))
      (and (not no-checks?) (not= "success" checks))
      (u/fail! u/exit-error (str "the pipeline or required checks have not passed: " (or checks "unknown")))
      (and (:no-checks opts) (not no-checks?))
      (u/fail! u/exit-error "--no-checks cannot be used when checks exist; review a draft without it")
      (not approved?) (u/fail! u/exit-error "required approvals are missing or could not be confirmed")
      (not ready?) (u/fail! u/exit-error (str "the host has not confirmed merge readiness: "
                                              (or readiness-status mergeability "unknown")
                                              (when (= "UNKNOWN" readiness-status)
                                                ". Retry shortly."))))
    (require-reviewed-head! expected sha "merging")
    (when no-checks?
      ((:confirm-no-checks! adapter) ref detail)
      (when-not (:no-checks opts)
        (u/fail! u/exit-error "no pipeline or checks found; use --no-checks only for a repository without CI")))
    ;; Every refusal above has passed: keep the values checked, so the draft can show them.
    (merge (cond-> {:op :merge :ref ref :url url :title title :sha sha :target target
                    :checks checks
                    :approvals (cond-> (select-keys (:approvals detail) [:given :required])
                                 approval-basis (assoc :confirmed-by approval-basis))
                    :readiness (cond-> {:mergeability mergeability}
                                 (and readiness-status (not= readiness-status mergeability))
                                 (assoc :status readiness-status))}
             no-checks? (assoc :no-checks true))
           ((:merge-options adapter) ref detail opts))))

;; ------------------------------------------------------------- draft & hash rendering

(defn- merge-checks-draft
  "Render the checks, approvals and readiness that merge-plan! confirmed."
  [{:keys [checks no-checks approvals readiness]}]
  (let [{:keys [given required confirmed-by]} approvals
        counts (str/join ", " (cond-> []
                                (some? given) (conj (str given " given"))
                                (some? required) (conj (str required " required"))))
        approval (cond
                   (and (seq counts) confirmed-by) (str counts "; confirmed by " confirmed-by)
                   confirmed-by (str "confirmed by " confirmed-by)
                   (seq counts) counts
                   :else "confirmed")]
    (str "\nChecks: " (if no-checks "none ran (explicit --no-checks)" checks)
         "\nApprovals: " approval
         "\nReadiness: " (:mergeability readiness)
         (when-let [status (:status readiness)] (str ", merge state " status)))))

(defn- field-draft
  "Display the branches on creation and the fields to be written."
  [{:keys [op repo source target fields]}]
  (str (when (= :open op) (str "Open in " repo "\nBranches: " source " -> " target))
       (when (contains? fields :title) (str "\nTitle: " (:title fields)))
       (when (contains? fields :text) (str "\nDescription:\n" (:text fields)))
       (when (contains? fields :draft) (str "\nStatus: " (if (:draft fields) "draft" "ready")))
       (when-let [names (:assignees fields)] (str "\nAssignees: " (str/join ", " names)))
       (when-let [names (:reviewers fields)] (str "\nReviewers: " (str/join ", " names)))))

(defn- hashed-change
  "The part of a plan that --draft-hash covers: the operation, the target, what is sent and,
  for an edit, the old values. Left out are the title, checks, approvals and readiness."
  [env {:keys [op ref fields people current comments] :as plan}]
  (cond-> (select-keys plan [:op :ref :repo :source :target :fields :thread :before :after :text
                             :resolutions :event :note-only :as-thread :sha :method :squash
                             :delete-source-branch :no-checks :reviewer-id
                             ;; The base of a GitLab line comment moves without a new head.
                             :diff-refs])
    ;; widget!12 means another MR once its project alias in the config changes.
    ref (assoc :ref (lookups/mr-key env ref))
    (= :edit op) (assoc :before (into {} (for [k (keys fields)
                                               :let [v (get current k)]]
                                           ;; Hosts list people in no fixed order.
                                           [k (if (#{:assignees :reviewers} k) (sort (username-set v)) v)])))
    ;; A username can pass to another account, and GitLab takes ids.
    (seq people) (assoc :people-ids (update-vals people #(mapv :id %))
                        :before-people-ids (update-vals (select-keys (:people-ids current) (keys people)) sort))
    (seq comments) (assoc :comments (mapv #(select-keys % [:file :old-path :new-path :line :old-line :code :text])
                                          comments))))

(defn- resolution-draft
  "Include the opening comment even for threads that will be skipped."
  [{:keys [resolutions after]}]
  (str/join "\n"
            (for [{:keys [thread before file line summary]} resolutions]
              (str "Thread: " thread "  "
                   (if (= before after)
                     (str "skip (already " (resolution after) ")")
                     (str (resolution before) " -> " (resolution after)))
                   (when file (str "  " file (when line (str ":" line))))
                   "  " summary))))

(defn- draft
  "Show the intended change, gate status and draft hash, or report a no-op."
  [{:keys [op ref title thread before after text noop? event note-only unapprove threads already-approved as-thread
           comments sha] :as plan} checks draft-hash]
  (let [gate-lines (for [{:keys [gate granted forbidden]} checks]
                     (str "\n" (name gate) ": "
                          (cond forbidden "forbidden" granted "granted" :else "not granted")))]
    {:text (if noop?
             (case op
               :edit (str ref " already has the requested fields. Nothing to do.")
               (:close :reopen) (str ref " already " (name after) ". Nothing to do.")
               :approve (if unapprove
                          (str ref ": nothing to withdraw")
                          (str ref " already approved."))
               :resolve (str ref " Nothing to do.\n" (resolution-draft plan)))
             (str "Draft" (when (and ref (or (not= op :approve) unapprove)) (str "\n" ref " — " title))
                  (when (= :reply op) (str "\nThread: " thread))
                  (case op
                    (:open :edit) (field-draft plan)
                    (:close :reopen) (str "\nState: " (name before) " -> " (name after)
                                          "\nDelete source branch: no"
                                          (when text (str "\nComment:\n" text)))
                    :resolve (str "\n" (resolution-draft plan))
                    :merge (str "\nTarget branch: " (:target plan)
                                "\nMerge method: " (:method plan)
                                "\nDelete source branch: " (if (:delete-source-branch plan) "yes" "no")
                                "\nHead: " (:sha plan)
                                (merge-checks-draft plan))
                    :stage-review (str "\nPrivate inline drafts for "
                                       (when-let [user (:reviewer plan)] (str user " "))
                                       "(account " (:reviewer-id plan) "). No review will be submitted.")
                    :review (str "\nReview: " event
                                 (when note-only
                                   (str " (request changes unavailable; "
                                        (cond
                                          (seq comments) "submit a comment review"
                                          as-thread "post as a thread"
                                          :else "post as a note")
                                        ")"))
                                 "\n" (if (:state-only plan) "No comment will be posted." (or text "No overall text.")))
                    :approve (str (cond unapprove "\nWithdraw approval"
                                        already-approved "\nAlready approved"
                                        :else "\nApprove")
                                  (when (some? threads)
                                    (str "\nResolve threads: " (if (seq threads) (str/join ", " threads) "none"))))
                    (when text (str "\nComment:\n" text)))
                  (when as-thread "\nComment type: resolvable general thread")
                  (when (seq comments)
                    (str "\nHead: " sha
                         (apply str (for [comment comments]
                                      (str "\n" (diff/location comment)
                                           "\n  | " (:code comment) "\n" (:text comment))))))
                  "\nGates:" (apply str gate-lines)
                  (when draft-hash (str "\nDraft hash: " draft-hash))
                  (when (seq comments)
                    (str (if (= op :stage-review) "\nTo stage privately, use --sha " "\nTo post, use --sha ") sha))))
     :data (cond-> {:draft (not noop?) :no-op (boolean noop?)
                    :changes [(dissoc plan :url :noop? :current :people :source-repo :source-branch :diff-refs
                                      :host-deletes-branch?)] :gates checks}
             ;; Only the user approves, and the host receives the full SHA.
             (not= :approve op) (assoc :draft-hash draft-hash))}))

;; ------------------------------------------------------------- read-back verification

(defn- matching-note?
  "Match the server-issued ID and text after host normalization."
  [adapter id text note]
  (and (= id (:id note))
       (string? (:text note))
       (same-field? adapter :text text (:text note))))

(defn- verified-comment?
  "Check the comment in the same form in which the host stored it."
  [adapter {:keys [comments as-thread ref text] :as plan} {:keys [id] :as receipt}]
  (cond
    (seq comments) ((:verify-inline adapter) plan receipt)
    as-thread ((:verify-thread adapter) plan receipt)
    id (matching-note? adapter id text ((:read-note adapter) ref id))))

(defn- check-gitlab-reviewers!
  "A successful edit can silently drop reviewers. Name each one missing from the read-back."
  [ref requested actual]
  (let [kept (username-set actual)
        missing (remove #(kept (str/lower-case %)) requested)]
    (when (seq missing)
      (u/fail! u/exit-manual
               (str ref ": read-back did not show " (str/join ", " missing)
                    " in the GitLab reviewer list. " gitlab-reviewer-limit)
               {:writes/mismatch? true}))))

(defn- verified?
  "Read back the requested fields, exact note, or resolution of the original thread."
  [adapter {:keys [op ref thread text after fields source target sha comments] :as plan}
   {:keys [id] result-ref :ref :as receipt}]
  (case op
    (:open :edit) (let [target-ref (or result-ref ref)
                        actual (live! adapter :mr-fields target-ref)]
                    (when (and (= :gitlab (:kind adapter)) (:reviewers fields))
                      (check-gitlab-reviewers! target-ref (:reviewers fields) (:reviewers actual)))
                    (and (every? (fn [[k v]] (same-field? adapter k v (get actual k))) fields)
                         (or (= :edit op)
                             (and (= :opened (:state actual))
                                  (= source (:source actual))
                                  (= target (:target actual))
                                  (or (nil? sha) (= sha (:sha actual)))))))
    :note (verified-comment? adapter plan receipt)
    :review (and (or (:state-only plan)
                     (and (not (seq comments)) (not= :gitlab (:kind adapter)))
                     (verified-comment? adapter plan receipt))
                 ((:verify-review adapter) plan receipt))
    :approve ((:verify-review adapter) plan receipt)
    :merge (= :merged (:state (live! adapter :mr-info ref)))
    (:close :reopen) (= after (:state (live! adapter :mr-info ref)))
    :reply (when id
             (let [target (find-thread (live! adapter :mr-threads ref) thread)]
               (some #(matching-note? adapter id text %) (:notes target))))
    :resolve (= after (:resolved (find-thread (live! adapter :mr-threads ref) thread)))))

(defn known-github-issues
  "Resolve GitHub issue numbers mentioned in item `it` that are confirmed not to be pull
  requests, before taking the item write lock. Unreadable or new refs stay unclassified."
  [ws it]
  (if (and (= :github (get-in ws [:config :tickets :adapter]))
           (nil? (item/produced-mrs (:doc it))))
    (let [env (lookups/env ws false)
          refs (lookups/ticket-refs env (lookups/item-text it))
          found (lookups/tickets! env refs)]
      (set (for [r refs :when (false? (:pull-request (get found (lookups/ticket-key env r))))]
             r)))
    #{}))

;; ------------------------------------------------------------- composable open & reconciliation API

(defn- audit-entry
  "The writes.log entry for a plan. extra adds what the receipt says about the change."
  [by it approved checks {:keys [comments] :as plan} ref changed extra]
  (let [{:keys [gate basis]} (first checks)]
    {:time (u/utc-str) :by by :item (:id it) :ref ref
     :change (cond-> (merge (select-keys plan [:op :thread :before :after :repo :source :target
                                               :event :unapprove :sha :method :as-thread
                                               :squash :delete-source-branch :no-checks])
                            extra)
               (seq comments) (assoc :lines (mapv #(select-keys % [:file :line :old-line]) comments))
               (seq changed) (assoc :fields (sort (keys changed))))
     :gate gate :basis basis
     :approval (when (= basis :approval) approved)}))

(defn create-mr!
  "Execute an `:open` plan through `writes/apply-checked!`, invalidate lookup caches, and
  append the audit entry to `writes.log`, without linking the item or running read-back
  verification yet.

  `env` is `{:ws ws :host adapter :check-gates (fn [ws it] checks)}` (with optional `:hcfg`).
  On uncertain remote outcomes (timeouts, connection drops, 5xx responses, or
  `:http/outcome-unknown?` from HTTP retries), records an `:unconfirmed` audit entry and
  rethrows with `:http/outcome-unknown? true` in `ex-data`. Confirmed rejections (e.g.
  `:http/refused?` or 4xx responses) rethrow with their original `ex-data` and write no
  audit entry.

  Returns `{:ref ref :url url :receipt receipt :verified-plan verified-plan}`."
  [{:keys [ws host check-gates] :as env} by it approved checks {:keys [fields] :as plan}]
  (let [write! (fn []
                 (try
                   ((:apply-write host) plan)
                   (catch clojure.lang.ExceptionInfo e
                     (if (or (:http/outcome-unknown? (ex-data e))
                             (writes/write-refused? e))
                       (throw e)
                       (throw (ex-info (ex-message e)
                                       (assoc (ex-data e) :http/outcome-unknown? true)
                                       e))))
                   (catch Exception e
                     (throw (ex-info (or (ex-message e) (.getName (class e)))
                                     {:taskdock/exit u/exit-error :http/outcome-unknown? true}
                                     e)))))
        {:keys [url people-error incomplete-fields] :as receipt}
        (writes/apply-checked!
         ws it checks check-gates write!
         (fn []
           (lookups/forget-mr! env (:ref plan))
           (writes/append-audit! ws (audit-entry by it approved checks plan (:ref plan) fields
                                                 {:unconfirmed true}))))
        ref (or (:ref receipt) (:ref plan))
        changed (reduce dissoc fields incomplete-fields)
        verified-plan (cond-> plan (seq incomplete-fields) (assoc :fields changed))
        partial? (boolean people-error)]
    (try
      (lookups/forget-mr! env ref)
      (writes/append-audit! ws (audit-entry by it approved checks plan ref changed
                                            (cond-> (select-keys receipt [:note-only :dismissed])
                                              partial? (assoc :partial true))))
      (catch Exception e
        ;; The MR was already created on the host; mark outcome-unknown so callers keep
        ;; :opening and reconcile read-only on resume instead of attempting a duplicate create.
        (u/fail! u/exit-manual
                 (str "MR write was made, but writes.log could not be updated: "
                      (ex-message e))
                 {:http/outcome-unknown? true :writes/audit-failed? true :ref ref})))
    {:ref ref
     :url url
     :receipt receipt
     :verified-plan verified-plan}))

(defn audit-adopted-open!
  "Append a confirmed `:open` audit entry to `writes.log` when adopting an already-opened
  MR discovered by `reconcile-open!`, unless `writes.log` already contains a confirmed
  `:open` entry for `ref` and `it`. Returns true if an entry was appended, false if
  already recorded."
  ([ws by it approved checks plan ref]
   (audit-adopted-open! ws by it approved checks plan ref nil))
  ([ws by it approved checks {:keys [fields] :as plan} ref {:keys [since-offset]}]
   (let [entries (writes/read-audit-since ws (or since-offset 0))
         item-id (:id it)
         confirmed? (some (fn [entry]
                            (and (= item-id (:item entry))
                                 (= ref (:ref entry))
                                 (= "open" (get-in entry [:change :op]))
                                 (not (get-in entry [:change :unconfirmed]))))
                          entries)]
     (if confirmed?
       false
       (do
         (writes/append-audit! ws (audit-entry by it approved checks (assoc plan :op :open)
                                               ref fields {:adopted true}))
         true)))))

(defn link-mr!
  "Link a newly opened MR `ref` to in-progress item `it` via `cmd/add-related!`.
  Uses `:known-issues` when supplied (e.g. precomputed for `:post-link-digest`), otherwise
  resolves GitHub issues via `known-github-issues`. Optional `:check` runs under the item
  write lock alongside the claim check. Returns the rewritten item map including `:path`,
  `:skipped`, and `:unclassified`."
  [ws it ref & [{:keys [check known-issues]}]]
  (cmd/add-related! ws (:id it) [ref]
                    (cond-> {:claim it
                             :produced [ref]
                             :opened? true
                             :known-issues (if (some? known-issues)
                                             known-issues
                                             (known-github-issues ws it))}
                      check (assoc :check check))))

(defn verify-mr!
  "Read back an opened MR from `host` and verify that it is `:opened`, matches `:source`,
  `:target`, head `:sha` (when `(:sha plan)` is non-nil), and all requested `:fields`
  (including GitLab reviewer read-back). Fails with exit 4 (`u/exit-manual`) on mismatch."
  [host plan receipt]
  (let [plan (assoc plan :op :open)
        ref (or (:ref receipt) (:ref plan))]
    (writes/verify! (partial verified? host) plan receipt ref)))

(defn- format-people
  "Render a sequence of usernames for mismatch diagnostics."
  [names]
  (if (seq names) (str/join ", " names) "none"))

(defn- describe-field-mismatch
  "Describe a single MR field mismatch between expected and live values."
  [field expected actual]
  (case field
    :title "title differs"
    :text "description differs"
    :draft (str "draft is " (boolean actual) " (expected " (boolean expected) ")")
    :assignees (str "assignees are " (format-people actual) " (expected " (format-people expected) ")")
    :reviewers (str "reviewers are " (format-people actual) " (expected " (format-people expected) ")")
    (str (name field) " differs")))

(defn reconcile-open!
  "Read-only host reconciliation after an uncertain MR create attempt (`:opening`).
  Queries exact branch-filter list endpoints across all states via `(:find-open-candidates host)`
  and never modifies host state.

  Returns one of:
  - `{:status :none :candidates []}`
  - `{:status :match :ref ref :url url :mr candidate}`
  - `{:status :conflict :reason kw :details msg :candidates [...]}` where `:reason` is
    one of `:multiple-matches`, `:not-open`, `:branch-mismatch`, `:sha-mismatch`, or
    `:fields-mismatch`."
  [host {:keys [repo source target sha fields]}]
  (when (some #(or (not (string? %)) (str/blank? %)) [repo source target])
    (u/fail! u/exit-error "reconcile-open! requires nonblank :repo, :source, and :target"))
  (let [candidates (vec ((:find-open-candidates host) repo source target))]
    (case (count candidates)
      0 {:status :none :candidates []}
      1 (let [c (first candidates)
              state-ok? (= :opened (:state c))
              branch-ok? (and (= source (:source c)) (= target (:target c)))
              sha-ok? (or (nil? sha) (= sha (:sha c)))
              field-mismatches (into []
                                     (keep (fn [[k v]]
                                             (when-not (same-field? host k v (get c k))
                                               (describe-field-mismatch k v (get c k)))))
                                     (sort-by key fields))
              mismatches (cond-> []
                           (not state-ok?)
                           (conj (str "state is " (name (or (:state c) :unknown)) " (expected opened)"))
                           (not branch-ok?)
                           (conj (str "branches are " (:source c) " -> " (:target c)
                                      " (expected " source " -> " target ")"))
                           (not sha-ok?)
                           (conj (str "head SHA is " (or (:sha c) "missing") " (expected " sha ")"))
                           (seq field-mismatches)
                           (into field-mismatches))]
          (if (empty? mismatches)
            {:status :match :ref (:ref c) :url (:url c) :mr c}
            {:status :conflict
             :reason (cond
                       (not state-ok?) :not-open
                       (not branch-ok?) :branch-mismatch
                       (not sha-ok?) :sha-mismatch
                       :else :fields-mismatch)
             :details (str (:ref c) ": " (str/join "; " mismatches))
             :candidates [c]}))
      {:status :conflict
       :reason :multiple-matches
       :details (str "multiple merge requests match " source " -> " target " in " repo ": "
                     (str/join ", " (map (fn [{:keys [ref state]}]
                                           (str ref " (" (name (or state :unknown)) ")"))
                                         candidates)))
       :candidates candidates})))

;; ------------------------------------------------------------- CLI execution & dispatch

(defn- apply-open-plan!
  "CLI execution of an `:open` plan: create and audit, link to the claimed item, verify on
  the host, and report any partial people-assignment failure."
  [{:keys [ws host] :as env} by it approved checks plan]
  (let [{:keys [ref url receipt verified-plan]} (create-mr! env by it approved checks plan)
        ;; The create response identifies the new MR even if the follow-up read fails.
        linked (when it
                 (try (link-mr! ws it ref)
                      (catch Exception e
                        (u/fail! u/exit-error (str "opened " ref " " url ", but linking it to "
                                                   (:id it) " failed: " (ex-message e))))))
        _ (when-let [earlier (:unclassified linked)]
            (u/warn! (str (:id it) " already mentions " (str/join ", " earlier) ", so " ref
                          " was added only to Related. Record the MRs this item produced: taskdock link "
                          (:id it) " --produced-mr REF,REF")))
        _ (try
            (verify-mr! host verified-plan receipt)
            (catch Exception e
              (u/fail! u/exit-manual
                       (str "opened " ref " " url
                            (if linked (str " and linked it to " (:id it)) "; no item was linked")
                            ", but verification failed: " (ex-message e)))))]
    (when-let [people-error (:people-error receipt)]
      (u/fail! u/exit-error
               (str ref " opened, but " people-error
                    ". Read the current fields and retry with mr edit.")))
    {:text (str ref " " url (when linked (str "\n" (:path linked))))
     :data (cond-> (merge (select-keys plan [:op :ref :thread :after]) (dissoc receipt :verification))
             linked (assoc :path (:path linked)))}))

(defn record-private-review!
  "Audit private staging, including a receipt recovered by reads alone. A crash
  after appending the original entry must not produce a second confirmation."
  [{:keys [ws] :as env} by it approved checks plan receipt outcome]
  (let [ref (or (:ref receipt) (:ref plan))
        evidence (merge (select-keys plan [:reviewer-id :diff-refs])
                        (select-keys receipt [:review-id :comment-ids :draft-ids]))
        entry (audit-entry by it approved checks plan ref nil
                           (cond-> evidence (= :uncertain outcome) (assoc :unconfirmed true)))]
    (lookups/forget-mr! env ref)
    (when-not (and (= :recovered outcome)
                   (some #(and (= by (:by %)) (= (:id it) (:item %)) (= ref (:ref %))
                               (= "stage-review" (get-in % [:change :op]))
                               (not (get-in % [:change :unconfirmed]))
                               (= evidence (select-keys (:change %) (keys evidence))))
                         (writes/read-audit-since ws)))
      (writes/append-audit! ws entry))))

(defn apply-stage-review!
  "Keep staging separate from public review events. Each adapter verifies the
  private state and pins before returning, including the last GitLab draft."
  [{:keys [ws host check-gates] :as env} by it approved checks plan]
  (let [partial-receipt (volatile! nil)
        stage! (fn []
                 (try
                   ((:stage-inline-review! host) (select-keys plan [:ref :sha :diff-refs :reviewer-id :comments
                                                                    :draft-ids :checkpoint!]))
                   (catch clojure.lang.ExceptionInfo e
                     ;; A lost response or failed read-back can leave private work
                     ;; behind. Keep known IDs for the unconfirmed audit entry.
                     (vreset! partial-receipt (:receipt (ex-data e)))
                     (throw e))))
        record! (partial record-private-review! env by it approved checks plan)
        receipt (writes/apply-checked! ws it checks check-gates stage! #(record! @partial-receipt :uncertain))]
    (when-let [checkpoint! (:checkpoint! plan)] (checkpoint! :confirmed receipt))
    (try (record! receipt :confirmed)
         (catch Exception e
           (u/fail! u/exit-manual (str "Private comments staged, but writes.log could not be updated: "
                                       (ex-message e)))))
    {:text (str (:ref receipt) " staged " (count (:comments plan))
                " private inline comments for account " (:reviewer-id receipt) ". Review not submitted.")
     :data (assoc receipt :op :stage-review)}))

(defn- apply-plan!
  "Apply, invalidate the old cache and audit the accepted write before verification. A write
  with an unknown outcome is audited as :unconfirmed."
  [{:keys [ws host check-gates] :as env} by it approved checks {:keys [op thread after fields unapprove comments as-thread] :as plan}]
  (if (= :open op)
    (apply-open-plan! env by it approved checks plan)
    (let [{:keys [id url discussion status-error people-error incomplete-fields review-error branch-error note-only]
           :as receipt} (writes/apply-checked!
                         ws it checks check-gates #((:apply-write host) plan)
                         (fn []
                           (lookups/forget-mr! env (:ref plan))
                           (writes/append-audit! ws (audit-entry by it approved checks plan (:ref plan) fields
                                                                 {:unconfirmed true}))))
          ref (or (:ref receipt) (:ref plan))
          thread-label (when (and as-thread discussion) (str "; thread " discussion))
          changed (reduce dissoc fields incomplete-fields)
          verified-plan (cond-> plan (seq incomplete-fields) (assoc :fields changed))
          partial? (or review-error branch-error people-error (and status-error (seq (:people plan))))]
      (lookups/forget-mr! env ref)
      (try
        (writes/append-audit! ws (audit-entry by it approved checks plan ref changed
                                              (cond-> (select-keys receipt [:note-only :dismissed])
                                                partial? (assoc :partial true))))
        (catch Exception e
          (u/fail! u/exit-error (str "MR write was made, but writes.log could not be updated: "
                                     (ex-message e)))))
      (when status-error
        (writes/verify! (partial verified? host) verified-plan receipt ref)
        (let [skipped (filter (:people plan) [:assignees :reviewers])]
          (u/fail! u/exit-error
                   (str ref " fields updated, but draft status change failed: " status-error
                        (when (seq skipped)
                          (str "; skipped " (str/join " and " (map name skipped))))))))
      (when (and review-error (= :approve op))
        (u/fail! u/exit-error (str ref " approval withdrawal was partial: " review-error)))
      (let [read-back (writes/verify! (partial verified? host) verified-plan receipt ref)]
        (when (and (:state-only plan) (= :unavailable read-back))
          (u/fail! u/exit-manual (str ref " change request read-back unavailable")))
        (when branch-error
          (u/fail! u/exit-error (str ref " merged, but source branch deletion failed: " branch-error)))
        (when review-error
          (u/fail! u/exit-error (str ref (if (seq comments) " review" (str " comment " id))
                                     " posted" thread-label ", but requesting changes failed: " review-error)))
        (when people-error
          (u/fail! u/exit-error
                   (str ref ": " people-error
                        ". Read the current fields and retry with mr edit.")))
        {:text (str (case op
                      :edit (str ref " edited: " url)
                      :note (str ref " comment " id)
                      :review (cond
                                (:state-only plan) (str ref " " (:event plan))
                                (seq comments) (str ref " review" (when id (str " " id))
                                                    ": " (count comments) " line comments"
                                                    (when note-only " (request changes unavailable)"))
                                note-only (str ref " comment " id " posted as a " (if as-thread "thread" "note")
                                               " (request changes unavailable)")
                                :else (str ref " review " id " " (:event plan)))
                      :approve (str ref (if unapprove " approval withdrawn" " approved"))
                      :merge (str ref " merged")
                      :reply (str ref " " thread " reply " id)
                      :resolve (str ref " " thread " " (resolution after)))
                    thread-label
                    (when (= :unavailable read-back) " (change request read-back unavailable)"))
         :data (cond-> (merge (select-keys plan [:op :ref :thread :after]) (dissoc receipt :verification))
                 (= :unavailable read-back) (assoc :read-back read-back))}))))

(defn- resolution-failure!
  "A failed request may have reached the host. Check that thread before reporting progress."
  [host ref after changed [failed & remaining] skipped e]
  (let [state (try (:resolved (find-thread (live! host :mr-threads ref) failed))
                   (catch Exception _ nil))
        changed (cond-> changed (= state after) (conj failed))
        unchanged (if (= state (not after)) (cons failed remaining) remaining)
        show #(if (seq %) (str/join ", " %) "none")]
    (u/fail! (or (u/exit-code e) u/exit-error)
             (str ref " thread " failed " failed: " (ex-message e)
                  "\nChanged: " (show changed)
                  "\nNot changed: " (show unchanged)
                  (when (nil? state) (str "\nUnknown outcome: " failed))
                  (when (seq skipped) (str "\nSkipped (already " (resolution after) "): " (show skipped))))
             (ex-data e))))

(defn- apply-resolutions!
  "Stop at the first failure. Each thread gets its own gate recheck, audit and verification."
  [{:keys [host] :as env} by it approved checks {:keys [ref after resolutions]}]
  (let [groups (group-by :before resolutions)
        skipped (mapv :thread (groups after))
        pending (mapv :thread (groups (not after)))]
    (loop [[id & more :as left] pending changed []]
      (let [result (try
                     (apply-plan! env by it approved checks
                                  {:op :resolve :ref ref :thread id :before (not after) :after after})
                     (catch Exception e
                       (resolution-failure! host ref after changed left skipped e)))
            changed (conj changed id)]
        (cond
          (seq more) (recur more changed)
          (= 1 (count resolutions)) result
          :else {:text (str/join "\n" (for [{:keys [thread before]} resolutions]
                                        (str ref " " thread (if (= before after) " skipped, already " " ")
                                             (resolution after))))
                 :data {:op :resolve :ref ref :after after :changed changed :skipped skipped}})))))

(defn- last-transition [ws draft-hash]
  (some #(when (= draft-hash (get-in % [:change :transition-hash])) (:change %))
        (rseq (writes/read-audit-since ws))))

(defn- verify-transition-note! [host {:keys [ref] :as note} receipt]
  (when-not (:id receipt)
    (u/fail! u/exit-manual (str ref " comment outcome unknown. Check the conversation before retrying without text.")))
  (writes/verify! (partial verified? host) note receipt ref)
  (:id receipt))

(defn- transition-note!
  "Reuse the receipt for an unfinished draft, even across CLI invocations. Verify the
  exact note before proceeding. A missing receipt is unsafe to retry automatically."
  [{:keys [ws host check-gates] :as env} by it approved checks {:keys [ref text]} draft-hash]
  (let [note {:op :note :ref ref :text text}
        prior (last-transition ws draft-hash)
        record! (fn [extra]
                  (lookups/forget-mr! env ref)
                  (writes/append-audit! ws (audit-entry by it approved (rest checks) note ref nil
                                                        (assoc extra :transition-hash draft-hash))))
        receipt (if (= "note" (:op prior))
                  prior
                  (let [result (writes/apply-checked! ws it checks check-gates
                                                      #((:apply-write host) note)
                                                      #(record! {:unconfirmed true}))]
                    (try (record! {:id (:id result)})
                         (catch Exception e
                           (u/fail! u/exit-manual
                                    (str ref " comment posted but audit failed. Retry without text. " (ex-message e)))))
                    result))]
    (verify-transition-note! host note receipt)))

(defn- apply-transition!
  "Keep the comment pending until the host confirms the requested state. Both calls
  recheck both gates, but each audit entry records the gate for its own write."
  [{:keys [ws host check-gates] :as env} by it approved checks {:keys [ref op text] :as plan} draft-hash]
  (let [id (when text (transition-note! env by it approved checks plan draft-hash))
        record! (fn [extra]
                  (lookups/forget-mr! env ref)
                  (writes/append-audit! ws (audit-entry by it approved checks plan ref nil extra)))]
    (try
      (let [receipt (writes/apply-checked! ws it checks check-gates
                                           #((:apply-write host) (dissoc plan :text))
                                           #(record! {:unconfirmed true}))]
        (try (writes/verify! (partial verified? host) plan receipt ref)
             (catch Exception e
               (record! {:unconfirmed true})
               (throw e)))
        (record! (when id {:transition-hash draft-hash}))
        {:text (str ref (if (= op :close) " closed" " reopened") (when id (str " (comment " id ")")))
         :data (cond-> (select-keys plan [:op :ref :after]) id (assoc :comment-id id))})
      (catch Exception e
        (if id
          (throw (ex-info (str ref " comment " id " posted, but " (name op) " failed or could not be confirmed: "
                               (ex-message e)) (ex-data e) e))
          (throw e))))))

(defn post-review!
  "Publish a runner-verified comment through the normal gate, audit and read-back path."
  [{:keys [host check-gates ws] :as env} by it ref sha text]
  (when-let [validate (:validate-text host)] (validate text))
  (apply-plan! env by it nil (check-gates ws it)
               {:op :review :ref ref :sha sha :event "COMMENT" :text text}))

(defn- approve-and-resolve!
  "Apply and verify approval first, then attempt each planned thread and report partial results."
  [{:keys [host] :as env} by it checks {:keys [ref threads sha already-approved] :as plan}]
  (let [result (if already-approved
                 (do
                   ;; There is no approval write to check the SHA when only resolving threads.
                   (when-not (= sha (:sha (meta (live! host :mr-info ref))))
                     (u/fail! u/exit-conflict "the merge request head changed; review the new head before approving"))
                   {:text (str ref " already approved") :data {:op :approve :ref ref}})
                 (apply-plan! env by it nil checks plan))]
    (if (seq threads)
      (let [failed (filterv (fn [id]
                              (try
                                (apply-plan! env by it nil checks
                                             {:op :resolve :ref ref :thread id :before false :after true})
                                false
                                (catch Exception _ true)))
                            threads)]
        (when (seq failed)
          (let [remaining (try (open-thread-ids host ref) (catch Exception _ nil))]
            (u/fail! u/exit-error
                     (str ref " approved; resolution failed for " (str/join ", " failed)
                          (if remaining
                            (str ". Still open: " (if (seq remaining) (str/join ", " remaining) "none"))
                            ". Could not read back open threads.")))))
        (-> result
            (update :text str "; resolved " (str/join ", " threads))
            (assoc-in [:data :resolved] threads)))
      result)))

(defn- require-human!
  "Give agents the shell command to pass along, without contacting the host."
  [ws by ctx]
  (let [user-by (get-in ws [:config :user :by])]
    (when-not (and by (= by user-by))
      (let [ref (cmd/arg! ctx 0 "REF")]
        (u/fail! u/exit-error
                 (cond
                   (not user-by) ":user :by is not set in config.edn. Ask the user to set it before approving."
                   (next (u/split-lists (:args ctx)))
                   "Only the user may approve. Use mr draft approve with the same refs and pass along its final command."
                   :else
                   (str "Ask the user to run this themselves: taskdock mr approve "
                        (u/shell-quote ref) " --by " (u/shell-quote user-by)
                        (when-not (get-in ctx [:opts :unapprove])
                          " --sha REVIEWED_SHA")
                        (when (get-in ctx [:opts :resolve]) " --resolve")
                        (when (get-in ctx [:opts :unapprove]) " --unapprove")
                        (when (get-in ctx [:opts :keep-threads]) " --keep-threads"))))))))

(defn- approval-targets!
  "Parse the entire list offline. A valid GitLab slug can still need live project discovery."
  [adapter {:keys [args opts] :as ctx}]
  (let [{:keys [sha unapprove keep-threads resolve]} opts
        _ (cmd/arg! ctx 0 "REF")
        targets
        (loop [[word next-word :as words] (seq (u/split-lists args)) targets []]
          (if-not words
            targets
            (let [split? (and (= :gitlab (:kind adapter)) next-word (re-matches #"!\d+" next-word))
                  ref (if split? (str word next-word) word)
                  {:keys [num error]} ((:parse-ref adapter) ref)
                  tail (drop (if split? 2 1) words)
                  head (some->> (first tail) (re-matches #"(?i)[0-9a-f]{7,64}"))]
              (when-not (and num (pos? num))
                (u/fail! u/exit-error (or error (str "invalid merge request ref: " ref))))
              (recur (if head (next tail) (seq tail)) (conj targets [ref head])))))]
    (when (empty? targets) (u/fail! u/exit-error "give at least one REF"))
    (when (and sha (or (next targets) (second (first targets))))
      (u/fail! u/exit-error "--sha requires one REF without a positional SHA"))
    (when (and unapprove (or (next targets) sha (second (first targets)) resolve keep-threads))
      (u/fail! u/exit-error "--unapprove takes one REF without a SHA or thread flags"))
    (when (and resolve keep-threads)
      (u/fail! u/exit-error "give either --resolve or --keep-threads"))
    (when keep-threads
      (u/warn! "--keep-threads is deprecated. Threads now stay open by default."))
    (if sha (assoc-in targets [0 1] sha) targets)))

(defn- approval-summary
  [{:keys [title url state draft] :as mr}]
  (let [{:keys [sha author source target conflicts]} (meta mr)]
    (str (:ref mr) " — " title "\n" url "\n"
         source " -> " target " | " author " | " (name state)
         (when draft " | draft") (when conflicts " | conflicts")
         "\nHead: " sha)))

(defn- check-author!
  "Compare host accounts, since the local --by may differ from the host login."
  [host {:keys [author-id author]}]
  (let [{:keys [id username]} ((:viewer host))
        own? (cond
               (and id author-id) (= id author-id)
               (and author username) (= (str/lower-case author) (str/lower-case username))
               :else (u/fail! u/exit-error "cannot verify the merge request author and authenticated user"))]
    (when own?
      (u/fail! u/exit-error "cannot approve your own merge request"))))

(defn- approval-result!
  "Keep each refusal local, including failures after approval during thread resolution."
  [{:keys [host ws] :as env} by it apply? opts [input expected]]
  (let [summary (volatile! nil)]
    (try
      (let [ref (host/pin-ref! host input false)
            {:keys [url title] :as mr} (live! host :mr-info ref)
            _ (when-not (host/same-host? ref url)
                (u/fail! u/exit-error "the MR URL does not match the configured git host"))
            sha (:sha (meta mr))
            _ (when-not (:unapprove opts)
                (vreset! summary (approval-summary (assoc mr :ref ref)))
                (require-reviewed-head! expected sha "approving")
                (check-author! host (meta mr)))
            plan (approval-plan! host {:op :approve :ref ref :title title :url url :sha sha} opts)
            human [{:gate :approve-mr :basis :human :granted true}]
            result (if (or (not apply?) (:noop? plan))
                     (draft plan (writes/gate-checks ws it false (when-not (:noop? plan) [:approve-mr]) nil) nil)
                     (approve-and-resolve! (assoc env :check-gates (constantly human)) by it human plan))]
        (cond-> result
          @summary (update :text #(str @summary "\n" %))
          (and apply? (:sha plan)) (assoc-in [:data :sha] sha)
          (not (:noop? plan)) (assoc :target [ref (:sha plan)])))
      (catch Exception e
        (let [exit (or (u/exit-code e) u/exit-error)]
          (u/warn! (str "taskdock: " input ": " (ex-message e)))
          {:exit exit :text @summary :data {:ref input :error (ex-message e) :exit exit}})))))

(defn- approvals!
  "Run in input order. Only successful drafts with work to do belong in the handoff."
  [{:keys [ws host] :as env} by it apply? {:keys [opts] :as ctx}]
  (let [targets (approval-targets! host ctx)
        results (mapv #(approval-result! env by it apply? opts %) targets)
        ready (keep :target results)
        command (when (and (not apply?) (seq ready))
                  (str "taskdock mr approve "
                       (str/join " " (for [[ref sha] ready]
                                       (str (u/shell-quote ref) (when sha (str " " sha)))))
                       " --by " (if-let [user (get-in ws [:config :user :by])] (u/shell-quote user) "<your id>")
                       (when (:resolve opts) " --resolve")
                       (when (:unapprove opts) " --unapprove")))]
    {:exit (reduce max 0 (keep :exit results))
     :text (str/join "\n" (cond-> (into [] (keep :text) results) command (conj command)))
     :data (if (next results) (mapv :data results) (:data (first results)))}))

(defn- run-single!
  [{:keys [ws hcfg host] :as env} by it approved op apply? {:keys [opts] :as ctx}]
  (let [adapter host
        as-thread (:thread opts)
        fields? (#{:open :edit} op)
        state? (#{:close :reopen} op)
        plan (cond
               state? (state-plan! adapter op ctx)
               fields? (field-plan! adapter op ctx)
               (= :merge op) (merge-plan! adapter apply? ctx)
               (= :stage-review op) (stage-review-plan! adapter apply? ctx)
               (= :review op) (review-plan! adapter ctx)
               :else (comment-plan! adapter op ctx))
        ;; Validate the supplied URL against the live host before shortening it.
        ;; Keep issue-style GitHub input out of drafts, receipts and audit rows.
        plan (if (and (= :github (:kind adapter)) (:ref plan))
               (update plan :ref (:ref-key adapter))
               plan)
        plan (if (#{:note :review} op)
               (inline-plan! adapter op apply? ctx plan)
               plan)
        plan (if as-thread
               (do (when (str/blank? (:text plan))
                     (u/fail! u/exit-error "--thread needs nonblank text"))
                   (assoc plan :as-thread true))
               plan)
        ;; Check comment text and a new description alike: GitLab runs quick actions in both.
        _ (when-let [validate (:validate-text adapter)]
            (doseq [text (concat [(:text plan) (get-in plan [:fields :text])] (map :text (:comments plan)))
                    :when text]
              (validate text)))
        required (when-not (:noop? plan)
                   (cond state? (cond-> [:mr-close] (:text plan) (conj :mr-comment))
                         fields? [:open-mr]
                         (= :merge op) [:merge]
                         (= :stage-review op) [:mr-review-draft]
                         :else [:mr-comment]))
        ;; Search once, before the rechecks that run ahead of every HTTP write. They still read
        ;; the item again, so the short ref must still be there. An approval needs no search.
        short (when-not (or approved (= :open op)) (resolve-short-ref! env it plan required))
        check-gates (fn [ws it]
                      (writes/gate-checks ws it (or (= :open op) (named-by-item? env it plan short)) required approved))
        checks (check-gates ws it)
        draft-hash (when-not (:noop? plan)
                     (writes/draft-hash (:base-url hcfg) [(hashed-change env plan)]))
        ;; A failed read-back can leave the comment pending even though the
        ;; transition succeeded. Match the draft against its original state.
        [pending-hash pending-note] (when (and apply? state? (:noop? plan) (:text plan))
                                      (let [original (assoc plan :before (if (= op :close) :opened :closed))
                                            hash (writes/draft-hash (:base-url hcfg) [(hashed-change env original)])
                                            prior (last-transition ws hash)]
                                        (when (= "note" (:op prior)) [hash prior])))]
    (when apply?
      (writes/require-draft! checks (or draft-hash pending-hash)
                             (when (contains? opts :draft-hash) (cmd/opt! ctx :draft-hash))))
    (when pending-hash
      ;; Someone else may have changed the state while the comment was uncertain.
      (verify-transition-note! host (assoc (select-keys plan [:ref :text]) :op :note) pending-note)
      (writes/append-audit! ws (audit-entry by it approved checks plan (:ref plan) nil
                                            {:transition-hash pending-hash :reconciled true})))
    (if (or (not apply?) (:noop? plan))
      (draft plan checks draft-hash)
      (let [env (assoc env :check-gates check-gates)
            result (cond
                     state? (apply-transition! env by it approved checks plan draft-hash)
                     (= :stage-review op) (apply-stage-review! env by it approved checks plan)
                     (= :resolve op) (apply-resolutions! env by it approved checks plan)
                     :else (apply-plan! env by it approved checks plan))]
        (if-let [sha (:sha plan)]
          (-> result
              (update :text str "\nHead: " sha)
              (assoc-in [:data :sha] sha))
          result)))))

(defn run-write
  "Plan an MR write. Draft mode only reads live data."
  [op mode {:keys [opts] :as ctx}]
  (let [approval? (= :approve op)
        apply? (= :write mode)
        ws (when (and approval? apply?) (cmd/ws! ctx))
        _ (when ws (require-human! ws (:by ctx) ctx))
        _ (when (:q opts)
            (u/fail! u/exit-error "MR writes require live merge request data; remove -q"))
        _ (when (contains? opts :sha)
            (when-not (and (string? (:sha opts)) (re-matches #"(?i)[0-9a-f]{7,64}" (:sha opts)))
              (u/fail! u/exit-error "--sha takes 7 to 64 hexadecimal characters from the start of the reviewed head SHA")))
        ws (or ws (cmd/ws! ctx))
        ;; A draft changes nothing, so it does not record the session.
        by (if apply? (cmd/session! ctx) (cmd/by! ctx))
        hcfg (get-in ws [:config :git-host])
        adapter (or (host/adapter hcfg)
                    (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
        as-thread (:thread opts)
        _ (when as-thread
            (cond
              (not= :gitlab (:kind adapter))
              (u/fail! u/exit-error "--thread is GitLab only; GitHub general comments cannot be resolved")
              (some opts [:file :line :old-line :sha :comments-file])
              (u/fail! u/exit-error "--thread cannot be combined with line comments or --sha")))
        env {:ws ws :hcfg hcfg :host adapter}
        it (when (contains? opts :item) (writes/claimed-item! ws by (cmd/opt! ctx :item)))
        approved (when (contains? opts :approved) (cmd/opt! ctx :approved))]
    (if approval?
      (approvals! env by it apply? ctx)
      (run-single! env by it approved op apply? ctx))))
