(ns taskdock.githost.read
  "Read merge requests by branch, ticket, or ref. Adapters normalize host data for text and
  JSON. mr wait asks the host for checks at a fixed interval because a host sends no
  event that a local file watcher could see."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.githost.core :as host]
            [taskdock.githost.diff :as diff]
            [taskdock.http :as http]
            [taskdock.lookups :as lookups]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u])
  (:import [java.util.regex Pattern]))

(defn- adapter!
  "Get the workspace's git-host adapter, or report a configuration error."
  [ctx]
  (or (host/adapter (get-in (cmd/ws! ctx) [:config :git-host]))
      (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn")))

(defn- live-adapter!
  "Detail commands have no offline cache."
  [ctx]
  (when (get-in ctx [:opts :q])
    (u/fail! u/exit-error "merge request details, threads and checks are unavailable with -q"))
  (adapter! ctx))

(defn- target!
  "The ref and the adapter of a command, or a usage error."
  [{:keys [args] :as ctx}]
  (let [ref (cmd/arg! ctx 0 "merge request ref")]
    (when (> (count args) 1)
      (u/fail! u/exit-error "expected one merge request ref"))
    [ref (live-adapter! ctx)]))

(defn- lookup!
  "Run an adapter operation for ref, or report a lookup error."
  [adapter operation ref & args]
  (let [result (apply (operation adapter) ref args)]
    (cond
      (:error result) (u/fail! u/exit-error (:error result))
      (:missing result) (u/fail! u/exit-error (str "merge request not found: " ref))
      :else result)))

(defn- fetch!
  "Fetch a command's data or report a usage or lookup error."
  [ctx operation]
  (let [[ref adapter] (target! ctx)]
    (lookup! adapter operation ref)))

(defn- display
  "One value on a labeled line, using a dash for unavailable data."
  [v]
  (if (nil? v) "-" (str/replace (if (keyword? v) (name v) (str v)) #"\s+" " ")))

(defn- mr-table
  "Render the same columns for branch and ticket searches."
  [rows]
  {:data rows
   :text (str/join "\n"
                   (for [{:keys [ref state target title]} rows]
                     (str/join "  " (map display [ref state target title]))))})

(defn- ticket-patterns
  "Match ticket refs in text. Only source branches can also match a bare number."
  [ref]
  (let [[_ project n] (re-matches #"([\w./-]+)?#(\d+)" ref)
        end "(?![\\p{L}\\p{N}])"
        mention (if n
                  (str "(?<![\\p{L}\\p{N}/])#" n end
                       (when project (str "|(?<![\\w/.-])" (Pattern/quote ref) end)))
                  (str "(?<![\\p{L}\\p{N}])" (Pattern/quote ref) end))
        text (re-pattern (str "(?iu)" mention))]
    [text (if n
            (re-pattern (str "(?iu)" mention "|(?<![\\p{L}\\p{N}#!])" n end))
            text)]))

(defn- search-repos
  "Resolve the explicit repositories or use the defaults for this git host."
  [hcfg tcfg ref repos]
  (let [aliases (:project-aliases hcfg)
        gitlab? (= :gitlab (:adapter hcfg))
        repo (or (second (re-matches #"([\w.-]+/[\w.-]+)#\d+" (or ref "")))
                 (when (and (= :github (:adapter tcfg)) (or (nil? ref) (re-matches #"#\d+" ref)))
                   (tickets/default-project tcfg)))
        selected (or (seq (u/split-lists repos))
                     (if gitlab? (vals aliases) (when repo [repo])))]
    (when-not (seq selected)
      (u/fail! u/exit-error "no repositories to search; give --repo"))
    (->> selected
         (map #(if gitlab? (get aliases % %) (str/lower-case %)))
         distinct sort vec)))

(defn- refused-token
  "Name the host and credential source without echoing command arguments or server text."
  [{:keys [base-url token-file token-env token-cmd]}]
  (str (.getHost (java.net.URI. (or base-url "https://api.github.com")))
       ": HTTP 401 (check "
       (cond token-file (str "token file " (display token-file))
             token-env (str "token variable " (display token-env))
             (seq token-cmd) ":token-cmd"
             :else "the token")
       ")"))

(defn- find-in-repos
  "All repositories in this workspace share one host and token. Start each lookup
  only after the previous one so a 401 stops requests immediately."
  [cfg lookup repos terms]
  (reduce (fn [acc [repo term]]
            (try
              (let [rows (lookup repo term)]
                (when (:truncated? (meta rows))
                  (u/warn! (str (display repo) ": listing truncated after " (count rows) " merge requests")))
                (update acc :rows into rows))
              (catch Exception e
                (if (= 401 (http/status-of e))
                  (do (u/warn! (refused-token cfg))
                      (reduced (assoc acc :failed? true :refused? true)))
                  (do (u/warn! (str (display repo) ": " (display (ex-message e))))
                      (assoc acc :failed? true))))))
          {:rows []}
          ;; Branch searches and unfiltered listings need one lookup per repo too.
          (for [repo repos term (or (seq terms) [nil])] [repo term])))

(defn find-mrs
  "List explicit repositories or search by branch and/or text. Keep partial matches."
  [{:keys [opts] :as ctx}]
  (let [{:keys [source search repo state] :or {state "all"}} opts
        terms (seq (distinct search))]
    (when (or (not (or source terms repo)) (and source (str/blank? source)) (some str/blank? terms))
      (u/fail! u/exit-error "give --source BRANCH, --search TEXT or --repo R"))
    (when (and repo (empty? (u/split-lists repo)))
      (u/fail! u/exit-error "give a repository with --repo"))
    (when-not (#{"opened" "merged" "closed" "all"} state)
      (u/fail! u/exit-error "--state must be opened, merged, closed or all"))
    (when (:q opts)
      (u/fail! u/exit-error "merge request search is unavailable with -q"))
    (let [adapter (adapter! ctx)
          {:keys [git-host tickets]} (:config (cmd/ws! ctx))
          repos (search-repos git-host tickets nil repo)
          lookup (fn [r term] ((:mr-find adapter) r source (keyword state) term))
          {:keys [rows failed? refused?]} (find-in-repos git-host lookup repos terms)
          ;; Keep the first occurrence's position even if a later query sees an updated title.
          by-ref (into {} (map (juxt :ref identity)) rows)
          rows (mapv by-ref (distinct (map :ref rows)))
          scope (str/join ", " repos)
          heading (when (and (not refused?) (or (nil? repo) (> (count repos) 1))) (str "searched: " scope))]
      (when (and heading (:json opts)) (u/warn! heading))
      {:data rows
       :exit (when failed? u/exit-error)
       :text (cond
               (seq rows) (str (when heading (str heading "\n")) (:text (mr-table rows)))
               failed? heading
               :else (str "no merge requests" (when (or source terms) " for ")
                          (str/join " and " (keep identity [(when source (str "source " (display source)))
                                                            (when terms (str "text " (str/join " or " (map display terms))))]))
                          " in " (display (if heading scope (first (u/split-lists repo))))
                          " (state: " state ")"))})))

(defn ticket-mrs
  "Find MRs that mention a ticket, whether or not a taskdock item names them."
  [{:keys [opts] :as ctx}]
  (let [raw-ref (cmd/arg! ctx 0 "ticket ref")
        state (get opts :state "opened")
        {:keys [config] :as ws} (cmd/ws! ctx)
        hcfg (:git-host config)
        tcfg (:tickets config)
        ref (tickets/check-ref! tcfg (str/trim raw-ref))
        adapter (adapter! ctx)]
    (when-not (#{"opened" "all"} state)
      (u/fail! u/exit-error "--state must be opened or all"))
    (let [repos (search-repos hcfg tcfg ref (:repo opts))
          search-ref (if (str/starts-with? ref "#")
                       (str (tickets/default-project tcfg) ref)
                       ref)
          [text-pattern branch-pattern] (ticket-patterns search-ref)
          key {:host [(:kind adapter) (:base-url hcfg)] :repos repos
               :ref (str/lower-case search-ref) :state state}
          {:keys [rows uncached error]}
          (lookups/ticket-mrs!
           ws (:q opts) key
           (fn []
             ;; The list endpoints include source branches. Host text search can miss branch-only
             ;; matches, so read the selected repositories in order and check all three fields.
             (->> repos
                  (mapcat #((:mr-list adapter) % (keyword state)))
                  (filter (fn [{:keys [title description source]}]
                            (or (re-find text-pattern (or title ""))
                                (re-find text-pattern (or description ""))
                                (re-find branch-pattern (or source "")))))
                  (map #(select-keys % [:ref :state :target :title]))
                  (distinct)
                  vec)))]
      (cond
        uncached (u/fail! u/exit-unavailable "no cached merge request search for this ticket")
        error (u/fail! u/exit-error error)
        :else (mr-table rows)))))

(defn- show-one
  "Show one merge request and its review and merge status."
  [ctx]
  (let [[ref adapter] (target! ctx)
        {:keys [title state source target author assignees reviewers
                checks approvals mergeability mergeability-hint url description]
         :as mr} (lookup! adapter :mr-show ref)
        sha (get-in (meta mr) [:merge :sha])
        reviewer-names (for [{:keys [username state]} reviewers]
                         (str username " (" (name state) ")"))
        lines [["Title" title] ["State" state] ["Source" source] ["Target" target] ["Head" sha]
               ["Author" author] ["Assignees" (if (nil? assignees) "unknown" (not-empty (str/join ", " assignees)))]
               ["Reviewers" (if (nil? reviewers) "unknown" (not-empty (str/join ", " reviewer-names)))]
               ["Checks" checks]
               ["Approvals" (str (display (:given approvals)) " / " (display (:required approvals)))]
               ["Mergeability" (if mergeability-hint
                                 (str "unknown (" mergeability "). " mergeability-hint)
                                 mergeability)]
               ["URL" url]]]
    {:data (assoc mr :sha sha)
     :text (str (when (= :gitlab (:kind adapter)) (str "Ref: " (display (:ref mr)) "\n"))
                (str/join "\n" (map (fn [[label value]] (str label ": " (display value))) lines))
                (when (seq description) (str "\n\n" description)))}))

(defn- brief-refs
  "Expand stdin in place so the output follows the input, including duplicates."
  [args]
  (let [args (u/split-lists args)]
    (when (> (count (filter #{"-"} args)) 1)
      (u/fail! u/exit-error "give - only once to read merge request refs from stdin"))
    (or (seq (mapcat #(if (= "-" %) (u/split-lists (str/split (slurp *in*) #"\s+")) [%]) args))
        (u/fail! u/exit-error "missing merge request ref"))))

(defn- brief-line [{:keys [ref state target checks mergeability review-state title error]}]
  (str/join "  " (map display (if error
                                [ref "error" error]
                                [ref state target checks mergeability review-state title]))))

(defn- show-brief [{:keys [args] :as ctx}]
  (let [adapter (live-adapter! ctx)
        refs (brief-refs args)
        results (http/pmap-pool #(lookup! adapter :mr-brief %) refs)
        ;; Keep the input ref on failure and leave the pool's exception out of JSON.
        rows (mapv (fn [ref result]
                     (if (http/failed? result)
                       {:ref ref :error (or (:error result) "lookup failed")}
                       result))
                   refs results)
        failed (count (filter :error rows))
        unmerged (count (remove #(or (:error %) (= :merged (:state %))) rows))
        summary (str unmerged " not merged" (when (pos? failed) (str ", " failed " failed")))]
    {:data {:rows rows :not-merged unmerged :failed failed}
     :text (str/join "\n" (concat (map brief-line rows) [summary]))
     :exit (when (pos? failed) u/exit-error)}))

(defn show
  "Show one merge request in full or a short status for each supplied ref."
  [ctx]
  (if (get-in ctx [:opts :brief]) (show-brief ctx) (show-one ctx)))

(defn show-diff
  "Read the pinned diff once for both text and JSON."
  [{:keys [opts] :as ctx}]
  (let [[ref adapter] (target! ctx)
        {:keys [since since-review stat]} opts]
    (when (and since since-review)
      (u/fail! u/exit-error "use either --since or --since-review"))
    (when (and since (not (re-matches #"(?i)[0-9a-f]{7,64}" since)))
      (u/fail! u/exit-error "--since needs a commit SHA (7 to 64 hex digits)"))
    (let [result (lookup! adapter :mr-diff ref opts)]
      {:data result :text (diff/render result stat)})))

(defn- note-text [{:keys [author date text system]}]
  (str "\n" (display author) "  " (display date) (when system "  [system]") "\n" text))

(defn threads
  "Show one block per thread, optionally limited to open review discussions."
  [{:keys [opts] :as ctx}]
  (let [result (fetch! ctx :mr-threads)
        rows (if (:unresolved opts)
               (filterv #(false? (:resolved %)) result)
               result)]
    {:data rows
     ;; GitLab adds events both as standalone discussions and inside review threads.
     ;; Hide them only in text so JSON retains each thread's full history.
     :text (str/join "\n\n"
                     (for [{:keys [id resolved file line notes]} rows
                           :let [visible (if (:include-system opts) notes (remove :system notes))]
                           :when (seq visible)]
                       (str id "  " (case resolved true "resolved" false "unresolved" "note")
                            (when file (str "  " file (when line (str ":" line))))
                            (apply str (map note-text visible)))))}))

(defn- selected-check
  "Resolve the displayed ID first, then an exact name. Refuse ambiguous names."
  [rows job]
  (or (some #(when (= job (:id %)) %) rows)
      (let [matches (filter #(= job (:name %)) rows)]
        (case (count matches)
          0 (u/fail! u/exit-error (str "no check matches " job))
          1 (first matches)
          (u/fail! u/exit-error (str "more than one check named " job "; use an ID: "
                                     (str/join ", " (map :id matches))))))))

(defn- check-line
  "One line per check, with an ID that can select it for --log."
  [{:keys [id name state url]}]
  (str/join "  " (map display [id name state url])))

(defn checks
  "List a merge request's checks, or show the tail of a selected check's log."
  [{:keys [opts] :as ctx}]
  (let [{:keys [failed log tail]} opts
        n (if tail (parse-long tail) 100)]
    (when (and tail (or (nil? log) (not (and n (pos? n)))))
      (u/fail! u/exit-error "--tail needs --log and a positive line count"))
    (let [[ref adapter] (target! ctx)
          all (lookup! adapter :mr-checks ref)
          {:keys [statuses-unavailable? pipeline-unverified?]} (meta all)
          rows (if failed (filterv #(host/failed-check-states (:state %)) all) all)]
      (when pipeline-unverified?
        (u/warn! "Warning: could not verify the pipeline against the head. Checks may be incomplete."))
      (when statuses-unavailable?
        (u/warn! "Warning: could not read source commit statuses. Checks may be incomplete."))
      (if (nil? log)
        {:data rows
         :text (if (and (empty? all) (not statuses-unavailable?) (not pipeline-unverified?))
                 "No checks reported yet for the head."
                 (str/join "\n" (map check-line rows)))}
        (let [check (selected-check rows log)
              text ((:check-log adapter) check)
              lines (when-not (str/blank? text)
                      (str/join "\n" (take-last n (str/split-lines text))))]
          {:data (assoc check :log lines)
           :text (str (check-line check) "\n" (or lines "No log available from the git host."))})))))

;; ------------------------------------------------------------------ mr wait

(def default-interval-ms
  "How often mr wait asks the host again when --interval is not given."
  30000)

(def min-interval-ms
  "The shortest --interval: a shorter one spends the host's rate limit for no gain."
  10000)

;; Tests bind these, so a wait runs without real sleeps and against a fake clock.
(def ^:dynamic *sleep!* (fn [ms] (Thread/sleep (long ms))))
(def ^:dynamic *clock* u/epoch-ms)

;; Check states, lower case: GitHub's statusCheckRollup and GitLab's head pipeline status.
;; nil means the host reports no checks yet: a CI router can add its first status a minute
;; after the merge request opens, so that is pending, not a result. A state that is in
;; neither set is final and not a pass (failure, error, failed, canceled, skipped, manual).
(def ^:private pending-checks
  #{nil "none yet" "unknown" "pending" "expected" "created" "waiting_for_resource" "preparing" "running"
    "scheduled" "canceling"})
(def ^:private passed-checks #{"success"})

(defn- checks-state
  "What a detail says about the checks: :pending, :passed or :failed. A final GitLab
  status of an older head pipeline is pending: the pipeline of the new head comes next."
  [{:keys [checks]}]
  (cond
    (contains? pending-checks checks) :pending
    (contains? passed-checks checks) :passed
    :else :failed))

(defn- poll!
  "One lookup for mr wait. A 429 stops the wait: http/request! already waited out the
  host's Retry-After, so asking again soon would only extend the limit."
  [adapter ref]
  (try
    (lookup! adapter :mr-detail ref)
    (catch clojure.lang.ExceptionInfo e
      (if (= 429 (http/status-of e))
        (u/fail! u/exit-error (str "the git host rate-limits taskdock (HTTP 429): stopped waiting for "
                                   ref ". Wait a few minutes, then run mr wait again with a longer --interval"))
        (throw e)))))

(defn wait
  "Wait until the checks of one merge request are final: exit 0 when they pass, 1 when they
  fail or the merge request closes first, 2 when --timeout runs out. No checks yet is pending.
  Without --timeout it waits until the checks are final."
  [{:keys [opts] :as ctx}]
  (let [[ref adapter] (target! ctx)
        timeout-ms (u/parse-duration-ms (:timeout opts))
        interval-ms (or (u/parse-duration-ms (:interval opts)) default-interval-ms)
        _ (when (< interval-ms min-interval-ms)
            (u/fail! u/exit-error (str "--interval must be at least " (quot min-interval-ms 1000) "s")))
        start (*clock*)
        line (fn [{:keys [checks url]}] (str "Checks: " (display checks) "  " (display url)))]
    (loop [shown nil]
      (let [{:keys [state] :as mr} (poll! adapter ref)
            result (checks-state mr)
            waited (- (*clock*) start)]
        (cond
          (= :passed result) {:data mr :text (line mr)}
          (= :failed result) {:data mr :text (line mr) :exit u/exit-error}
          (#{:merged :closed} state)
          {:data mr :exit u/exit-error
           :text (str (line mr) "\nthe merge request is " (name state) " and has no final checks")}
          (and timeout-ms (>= waited timeout-ms))
          {:data mr :exit u/exit-unavailable
           :text (str "still waiting after " (u/fmt-wait waited) ". " (line mr))}
          :else
          (let [now-shown (display (:checks mr))]
            ;; Say what it waits for once per state, not every round.
            (when (not= shown now-shown)
              (u/warn! (str "waiting for the checks of " ref ": "
                            (if (:checks mr) now-shown "none reported yet"))))
            (*sleep!* (cond->> interval-ms timeout-ms (min (max 0 (- timeout-ms waited)))))
            (recur now-shown)))))))
