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
            [taskdock.writes :as writes])
  (:import [java.net URI]))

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

(defn- url-host-port
  "The [host port] of a web ref, ignoring case. The port is nil when it is the scheme's default."
  [ref]
  (when-let [[_ scheme] (re-find #"^(https?)://" (str ref))]
    (when-let [authority (try (some-> (URI. ref) .getAuthority str/lower-case)
                              (catch java.net.URISyntaxException _ nil))]
      (let [[_ host port] (re-matches #"(.*?)(?::(\d*))?" authority)]
        [host (when-not (contains? #{nil "" ({"http" "80" "https" "443"} scheme)} port) port)]))))

(defn- same-host?
  "Shorthand uses the configured host; full URLs must name the live MR's host. The live URL
  has the configured port, which can be for the API only, so a browser URL may omit it."
  [ref live-url]
  (or (not (re-find #"^https?://" ref))
      (when-let [[live-host live-port] (url-host-port live-url)]
        (let [[host port] (url-host-port ref)]
          (and (= live-host host) (or (nil? port) (= live-port port)))))))

(defn- username-set [names]
  (into #{} (map str/lower-case) names))

(defn- same-field?
  "Compare descriptions as hosts store them and compare usernames without regard to order or case."
  [adapter field a b]
  (case field
    :text (let [normalize (or (:normalize-text adapter) #(str/replace % #"\r\n?" "\n"))]
            (= (normalize (or a "")) (normalize (or b ""))))
    (:assignees :reviewers) (= (username-set a) (username-set b))
    (= a b)))

(defn- people-plan
  "Resolve every requested username before applying any write, sharing lookups across both roles."
  [adapter opts]
  (let [lookup (memoize (fn [username]
                          (or ((:lookup-user adapter) username)
                              (u/fail! u/exit-error (str "unknown " (name (:kind adapter))
                                                         " user: " username)))))]
    (into {}
          (for [[flag field] [[:assignee :assignees] [:reviewer :reviewers]]
                :when (contains? opts flag)]
            (let [names (u/split-lists (get opts flag))]
              (when (empty? names)
                (u/fail! u/exit-error (str "--" (name flag) " needs at least one username")))
              [field (vec (distinct (map lookup names)))])))))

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
            (u/fail! u/exit-error "give either --draft or --ready"))
        title (when (or opening? (contains? opts :title)) (cmd/opt! ctx :title))
        _ (when-let [validate (and title (:validate-title adapter))] (validate title))
        people (people-plan adapter opts)
        fields (cond-> (update-vals people #(mapv :username %))
                 title (assoc :title title)
                 (or (contains? opts :text) (contains? opts :text-file))
                 (assoc :text (writes/text-input! ctx))
                 (or opening? draft ready) (assoc :draft (boolean draft)))]
    (if opening?
      (let [source (cmd/opt! ctx :source)
            target (when (contains? opts :target) (cmd/opt! ctx :target))
            {:keys [repo target existing]} ((:open-target adapter) (cmd/opt! ctx :repo) source target)]
        (when existing
          (u/fail! u/exit-error (str "an open merge request already exists for these branches: " existing)))
        {:op op :repo repo :source source :target target :fields fields :people people})
      (let [ref (target-ref! adapter ctx)
            current (live! adapter :mr-fields ref)
            fields (into {} (remove (fn [[k v]] (same-field? adapter k v (get current k)))) fields)]
        (when-not (same-host? ref (:url current))
          (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        {:op op :ref ref :url (:url current) :title (:title current)
         :current current :fields fields :people (select-keys people (keys fields))
         :noop? (empty? fields)}))))

(defn- comment-plan!
  "Read the MR and check thread membership before building the draft or sending a write."
  [adapter op ctx]
  (let [ref (target-ref! adapter ctx)
        thread (when (#{:reply :resolve} op) (cmd/arg! ctx 1 "THREAD"))
        text (when (#{:note :reply} op) (writes/text-input! ctx))
        {:keys [url title] :as mr} (live! adapter :mr-info ref)
        _ (when-not (same-host? ref url)
            (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        ;; A GitHub mutation takes a global thread ID, so verify membership on the selected PR.
        target (when thread (find-thread (live! adapter :mr-threads ref) thread))
        desired (not (get-in ctx [:opts :unresolve]))]
    (when (and thread (nil? target))
      (u/fail! u/exit-error (str "thread " thread " not found on " ref)))
    (when (= :reply op)
      ;; GitLab turns a single comment into a thread on reply. System events can
      ;; also appear alongside comments in a thread that accepts replies.
      (when (and (= :gitlab (:kind adapter)) (every? :system (:notes target)))
        (u/fail! u/exit-error "cannot reply to a GitLab system note"))
      (when (and (= :github (:kind adapter)) (nil? (:resolved target)))
        (u/fail! u/exit-error "GitHub only supports replies to review threads. Use mr note for a general comment.")))
    (when (and (= :resolve op) (nil? (:resolved target)))
      (u/fail! u/exit-error "the selected thread cannot be resolved"))
    (cond-> (with-meta {:op op :ref ref :title title :url url} (meta mr))
      (= :approve op) (assoc :sha (:sha (meta mr)))
      thread (assoc :thread thread)
      (some? text) (assoc :text text)
      (= :resolve op) (assoc :before (:resolved target) :after desired
                             :noop? (= (:resolved target) desired)))))

(defn- named-by-item?
  "Compare canonical MR refs, including project aliases and full URLs on the target host.
  short is the item's unaliased short ref that resolved to the target, or nil."
  [env it {:keys [ref url]} short]
  (let [key (lookups/mr-key env ref)]
    (when it
      (some #(and (same-host? % url) (or (= short %) (= key (lookups/mr-key env %))))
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
          comments (try (json/parse-string-strict raw true)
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
                   :review (review-comments! ctx)
                   nil)
        expected (:sha opts)
        sha (:sha (meta plan))]
    (when (and (= :review op) (seq comments))
      (cond
        (and (nil? text) (= :github (:kind adapter)))
        (u/fail! u/exit-error "GitHub requires overall review text; give --text or --text-file")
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

(defn- approval-plan!
  "Plan approval and resolution independently, using the authenticated reviewer's state."
  [adapter {:keys [ref sha] :as plan} {:keys [unapprove keep-threads]} expected]
  (when-not unapprove
    (require-reviewed-head! expected sha "approving"))
  (let [{:keys [approved? approved-head?]} (live! adapter :own-approval ref sha)]
    (if unapprove
      (assoc (dissoc plan :sha) :unapprove true :noop? (not approved?))
      (let [threads (when-not keep-threads (open-thread-ids adapter ref))]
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
  "Select the review event, host fallback, or threads to resolve after approval."
  [adapter op apply? {:keys [opts] :as ctx}]
  (let [{:keys [comment request-changes unapprove keep-threads]} opts
        expected (when (= :approve op) (:sha opts))]
    (when (and (= :review op)
               (or (and comment request-changes)
                   (not (or comment request-changes (:comments-file opts)))))
      (u/fail! u/exit-error "give exactly one of --comment and --request-changes"))
    (when (and unapprove keep-threads)
      (u/fail! u/exit-error "give either --unapprove or --keep-threads"))
    (when (and unapprove expected)
      (u/fail! u/exit-error "--sha is only for approving"))
    (when (and (= :approve op) apply? (not unapprove) (nil? expected))
      (u/fail! u/exit-error "give --sha with the reviewed head shown by mr draft approve"))
    (when (= "-" (:comments-file opts) (:text-file opts))
      (u/fail! u/exit-error "only one of --text-file and --comments-file may read stdin"))
    (let [plan (comment-plan! adapter op ctx)]
      (case op
        :review (let [text (when (or (:text opts) (:text-file opts) (not (:comments-file opts)))
                             (writes/text-input! ctx))
                      supported? (:request-changes-supported? adapter)]
                  (when (and request-changes (= :gitlab (:kind adapter)))
                    (require-gitlab-reviewer! adapter plan))
                  (assoc plan :text text :event (if request-changes "REQUEST_CHANGES" "COMMENT")
                         :note-only (boolean (and request-changes supported? (not (supported?))))))
        :approve (approval-plan! adapter plan opts expected)))))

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
      (not (same-host? ref url)) (u/fail! u/exit-error "the MR URL does not match the configured git host")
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
                             :event :note-only :as-thread :sha :method :squash
                             :delete-source-branch :no-checks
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

(defn- draft
  "Show the intended change, gate status and draft hash, or report a no-op."
  [{:keys [op ref title thread before after text noop? event note-only unapprove threads already-approved as-thread
           comments sha] :as plan} checks draft-hash]
  (let [{:keys [gate granted forbidden]} (first checks)]
    {:text (if noop?
             (case op
               :edit (str ref " already has the requested fields. Nothing to do.")
               :approve (if unapprove
                          (str ref ": nothing to withdraw")
                          (str ref " already approved.\nHead: " (:sha plan)))
               (str ref " " thread " already " (resolution after) ". Nothing to do."))
             (str "Draft\n" (when ref (str ref " — " title))
                  (when thread (str "\nThread: " thread))
                  (case op
                    (:open :edit) (field-draft plan)
                    :resolve (str "\nResolution: " (resolution before) " -> " (resolution after))
                    :merge (str "\nTarget branch: " (:target plan)
                                "\nMerge method: " (:method plan)
                                "\nDelete source branch: " (if (:delete-source-branch plan) "yes" "no")
                                "\nHead: " (:sha plan)
                                (merge-checks-draft plan))
                    :review (str "\nReview: " event
                                 (when note-only
                                   (str " (request changes unavailable; "
                                        (cond
                                          (seq comments) "submit a comment review"
                                          as-thread "post as a thread"
                                          :else "post as a note")
                                        ")"))
                                 "\n" (or text "No overall text."))
                    :approve (str (cond unapprove "\nWithdraw approval"
                                        already-approved "\nAlready approved"
                                        :else "\nApprove")
                                  (when-not unapprove (str "\nHead: " (:sha plan)))
                                  (when (some? threads)
                                    (str "\nResolve threads: " (if (seq threads) (str/join ", " threads) "none"))))
                    (when text (str "\nComment:\n" text)))
                  (when as-thread "\nComment type: resolvable general thread")
                  (when (seq comments)
                    (str "\nHead: " sha
                         (apply str (for [comment comments]
                                      (str "\n" (diff/location comment)
                                           "\n  | " (:code comment) "\n" (:text comment))))))
                  "\nGates:\n" (name gate) ": "
                  (cond forbidden "forbidden" granted "granted" :else "not granted")
                  (when draft-hash (str "\nDraft hash: " draft-hash))
                  (when (seq comments) (str "\nTo post, use --sha " sha))))
     :data (cond-> {:draft (not noop?) :no-op (boolean noop?)
                    :changes [(dissoc plan :url :noop? :current :people :source-repo :source-branch :diff-refs
                                      :host-deletes-branch?)] :gates checks}
             ;; An approval has no hash: only the user runs it, with --sha.
             (not= :approve op) (assoc :draft-hash draft-hash))}))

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
                    " in the GitLab reviewer list. " gitlab-reviewer-limit)))))

(defn- verified?
  "Read back the requested fields, exact note, or resolution of the original thread."
  [adapter {:keys [op ref thread text after fields source target comments] :as plan}
   {:keys [id] result-ref :ref :as receipt}]
  (case op
    (:open :edit) (let [actual (live! adapter :mr-fields (or result-ref ref))]
                    (when (and (= :edit op) (= :gitlab (:kind adapter)) (:reviewers fields))
                      (check-gitlab-reviewers! ref (:reviewers fields) (:reviewers actual)))
                    (and (every? (fn [[k v]] (same-field? adapter k v (get actual k))) fields)
                         (or (= :edit op)
                             (and (= :opened (:state actual))
                                  (= source (:source actual)) (= target (:target actual))))))
    :note (verified-comment? adapter plan receipt)
    :review (and (or (and (not (seq comments)) (not= :gitlab (:kind adapter)))
                     (verified-comment? adapter plan receipt))
                 ((:verify-review adapter) plan receipt))
    :approve ((:verify-review adapter) plan receipt)
    :merge (= :merged (:state (live! adapter :mr-info ref)))
    :reply (when id
             (let [target (find-thread (live! adapter :mr-threads ref) thread)]
               (some #(matching-note? adapter id text %) (:notes target))))
    :resolve (= after (:resolved (find-thread (live! adapter :mr-threads ref) thread)))))

(defn- known-github-issues [ws it]
  ;; GitHub issue numbers can also refer to pull requests. Resolve them before
  ;; taking the item write lock. New or unreadable refs stay unclassified.
  (if (and (= :github (get-in ws [:config :tickets :adapter]))
           (nil? (item/produced-mrs (:doc it))))
    (let [env (lookups/env ws false)
          refs (lookups/ticket-refs env (lookups/item-text it))
          found (lookups/tickets! env refs)]
      (set (for [r refs :when (false? (:pull-request (get found (lookups/ticket-key env r))))]
             r)))
    #{}))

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

(defn- apply-plan!
  "Apply, invalidate the old cache and audit the accepted write before verification. A write
  with an unknown outcome is audited as :unconfirmed."
  [{:keys [ws host check-gates] :as env} by it approved checks {:keys [op thread after fields unapprove comments as-thread] :as plan}]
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
    ;; The create response identifies the new MR even if the follow-up read fails.
    (let [linked (when (and it (= :open op))
                   (try (cmd/add-related! ws (:id it) [ref] {:claim it :produced [ref] :opened? true
                                                             :known-issues (known-github-issues ws it)})
                        (catch Exception e
                          (u/fail! u/exit-error (str "opened " ref " " url ", but linking it to "
                                                     (:id it) " failed: " (ex-message e))))))
          _ (when-let [earlier (:unclassified linked)]
              (u/warn! (str (:id it) " already mentions " (str/join ", " earlier) ", so " ref
                            " was added only to Related. Record the MRs this item produced: taskdock link "
                            (:id it) " --produced-mr REF,REF")))
          read-back (try
                      (writes/verify! (partial verified? host) verified-plan receipt ref)
                      (catch Exception e
                        (if (= :open op)
                          (u/fail! u/exit-manual
                                   (str "opened " ref " " url
                                        (if linked (str " and linked it to " (:id it)) "; no item was linked")
                                        ", but verification failed: " (ex-message e)))
                          (throw e))))]
      (when branch-error
        (u/fail! u/exit-error (str ref " merged, but source branch deletion failed: " branch-error)))
      (when review-error
        (u/fail! u/exit-error (str ref (if (seq comments) " review" (str " comment " id))
                                   " posted" thread-label ", but requesting changes failed: " review-error)))
      (when people-error
        (u/fail! u/exit-error
                 (str ref (if (= :open op) " opened, but " ": ") people-error
                      ". Read the current fields and retry with mr edit.")))
      {:text (str (case op
                    :open (str ref " " url)
                    :edit (str ref " edited: " url)
                    :note (str ref " comment " id)
                    :review (cond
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
                  (when (= :unavailable read-back) " (change request read-back unavailable)")
                  (when linked (str "\n" (:path linked))))
       :data (cond-> (merge (select-keys plan [:op :ref :thread :after]) (dissoc receipt :verification))
               (= :unavailable read-back) (assoc :read-back read-back)
               linked (assoc :path (:path linked)))})))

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
                 (if user-by
                   (str "Ask the user to run this themselves: taskdock mr approve "
                        (u/shell-quote ref) " --by " (u/shell-quote user-by)
                        (when-not (get-in ctx [:opts :unapprove])
                          (str " --sha " (u/shell-quote (or (get-in ctx [:opts :sha]) "REVIEWED_SHA"))))
                        (when (get-in ctx [:opts :unapprove]) " --unapprove")
                        (when (get-in ctx [:opts :keep-threads]) " --keep-threads"))
                   ":user :by is not set in config.edn. Ask the user to set it before approving."))))))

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
        approved (when (contains? opts :approved) (cmd/opt! ctx :approved))
        fields? (#{:open :edit} op)
        plan (cond
               fields? (field-plan! adapter op ctx)
               (= :merge op) (merge-plan! adapter apply? ctx)
               (#{:review :approve} op) (review-plan! adapter op apply? ctx)
               :else (comment-plan! adapter op ctx))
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
        required (when-not (:noop? plan) [(cond approval? :approve-mr
                                                fields? :open-mr
                                                (= :merge op) :merge
                                                :else :mr-comment)])
        ;; Search once, before the rechecks that run ahead of every HTTP write. They still read
        ;; the item again, so the short ref must still be there. An approval needs no search.
        short (when-not (or approved (= :open op)) (resolve-short-ref! env it plan required))
        check-gates (fn [ws it]
                      (writes/gate-checks ws it (or (= :open op) (named-by-item? env it plan short)) required approved))
        checks (check-gates ws it)
        draft-hash (when-not (or approval? (:noop? plan))
                     (writes/draft-hash (:base-url hcfg) [(hashed-change env plan)]))]
    (when (and apply? (not approval?))
      (writes/require-draft! checks draft-hash
                             (when (contains? opts :draft-hash) (cmd/opt! ctx :draft-hash))))
    (if (or (not apply?) (:noop? plan))
      (draft plan checks draft-hash)
      (let [human [{:gate :approve-mr :basis :human :granted true}]
            result (if approval?
                     ;; require-human! already decided this; gates do not apply to a person.
                     (approve-and-resolve! (assoc env :check-gates (constantly human)) by it human plan)
                     (apply-plan! (assoc env :check-gates check-gates) by it approved checks plan))]
        (if-let [sha (:sha plan)]
          (-> result
              (update :text str "\nHead: " sha)
              (assoc-in [:data :sha] sha))
          result)))))
