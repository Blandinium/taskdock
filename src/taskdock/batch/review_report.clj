(ns taskdock.batch.review-report
  "Private, offline MR review reports. The checkpoint owns the history and
  references immutable validated assessments by digest. Never read scratch,
  invoke a worker or ask the host to reconstruct an earlier result."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as store]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn- redact [value]
  ;; Evidence can quote a credential from a diff. Drop the whole field,
  ;; including any continuation lines, in both renderings.
  (if (and (string? value)
           (or (re-find #"(?i)bearer\s+|(?:authorization|cookie|token|password|secret|api[-_]?key|request[-_ ]?body|transcript)[\"']?\s*[:=]" value)
               (re-find #"(?i)https?://[^/\s]+@|\b(?:gh[pousr]_|github_pat_|glpat-|sk-)[\w-]+|-----BEGIN [^-]*PRIVATE KEY" value)))
    "[redacted]"
    value))

(defn- evidence [{:keys [path digest]} sha]
  ;; Check the exact bytes before decoding. Never substitute the next
  ;; attempt's file, a changed assessment, or a parser diagnostic.
  (when path
    (or (try
          (when (fs/directory? (fs/parent path) {:nofollow-links true})
            (let [raw (fsx/read-regular-text-nofollow path)]
              (when (and raw (= digest (u/text-digest raw)))
                (let [doc (json/parse-string raw true)]
                  (when (= sha (:reviewed-sha doc))
                    (cond-> (select-keys doc [:version :reviewed-sha :scope :change-summary :rationale
                                              :complete :certain :verdict :explanation :findings :local-findings
                                              :prior-concerns :reassessed :thread-actions])
                      (:review-context doc)
                      (assoc :review-context (select-keys (:review-context doc) [:mode :snapshot :baseline]))))))))
          (catch Exception _ nil))
        {:unavailable true})))

(defn- receipt [r]
  ;; No plan, body, line text, audit entry or host response belongs here.
  (select-keys r [:review-id :draft-ids :comment-ids :sha :ref :reviewer-id]))

(defn- attempt [{:keys [review assessment sha failure provider-error] :as a}]
  (let [findings (or (:findings review) assessment)
        head (or (:reviewed-sha review) sha)]
    (cond-> (select-keys a [:attempt-id :kind :started :ended :worker-started :worker-ended :outcome])
      ;; A decision may include free-form prose after the blocker category.
      failure (assoc :failure (if (str/starts-with? failure "BLOCKED: needs a decision")
                                "BLOCKED: needs a decision" failure))
      provider-error (merge (select-keys provider-error [:category :http-status]))
      review (merge (select-keys review [:reviewed-sha :reviewed-at :baseline-at]))
      findings (assoc :reviewed-sha head :verdict (:verdict findings)
                      :assessment (evidence findings head)))))

(defn- result [items {:keys [item reviewed-sha private-drafts] :as row}]
  (let [{:keys [history existing-mr execution publication]} (items item)
        ready (:ready execution)
        {:keys [draft-receipt partial-receipt draft-state]} publication
        attempts (mapv attempt history)]
    (cond-> (merge (dissoc row :path)
                   (select-keys existing-mr [:source :sha :target :target-sha :activity :request])
                   {:attempt-id (or (:attempt-id ready) (:attempt-id (peek attempts))) :attempts attempts})
      ;; A legacy checkpoint has only the current :ready reference.
      (and (get-in ready [:findings :path]) (nil? (:attempt-id ready)))
      (assoc :assessment (evidence (:findings ready) reviewed-sha))
      draft-state (assoc :draft-state draft-state)
      (pos? private-drafts) (assoc :verified-receipt (receipt draft-receipt))
      (and partial-receipt (zero? private-drafts))
      (assoc :partial-receipt (receipt partial-receipt)))))

(defn- snapshot [{:keys [id started status items review-report] :as run}]
  ;; Project only the review summary. Ordinary run data contains instructions,
  ;; worker summaries, local paths and recovery fields that must stay out.
  (let [reviews (get-in (store/report-data run) [:summary :reviews])]
    (walk/postwalk redact
                   (-> reviews
                       (assoc :version 1 :snapshot-id (:snapshot-id review-report)
                              :run-id id :started started :status status)
                       (update :results #(mapv (partial result items) %))))))

(defn- escape-text [s]
  ;; Collapse line breaks so prose cannot start a heading, list or HTML
  ;; block. Only validated MR destinations are emitted as active links.
  (-> (str s)
      (str/replace #"[\s\p{Cc}\p{Cf}]+" " ")
      (str/replace #"[\\`*_{}\[\]()<>#+!|~&]" "\\\\$0")))

(defn- display [k v]
  (cond
    (keyword? v) (name v)
    (and (integer? v) (#{:started :ended :as-of :reviewed-at} k)) (str (java.time.Instant/ofEpochMilli v))
    (vector? v) (str/join ", " v)
    :else v))

(defn- fields [row keys]
  (str/join " · " (for [k keys :let [v (get row k)] :when (some? v)]
                    (str (name k) " " (escape-text (display k v))))))

(defn- assessment-lines [doc]
  (when doc
    (concat
     (when (:unavailable doc) ["Evidence unavailable. Check the original private findings file."])
     (for [k [:scope :change-summary :rationale :verdict :explanation] :when (get doc k)]
       (fields doc [k]))
     (when-let [{:keys [mode baseline]} (:review-context doc)]
       [(str "Mode " (escape-text mode)
             (when baseline (str " · Baseline " (fields baseline [:sha :target-sha :activity :request]))))])
     (for [k [:findings :local-findings :prior-concerns :reassessed :thread-actions]
           row (get doc k)]
       (str "- " (name k) " · "
            (fields row [:id :thread-id :comment-id :action :outcome :severity :defect :file :side :line
                         :commit :text :concern :evidence :reasoning :url]))))))

(defn- lines [{:keys [host ref url previous-review attempts assessment] :as row}]
  (let [title (escape-text (str host " " ref))
        prior (:run-id previous-review)]
    (remove str/blank?
            (concat
             [(str "## " (if url (str "[" title "](" url ")") title))
              (fields row [:item :reviewer-id :pass :status :outcome :reason :http-status])
              (fields row [:source :sha :target :target-sha :activity :request])
              (fields row [:reviewed-sha :reviewed-at :verdict :findings :private-drafts])
              (fields row [:draft-state])
              (when-let [r (:verified-receipt row)]
                (str "Verified receipt · " (fields r [:review-id :draft-ids :comment-ids])))
              (when-let [r (:partial-receipt row)]
                (str "Partial receipt · " (fields r [:review-id :draft-ids :comment-ids])))
              (when (and prior (re-matches #"[a-f0-9-]{36}" prior))
                (str "[Previous review](../" prior "/review-report.md) · "
                     (fields previous-review [:pass :item :reviewed-at :reviewed-sha])))
              (:guidance row)]
             (assessment-lines assessment)
             (mapcat (fn [a]
                       (cons (str "### Attempt " (escape-text (:attempt-id a)) " · "
                                  (fields a [:kind :outcome :started :ended]))
                             (cons (fields a [:failure :category :http-status :reviewed-at :reviewed-sha :verdict])
                                   (assessment-lines (:assessment a)))))
                     attempts)))))

(defn- render-markdown [{:keys [snapshot-id totals results discovery] :as doc}]
  (str/join "\n\n"
            (concat ["# Private MR reviews"
                     (str "Snapshot " snapshot-id)
                     (fields doc [:run-id :status :started :as-of])
                     (fields totals [:reviews :findings :private-drafts :staged :posted :no-findings :preserved :skipped :failed])
                     "Draft counts reflect verification during this run. Later manual submission is unknown."]
                    (mapcat lines results)
                    (when (seq (:results discovery))
                      (cons "## Discovery" (mapcat lines (:results discovery))))
                    [""])))

(defn- pending [{:keys [id items import-results] :as run}]
  (if (or (some :existing-mr (vals items)) (seq import-results))
    (let [dir (fs/absolutize (fs/path (store/folder) id))]
      (assoc run :review-report {:state :pending :snapshot-id (str (random-uuid))
                                 :json (str (fs/path dir "review-report.json"))
                                 :markdown (str (fs/path dir "review-report.md"))}))
    run))

(defn- write-pair! [run]
  (let [{:keys [json markdown]} (:review-report run)
        dir (fs/parent json)
        doc (snapshot run)]
    ;; Work may already have created this directory with the default umask.
    ;; Restrict it before writing even temporary files. Windows inherits ACLs.
    (fs/create-dirs dir)
    (policy/check! (fs/directory? dir {:nofollow-links true}) "invalid review directory")
    (when-not (u/windows?) (fs/set-posix-file-permissions dir "rwx------"))
    (doseq [[path text] [[json (json/generate-string doc {:pretty true})]
                         [markdown (render-markdown doc)]]]
      (fsx/atomic-write! path text {:private? true}))))

(defn- write-report! [run save-lock]
  (try
    (write-pair! run)
    ;; The OS lock excludes concurrent resumes. Keep the runner's checkpoint
    ;; monitor free during rendering and both file writes.
    (locking save-lock
      (store/checkpoint! (assoc-in run [:review-report :state] :ready)))
    (catch Exception _
      ;; Do not leak private paths or input through exception messages.
      (u/fail! u/exit-error (str "Could not save both review reports. " (store/report-paths run))))))

(defn finalize!
  "Checkpoint terminal facts before writing either report. A crash between
  renames leaves a pending marker. Never mask the original worker failure."
  [run-atom save-lock finish]
  (let [run (store/swap-save! run-atom save-lock (comp pending finish))]
    (if-not (:review-report run)
      run
      (try
        (let [saved (write-report! run save-lock)]
          (when (= :failed (:status saved)) (u/warn! (store/report-paths saved)))
          (reset! run-atom saved))
        (catch Exception e
          (if (= :failed (:status run))
            (do (u/warn! (ex-message e)) run)
            (throw e)))))))

(defn regenerate!
  "Rebuild both formats under the run lock without scheduling any work.
  Preserve the checkpoint time and every publication and completion fact."
  [ctx id]
  (with-open [_ (store/acquire-run-lock! id)]
    (let [run (pending (store/load-run ctx))]
      (policy/check! (:review-report run) "no MR reviews in this run")
      (policy/check! (#{:done :failed :waiting :paused} (:status run)) "resume the unfinished run first")
      (let [saved (write-report! (store/checkpoint! run) (Object.))]
        {:text (store/report-paths saved) :data (:review-report saved)}))))
