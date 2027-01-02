(ns taskdock.batch.review-summary
  "Offline review results for agent report and jobs. Build the same
  dashboard from checkpoint facts and verified evidence for every format."
  (:require [clojure.string :as str]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.review-details :as details]
            [taskdock.githost.review-ref :as refs]))

(defn- publication-status [{:keys [publication publish-review?] :as it}]
  (let [{:keys [stage draft-receipt]} publication]
    (cond
      (not (or publish-review? (policy/stage-review? it))) :local
      (#{:review-staging :review-posting} stage) :uncertain
      (not= :verified stage) :pending
      ;; An intent, partial receipt or successful worker alone cannot prove
      ;; staging. Apply the same receipt checks as interrupted completion.
      (not (and (policy/ready-verified? it)
                (= (get-in it [:execution :ready :sha]) (get-in it [:execution :ready :reviewed-sha]))
                (try (policy/check-review-receipt! it) true (catch Exception _ false)))) :uncertain
      publish-review? :posted
      draft-receipt :staged
      :else :no-drafts)))

(defn item-fields
  "Describe the latest assessment for the ordinary per-item report. A
  preflight can be inconclusive without a worker having reviewed any SHA."
  [{:keys [history execution] :as it}]
  (let [{:keys [assessment sha]} (peek history)
        ready (:ready execution)
        reviewed (or (:reviewed-sha ready) (when assessment sha))
        findings (or assessment (:findings ready))]
    (cond-> {}
      findings (assoc :findings (dissoc findings :digest))
      reviewed (assoc :reviewed-sha reviewed)
      assessment (assoc :review-status :inconclusive)
      (and reviewed (not assessment)) (assoc :review-status (publication-status it)))))

(defn- target [info reviewer-id repo number url]
  (let [ref (when (and repo (pos-int? number))
              (str repo (if (= :github (:kind info)) "#" "!") number))]
    {:key (when ref (refs/review-key info reviewer-id repo number))
     :host (refs/authority info) :instance (refs/instance info) :reviewer-id reviewer-id
     :ref ref :repo repo :number number :url (refs/safe-url info ref url)}))

(defn review-target
  "Canonical account and browser destination from immutable plan facts.
  Older plans may have no browser URL. Never use the local checkout path."
  [{:keys [existing-mr review-url]}]
  (let [{:keys [host repo ref reviewer-id]} existing-mr
        number (some->> ref (re-find #"(?:[!#]|/pull/)([1-9]\d*)$") second parse-long)]
    (target host reviewer-id repo number review-url)))

(defn- active-reviews [item]
  (remove :context (or (:reviews item) [item])))

(defn import-rows
  "Keep only report fields from a real JSON import. Match selected rows to
  the independently planned requests before saving anything in a checkpoint."
  [order items {:keys [draft selected-ids results]}]
  (let [info (get-in (first (active-reviews (items (first order)))) [:existing-mr :host])
        selected (remove #(= "skip" (:action %)) results)
        invalid "review import does not match the planned reviews"]
    (policy/check! (and (false? draft) (vector? results) (every? map? results)
                        (= order selected-ids (distinct (map :id selected)))
                        (= (frequencies (map (juxt :id :ref) selected))
                           (frequencies (for [id order m (active-reviews (items id))]
                                          [id (get-in m [:existing-mr :ref])])))) invalid)
    (mapv
     (fn [{:keys [id action reason host instance reviewer-id repo number url http-status] :as row}]
       ;; Do not take a web root, arbitrary text, paths or instructions from
       ;; the file. Handle a failed list request with only a host and status.
       (policy/check! (and (= host (refs/authority info))
                           (or (nil? instance) (= instance (refs/instance info)))
                           (or (nil? reviewer-id) (pos-int? reviewer-id))
                           (or (nil? number) (pos-int? number))
                           (or (nil? repo) (and (string? repo) (re-matches #"[\w.-]+(?:/[\w.-]+)+" repo)))) invalid)
       (let [t (target info reviewer-id repo number url)]
         (if (= "skip" action)
           (policy/check! (and (string? reason) (re-matches #"[a-z][a-z-]{0,63}" reason)) invalid)
           (let [pins (some #(when (= (:ref row) (:ref %)) %)
                            (map :existing-mr (active-reviews (items id))))]
             (policy/check! (and (#{"created" "reused"} action) (:review-key pins)
                                 (= instance (:instance t)) (= (:ref row) (:ref t))
                                 (= (:key t) (:review-key pins))
                                 (= (select-keys pins [:sha :target-sha]) (select-keys row [:sha :target-sha]))) invalid)))
         (details/redacted
          (cond-> (assoc (dissoc t :key) :action action)
            (= "skip" action) (assoc :reason reason)
            (and (integer? http-status) (<= 100 http-status 599)) (assoc :http-status http-status)))))
     results)))

(defn- guidance [status outcome]
  (case status
    :uncertain "Inspect the host and writes.log before any retry or skip. Preview recovery with agent resume draft."
    :preserved "Check the existing private review on the host before importing again."
    :stale "Check the current head and discussions. Preview a fresh import with mr import-reviews draft."
    :incomplete "Inspect the private assessment and verify the current diff and discussions before retrying."
    :staged (if (#{:failed :interrupted} outcome)
              "Inspect the host and writes.log. Preview recovery with agent resume draft before changing drafts."
              "Check the current head and private drafts on the host before submitting manually.")
    (when (#{:failed :interrupted :blocked} outcome)
      "Inspect the failure and preview recovery with agent resume draft before retrying.")))

(defn- review-result [{:keys [existing-mr execution]} status outcome failure reviewed-sha findings]
  ;; Publication, item outcome and review validity are independent. In
  ;; particular, an attempt can save evidence before the last activity check.
  (let [;; Conflict resolution replaces the source tip before review.
        pinned (or (get-in execution [:merge :sha]) (:sha existing-mr))
        ready (get-in execution [:ready :sha])]
    (cond
      (#{:preserved :skipped} status) status
      (or (#{"review activity changed, import reviews again" "already reviewed, no fresh activity"
             "MR source, target or reviewer changed" "MR source, target or head changed"
             "MR diff changed since planning" "stale inline positions" "review does not match pinned SHA"} failure)
          (and reviewed-sha (some #(and % (not= reviewed-sha %)) [pinned ready]))) :stale
      (or (= :inconclusive status) (= "INCONCLUSIVE" (:verdict findings))
          (and (= 2 (:version findings)) (not (and (:complete findings) (:certain findings))))) :incomplete
      (= :uncertain status) :uncertain
      (not= :done outcome) outcome
      (or (not reviewed-sha) (= :pending status)) :incomplete
      :else :reviewed)))

(defn- execution-row [{:keys [execution review-pass previous-review history] :as it}
                      {:keys [item outcome failure reviewed-sha review-status findings]}]
  (let [status (cond
                 (= "pending review preserved" failure) :preserved
                 (= :skipped outcome) :skipped
                 :else (or review-status outcome))
        ready (:ready execution)
        review (:review (peek history))
        sha (or reviewed-sha (:reviewed-sha review))
        result (review-result it status outcome failure sha findings)
        {:keys [count counts verdict version]} findings
        ;; Severity counts already include outstanding threads and earlier
        ;; concerns. Adding thread actions or inline counts would count twice.
        n (if (= 2 version) (when counts (reduce + 0 (vals counts))) count)
        clean? (and (= :reviewed result) (= 0 n) (#{:local :no-drafts} status)
                    (if (= 2 version) (= "APPROVE" verdict) (nil? verdict)))]
    (merge (review-target it)
           (select-keys it [:live-tests :review-base])
           (when review-pass {:pass review-pass})
           (when (and sha (not review-pass)) {:attempted-pass (inc (or (:pass previous-review) 0))})
           (when previous-review {:previous-review previous-review})
           {:item item :outcome outcome :status status :result result
            :reviewed-sha sha :reviewed-at (or (:reviewed-at ready) (:reviewed-at review))
            :findings n :inline-findings count :no-findings (boolean clean?)
            :private-drafts (if (= :staged review-status) count 0)
            :guidance (guidance (if (#{:incomplete :stale} result) result status) outcome)}
           (select-keys findings [:verdict :counts :new-counts :local-count :prior-count :action-counts
                                  :thread-actions :complete :certain :path]))))

(defn- severity-split [{:keys [counts new-counts prior-count inline-findings local-count] :as row}]
  ;; For old checkpoints recover the split from the digest-bound file.
  ;; Subtract fresh findings from the reconciled total so a linked prior
  ;; concern and its outstanding discussion cannot be counted twice.
  (let [doc (details/current-assessment row)
        fresh (or new-counts
                  (when (= 0 inline-findings local-count) {})
                  (when (:findings doc)
                    (frequencies (map :severity (concat (:findings doc) (:local-findings doc)))))
                  (when (and (= 0 prior-count) (empty? (:thread-actions row))) counts))]
    (when (and counts fresh)
      (let [split (fn [m] (into {} (for [s ["blocking" "minor" "suggestion"]]
                                     [s (get m s 0)])))
            new (split fresh)
            remaining (merge-with - (split counts) new)]
        (when (every? (complement neg?) (vals remaining))
          {:new-counts new :outstanding-counts remaining})))))

(defn- describe [{:keys [result verdict no-findings findings action-counts attempts] :as row}]
  (let [{:keys [new-counts outstanding-counts] :as split} (severity-split row)
        fixed (get action-counts "Resolve" 0)
        reason (case result
                 :stale "The review no longer matches the pinned request."
                 :incomplete "The review is incomplete or uncertain."
                 :preserved "Existing private drafts were left untouched."
                 :uncertain "Publication could not be verified."
                 :reviewed (case verdict
                             "REQUEST CHANGES" "Blocking concerns remain."
                             "COMMENT" (if (get-in row [:live-tests :approval-blocked])
                                         "Live checks prevent approval."
                                         "Only nonblocking concerns remain.")
                             "APPROVE" "Complete and certain with no remaining concerns."
                             nil)
                 nil)]
    (cond-> (merge row split {:verdict-reason reason :fixed-awaiting-resolution fixed})
      (and (= :reviewed result) (nil? (:guidance row)) (pos? (or findings 0)))
      (assoc :guidance "Check the remaining concerns against the current head before responding.")
      (:failure (peek attempts)) (assoc :reason (:failure (peek attempts)))
      no-findings (assoc :remarks "No remarks")
      (and (= :reviewed result) new-counts (pos? findings)
           (every? zero? (vals new-counts)) (some pos? (vals outstanding-counts)))
      (assoc :remarks (str "No new remarks. " findings (if (= 1 findings) " concern remains." " concerns remain."))))))

(defn- import-target [{:keys [host instance ref repo number reviewer-id url]}]
  ;; Older import rows have no instance. Only a direct link at the root
  ;; can then be checked. Never infer a trusted prefix from the URL itself.
  (let [[_ kind prefix] (re-matches #"(gitlab|github)(/.*)?" (or instance ""))
        info {:host host :kind (if kind (keyword kind) (if (str/includes? (str ref) "#") :github :gitlab))
              :path-prefix prefix}]
    (target info reviewer-id repo number url)))

(defn- discovery-row [{:keys [reason http-status] :as row}]
  (let [reason (name reason)
        status (case reason "pending-review" :preserved ("api-error" "plan-error") :failed :skipped)]
    (merge (import-target row)
           {:status status :result status :reason reason
            :guidance (case reason
                        "plan-error" "Check the item and preview it with agent run draft."
                        "api-error" "Check host access and preview discovery with mr import-reviews draft."
                        (guidance status nil))}
           (when http-status {:http-status http-status}))))

(defn- unique-rows [rows]
  ;; Preserve first-seen order. A newer assessment replaces an older one
  ;; for the same account and request. Never group unidentified API errors.
  (let [indexed (map-indexed (fn [i row] (update row :key #(or % i))) rows)
        groups (group-by :key indexed)]
    (mapv (fn [k]
            (let [matches (groups k)
                  latest (last (sort-by :reviewed-at matches))]
              (assoc latest :url (some :url matches))))
          (distinct (map :key indexed)))))

(defn- count-status [rows status]
  (count (filter #(= status (:status %)) rows)))

(defn- priority [{:keys [result verdict findings fixed-awaiting-resolution]}]
  ;; Stable sort preserves selection order within each action group.
  (cond
    (= :skipped result) 3
    (not= :reviewed result) 0
    (= "REQUEST CHANGES" verdict) 1
    (or (pos? (or findings 0)) (pos? fixed-awaiting-resolution)) 2
    :else 4))

(defn- labeled-rows [rows]
  ;; A short ref is sufficient until the same repository and number
  ;; occur across installations, including in the discovery section.
  (let [instances (group-by #(some-> (:ref %) str/lower-case) rows)]
    (fn [{:keys [ref host instance] :as row}]
      (let [matches (instances (some-> ref str/lower-case))
            qualify? (next (distinct (map (juxt :host :instance) matches)))
            prefix (second (re-matches #"(?:gitlab|github)(/.*)?" instance))]
        (assoc (dissoc row :key) :label (cond (nil? ref) (or host "Unknown request")
                                              qualify? (str host prefix "/" ref)
                                              :else ref))))))

(defn summary
  "Combine current item results with optional persisted mr import-reviews
  results (EDN rows or the decoded JSON envelope). Selected items and page
  duplicates are not additional skips. Discovery never adds to run totals."
  [{:keys [items updated import-results strategy review-report]} item-summaries]
  (let [imports (if (map? import-results) (:results import-results) import-results)
        selected (into {} (for [row imports :when (not= "skip" (name (:action row)))
                                :let [{:keys [key url]} (import-target row)] :when key]
                            [key url]))
        results (unique-rows (for [s item-summaries
                                   it (active-reviews (items (:item s)))
                                   :when (:existing-mr it)
                                   :let [attempt (peek (:history it))
                                         facts (if (:index it)
                                                 (merge (item-fields it)
                                                        {:item (:item s)
                                                         :failure (:failure attempt)
                                                         :outcome (or (:outcome attempt) (:outcome s))})
                                                 s)
                                         row (execution-row it facts)]]
                               (update row :url #(or % (selected (:key row))))))
        selected-keys (into (set (keys selected)) (map :key results))
        discovery (unique-rows (for [row imports
                                     :when (and (= "skip" (name (:action row)))
                                                (not= "duplicate" (name (:reason row))))
                                     :let [skip (discovery-row row)]
                                     :when (not (selected-keys (:key skip)))]
                                 skip))
        label (labeled-rows (concat results discovery))
        results (->> results
                     (map #(describe (details/details (some (fn [it] (when (= (:key %) (:key (review-target it))) it))
                                                            (active-reviews (items (:item %)))) (label %))))
                     (sort-by priority) vec)
        discovery (mapv (comp details/redacted label) (sort-by priority discovery))]
    (when (or (= :existing-mr strategy) (some? import-results) (seq results))
      {:as-of updated :manual-submission :unknown
       :paths (select-keys review-report [:markdown :json])
       :totals {:reviews (count results)
                :outcome-counts (frequencies (map :result results))
                ;; A failed or outdated APPROVE is historical evidence only.
                :verdict-counts (frequencies (for [{:keys [result verdict]} results
                                                   :when (or (and (= :reviewed result) verdict)
                                                             (and (= :incomplete result) (= "INCONCLUSIVE" verdict)))]
                                               verdict))
                :findings (reduce + 0 (keep :findings results))
                :private-drafts (reduce + 0 (map :private-drafts results))
                :staged (count (filter #(pos? (:private-drafts %)) results))
                :posted (count-status results :posted)
                :no-findings (count (filter :no-findings results))
                :preserved (count-status results :preserved)
                :skipped (count-status results :skipped)
                :failed (count (filter #(and (not= :preserved (:status %))
                                             (#{:failed :interrupted} (:outcome %))) results))
                :action-counts (reduce (partial merge-with +) {} (keep :action-counts results))}
       :results results
       :discovery {:skipped (count-status discovery :skipped)
                   :preserved (count-status discovery :preserved)
                   :failed (count-status discovery :failed)
                   :results discovery}})))
