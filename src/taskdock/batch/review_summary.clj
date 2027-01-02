(ns taskdock.batch.review-summary
  "Offline review results for agent report and jobs. Work only from saved
  facts, without opening findings files, contacting hosts or firing hooks."
  (:require [clojure.string :as str]
            [taskdock.batch.policy :as policy]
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
        number (some->> ref (re-find #"[!#]([1-9]\d*)$") second parse-long)]
    (target host reviewer-id repo number review-url)))

(defn- guidance [status outcome]
  (case status
    :uncertain "Inspect the host and writes.log before any retry or skip. Preview recovery with agent resume draft."
    :preserved "Check the existing private review on the host before importing again."
    :inconclusive "Inspect the private assessment and verify the current diff and discussions."
    :staged (if (#{:failed :interrupted} outcome)
              "Inspect the host and writes.log. Preview recovery with agent resume draft before changing drafts."
              "Check the current head and private drafts on the host before submitting manually.")
    (when (#{:failed :interrupted} outcome)
      "Inspect the failure and preview recovery with agent resume draft before retrying.")))

(defn- execution-row [{:keys [execution review-pass previous-review] :as it}
                      {:keys [item outcome failure reviewed-sha review-status findings]}]
  (let [status (cond
                 (= "pending review preserved" failure) :preserved
                 (= :skipped outcome) :skipped
                 :else (or review-status outcome))
        {:keys [count counts verdict version complete certain]} findings
        ;; Severity counts already include outstanding threads and earlier
        ;; concerns. Adding thread actions or inline counts would count twice.
        n (if (= 2 version) (when counts (reduce + 0 (vals counts))) count)
        clean? (and (= 0 n) (#{:local :no-drafts} status)
                    (or (not= 2 version) (and complete certain (= "APPROVE" verdict))))]
    (merge (review-target it)
           (when review-pass {:pass review-pass})
           (when previous-review {:previous-review previous-review})
           {:item item :outcome outcome :status status
            :reviewed-sha reviewed-sha :reviewed-at (get-in execution [:ready :reviewed-at])
            :findings n :inline-findings count :no-findings (boolean clean?)
            :private-drafts (if (= :staged review-status) count 0)
            :guidance (guidance status outcome)}
           (select-keys findings [:verdict :counts :local-count :prior-count :action-counts
                                  :thread-actions :complete :certain :path]))))

(defn- import-target [{:keys [host instance ref repo number reviewer-id url]}]
  ;; Older import rows have no instance. Only a direct link at the root
  ;; can then be checked. Never infer a trusted prefix from the URL itself.
  (let [[_ kind prefix] (re-matches #"(gitlab|github)(/.*)?" (or instance ""))
        info {:host host :kind (if kind (keyword kind) (if (str/includes? (str ref) "#") :github :gitlab))
              :path-prefix prefix}]
    (target info reviewer-id repo number url)))

(defn- discovery-row [{:keys [reason http-status] :as row}]
  (let [reason (name reason)
        status (case reason "pending-review" :preserved "api-error" :failed :skipped)]
    (merge (import-target row)
           {:status status :reason reason
            :guidance (if (= :failed status)
                        "Check host access and preview discovery with mr import-reviews draft."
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

(defn summary
  "Combine current item results with optional persisted mr import-reviews
  results (EDN rows or the decoded JSON envelope). Selected items and page
  duplicates are not additional skips. Discovery never adds to run totals."
  [{:keys [items updated import-results]} item-summaries]
  (let [imports (if (map? import-results) (:results import-results) import-results)
        selected (into {} (for [row imports :when (not= "skip" (name (:action row)))
                                :let [{:keys [key url]} (import-target row)] :when key]
                            [key url]))
        results (unique-rows (for [s item-summaries
                                   :let [it (items (:item s))]
                                   :when (:existing-mr it)
                                   :let [row (execution-row it s)]]
                               (update row :url #(or % (selected (:key row))))))
        selected-keys (into (set (keys selected)) (map :key results))
        discovery (unique-rows (for [row imports
                                     :when (and (= "skip" (name (:action row)))
                                                (not= "duplicate" (name (:reason row))))
                                     :let [skip (discovery-row row)]
                                     :when (not (selected-keys (:key skip)))]
                                 skip))]
    (when (or (seq results) (seq discovery))
      {:as-of updated :manual-submission :unknown
       :totals {:reviews (count results)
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
       :results (mapv #(dissoc % :key) results)
       :discovery {:skipped (count-status discovery :skipped)
                   :preserved (count-status discovery :preserved)
                   :failed (count-status discovery :failed)
                   :results (mapv #(dissoc % :key) discovery)}})))
