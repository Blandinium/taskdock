(ns taskdock.batch.review-render
  "Plain text and Markdown views of the offline review dashboard. Both
  use the same ordering, advisory decisions and validated link targets."
  (:require [clojure.string :as str]))

(defn- plain [s]
  (str/replace (str s) #"[\s\p{Cc}\p{Cf}]+" " "))

(defn- escape-text [s]
  ;; Collapse line breaks so private prose cannot start a heading, list
  ;; or HTML block. Only checked destinations go into Markdown links.
  (str/replace (plain s) #"[\\`*_{}\[\]()<>#+!|~&]" "\\\\$0"))

(defn- link [md? label url]
  (if md?
    (if url (str "[" label "](" url ")") label)
    (str label (when url (str "  " url)))))

(defn reference
  "Render the full target next to its URL, or link the whole label in Markdown."
  [md? {:keys [label url]}]
  ;; Keep ! and # literal inside the label. Escape delimiters even for a
  ;; legacy ref with no safe destination.
  (link md? (if md? (str/replace (plain label) #"[\\`*_{}\[\]<>|~&]" "\\\\$0") (plain label)) url))

(defn- display [k v]
  (cond
    (keyword? v) (name v)
    (and (integer? v) (#{:started :ended :as-of :reviewed-at} k)) (str (java.time.Instant/ofEpochMilli v))
    (vector? v) (str/join ", " v)
    :else v))

(defn- fields [fmt row keys]
  (str/join " · " (for [k keys :let [v (get row k)] :when (some? v)]
                    (str (name k) " " (fmt (display k v))))))

(defn- counts [m]
  (if (seq m)
    (str/join "  " (for [[k n] (sort-by (comp name key) m)] (str (name k) "=" n)))
    "-"))

(defn- totals-lines [{:keys [as-of totals discovery]}]
  (let [{:keys [reviews outcome-counts verdict-counts action-counts]} totals]
    (remove nil?
            [(str "MR reviews  total=" reviews "  " (counts outcome-counts)
                  (when as-of (str "  as of " (display :as-of as-of))))
             (str "Advisory verdicts  " (counts verdict-counts))
             (counts (select-keys totals [:findings :no-findings :staged :posted :private-drafts]))
             (when (seq action-counts) (str "Suggested thread actions  " (counts action-counts)))
             (when (seq (:results discovery))
               (str "Review discovery  " (counts (dissoc discovery :results))))
             "Private draft counts reflect verification during the run. Later manual submission is unknown."])))

(defn- live-lines [fmt {:keys [reason checks approval-blocked] :as tests}]
  (when tests
    (cons (str "Live tests  " (if approval-blocked "approval blocked" "no test restriction")
               (when reason (str " · skipped " (fmt reason))))
          (for [check checks]
            (str (fields fmt check [:check :server :build :sha :target-sha :result :remaining])
                 (when-let [pins (:revisions check)]
                   (str " · combined only · "
                        (str/join " + " (map #(fields fmt % [:repo :sha :target-sha]) pins)))))))))

(defn- overview [md? {:keys [item reviewer-id result status pass attempted-pass reviewed-sha
                             verdict verdict-reason reason http-status remarks private-drafts
                             findings inline-findings new-counts outstanding-counts action-counts
                             fixed-awaiting-resolution path guidance] :as row}]
  (let [fmt (if md? escape-text plain)
        sep (if md? " · " "  ")
        lines [(str/join sep (remove nil? [(reference md? row) item
                                           (when reviewer-id (str "reviewer=" reviewer-id))
                                           (name result) (when (not= result status) (name status))
                                           (when reason (fmt reason)) http-status]))
               (when item
                 (str (if attempted-pass (str "attempted-pass=" attempted-pass) (str "pass=" (or pass "-")))
                      sep "reviewed  " (or reviewed-sha "-") sep
                      (if (or (= :reviewed result) (= "INCONCLUSIVE" verdict) (nil? verdict))
                        (str "advisory=" (or verdict "-"))
                        (str "attempt-verdict=" verdict))
                      (when verdict-reason (str sep verdict-reason))))
               (when item
                 (str (when remarks (str remarks sep))
                      "findings=" (or findings "-") sep "inline=" (or inline-findings "-")
                      sep "verified-private-drafts=" private-drafts))
               (when new-counts
                 (str "New  " (counts new-counts) sep "Outstanding  " (counts outstanding-counts)))
               (when (seq action-counts)
                 (str "Suggested thread actions  " (counts action-counts)
                      (when (pos? fixed-awaiting-resolution)
                        (str sep "Fixed threads awaiting manual resolution=" fixed-awaiting-resolution))))
               (when guidance (str "Next  " guidance))
               (when path (fmt path))]]
    (str/join (if md? "  \n" "\n  ") (concat (remove nil? lines) (live-lines fmt (:live-tests row))))))

(defn- assessment-lines [md? fmt doc]
  (when doc
    (concat
     (when (:unavailable doc) ["Evidence unavailable. Check the original private findings file."])
     (for [k [:scope :change-summary :rationale :verdict :explanation] :when (get doc k)]
       (fields fmt doc [k]))
     (when-let [{:keys [mode baseline]} (:review-context doc)]
       [(str "Mode " (fmt mode)
             (when baseline (str " · Baseline " (fields fmt baseline [:sha :target-sha :activity :request]))))])
     (for [k [:findings :local-findings :prior-concerns :reassessed :thread-actions]
           {:keys [url action] :as row} (get doc k)]
       (str "- " (link md? (name k) url) " · "
            (fields fmt row [:id :thread-id :comment-id :finding-id :action :outcome :severity :defect :file :side :line
                             :commit :text :concern :evidence :reasoning])
            (when (= "Resolve" action) " · Fixed, awaiting manual resolution"))))))

(defn- details [md? {:keys [previous-review attempts assessment] :as row}]
  (let [fmt (if md? escape-text plain)
        prior (:run-id previous-review)]
    (remove str/blank?
            (concat
             [(str (if md? "## " "Review details  ") (reference md? row))
              (fields fmt row [:item :reviewer-id :pass :status :outcome :result])
              (fields fmt row [:source :sha :target :target-sha :activity :request])
              (fields fmt row [:reviewed-sha :reviewed-at :verdict :findings :private-drafts :draft-state])
              (when-let [r (:verified-receipt row)]
                (str "Verified receipt · " (fields fmt r [:review-id :draft-ids :comment-ids])))
              (when-let [r (:partial-receipt row)]
                (str "Partial receipt · " (fields fmt r [:review-id :draft-ids :comment-ids])))
              (when (and prior (re-matches #"[a-f0-9-]{36}" prior))
                (str (if md? (str "[Previous review](../" prior "/review-report.md)") (str "Previous review " prior))
                     " · " (fields fmt previous-review [:pass :item :reviewed-at :reviewed-sha])))]
             (assessment-lines md? fmt assessment)
             (mapcat (fn [a]
                       (concat [(str (when md? "### ") "Attempt " (fmt (or (:attempt-id a) "-")) " · "
                                     (fields fmt a [:kind :outcome :started :ended]))
                                (fields fmt a [:failure :category :http-status :reviewed-at :reviewed-sha :verdict])]
                               (assessment-lines md? fmt (:assessment a))))
                     attempts)))))

(defn- dashboard [md? {:keys [results discovery]} full?]
  (concat (map #(overview md? %) results)
          (when (seq (:results discovery))
            (cons (if md? "## Review discovery" "Review discovery")
                  (map #(overview md? %) (:results discovery))))
          (when full? (mapcat #(details md? %) results))))

(defn text-lines
  "Lead the run report with compact review totals, then show the requests
  and optionally the same private evidence as in the saved reports."
  [reviews paths full?]
  (when reviews
    (concat (totals-lines reviews) (when paths [paths]) [""]
            (dashboard false reviews full?) [""])))

(defn markdown
  "Render the saved private report with direct links and attempt history."
  [{:keys [snapshot-id paths] :as doc}]
  (str/join "\n\n"
            (concat ["# Private MR reviews"]
                    (totals-lines doc)
                    [(str "Snapshot " snapshot-id)
                     (fields escape-text doc [:run-id :status :started :as-of])
                     (str "Markdown  " (escape-text (:markdown paths)))
                     (str "JSON  " (escape-text (:json paths)))]
                    (dashboard true doc true)
                    [""])))
