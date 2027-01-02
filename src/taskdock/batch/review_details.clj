(ns taskdock.batch.review-details
  "Read immutable private assessments for offline review reports. Only
  project verified evidence and safe receipt fields, never worker scratch."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [taskdock.fsx :as fsx]
            [taskdock.githost.review-ref :as refs]
            [taskdock.util :as u]))

(defn- redact [value]
  ;; Evidence can quote a credential from a diff. Drop the whole field,
  ;; including any continuation lines, in both renderings.
  (if (and (string? value)
           (or (re-find #"(?i)bearer\s+|(?:authorization|cookie|token|password|secret|api[-_]?key|request[-_ ]?body|transcript)[\"']?\s*[:=]" value)
               (re-find #"(?i)https?://[^/\s]+@|\b(?:gh[pousr]_|github_pat_|glpat-|sk-)[\w-]+|-----BEGIN [^-]*PRIVATE KEY" value)))
    "[redacted]"
    value))

(defn redacted
  "Scrub every projected field, including discovery results from old checkpoints."
  [row]
  (walk/postwalk redact row))

(defn- thread-link [host ref url]
  ;; The runner pins discussion anchors. Recheck the underlying request
  ;; before making an archived link clickable, including on older runs.
  (when (string? url)
    (let [[base fragment] (str/split url #"#" 2)]
      (when (and (refs/safe-url host ref base)
                 (re-matches (if (= :github (:kind host)) #"discussion_r[1-9]\d*" #"note_[1-9]\d*")
                             (or fragment "")))
        url))))

(defn- link-findings [{:keys [host ref]} url doc]
  ;; Only a verified discussion identifies an individual host comment.
  ;; A private draft ID need not become a public comment ID. Fall back to
  ;; the pinned MR and retain the file, side and line for navigation.
  (let [threads (mapv #(update % :url (partial thread-link host ref)) (:thread-actions doc))
        links (into {} (for [{:keys [finding-id url]} threads :when (and finding-id url)]
                         [finding-id url]))]
    (reduce (fn [d k]
              (if (contains? d k)
                (update d k #(mapv (fn [f] (assoc f :url (or (links (:id f)) url))) %))
                d))
            (cond-> doc (:thread-actions doc) (assoc :thread-actions threads))
            [:findings :local-findings :prior-concerns])))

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
                                              :prior-concerns :reassessed :thread-actions :live-tests])
                      (:review-context doc)
                      (assoc :review-context (select-keys (:review-context doc) [:mode :snapshot :baseline]))))))))
          (catch Exception _ nil))
        {:unavailable true})))

(defn- receipt [r]
  ;; No plan, body, line text, audit entry or host response belongs here.
  (select-keys r [:review-id :draft-ids :comment-ids :sha :ref :reviewer-id]))

(defn- attempt [read-doc {:keys [review assessment sha failure provider-error] :as a}]
  (let [findings (or (:findings review) assessment)
        head (or (:reviewed-sha review) sha)]
    (cond-> (select-keys a [:attempt-id :kind :started :ended :worker-started :worker-ended :outcome])
      ;; A decision may include free-form prose after the blocker category.
      failure (assoc :failure (if (str/starts-with? failure "BLOCKED: needs a decision")
                                "BLOCKED: needs a decision" failure))
      provider-error (merge (select-keys provider-error [:category :http-status]))
      review (merge (select-keys review [:reviewed-sha :reviewed-at :baseline-at]))
      findings (assoc :reviewed-sha head :verdict (:verdict findings)
                      :assessment (read-doc findings head)))))

(defn details
  "Project a review's attempt history and verified receipts. Read each
  assessment once, including legacy checkpoints with only a ready record."
  [{:keys [history existing-mr execution publication]} {:keys [reviewed-sha private-drafts url] :as row}]
  (let [ready (:ready execution)
        {:keys [draft-receipt partial-receipt draft-state]} publication
        read-doc (fn [findings sha]
                   (when-let [doc (evidence findings sha)]
                     (link-findings existing-mr url doc)))
        attempts (mapv (partial attempt read-doc) history)
        current (or (:attempt-id ready) (:attempt-id (peek attempts)))]
    (redacted
     (cond-> (merge row
                    (select-keys existing-mr [:source :sha :target :target-sha :activity :request])
                    {:attempt-id current :attempts attempts})
       (and (get-in ready [:findings :path]) (nil? (:attempt-id ready)))
       (assoc :assessment (read-doc (:findings ready) reviewed-sha))
       draft-state (assoc :draft-state draft-state)
       (pos? private-drafts) (assoc :verified-receipt (receipt draft-receipt))
       (and partial-receipt (zero? private-drafts))
       (assoc :partial-receipt (receipt partial-receipt))))))

(defn current-assessment
  "Find the originating assessment even when a later attempt finished
  staging. Never borrow a verdict from an unrelated earlier attempt."
  [{:keys [assessment attempts attempt-id]}]
  (or assessment
      (:assessment (if attempt-id
                     (some #(when (= attempt-id (:attempt-id %)) %) attempts)
                     (peek attempts)))))
