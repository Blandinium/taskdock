(ns taskdock.githost.review
  "Activity for authors and reviewers, shared by both git hosts for `mrs`.
  Adapters supply only human notes and submitted reviews."
  (:require [taskdock.githost.core :as host]
            [taskdock.util :as u]))

(defn- instant [date]
  ;; In particular, GitLab commit dates can carry a different offset than note dates.
  (when date (java.time.Instant/parse date)))

(defn activity-digest
  "Fingerprint replies and resolutions without retaining prose.
  Counts alone miss a replaced reply. Ignore page order and the reviewer's own
  comments so submitting yesterday's drafts doesn't itself request another review."
  [me threads]
  ;; Imported workers assess outstanding discussions even before the
  ;; reviewer joins them. Only replies count, never a newly submitted root.
  (let [events (for [{:keys [id notes resolved resolved-by resolved-at]} threads
                     :let [replies (remove #(= me (:author %)) (rest notes))]]
                 [(seq (sort-by pr-str (map (juxt :id :date :updated) replies)))
                  ;; GitHub has no resolution timestamp. Moving the same
                  ;; resolver between two threads is still fresh activity.
                  (when resolved [id resolved-by resolved-at])])]
    (u/text-digest (pr-str (sort-by pr-str (filter #(some some? %) events))))))

(defn- last-activity [me threads submitted]
  (let [mine (for [n (mapcat :notes threads) :when (= me (:author n))] (instant (:date n)))]
    (last (sort (keep identity (cons submitted mine))))))

(defn last-head
  "Use the same cutoff as `mrs`. Never infer a push time from a commit date.
  GitLab can supply the diff version in effect at a plain note's timestamp."
  [me threads reviews version-at]
  (let [mine (concat reviews (filter #(= me (:author %)) (mapcat :notes threads)))
        submitted (last (sort (keep (comp instant :date) reviews)))
        since (last-activity me threads submitted)
        heads (set (for [n mine :when (= since (instant (:date n)))] (:sha n)))
        sha (when (and me since (every? :date mine) (= 1 (count heads)))
              (or (first heads) (when version-at (version-at since))))]
    (or (when (and sha (re-matches #"(?i)[0-9a-f]{7,64}" sha)) sha)
        (u/fail! u/exit-error "cannot determine the head at your last review or note; use --since SHA"))))

(defn- later-note? [me since {:keys [author date]}]
  (and author (not= author me) date (or (nil? since) (.isAfter (instant date) since))))

(defn author-summary
  "A general comment (:resolved nil) waits for any later reply. Each open thread
  needs an answer of its own, even if the author has replied elsewhere since."
  [me reviewers threads {:keys [mergeability checks]}]
  (let [since (last-activity me threads nil)
        comments (count (filter #(later-note? me since %)
                                (mapcat :notes (filter #(nil? (:resolved %)) threads))))
        open (count (for [{:keys [resolved notes]} threads
                          :let [author (:author (last notes))]
                          :when (and (false? resolved) author (not= me author))]
                      author))
        reasons (cond-> {}
                  (some #(= :requested-changes (:state %)) reviewers) (assoc :changes-requested true)
                  (pos? open) (assoc :open-threads open)
                  (pos? comments) (assoc :general-comments comments)
                  (= "conflicts" mergeability) (assoc :conflicts true)
                  (host/failed-check-states checks) (assoc :failed-checks true))]
    {:reviewers reviewers :needs-you (boolean (seq reasons)) :review-reasons reasons}))

(defn- thread-counts
  "A reply can be in any discussion we joined. Only the opener owns a resolution."
  [me since {:keys [notes resolved resolved-by resolved-at]}]
  (cond
    resolved
    ;; GitHub supplies the resolver but no timestamp. GitLab supplies both.
    (when (and (= me (:author (first notes))) resolved-by (not= me resolved-by)
               (or (nil? resolved-at) (.isAfter (instant resolved-at) since)))
      {:resolved-threads 1})

    (some #(= me (:author %)) notes)
    (let [n (count (filter #(later-note? me since %) notes))]
      (when (pos? n) {:replies n}))))

(defn reasons
  "Return re-check counts, {} while waiting, or nil before the first note or submitted review.
  Fetch commit dates only once there is a timestamp to compare them with."
  [me threads {:keys [date sha head]} commit-dates]
  (let [submitted (instant date)
        since (last-activity me threads submitted)]
    (when since
      (let [;; An older reviewed SHA says nothing about changes after a newer note.
            reviewed-head? (and sha head (= since submitted))
            commits (if (and reviewed-head? (= sha head))
                      0
                      (count (filter #(.isAfter % since) (keep instant (commit-dates)))))
            counts (reduce #(merge-with + %1 (thread-counts me since %2)) {} threads)]
        (cond-> counts
          (pos? commits) (assoc :new-commits commits)
          ;; A force push or a late push of old commits can change the head
          ;; without leaving any later commit dates to count.
          (and (zero? commits) reviewed-head? (not= sha head)) (assoc :head-changed true))))))

(defn summary
  "Keep a request for changes visible even when there is something to re-check.
  Without a decision, activity can supersede a fresh review request."
  [state counts]
  (cond-> {:review-state (cond
                           (= :changes-requested state) state
                           (seq counts) :re-check
                           counts :waiting-on-author
                           :else state)}
    (seq counts) (assoc :review-reasons counts)))
