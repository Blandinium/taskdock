(ns taskdock.githost.review
  "Activity since the token owner's last public note or review, shared by both git hosts
  for `mrs --reviewing`. Adapters supply only human notes and submitted reviews.")

(defn- instant [date]
  ;; In particular, GitLab commit dates can carry a different offset than note dates.
  (when date (java.time.Instant/parse date)))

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
    (let [n (count (filter (fn [{:keys [author date]}]
                             (and author (not= author me) date (.isAfter (instant date) since)))
                           notes))]
      (when (pos? n) {:replies n}))))

(defn reasons
  "Return re-check counts, {} while waiting, or nil before the first note or submitted review.
  Fetch commit dates only once there is a timestamp to compare them with."
  [me threads {:keys [date sha head]} commit-dates]
  (let [submitted (instant date)
        mine (for [n (mapcat :notes threads) :when (= me (:author n))] (instant (:date n)))
        since (last (sort (keep identity (cons submitted mine))))]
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
