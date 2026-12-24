(ns taskdock.deps
  "Waits, readiness, claim order, cycles, filters. Pure.

  An item here is a map {:id :state :title :waits [ids] :not-before :resources [names] :moved-to id
  :extra [[name value]...]}. A lookup is a function id -> item (or nil when unknown); it may reach
  items of other workspaces."
  (:require [clojure.string :as str]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.util :as u]))

;; Live items can still change; a wait on one holds its waiter back.
(def live-states #{:open :in-progress :blocked})
;; A wait on a finished item is met. Dropped counts as met: nothing more will come of it.
(def finished-states #{:done :dropped})

(defn follow-moves
  "Follow `Moved to:` links from id. Returns the final id.
  An item moved to another workspace leaves a stub with `Moved to:`, so waits on the old id keep
  working. The seen set and the cap of 20 hops stop a loop of stubs from hanging."
  [lookup id]
  (loop [id id seen #{}]
    (let [it (lookup id)]
      (if (and it (:moved-to it) (not (seen id)) (< (count seen) 20))
        (recur (:moved-to it) (conj seen id))
        id))))

(defn wait-states
  "Each wait of item, after moves, with its state: [{:id :state}]. Unknown ids get state nil."
  [item lookup]
  (->> (:waits item)
       (map #(follow-moves lookup %))
       (remove #(= % (:id item)))   ; a wait on itself (after moves) is ignored
       distinct
       (mapv (fn [id] {:id id :state (:state (lookup id))}))))

(defn unmet-waits
  "Waits that hold the item back: known and not done or dropped.
  An unknown id does not hold anything back; `doctor` and `show` report it instead."
  [item lookup]
  (filterv #(and (:state %) (not (finished-states (:state %)))) (wait-states item lookup)))

(defn deferred?
  "Whether Not before still holds this item back. A malformed hand edit must
  never cause an early claim."
  [{:keys [not-before]} now]
  (when not-before
    (if-let [start (u/parse-not-before not-before)]
      (.isBefore now start)
      true)))

(defn ready?
  "True when the item is open, its start time has arrived and every wait is met."
  [item lookup now]
  (and (= :open (:state item)) (not (deferred? item now)) (empty? (unmet-waits item lookup))))

;; ------------------------------------------------------------- cycles

(defn- rotate-to-min
  "Rotate a cycle to start at its lowest id, so the same cycle always prints the same way."
  [cycle]
  (let [m (first (ids/sort-ids cycle))
        i (.indexOf ^java.util.List cycle m)]
    (vec (concat (drop i cycle) (take i cycle)))))

(defn cycles
  "Elementary cycles among live items, each once, rotated to start at its lowest id."
  [items lookup]
  ;; Only live items matter: a cycle through a done item is already broken.
  (let [live (filter #(live-states (:state %)) items)
        live-ids (set (map :id live))
        ;; id -> the live ids it waits on (after moves), sorted so output is stable.
        graph (into {} (map (fn [it]
                              [(:id it) (->> (:waits it)
                                             (map #(follow-moves lookup %))
                                             (filter live-ids)
                                             (remove #(= % (:id it)))
                                             distinct
                                             ids/sort-ids)])
                            live))
        order (vec (ids/sort-ids live-ids))
        rank (zipmap order (range))   ; id -> its position in sort order
        found (atom [])]
    ;; Each cycle is found from its lowest node, walking only through higher nodes. That way
    ;; a cycle is found once (from its lowest member), not once per member.
    (doseq [start order]
      (letfn [(walk [node path on-path]
                ;; Cap the output: a badly tangled queue could have very many cycles.
                (when (< (count @found) 100)
                  (doseq [nxt (graph node)]
                    (cond
                      (= nxt start) (swap! found conj path)   ; back at the start: a cycle
                      (and (> (rank nxt) (rank start)) (not (on-path nxt)))
                      (walk nxt (conj path nxt) (conj on-path nxt))))))]
        (walk start [start] #{start})))
    (->> @found (map rotate-to-min) distinct vec)))

(defn cycle-warning
  "The warning printed for a cycle, with a command that breaks it."
  [cycle]
  (str "warning: cycle " (str/join " -> " (conj cycle (first cycle)))
       ": none of these items can start. Fix it with: taskdock depend "
       (first cycle) " --off " (second cycle)))

;; ------------------------------------------------------------- release lines and filters

(defn release-lines
  "An item's release lines: version-like tokens in the title's last (...), else from resource
  names through :from-resource rules.
  A release line is a version such as `9.1`. Items for a line nobody works on now can be left
  out with `--skip-version`. versions-cfg is the workspace's `:versions` config:
  `:token-regex` finds versions in the title; `:from-resource` is [[regex replacement] ...],
  so a resource `staging-9.1` can map to `9.1`."
  [it {:keys [token-regex from-resource]}]
  (let [re (re-pattern (or token-regex "\\b\\d+\\.\\d+\\b"))
        from-title (some->> (item/title-tags (:title it)) (re-seq re)
                            ;; re-seq gives vectors when the regex has groups; use the whole match.
                            (map #(if (string? %) % (first %))) distinct vec)]
    (if (seq from-title)
      from-title
      (->> (:resources it)
           (keep (fn [r]
                   (some (fn [[pat repl]]
                           (let [m (re-matcher (re-pattern pat) r)]
                             (when (.matches m)
                               (.replaceFirst m (str repl)))))
                         from-resource)))
           distinct
           vec))))

(defn extra-value
  "Value of an extra field (case-insensitive name), or nil."
  [it name]
  (some (fn [[n v]] (when (= (str/lower-case n) (str/lower-case name)) v)) (:extra it)))

(def priority-rank {"high" 0 "normal" 1 "low" 2})

(defn claim-order
  "Sort items by priority then numeric id. Missing and unrecognized
  priorities sort as normal so older items with a custom field still participate."
  [items]
  (sort-by (fn [it]
             (let [p (some-> (extra-value it "priority") str/trim str/lower-case)]
               [(get priority-rank p (priority-rank "normal")) (ids/sort-key (:id it))]))
           items))

(defn ready-items
  "Ready items in claim order."
  [items lookup now]
  (claim-order (filter #(ready? % lookup now) items)))

(defn run-order
  "Order a sequential batch: repeatedly take the first item in claim order whose waits are
  met, counting the items already taken as finished. Items that can never become ready
  (a wait outside the batch, or a cycle) come last, for the caller to refuse."
  [items lookup]
  (loop [remaining (claim-order items), taken #{}, ordered []]
    (if-let [it (first (filter (fn [it] (every? #(taken (:id %)) (unmet-waits it lookup))) remaining))]
      (recur (remove #(= (:id it) (:id %)) remaining) (conj taken (:id it)) (conj ordered it))
      (into ordered remaining))))

(defn skip-reason
  "Why the filters leave this item out, or nil. opts: {:skip #{ids} :skip-versions #{...}
  :where [[name value]...]}.
  The reason is shown by `next --explain`, so it says which filter applied."
  [it {:keys [skip skip-versions where]} versions-cfg]
  (or (when (contains? skip (:id it)) "skipped by --skip")
      (when (seq skip-versions)
        (let [lines (release-lines it versions-cfg)]
          ;; Skip only when every line of the item is skipped; an item for 9.1 and 9.2 still
          ;; matters when only 9.1 is skipped.
          (when (and (seq lines) (every? skip-versions lines))
            (str "release lines " (str/join ", " lines) " skipped by --skip-version"))))
      ;; Every --where must match (case-insensitive, trimmed).
      (some (fn [[n v]]
              (let [have (extra-value it n)]
                (when-not (and have (= (str/lower-case (str/trim have))
                                       (str/lower-case (str/trim v))))
                  (str n " is " (or have "unset") ", not " v " (--where)"))))
            where)))
