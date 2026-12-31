(ns taskdock.report
  "Output of list, next, status, lock list and resources: text and data for --json. Pure,
  except that ages and readiness use the current time."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.deps :as deps]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn table
  "Pad every column but the last to its widest cell. rows: vectors of strings."
  [rows indent]
  (if (empty? rows)
    []
    ;; n: the widest row's column count; shorter rows are padded with empty cells. The last
    ;; column is not padded, so long titles do not push trailing spaces.
    (let [n (apply max (map count rows))
          widths (for [i (range (dec n))] (apply max 0 (map #(count (str (get % i ""))) rows)))]
      (mapv (fn [r]
              (str indent
                   (str/trimr
                    (str/join "  " (map-indexed (fn [i c]
                                                  (if (< i (dec n))
                                                    (format (str "%-" (max 1 (nth widths i)) "s") (str c))
                                                    (str c)))
                                                (concat r (repeat (- n (count r)) "")))))))
            rows))))

(defn phase-info
  "`approval, 2026-12-07 10:31: commit + push` -> {:phase :stamp :note}.
  Stamp and note are optional. A line that does not fit the shape is all phase."
  [phase-line]
  (when-not (u/no-value? phase-line)
    (let [[_ ph st note] (re-matches #"^\s*([\w-]+)\s*(?:,\s*(\d{4}-\d{2}-\d{2} \d{2}:\d{2}))?\s*(?::\s*(.*))?$"
                                     (str phase-line))]
      (if ph
        {:phase ph :stamp st :note (not-empty (some-> note str/trim))}
        {:phase (str/trim (str phase-line))}))))

(defn state-name
  "A state's display name; for a state from another store (a keyword this store does not
  know), its own name."
  [st] (files/state-names st (some-> st name)))

(defn item-state-line
  "The `State: ...` header line printed above an item's text in `show`.
  Includes the archive subfolder (such as `2026-12`) for done/dropped items, and the phase
  and holder for items in progress."
  [{:keys [state phase claimed-by path]}]
  (let [details (case state
                  :in-progress (keep identity [phase (when claimed-by (str "by " claimed-by))])
                  ;; The store also accepts files directly under done/ or dropped/.
                  (:done :dropped) (when-let [month (re-matches #"\d{4}-\d{2}" (fs/file-name (fs/parent path)))]
                                     [month])
                  nil)]
    (str "State: " (state-name state)
         (when (seq details)
           (str " (" (str/join ", " details) ")")))))

(defn waits-text
  "Format dependencies with their phase when available, falling back to their state."
  [ws]
  (str/join ", " (map (fn [{:keys [id state phase]}]
                        (str id " (" (or phase (state-name state) "unknown") ")"))
                      ws)))

;; ------------------------------------------------------------- list

(defn- json-field
  "A field for --json: the vector of its values when it is a bullet list (`add --needs X
  --needs Y`), else v, its value as before."
  [it name v]
  (or (item/field-bullets (:doc it) name) v))

(defn- one-line
  "A field value for a one-line note: a vector of bullet values, or a value whose bullets
  item/field-entries joined with \"\\n\", joined with \"; \"."
  [v]
  (str/join "; " (if (string? v) (str/split-lines v) v)))

(defn item-row
  "One `list` row: [workspace?] id, state, phase, added, resources, title. The title notes
  the start date and unmet waits."
  [it lookup & [ws-col?]]
  ;; Only open and blocked items can be held back by waits.
  (let [unmet (when (#{:open :blocked} (:state it)) (deps/unmet-waits it lookup))]
    (cond-> []
      ws-col? (conj (str (:workspace it)))
      true (into [(:id it)
                  (state-name (:state it))
                  (or (:phase it) "-")
                  (or (:added it) "-")
                  (if (seq (:resources it)) (str/join "," (:resources it)) "-")
                  (str (u/truncate (:title it) 80)
                       (when-let [date (:not-before it)] (str " [not before " date "]"))
                       (when (seq unmet) (str " [waits on " (str/join "," (map :id unmet)) "]")))]))))

(defn item-data
  "An item for --json output. Keys are stable: scripts depend on them."
  [it lookup now]
  (let [unmet (deps/unmet-waits it lookup)]
    {:id (:id it)
     :workspace (:workspace it)
     :title (:title it)
     :state (state-name (:state it))
     :phase (:phase it)
     :phase-line (:phase-line it)
     :path (:path it)
     :added (:added it)
     :not-before (:not-before it)
     :related (item/related-entries (:related it))
     :produced-mrs (item/produced-mrs (:doc it))
     :waits-on (:waits it)
     :unmet-waits (mapv :id unmet)
     :ready (deps/ready? it lookup now)
     :resources (:resources it)
     :checkout (:checkout it)
     :branch (:branch it)
     :base (:base it)
     :needs-from-user (json-field it "Needs from the user" (:needs it))
     :done-when (json-field it "Done when" (:done-when it))
     :claimed-by (:claimed-by it)
     :claimed (:claimed it)
     :blocked-by (:blocked-by it)
     :result (:result it)
     :granted (:granted it)
     :moved-to (:moved-to it)
     :moved-from (:moved-from it)
     :fields (into (array-map) (:extra it))}))

;; ------------------------------------------------------------- status

;; How long the item has been in its current phase, from the stamp in `Phase:`.
(defn- phase-age [it]
  (let [pi (phase-info (:phase-line it))]
    (if (:stamp pi) (u/age-since (:stamp pi)) "-")))

(defn status-sections
  "{:needs-you [...] :in-progress [...] :ready [...] :waiting [...] :blocked [...] :locks [...]}
  with one map per row."
  [items lookup locks]
  (let [;; Use one instant for both sections so an item cannot disappear at midnight.
        now (u/now)
        base #(select-keys % [:id :workspace :title :not-before])
        in-prog (filter #(= :in-progress (:state %)) items)
        ;; Phases where an agent has stopped and waits for the user.
        needs? #(#{"asking" "approval"} (:phase %))
        ;; unmet-waits resolves moved items, so look up the phase using the resolved id.
        waits (fn [it] (mapv (fn [{:keys [id state]}]
                               {:id id :state (state-name state) :phase (:phase (lookup id))})
                             (deps/unmet-waits it lookup)))
        row (fn [it] (let [pi (phase-info (:phase-line it))
                           unmet (not-empty (waits it))]
                       (cond-> (assoc (base it)
                                      :phase (or (:phase it) "-") :age (phase-age it)
                                      :by (:claimed-by it)
                                      :note (when-not (= "waiting-items" (:phase it)) (:note pi)))
                         unmet (assoc :waits unmet))))
        locks-by-holder (group-by :holder locks)]
    ;; An item shows up in one of needs-you / in-progress, and possibly in ready, waiting or
    ;; blocked. Locks are listed on their own and, for a working item, next to it.
    {:needs-you (mapv row (filter needs? in-prog))
     :in-progress (mapv (fn [it]
                          (let [r (row it)]
                            ;; An item still waiting for its locks holds none yet; skip the lookup.
                            (if (= "waiting-locks" (:phase it))
                              r
                              (assoc r :locks (mapv :name (filter #(= (:item %) (:id it))
                                                                  (get locks-by-holder (:by r))))))))
                        (remove needs? in-prog))
     :ready (mapv (fn [it] (assoc (base it)
                                  :needs (when (:needs it)
                                           (json-field it "Needs from the user" (:needs it)))
                                  :resources (:resources it)))
                  (deps/ready-items items lookup now))
     :waiting (vec (keep (fn [it]
                           (when (#{:open :blocked} (:state it))
                             (let [unmet (waits it)]
                               (when (or (seq unmet) (deps/deferred? it now))
                                 (assoc (base it) :state (state-name (:state it)) :waits unmet)))))
                         items))
     :blocked (mapv (fn [it] (assoc (base it)
                                    :blocked-by (:blocked-by it)
                                    :waits-met (and (not (deps/deferred? it now))
                                                    (empty? (deps/unmet-waits it lookup)))))
                    (filter #(= :blocked (:state %)) items))
     :locks (mapv (fn [l] {:name (:name l) :item (:item l) :workspace (:workspace l)
                           :age (u/age-since (:since l)) :holder (:holder l) :why (:why l)
                           :title (:title (lookup (:item l))) :waiters (:waiters l)})
                  locks)}))

;; Sections in screen order. `status --only` takes one of these keys.
(def section-titles
  [[:needs-you "NEEDS YOU"] [:in-progress "IN PROGRESS"] [:ready "READY"]
   [:waiting "WAITING ON ITEMS OR DATES"] [:blocked "BLOCKED"] [:locks "LOCKS"]])

(defn with-notes
  "Table rows, each followed by its indented note lines."
  [rows notes]
  (let [lines (table rows "  ")
        ;; Note lines start under the second column: indent plus the first cell's width.
        pad (str "  " (apply str (repeat (inc (count (str (ffirst rows)))) " ")))]
    (vec (mapcat (fn [l ns] (cons l (map #(str pad " " %) ns))) lines notes))))

(defn- date-notes [{:keys [not-before]}]
  (if not-before [(str "not before " not-before)] []))

(defn- progress-notes
  "Keep question and approval notes alongside the current unfinished dependencies."
  [{:keys [note waits] :as row}]
  (cond-> (date-notes row)
    note (conj note)
    (seq waits) (conj (str "waits on " (waits-text waits)))))

(defn section-lines
  "Text lines for one status section."
  [k rows]
  (case k
    :needs-you (with-notes (mapv (juxt :id :phase :age :by :title) rows)
                 (mapv progress-notes rows))
    :in-progress (with-notes (mapv (juxt :id :phase :age :by :title) rows)
                   (mapv progress-notes rows))
    :ready (with-notes (mapv (juxt :id :title) rows)
             (mapv #(cond-> (date-notes %)
                      (:needs %) (conj (str "needs you: " (one-line (:needs %))))
                      (seq (:resources %)) (conj (str "resources: " (str/join ", " (:resources %)))))
                   rows))
    :waiting (with-notes (mapv (juxt :id :title) rows)
               (mapv progress-notes rows))
    :blocked (with-notes (mapv (juxt :id :title) rows)
               (mapv #(cond-> (date-notes %)
                        (:blocked-by %) (conj (:blocked-by %))
                        (seq (:mrs %)) (conj (str "MRs: " (str/join ", " (map (fn [m] (str (:ref m) " " (:state m))) (:mrs %)))
                                                  (when (:unblocked? %) "             <-- UNBLOCKED?")))
                        (and (:unblocked? %) (empty? (:mrs %))) (conj "<-- UNBLOCKED?"))
                     rows))
    :locks (with-notes (mapv #(vector (:name %) (or (:item %) "-") (:age %) (or (:holder %) "?")
                                      (if (:title %) (str "(" (:title %) ")") (or (:why %) "")))
                             rows)
             (mapv #(or (:waiters %) []) rows))))

(defn- ready-questions [sections]
  ;; Count each item once, even when its questions are a bullet list.
  (let [ids (mapv :id (filter :needs (:ready sections)))]
    {:count (count ids) :ids ids}))

(defn status-data
  "Status JSON. Derive the summary after merging workspaces, before filtering sections."
  [sections only]
  (cond-> (if only {only (get sections only [])} sections)
    (or (nil? only) (#{:needs-you :ready} only))
    (assoc :ready-needs-answers (ready-questions sections))))

(defn status-text
  "The status screen. only: a section key, or nil for all."
  [sections only]
  (let [{ids :ids n :count} (ready-questions sections)
        ;; Show the summary once, even when both sections are visible.
        summary-key (if (= only :ready) :ready :needs-you)]
    (str/join "\n"
              (mapcat (fn [[k title]]
                        (when (or (nil? only) (= only k))
                          (let [rows (get sections k)
                                summary (when (and (pos? n) (= k summary-key))
                                          (str (when (= k :needs-you) " claimed")
                                               ", " n " ready with questions: " (str/join ", " ids)))]
                            (cons (str title " (" (count rows) summary ")")
                                  (section-lines k rows)))))
                      section-titles))))
