(ns taskdock.githost.review-groups
  "Bound private review sessions using pinned changes. Keep the host's prose
  and patches in memory only, outside the queue write lock."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.batch.git :as git]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]))

(defn limits
  "Read the maximum requests and total changed lines per worker."
  [cfg]
  (let [{:keys [size lines] :or {size 3 lines 1200}} (:review-groups cfg)]
    (when-not (and (map? (get cfg :review-groups {})) (pos-int? size) (<= size 10) (pos-int? lines))
      (u/fail! u/exit-error "review-groups requires :size 1 to 10 and positive :lines"))
    [size lines]))

(defn- optional [f]
  ;; Missing or incomplete comparison data must never disqualify a singleton.
  (try (f) (catch Exception _ nil)))

(defn- directory [{:keys [matching-checkouts checkout]}]
  (get matching-checkouts checkout))

(defn- changed-lines [adapter {:keys [sha target-sha ref diff-refs] :as row}]
  (or (optional
       #(let [stats (git/git (directory row) "--no-replace-objects" "diff" "--no-ext-diff"
                             "--no-textconv" "--numstat" (str target-sha "..." sha) "--")]
          (reduce + (for [line (str/split-lines stats)
                          :let [[a d] (str/split line #"\t" 3)]]
                      (+ (parse-long a) (parse-long d))))))
      (optional
       #(let [diff ((:mr-diff adapter) ref {:stat true :target-sha target-sha :diff-refs diff-refs})
              files (:files diff)]
          (when (and (= sha (:sha diff)) (seq files) (empty? (:warnings diff))
                     (not-any? :warning files))
            (reduce + (mapcat (juxt :additions :deletions) files)))))))

(defn- mentions? [a b]
  (let [text (str (:text a))
        refs (cond-> [(:ref b) (:url b)]
               (= (:repo a) (:repo b)) (conj (re-find #"[!#]\d+$" (:ref b))))]
    (some #(when % (re-find (re-pattern (str "(?i)(?<![\\w/.-])" (java.util.regex.Pattern/quote %)
                                             "(?![\\w/])")) text)) refs)))

(defn- signals [tracker {:keys [repo title text source]}]
  (let [pattern (tickets/ref-regex tracker)
        names (str title " " source)
        body (str names " " text)
        ;; Require a specific feature phrase or an explicit interface. A
        ;; repository, shared test server or generic ticket isn't a feature.
        generic #{"add" "update" "fix" "support" "change" "implement" "feature" "client"
                  "server" "backend" "frontend" "test" "tests" "build" "main" "staging"
                  "review" "changes" "release" "merge" "branch" "cleanup" "refactor"
                  "from" "the" "and" "for" "with" "new" "topic" "into" "version"}
        phrases (fn [s]
                  (->> (str/split (str/lower-case (str/replace (str s) pattern " ")) #"[^a-z0-9]+")
                       (remove #(or (< (count %) 3) (generic %) (re-matches #"\d+" %)))
                       (partition 2 1)))
        ticket-key (fn [ref]
                     (if (and (str/starts-with? ref "#") (not= :redmine (:adapter tracker)))
                       (str (or (tickets/default-project tracker) repo) ref)
                       ref))]
    {:tickets (set (map ticket-key (tickets/refs tracker body)))
     :work (set (concat (phrases title) (phrases source)
                        (re-seq #"(?<![\w/])(?:/[\w.-]+){2,}|\b\w+(?:Request|Response|Event|Schema|Contract)\b"
                                (str/replace (str title " " text) #"https?://\S+" ""))))}))

(defn- stacked? [a b]
  (and (= (:repo a) (:repo b)) (not= (:sha a) (:sha b))
       (or (= (:sha a) (:target-sha b))
           (optional #(let [dir (directory b)]
                        (and (git/descends? dir (:sha a) (:sha b))
                             (git/git-commit-exists? dir (:target-sha b))
                             (not (git/descends? dir (:sha a) (:target-sha b))))))
           (contains? @(:commits b) (:sha a)))))

(defn- edge [a b]
  (let [ticket (seq (set/intersection (:tickets a) (:tickets b)))
        mention (or (mentions? a b) (mentions? b a))
        stack (cond (stacked? a b) a (stacked? b a) b)
        work (seq (set/intersection (:work a) (:work b)))]
    (when (or ticket mention stack)
      (cond-> {:reason (cond stack :stacked
                             (not work) :uncertain
                             ticket :ticket-and-feature
                             :else :reference-and-feature)}
        stack (assoc :parent (:ref stack))))))

(defn evidence
  "Collect candidate pairs and sizes before entering the item write lock.
  Query the host for missing ancestry at most once per source."
  [adapter tracker rows]
  (git/with-local-reads
    (fn []
      (let [candidates (mapv (fn [row]
                               (merge row (signals tracker row)
                                      {:commits (delay (optional #((:review-commits adapter) (:ref row) (:sha row))))}))
                             (remove :reason rows))
            edges (into {} (for [a candidates b candidates :when (neg? (compare (:ref a) (:ref b)))
                                 :let [e (edge a b)] :when e] [#{(:ref a) (:ref b)} e]))
            linked (set (mapcat identity (keys edges)))]
        {:edges edges
         :sizes (into {} (for [r candidates :when (linked (:ref r))]
                           [(:ref r) (changed-lines adapter r)]))}))))

(defn- stack-bases [edges plans]
  ;; Preserve the boundary even when the size budget separates the two
  ;; requests. Only use a unique nearest parent, verified in Git at review.
  (let [heads (into {} (for [r plans :when (or (not (:reason r)) (= :already-reviewed (:reason r)))]
                         [(:ref r) (:sha r)]))
        parents (reduce (fn [m [pair {:keys [parent]}]]
                          (if (and parent (every? heads pair))
                            (update m (first (disj pair parent)) (fnil conj #{}) parent)
                            m))
                        {} edges)]
    (into {} (for [[child refs] parents
                   :let [nearest (set/difference refs (set (mapcat parents refs)))]
                   :when (= 1 (count nearest))]
               [child (heads (first nearest))]))))

(defn groups
  "Pack in canonical order. Require direct shared work with every peer.
  Existing live items retain their identity. Previously reviewed members
  may join only as context, never as independent work."
  [[size lines] {:keys [edges sizes]} plans]
  (let [bases (stack-bases edges plans)
        plans (map #(if-let [base (bases (:ref %))] (assoc % :review-base base) %) plans)
        link #(edges #{(:ref %1) (:ref %2)})
        candidates (filter #(or (= :create (:action %)) (= :already-reviewed (:reason %))) plans)
        ordered (sort-by (juxt #(boolean (:reason %)) :ref) candidates)
        fits? (fn [group row]
                (let [costs (map (comp sizes :ref) (conj group row))]
                  (and (< (count group) size) (every? nat-int? costs) (<= (reduce + costs) lines)
                       (every? #(when-let [e (link % row)] (not= :uncertain (:reason e))) group))))
        pack (fn [rows]
               (reduce (fn [groups row]
                         (if-let [i (first (keep-indexed #(when (fits? %2 row) %1) groups))]
                           (update groups i conj row)
                           (cond-> groups (not (:reason row)) (conj [row]))))
                       [] rows))
        ;; Split an open group again if new commits have grown beyond the
        ;; budget. Keep its ID for the first part, never combine two live IDs.
        existing (for [[_ rows] (group-by :id (filter #(= :reuse (:action %)) plans))
                       :let [wanted (:context-refs (first rows))
                             context (filter #(and (= :already-reviewed (:reason %)) (wanted (:ref %))) ordered)
                             parts (pack (concat (sort-by :index rows) context))]
                       [i part] (map-indexed vector parts)]
                   (if (zero? i)
                     part
                     (mapv #(-> % (dissoc :index :id :doc :path :original)
                                (assoc :action :create)) part)))
        batches (concat (pack ordered) existing)
        selected (set (map :ref (mapcat identity batches)))]
    (for [batch batches
          :let [refs (set (map :ref batch))
                links (for [[pair e] edges :when (some refs pair)
                            :let [separate? (not (every? refs pair))
                                  other (first (remove refs pair))
                                  costs (map sizes (conj refs other))]]
                        (cond-> (assoc e :refs (vec (sort pair)))
                          separate? (assoc :split (cond
                                                    (= :uncertain (:reason e)) :uncertain
                                                    (not (selected other)) :not-selected
                                                    (>= (count refs) size) :size
                                                    (not-every? nat-int? costs) :unknown-size
                                                    (> (reduce + costs) lines) :lines
                                                    :else :separate-item))))]]
      {:rows (vec batch)
       :lines (when (every? nat-int? (map sizes refs)) (reduce + (map sizes refs)))
       :links (vec (sort-by :refs links))
       :related (set (remove refs (mapcat :refs links)))})))
