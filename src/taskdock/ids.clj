(ns taskdock.ids
  "Ids: prefixes, ticket keys, ranges, canonical form, order. Pure.

  A file-backed workspace numbers its items with a short prefix: T1, T2, OPS7. Ticket-backed
  workspaces use the tracker's keys: PROJ-123 (Jira), #123 (Redmine), owner/repo#123 (GitHub and
  similar). All four can appear in one `Waits on` list, so they are parsed together here."
  (:require [clojure.string :as str]))

;; A workspace prefix: letters only, so `T26` splits cleanly into prefix and number.
(def prefix-re #"^[A-Za-z]{1,8}$")

;; Longest range `T1-T1000` that a list may expand to; a typo like `T1-T99999` is refused.
(def max-range 1000)

(defn valid-prefix? [p] (boolean (and (string? p) (re-matches prefix-re p))))

(defn parse-key
  "Classify one canonical or raw id. Returns {:kind :project :num :id} or nil.
  Kinds: :file (T26), :jira (PROJ-123), :redmine (#123), :repo (owner/repo#123)."
  [s]
  (let [s (str/trim (str s))]
    ;; Order matters: a file id has no dash, so it is tried before the Jira form. Numbers go
    ;; through parse-long so `T026` and `T26` give the same id.
    (or (when-let [[_ p n] (re-matches #"([A-Za-z]{1,8})(\d+)" s)]
          (let [p (str/upper-case p)]
            {:kind :file :project p :num (parse-long n) :id (str p (parse-long n))}))
        (when-let [[_ p n] (re-matches #"([A-Za-z][A-Za-z0-9_]*)-(\d+)" s)]
          (let [p (str/upper-case p)]
            {:kind :jira :project p :num (parse-long n) :id (str p "-" (parse-long n))}))
        (when-let [[_ n] (re-matches #"#(\d+)" s)]
          {:kind :redmine :project "" :num (parse-long n) :id (str "#" (parse-long n))})
        (when-let [[_ repo n] (re-matches #"([\w.-]+(?:/[\w.-]+)+)#(\d+)" s)]
          {:kind :repo :project repo :num (parse-long n) :id (str repo "#" (parse-long n))}))))

(defn canonical
  "Canonical form of an id typed on the command line, for a file-backed workspace with prefix.
  Accepts `T26`, `t26`, `26`. Other ticket keys are normalized too. nil if it does not parse."
  [prefix s]
  (let [s (str/trim (str s))]
    (if (re-matches #"\d+" s)
      (str (str/upper-case prefix) (parse-long s))
      (:id (parse-key s)))))

(defn sort-key
  "Order by project, then number (T9 before T10, PROJ-9 before PROJ-10)."
  [id]
  (if-let [{:keys [project num]} (parse-key id)]
    [0 (str/lower-case project) num (str id)]
    ;; Anything that is not an id sorts after all ids, by its text.
    [1 "" 0 (str id)]))

(defn sort-ids [ids] (sort-by sort-key ids))

(defn id-num
  "The number of an id (26 for T26 and PROJ-26), or nil."
  [id]
  (:num (parse-key id)))

(defn id-prefix
  "The prefix of a file id (\"T\" for T26); nil for ticket keys."
  [id] (let [k (parse-key id)] (when (= :file (:kind k)) (:project k))))

;; ------------------------------------------------------------- lists and ranges

(defn- normalize-dashes
  "Close up spaces around a dash, so `T73 - T80` reads as the range `T73-T80` and not as
  three tokens."
  [s]
  (str/replace s #"(?<=\w)\s*-\s*(?=\w)" "-"))

(defn- expand-range
  "Ids p<a> to p<b> inclusive, or nil if the range is backwards or longer than `max-range`."
  [p a b]
  (let [a (parse-long a) b (parse-long b)]
    (when (and (<= a b) (<= (- b a) max-range))
      (mapv #(str p %) (range a (inc b))))))

(defn- parse-token
  "Parse one token of a list -> {:ids [...]} or {:bad token}.
  Accepts, in this order: `26` (own prefix), `73-80` (own prefix), `T73-T80` / `T73-80`
  (a range in a file prefix), then any single id `parse-key` knows."
  [{:keys [prefix file-prefixes]} tok]
  (let [own (str/upper-case (or prefix "T"))
        file-prefixes (conj (set (map str/upper-case file-prefixes)) own)]
    (or
     (when (re-matches #"\d+" tok) {:ids [(str own (parse-long tok))]})
     (when-let [[_ a b] (re-matches #"(\d+)-(\d+)" tok)]
       (if-let [ids (expand-range own a b)] {:ids ids} {:bad tok}))
     ;; `XY2-5` is ambiguous: a range in prefix XY, or the Jira key XY2-5. It is a range only
     ;; when both ends name the prefix or XY is a known file prefix; otherwise fall through.
     (when-let [[_ p a p2 b] (re-matches #"([A-Za-z]{1,8})(\d+)-([A-Za-z]{1,8})?(\d+)" tok)]
       (let [p (str/upper-case p) p2 (some-> p2 str/upper-case)]
         (cond
           (and p2 (not= p p2)) {:bad tok}  ; T1-OPS5 is not a range
           (or p2 (contains? file-prefixes p))
           (if-let [ids (expand-range p a b)] {:ids ids} {:bad tok})
           :else nil)))                   ; a Jira key such as AB2-5
     (when-let [k (parse-key tok)] {:ids [(:id k)]})
     {:bad tok})))

(defn parse-list
  "Parse a `Waits on` style list: ids and ranges, comma or space separated.
  ctx: {:prefix \"T\" :file-prefixes #{\"OPS\"}}. Returns {:ids [distinct, in order] :bad [...]}.
  No-value spellings give no ids."
  [ctx s]
  (let [s (str/trim (str s))]
    (if (contains? #{"" "-" "none" "none known" "n/a"} (str/lower-case s))
      {:ids [] :bad []}
      (let [toks (->> (str/split (normalize-dashes s) #"[,;\s]+") (remove str/blank?))
            rs (map #(parse-token ctx %) toks)]
        {:ids (vec (distinct (mapcat :ids rs)))
         :bad (vec (keep :bad rs))}))))

(defn render-list
  "Render ids as a comma list, sorted, with runs of 3 or more file ids as ranges (T73-T80).
  Empty -> \"-\"."
  [ids]
  (let [ids (sort-ids (distinct ids))]
    (if (empty? ids)
      "-"
      (->> ids
           ;; Group sorted ids into runs of consecutive numbers in the same file prefix.
           ;; runs is a vector of vectors; each id extends the last run or starts a new one.
           (reduce (fn [runs id]
                     (let [k (parse-key id)
                           prev (peek runs)
                           pk (some-> prev peek parse-key)]
                       (if (and prev (= :file (:kind k)) (= :file (:kind pk))
                                (= (:project k) (:project pk)) (= (:num k) (inc (:num pk))))
                         (conj (pop runs) (conj prev id))
                         (conj runs [id]))))
                   [])
           ;; Short runs stay as single ids: `T1, T2` reads better than `T1-T2`.
           (mapcat (fn [run]
                     (if (>= (count run) 3) [(str (first run) "-" (peek run))] run)))
           (str/join ", ")))))
