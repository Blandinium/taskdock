(ns taskdock.ids
  "Ids: prefixes, ranges, canonical form, order. Pure.

  A workspace numbers its items with a short prefix: T1, T2, OPS7. Each registered workspace has
  its own prefix, so an id names one workspace. Ticket refs (PROJ-123, #123) are not ids: they
  live in `Related` and are found by taskdock.tickets.core."
  (:require [clojure.string :as str]))

;; A workspace prefix: letters only, so `T26` splits cleanly into prefix and number.
(def prefix-re #"^[A-Za-z]{1,8}$")

;; Longest range `T1-T1000` that a list may expand to; a typo like `T1-T99999` is refused.
(def max-range 1000)

(defn valid-prefix? [p] (boolean (and (string? p) (re-matches prefix-re p))))

(defn parse-key
  "Parse one canonical or raw id (`T26`, `t026`). Returns {:prefix :num :id} or nil."
  [s]
  ;; Numbers go through parse-long so `T026` and `T26` give the same id.
  (when-let [[_ p n] (re-matches #"([A-Za-z]{1,8})(\d+)" (str/trim (str s)))]
    (let [p (str/upper-case p)]
      {:prefix p :num (parse-long n) :id (str p (parse-long n))})))

(defn canonical
  "Canonical form of an id typed on the command line, in a workspace with prefix.
  Accepts `T26`, `t26`, `26`. nil if it does not parse."
  [prefix s]
  (let [s (str/trim (str s))]
    (if (re-matches #"\d+" s)
      (str (str/upper-case prefix) (parse-long s))
      (:id (parse-key s)))))

(defn sort-key
  "Order by prefix, then number (T9 before T10, OPS1 before T1)."
  [id]
  (if-let [{:keys [prefix num]} (parse-key id)]
    [0 (str/lower-case prefix) num (str id)]
    ;; Anything that is not an id sorts after all ids, by its text.
    [1 "" 0 (str id)]))

(defn sort-ids [ids] (sort-by sort-key ids))

(defn id-num
  "The number of an id (26 for T26), or nil."
  [id]
  (:num (parse-key id)))

(defn id-prefix
  "The prefix of an id (\"T\" for T26), or nil."
  [id] (:prefix (parse-key id)))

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
  (a range in one prefix), then a single id `T26`. Anything else, a ticket key such as
  PROJ-12 included, is bad: tickets go in `Related`, not in `Waits on`."
  [{:keys [prefix]} tok]
  (let [own (str/upper-case (or prefix "T"))]
    (or
     (when (re-matches #"\d+" tok) {:ids [(str own (parse-long tok))]})
     (when-let [[_ a b] (re-matches #"(\d+)-(\d+)" tok)]
       (if-let [ids (expand-range own a b)] {:ids ids} {:bad tok}))
     (when-let [[_ p a p2 b] (re-matches #"([A-Za-z]{1,8})(\d+)-([A-Za-z]{1,8})?(\d+)" tok)]
       (let [p (str/upper-case p) p2 (some-> p2 str/upper-case)]
         (if (and p2 (not= p p2))
           {:bad tok}                    ; T1-OPS5 is not a range
           (if-let [ids (expand-range p a b)] {:ids ids} {:bad tok}))))
     (when-let [k (parse-key tok)] {:ids [(:id k)]})
     {:bad tok})))

(defn parse-list
  "Parse a `Waits on` style list: ids and ranges, comma or space separated.
  ctx: {:prefix \"T\"}. Returns {:ids [distinct, in order] :bad [...]}.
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
  "Render ids as a comma list, sorted, with runs of 3 or more ids as ranges (T73-T80).
  Empty -> \"-\"."
  [ids]
  (let [ids (sort-ids (distinct ids))]
    (if (empty? ids)
      "-"
      (->> ids
           ;; Group sorted ids into runs of consecutive numbers in the same prefix.
           ;; runs is a vector of vectors; each id extends the last run or starts a new one.
           (reduce (fn [runs id]
                     (let [k (parse-key id)
                           prev (peek runs)
                           pk (some-> prev peek parse-key)]
                       (if (and prev k pk
                                (= (:prefix k) (:prefix pk)) (= (:num k) (inc (:num pk))))
                         (conj (pop runs) (conj prev id))
                         (conj runs [id]))))
                   [])
           ;; Short runs stay as single ids: `T1, T2` reads better than `T1-T2`.
           (mapcat (fn [run]
                     (if (>= (count run) 3) [(str (first run) "-" (peek run))] run)))
           (str/join ", ")))))
