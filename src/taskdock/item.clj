(ns taskdock.item
  "Parse and render the item format (README, Concepts: Items). Pure.

  A doc is {:lines [...] :crlf? bool}. Lines are split on LF only and keep any CR, so render
  gives back the exact bytes, whatever line ends the file uses. Only lines the tool changes are
  rewritten.

  An item file looks like this (fields before `**Prompt:**`, the prompt quoted with `> `):

      ### T26 - Fix the login page (W01)

      - **Added:** 2026-01-05 10:00
      - **Waits on:** T24, T25

      **Prompt:**

      > Fix the login page so that ...

  Dated Answers and Status blocks follow the prompt. Keep their original lines when editing."
  (:require [clojure.string :as str]
            [taskdock.util :as u]))

;; Fields a person writes and the tool reads.
(def builtin-fields
  ["Added" "Related" "Produced MRs" "Waits on" "Not before" "Resources"
   "Checkout" "Branch" "Base" "Needs from the user" "Done when"])
;; Fields the tool writes itself as an item moves through its states.
(def managed-fields ["Claimed" "Blocked by" "Result" "Phase" "Granted" "Moved to" "Moved from" "Taskdock follow-up" "Taskdock review group"])

(def ^:private reserved (set (map str/lower-case (concat builtin-fields managed-fields))))

(defn field-key
  "Case-insensitive field name for comparisons. The CLI spelling not-before and
  the Markdown label Not before refer to the same field, including in config checks."
  [name]
  (let [k (str/lower-case (str/trim (str name)))]
    (if (= k "not-before") "not before" k)))

;; Extra fields are kept, shown and filterable with --where. Priority also sets claim order.
(defn reserved-field? [name] (contains? reserved (field-key name)))

;; `- **Name:** value`. The name is matched lazily so a value may contain `:**`.
(def field-re #"^- \*\*(.+?):\*\*\s?(.*)$")
;; `### T26 - Title`.
(def header-re #"^###\s+(\S+)\s+-\s+(.*?)\s*$")

;; Line content without a trailing CR, for matching. The doc itself keeps the CR.
(defn- strip-cr [s] (if (str/ends-with? s "\r") (subs s 0 (dec (count s))) s))

(defn parse
  "Text -> doc."
  [text]
  ;; -1 keeps trailing empty strings, so a final newline (or its absence) survives the round trip.
  (let [lines (str/split (str text) #"\n" -1)]
    {:lines lines
     ;; The first line ending decides how new lines are written. `butlast` skips the last
     ;; element, which never has a line ending of its own.
     :crlf? (boolean (some-> (first (butlast lines)) (str/ends-with? "\r")))}))

(defn render "Doc -> text, byte-exact for untouched lines." [doc]
  (str/join "\n" (:lines doc)))

;; A new line in the doc's own line-ending style.
(defn- mk-line [doc s] (if (:crlf? doc) (str s "\r") s))

(defn- text-lines [doc] (map strip-cr (:lines doc)))

(defn header-index
  "Index of the `### ID - title` line, or nil."
  [doc]
  (first (keep-indexed (fn [i l] (when (re-matches header-re l) i)) (text-lines doc))))

(defn header
  "{:id :title} from the `### <ID> - <title>` line, or nil."
  [doc]
  (when-let [i (header-index doc)]
    (let [[_ id title] (re-matches header-re (strip-cr (nth (:lines doc) i)))]
      {:id id :title title})))

(defn prompt-index
  "Index of the `**Prompt:**` line, or nil. Field lines are only looked for above it, so a
  prompt may quote text that looks like a field."
  [doc]
  ;; Spaces around the marker are allowed, as people write items by hand. A field value can
  ;; never match: a bullet value `**Prompt:**` is the line `  - **Prompt:**`, which trims to
  ;; `- **Prompt:**`, and `add` and `set` refuse values with line breaks.
  (first (keep-indexed (fn [i l] (when (= "**Prompt:**" (str/trim l)) i)) (text-lines doc))))

(defn field-entries
  "Field lines before the `**Prompt:**` line: [{:idx :end :name :value :bullets}].
  :idx is the field line, :end the index after its last line. A `Needs from the user` or
  `Done when` field with an empty value may hold its values as `  - ` bullets on the lines
  below; then :bullets is their vector and :value joins them with \"\\n\"."
  [doc]
  (let [end (or (prompt-index doc) (count (:lines doc)))]
    (->> (text-lines doc)
         (take end)
         (keep-indexed (fn [i l]
                         (when-let [[_ n v] (re-matches field-re l)]
                           ;; Only these two fields own the bullets below them (`add` and
                           ;; `edit` write them). Other fields are free text: a bullet
                           ;; list after them may be part of a note a person wrote, and must
                           ;; not be taken into the field or removed with it.
                           (let [bullets (when (and (str/blank? v)
                                                    (#{"needs from the user" "done when"} (str/lower-case (str/trim n))))
                                           (mapv #(subs (strip-cr %) 4)
                                                 (take-while #(str/starts-with? % "  - ")
                                                             (subvec (:lines doc) (inc i) end))))]
                             (cond-> {:idx i :end (+ i 1 (count bullets)) :name (str/trim n)
                                      :value (if (seq bullets) (str/join "\n" bullets) (str/trim v))}
                               (seq bullets) (assoc :bullets bullets))))))
         vec)))

(defn- same-name? [a b] (= (field-key a) (field-key b)))

(defn field
  "Value of a field (case-insensitive name), or nil when the line is absent."
  [doc name]
  (:value (first (filter #(same-name? (:name %) name) (field-entries doc)))))

(defn field-bullets
  "The bullet values of a field written as a bullet list, or nil (see field-entries)."
  [doc name]
  (:bullets (first (filter #(same-name? (:name %) name) (field-entries doc)))))

(defn fields
  "All fields in file order: [[name value] ...]."
  [doc]
  (mapv (juxt :name :value) (field-entries doc)))

(defn extra-fields
  "Fields that are neither built-in nor managed by the tool, in order: [[name value] ...]."
  [doc]
  (vec (remove (comp reserved-field? first) (fields doc))))

(defn field-line
  "One field line: `- **name:** value`."
  [name value] (str "- **" name ":** " value))

(defn- field-lines
  "A vector value becomes bullets. The caller supplies the line endings."
  [name value]
  (if (vector? value)
    (cons (str "- **" name ":**") (map #(str "  - " %) value))
    [(field-line name value)]))

(defn set-field
  "Replace a field and its bullets, or add it after `after` (default Added), else after the
  last field. Pass a vector for a list of questions or checks."
  ([doc name value] (set-field doc name value nil))
  ([doc name value {:keys [after]}]
   (let [entries (field-entries doc)
         existing (first (filter #(same-name? (:name %) name) entries))
         replacement (mapv #(mk-line doc %) (field-lines name value))]
     (if existing
       ;; Replace in place: the field keeps its position.
       (update doc :lines (fn [lines]
                            (vec (concat (subvec lines 0 (:idx existing)) replacement
                                         (subvec lines (:end existing))))))
       ;; A new field goes after `after` if present, else after Added, else after the last
       ;; field; with no fields at all, after the header and a blank line.
       (let [anchor (or (some (fn [a] (first (filter #(same-name? (:name %) a) entries)))
                              (remove nil? [after "Added"]))
                        (peek entries))
             lines (:lines doc)]
         (if anchor
           (let [i (:end anchor)]
             (assoc doc :lines (vec (concat (subvec lines 0 i) replacement (subvec lines i)))))
           (let [i (inc (or (header-index doc) -1))]
             (assoc doc :lines (vec (concat (subvec lines 0 i) [(mk-line doc "")] replacement
                                            (subvec lines i)))))))))))

(defn remove-field
  "Remove every line of the field (case-insensitive name). Other lines are untouched."
  [doc name]
  (let [idxs (set (mapcat #(range (:idx %) (:end %))
                          (filter #(same-name? (:name %) name) (field-entries doc))))]
    (assoc doc :lines (vec (keep-indexed (fn [i l] (when-not (idxs i) l)) (:lines doc))))))

(defn- history-headings [doc]
  ;; Match before removing prompt quotes. The preceding blank line belongs to the
  ;; block so editing the prompt preserves the separator and its line ending.
  (keep-indexed
   (fn [i [blank heading]]
     (when (str/blank? blank)
       (when-let [[_ kind at] (re-matches #"\*\*(Answers|Status):\*\* \((\d{4}-\d{2}-\d{2} \d{2}:\d{2})\)" heading)]
         {:idx i :key (if (= kind "Answers") :answers :status-notes) :at at})))
   (partition 2 1 (text-lines doc))))

(defn- body-lines [lines]
  (->> lines (map strip-cr) (drop-while str/blank?) reverse (drop-while str/blank?) reverse))

(defn- before-history [doc headings]
  ;; A legacy item may have its only Prompt marker inside an answer.
  (if-let [end (:idx (first headings))]
    (update doc :lines subvec 0 end)
    doc))

(defn- prompt-text [doc]
  (when-let [i (prompt-index doc)]
    (str/join "\n" (map #(str/replace-first % #"^> ?" "")
                        (body-lines (subvec (:lines doc) (inc i)))))))

(defn prompt
  "The unquoted prompt before the first dated answer or status block, or nil without a marker."
  [doc]
  (prompt-text (before-history doc (history-headings doc))))

(defn content
  "The editable prompt and dated answers and status notes in file order for show --json."
  [doc]
  (let [lines (:lines doc)
        headings (history-headings doc)]
    (reduce (fn [result [{:keys [idx key at]} next-heading]]
              (let [body (subvec lines (+ idx 2) (:idx next-heading))]
                (update result key conj {:at at :text (str/join "\n" (body-lines body))})))
            {:prompt (prompt-text (before-history doc headings)) :answers [] :status-notes []}
            (partition 2 1 (concat headings [{:idx (count lines)}])))))

(defn set-header-id
  "The doc with the id in its `### <ID> - <title>` line replaced. Used by `move`, which gives the
  item a new id in its new workspace; nothing else on the line changes."
  [doc id]
  (if-let [i (header-index doc)]
    (let [l (nth (:lines doc) i)
          cr? (str/ends-with? l "\r")
          [_ _ title] (re-matches header-re (strip-cr l))]
      (assoc-in doc [:lines i] (str "### " id " - " title (when cr? "\r"))))
    doc))

;; ------------------------------------------------------------- title tags

(defn title-tags
  "The text inside the last parenthesis at the end of a title, or nil: `Fix (W01, 9.1)` -> `W01, 9.1`.
  Teams put short tags there, such as a week or a release line; see `deps/release-lines`."
  [title]
  (second (re-find #"\(([^()]*)\)\s*$" (str title))))

;; ------------------------------------------------------------- new items

(defn quote-prompt
  "Prompt text as a Markdown quote. Blank lines become a bare `>` so the quote stays one block."
  [text]
  (->> (str/split-lines (str/replace (str text) "\r\n" "\n"))
       (map #(if (str/blank? %) ">" (str "> " %)))
       (str/join "\n")))

(defn replace-title
  "Replace the title on the item header line. Keep every other line byte for byte. The doc must
  have an item header."
  [doc title]
  (let [lines (:lines doc)
        i (header-index doc)
        line (get lines i)
        prefix (re-find #"^###\s+\S+\s+-\s+" (strip-cr line))
        end (when (str/ends-with? line "\r") "\r")]
    (assoc doc :lines (assoc lines i (str prefix title end)))))

(defn replace-prompt
  "Replace the prompt and keep answers and status notes. Add a prompt marker if missing."
  [doc prompt]
  (let [prefix (before-history doc (history-headings doc))
        lines (:lines prefix)
        history (subvec (:lines doc) (count lines))
        before-prompt (if-let [marker (prompt-index prefix)]
                        (subvec lines 0 (inc marker))
                        (let [last-line (peek lines)
                              lines (cond
                                      (= "" last-line) (pop lines)
                                      (str/ends-with? last-line "\r") lines
                                      :else (conj (pop lines) (mk-line doc last-line)))]
                          (into lines (map #(mk-line doc %) ["" "**Prompt:**"]))))
        quoted (str/split (quote-prompt prompt) #"\n" -1)]
    (assoc doc :lines (into before-prompt (concat (map #(mk-line doc %) (cons "" quoted))
                                                  (if (seq history) history [""]))))))

(defn append-block
  "Append a block at the end of the doc: a blank line, the heading line (such as
  `**Answers:** (2026-12-11 10:00)`), a blank line and the text, then a final line end.
  Trailing blank lines are dropped first so blocks are always one blank line apart; every other
  line is kept byte for byte. Add a missing prompt marker before the block so field-like
  lines in a note or answer never become item metadata."
  [doc heading text]
  (let [lines (loop [ls (:lines doc)]
                (if (and (seq ls) (str/blank? (peek ls))) (recur (pop ls)) ls))
        ;; The last kept line may lack a line end (no final newline): give it one, in the doc's
        ;; style, because new lines follow it.
        lines (if-let [l (peek lines)]
                (conj (pop lines) (if (str/ends-with? l "\r") l (mk-line doc l)))
                lines)
        marker (when-not (prompt-index doc) ["**Prompt:**" ""])
        body (str/split-lines (str/replace (str/trim (str text)) "\r\n" "\n"))]
    (assoc doc :lines (-> lines
                          (into (map #(mk-line doc %) (concat (when (seq lines) [""]) marker [heading ""] body)))
                          (conj "")))))

(defn new-item-text
  "Text of a new item. fields: ordered [[name value] ...] after the header."
  [{:keys [id title fields prompt]}]
  (str "### " id " - " title "\n"
       "\n"
       (str/join "" (for [[n v] fields, line (field-lines n v)] (str line "\n")))
       "\n"
       "**Prompt:**\n"
       "\n"
       (quote-prompt prompt) "\n"))

(defn summary
  "Parsed view of a doc: {:id :title :fields [[n v]...] :extra [[n v]...] :prompt}."
  [doc]
  (let [{:keys [id title]} (header doc)]
    {:id id
     :title title
     :fields (fields doc)
     :extra (extra-fields doc)
     :prompt (prompt doc)}))

;; ------------------------------------------------------------- Related

(defn render-related
  "The `Related` value for entries: joined with \", \"; an entry that holds a comma is put in
  double quotes, so related-entries can split the value again. Entries never hold a double
  quote (add and link refuse one)."
  [entries]
  (str/join ", " (map #(if (str/includes? % ",") (str "\"" % "\"") %) entries)))

(defn related-entries
  "The entries of a `Related` value, as render-related writes it: split on commas outside
  double quotes, trimmed, the quotes around an entry taken off. No value (\"-\") gives []."
  [v]
  (if (u/no-value? v)
    []
    (let [[parts cur] (reduce (fn [[parts cur q?] c]
                                (cond
                                  (= c \") [parts (str cur c) (not q?)]
                                  (and (= c \,) (not q?)) [(conj parts cur) "" q?]
                                  :else [parts (str cur c) q?]))
                              [[] "" false]
                              v)]
      (->> (conj parts cur)
           (map str/trim)
           (map #(if (and (> (count %) 1) (str/starts-with? % "\"") (str/ends-with? % "\""))
                   (str/trim (subs % 1 (dec (count %))))
                   %))
           (remove str/blank?)
           vec))))

(defn produced-mrs
  "Recorded output refs, [] for explicitly none, or nil for legacy items."
  [doc]
  (some-> (field doc "Produced MRs") related-entries))

(defn render-produced
  "Merge new MR refs into the recorded outputs, preserving their order."
  [existing refs]
  (or (not-empty (render-related (distinct (concat existing refs)))) "-"))
