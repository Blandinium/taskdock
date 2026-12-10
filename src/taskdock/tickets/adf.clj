(ns taskdock.tickets.adf
  "Atlassian Document Format (ADF), the rich text of Jira Cloud: Markdown to ADF, and ADF back
  to Markdown-like text (pure).

  `markdown->adf` takes the Markdown that agents write: headings, paragraphs, bullet and
  numbered lists (nested by indentation), fenced code blocks, block quotes, tables, rules, and
  inline code, bold, italic, strike-through and links. Anything else stays as literal text.
  Single newlines inside a paragraph are soft breaks, as in Markdown: they become spaces.

  `->text` renders an ADF document as Markdown-like text. Drafts show it, and the Jira adapter
  compares the text of the document it sent with the one it reads back: Jira may split or join
  text nodes, so the documents are compared by their text, not node by node."
  (:require [clojure.string :as str]))

;; ------------------------------------------------------------- inline

(def ^:private inline-re
  ;; Groups: 1 escaped char, 2 code, 3-4 link text and href, 5 bold, 6 strike, 7 italic,
  ;; 8 bare URL. Italic takes `*x*` only: `_` is common inside names such as `jobs_dir`.
  #"\\([\\`*_{}\[\]()#+\-.!|~>])|`([^`]+)`|\[([^\]]+)\]\(([^)\s]+)\)|\*\*(.+?)\*\*|~~(.+?)~~|(?<![\w*])\*(?![\s*])(.+?)(?<![\s*])\*(?![\w*])|(https?://[^\s<>()`]*[^\s<>()`.,;:!?'\"])")

(defn- text-node [s marks]
  (cond-> {:type "text" :text s} (seq marks) (assoc :marks (vec marks))))

(defn- add-mark
  "nodes with mark added. ADF allows only a link next to a code mark, so other marks skip code."
  [nodes mark]
  (mapv (fn [n]
          (let [marks (:marks n)]
            (if (and (some #(= "code" (:type %)) marks) (not= "link" (:type mark)))
              n
              (assoc n :marks (conj (vec marks) mark)))))
        nodes))

(defn- merge-text
  "Join neighbouring text nodes with the same marks, and drop empty ones."
  [nodes]
  (reduce (fn [acc n]
            (let [prev (peek acc)]
              (cond
                (and (= "text" (:type n)) (empty? (:text n))) acc
                (and prev (= "text" (:type prev) (:type n)) (= (:marks prev) (:marks n)))
                (conj (pop acc) (update prev :text str (:text n)))
                :else (conj acc n))))
          [] nodes))

(defn inline
  "Inline Markdown s as a vector of ADF text nodes."
  [s]
  (let [m (re-matcher inline-re s)]
    (loop [pos 0 acc []]
      (if-not (.find m)
        (merge-text (conj acc (text-node (subs s pos) nil)))
        (let [before (text-node (subs s pos (.start m)) nil)
              [esc code ltext href bold strike em url] (map #(.group m (int %)) (range 1 9))
              nodes (cond
                      esc [(text-node esc nil)]
                      code [(text-node code [{:type "code"}])]
                      ltext (add-mark (inline ltext) {:type "link" :attrs {:href href}})
                      bold (add-mark (inline bold) {:type "strong"})
                      strike (add-mark (inline strike) {:type "strike"})
                      em (add-mark (inline em) {:type "em"})
                      url [(text-node url [{:type "link" :attrs {:href url}}])])]
          (recur (.end m) (into (conj acc before) nodes)))))))

(defn- paragraph [s]
  (let [content (inline s)]
    (cond-> {:type "paragraph"} (seq content) (assoc :content content))))

;; ------------------------------------------------------------- blocks

(def ^:private item-re #"^( *)([-*+]|\d+[.)]) +(.*)$")
(def ^:private heading-re #"^(#{1,6}) +(.*?)(?: +#+)? *$")
(def ^:private fence-re #"^ {0,3}(```+|~~~+) *([\w+#.-]*).*$")
(def ^:private rule-re #"^ {0,3}([-*_])(?: *\1){2,} *$")
(def ^:private table-sep-re #"^ *\|? *:?-+:? *(\| *:?-+:? *)*\|? *$")

(defn- blank? [line] (str/blank? line))
(defn- indent-of [line] (count (re-find #"^ *" line)))
(defn- table-row? [line] (str/starts-with? (str/trim line) "|"))

(defn- block-start?
  "true when line starts a block other than a paragraph, so a paragraph ends before it."
  [line]
  (boolean (or (re-matches item-re line) (re-matches heading-re line)
               (re-matches fence-re line) (re-matches rule-re line)
               (str/starts-with? (str/triml line) ">") (table-row? line))))

(defn- cells [line]
  (let [t (-> (str/trim line) (str/replace #"^\|" "") (str/replace #"(?<!\\)\|$" ""))]
    (mapv str/trim (str/split t #"(?<!\\)\|" -1))))

(defn- table [rows]
  (let [[head _sep & body] rows
        cell (fn [type s] {:type type :attrs {} :content [(paragraph (str/replace s "\\|" "|"))]})]
    {:type "table" :attrs {:isNumberColumnEnabled false :layout "default"}
     :content (into [{:type "tableRow" :content (mapv #(cell "tableHeader" %) (cells head))}]
                    (map (fn [r] {:type "tableRow" :content (mapv #(cell "tableCell" %) (cells r))}))
                    body)}))

(defn- list-entries
  "The lines of a list block as [{:indent n :ordered? b :start n :text s}]. A non-blank line
  that is not an item continues the item above it."
  [lines]
  (reduce (fn [acc line]
            (if-let [[_ ind marker text] (re-matches item-re line)]
              (let [ordered? (boolean (re-find #"\d" marker))]
                (conj acc {:indent (count ind) :ordered? ordered?
                           :start (when ordered? (parse-long (re-find #"\d+" marker)))
                           :text text}))
              (conj (pop acc) (update (peek acc) :text str " " (str/trim line)))))
          [] lines))

(defn- build-list
  "One list from entries at index i with this indent: [node next-i]. A deeper entry starts a
  list inside the item above it; a shallower one, or an entry of the other list kind, ends it."
  [entries i indent]
  (let [{:keys [ordered? start]} (nth entries i)]
    (loop [i i items []]
      (let [e (get entries i)]
        (if (or (nil? e) (< (:indent e) indent) (not= ordered? (:ordered? e)))
          [(cond-> {:type (if ordered? "orderedList" "bulletList") :content items}
             ordered? (assoc :attrs {:order (or start 1)}))
           i]
          (let [[children i] (loop [i (inc i) children []]
                               (let [c (get entries i)]
                                 (if (and c (> (:indent c) (:indent e)))
                                   (let [[node i] (build-list entries i (:indent c))]
                                     (recur i (conj children node)))
                                   [children i])))]
            (recur i (conj items {:type "listItem"
                                  :content (into [(paragraph (:text e))] children)}))))))))

(defn- take-list-lines
  "The lines of the list that starts at lines: items, their continuation lines, and blank lines
  between items. [list-lines rest]."
  [lines]
  (loop [taken [] more lines]
    (let [[line & tail] more]
      (cond
        (nil? line) [taken nil]
        (re-matches item-re line) (recur (conj taken line) tail)
        (blank? line) (if (some->> tail (drop-while blank?) first (re-matches item-re))
                        (recur taken (drop-while blank? tail))
                        [taken more])
        (and (seq taken) (pos? (indent-of line))) (recur (conj taken line) tail)
        (and (seq taken) (not (block-start? line))) (recur (conj taken line) tail)
        :else [taken more]))))

(defn- blocks
  "Markdown lines as a vector of ADF block nodes."
  [lines]
  (loop [lines lines acc []]
    (let [[line & tail] lines]
      (cond
        (nil? line) acc
        (blank? line) (recur tail acc)

        (re-matches fence-re line)
        (let [[_ fence lang] (re-matches fence-re line)
              closing? #(str/starts-with? (str/trim %) fence)
              [code more] (split-with (complement closing?) tail)
              text (str/join "\n" code)]
          (recur (rest more)
                 (conj acc (cond-> {:type "codeBlock"}
                             (seq lang) (assoc :attrs {:language lang})
                             (seq text) (assoc :content [{:type "text" :text text}])))))

        (re-matches heading-re line)
        (let [[_ hashes text] (re-matches heading-re line)
              content (inline text)]
          (recur tail (conj acc (cond-> {:type "heading" :attrs {:level (count hashes)}}
                                  (seq content) (assoc :content content)))))

        (re-matches rule-re line)
        (recur tail (conj acc {:type "rule"}))

        (str/starts-with? (str/triml line) ">")
        (let [[quoted more] (split-with #(str/starts-with? (str/triml %) ">") lines)
              inner (map #(str/replace (str/triml %) #"^> ?" "") quoted)]
          (recur more (conj acc {:type "blockquote" :content (blocks inner)})))

        (and (table-row? line) tail (re-matches table-sep-re (first tail)))
        (let [[rows more] (split-with table-row? lines)]
          (recur more (conj acc (table rows))))

        (re-matches item-re line)
        (let [[list-lines more] (take-list-lines lines)
              entries (list-entries list-lines)
              nodes (loop [i 0 nodes []]
                      (if (< i (count entries))
                        (let [[node i] (build-list entries i (:indent (nth entries i)))]
                          (recur i (conj nodes node)))
                        nodes))]
          (recur more (into acc nodes)))

        :else
        (let [[para more] (split-with #(not (or (blank? %) (block-start? %))) tail)]
          (recur more (conj acc (paragraph (str/join " " (map str/trim (cons line para)))))))))))

(defn markdown->adf
  "Markdown text as an ADF document."
  [text]
  (let [content (blocks (str/split-lines (str/replace (str text) "\r\n" "\n")))]
    {:type "doc" :version 1
     :content (if (seq content) content [{:type "paragraph"}])}))

;; ------------------------------------------------------------- ADF to text

(defn- mark-text [{:keys [text marks]}]
  (reduce (fn [s {:keys [type attrs]}]
            (case type
              "code" (str "`" s "`")
              "strong" (str "**" s "**")
              "em" (str "*" s "*")
              "strike" (str "~~" s "~~")
              "link" (if (= s (:href attrs)) s (str "[" s "](" (:href attrs) ")"))
              s))
          text
          ;; Render the link last, so it wraps the other marks as `[**x**](url)` does.
          (sort-by #(if (= "link" (:type %)) 1 0) marks)))

(defn- inline-text [nodes]
  (apply str (for [n (merge-text (map #(if (= "text" (:type %))
                                         (update % :marks (fn [ms] (some->> ms (sort-by :type) vec)))
                                         %)
                                      nodes))]
               (case (:type n)
                 "text" (mark-text n)
                 "hardBreak" "\n"
                 "mention" (str "@" (or (get-in n [:attrs :text]) (get-in n [:attrs :id])))
                 "emoji" (or (get-in n [:attrs :text]) (get-in n [:attrs :shortName]) "")
                 "inlineCard" (str (get-in n [:attrs :url]))
                 (or (some-> (:text n) str) "")))))

(declare block-text)

(defn- list-text [{:keys [type content attrs]} indent]
  (str/join "\n"
            (map-indexed
             (fn [i item]
               (let [marker (if (= "orderedList" type) (str (+ i (or (:order attrs) 1)) ". ") "- ")
                     pad (apply str (repeat indent " "))
                     [first-block & more] (:content item)]
                 (str pad marker (if (= "paragraph" (:type first-block))
                                   (inline-text (:content first-block))
                                   (block-text first-block (+ indent (count marker))))
                      (apply str (for [b more]
                                   (str "\n" (if (#{"bulletList" "orderedList"} (:type b))
                                               (list-text b (+ indent (count marker)))
                                               (block-text b (+ indent (count marker))))))))))
             content)))

(defn- block-text [{:keys [type content attrs] :as node} indent]
  (case type
    "paragraph" (inline-text content)
    "heading" (str (apply str (repeat (or (:level attrs) 1) "#")) " " (inline-text content))
    ("bulletList" "orderedList") (list-text node indent)
    "codeBlock" (str "```" (:language attrs) "\n" (inline-text content) "\n```")
    "rule" "---"
    "blockquote" (str/join "\n" (map #(str "> " %)
                                     (str/split-lines (str/join "\n\n" (map #(block-text % 0) content)))))
    "table" (str/join "\n"
                      (map-indexed
                       (fn [i row]
                         (let [cs (map (fn [c] (str/join " " (map #(block-text % 0) (:content c))))
                                       (:content row))
                               line (str "| " (str/join " | " cs) " |")]
                           (if (zero? i)
                             (str line "\n|" (str/join "|" (repeat (count cs) "---")) "|")
                             line)))
                       content))
    ("panel" "expand" "nestedExpand" "layoutSection" "layoutColumn")
    (str/join "\n\n" (map #(block-text % indent) content))
    ("mediaSingle" "mediaGroup") "[media]"
    (inline-text content)))

(defn ->text
  "An ADF document as Markdown-like text: blocks apart by a blank line, marks as Markdown."
  [doc]
  (when (map? doc)
    (str/join "\n\n" (map #(block-text % 0) (:content doc)))))
