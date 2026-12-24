(ns taskdock.githost.diff
  "Resolve old and new file coordinates against the lines in a unified diff."
  (:require [clojure.string :as str]
            [taskdock.util :as u]))

(defn- hunk-lines
  "Index text lines by their old and new coordinates, ignoring file headers and EOF markers."
  [patch]
  ;; old and new are nil outside a hunk. Hosts send one file's patch, starting at its first
  ;; @@ header; a row that fits none of the hunk prefixes ends the hunk, so text between hunks
  ;; never gets coordinates. "\ No newline at end of file" follows a line but is not one, so it
  ;; moves neither counter.
  (loop [[row & more] (str/split-lines (or patch "")), old nil, new nil, lines []]
    (if row
      (if-let [[_ a b] (re-find #"^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@" row)]
        (recur more (parse-long a) (parse-long b) lines)
        (if (and old new)
          (case (first row)
            \+ (recur more old (inc new) (conj lines {:line new :row row}))
            \- (recur more (inc old) new (conj lines {:old-line old :row row}))
            \space (recur more (inc old) (inc new) (conj lines {:old-line old :line new :row row}))
            \\ (recur more old new lines)
            (recur more nil nil lines))
          (recur more nil nil lines)))
      lines)))

(defn location
  "Describe the input path and side(s) for drafts and errors."
  [{:keys [file line old-line]}]
  (str file ":" (when line (str "new " line))
       (when (and line old-line) ", ") (when old-line (str "old " old-line))))

(defn resolve-lines
  "Find each pin and its code, filling in the old coordinate for context lines.
  clean-code scrubs host secrets and terminal controls from the preview."
  [files comments clean-code]
  ;; A review often puts several comments in one file: parse each patch once.
  (let [lines (memoize hunk-lines)]
    (mapv (fn [{:keys [file line old-line] :as comment}]
            (or (some (fn [{:keys [old-path new-path patch]}]
                        ;; A deleted line exists only under the old name, which differs from
                        ;; the new one when the file was renamed.
                        (when (= file (if line new-path old-path))
                          (when-let [pin (some (fn [pin]
                                                 (when (if line
                                                         (and (= line (:line pin))
                                                              (or (nil? old-line) (= old-line (:old-line pin))))
                                                         (= old-line (:old-line pin)))
                                                   pin))
                                               (lines patch))]
                            ;; An unchanged line has both coordinates. A pin with only old_line
                            ;; reads as a deleted line to GitLab, so ask for --line, which
                            ;; fills in both.
                            (when (and (nil? line) (:line pin))
                              (u/fail! u/exit-error
                                       (str (location comment) " is a context line; use --line " (:line pin)
                                            " with --file " new-path)))
                            ;; Strip only the diff marker, preserving indentation and blank lines.
                            (merge comment (dissoc pin :row)
                                   {:old-path old-path :new-path new-path
                                    :code (clean-code (subs (:row pin) 1))}))))
                      files)
                (u/fail! u/exit-error (str (location comment) " is outside the available diff"))))
          comments)))
