(ns taskdock.githost.diff
  "Display unified diffs and resolve old and new coordinates for line comments."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.util :as u]))

(defn ancestor!
  "Reject comparisons across a rebase, including a commit the host no longer has."
  [sha compare!]
  (let [result (try (compare!)
                    (catch Exception e (when-not (http/not-found? e) (throw e))))]
    (or result (u/fail! u/exit-error
                        (str sha " is unknown or no longer in the branch (rebased?); review the full diff")))))

(defn incomplete?
  "Check the host's changed-file count, including GitLab's capped counts."
  [expected files]
  (and (some? expected) (not= (str expected) (str (count files)))))

(def ^:private hunk-header #"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")

(defn- stats [patch]
  ;; Check hunk lengths too: a patch can stop mid-hunk without a truncation flag.
  (reduce
   (fn [s row]
     (if-let [[_ _ a _ b] (re-find hunk-header row)]
       (assoc s :old (parse-long (or a "1")) :new (parse-long (or b "1"))
              :cut (or (:cut s) (not= 0 (:old s) (:new s))))
       (case (first row)
         \+ (-> s (update :additions inc) (update :new dec))
         \- (-> s (update :deletions inc) (update :old dec))
         \space (-> s (update :old dec) (update :new dec))
         \\ s
         (assoc s :cut true))))
   {:old 0 :new 0 :additions 0 :deletions 0} (str/split-lines (or patch ""))))

(defn- display-path [path]
  ;; A filename must occupy one column, even when it contains a newline or
  ;; tab. Escape literal backslashes too so the displayed names stay distinct.
  (when path
    (str/replace path #"[\\\p{Cntrl}\p{Cf}\x80-\x9f\u2028\u2029]"
                 #(case %
                    "\\" "\\\\"
                    "\n" "\\n"
                    "\r" "\\r"
                    "\t" "\\t"
                    (http/escape-char %)))))

(defn- file-data [c {:keys [old-path new-path old-mode new-mode patch additions deletions omitted] :as file}]
  (let [{:keys [old new cut] :as counts} (stats patch)
        partial (or omitted cut (not= 0 old new) (str/blank? patch)
                    (and additions (not= additions (:additions counts)))
                    (and deletions (not= deletions (:deletions counts))))]
    (cond-> {:old-path (display-path (http/scrub c old-path)) :new-path (display-path (http/scrub c new-path))
             :status (:status file) :patch (http/visible-text c patch)
             :additions (or additions (when-not partial (:additions counts)))
             :deletions (or deletions (when-not partial (:deletions counts)))}
      (and old-mode new-mode (not= old-mode new-mode)) (assoc :old-mode old-mode :new-mode new-mode)
      partial (assoc :warning (or omitted "patch missing or incomplete (possibly binary or metadata only)")))))

(defn result
  "Keep host-wide warnings even when filtering the result to specific paths, and warn about
  each requested path that matches no file, so a typo does not look like an unchanged file."
  [c sha since files partial? {:keys [file stat]}]
  (let [paths (set file)
        selected (filter #(or (empty? paths) (paths (:old-path %)) (paths (:new-path %))) files)
        known (into #{} (mapcat (juxt :old-path :new-path)) files)
        rows (mapv #(file-data c %) selected)]
    {:sha sha :since since
     :warnings (into (if partial?
                       ["diff may be incomplete: the host limited the comparison or omitted files"]
                       [])
                     (map #(str "--file " (display-path (http/scrub c %)) " matches no file in this diff"))
                     (remove known (distinct file)))
     :files (if stat (mapv #(dissoc % :patch) rows) rows)}))

(defn merge-warning
  "Keep conflict resolutions visible in the full comparison. Like range-diff, skip
  merges in the commit list, and exclude commits already on the target."
  [result c commits source-ids]
  (if (some #(> (count (:parents %)) 1) commits)
    (let [source (set (source-ids))
          rows (for [{:keys [sha parents title]} commits
                     :when (and (source sha) (< (count parents) 2))]
                 {:sha sha :title (display-path (http/scrub c title))})]
      (-> result
          (update :warnings conj "range contains a merge; the diff may include changes from the target branch")
          (assoc :source-commits (vec rows))))
    result))

(defn render
  "Render file headers around host-provided hunks, or one count row per file."
  [{:keys [sha files warnings source-commits]} stat]
  (str/join "\n"
            (concat [sha] (map #(str "WARNING: " %) warnings)
                    (when source-commits
                      (cons (str "Non-merge commits in this range outside the target branch ("
                                 (count source-commits) ")")
                            (map #(str (:sha %) "  " (:title %)) source-commits)))
                    (for [{:keys [old-path new-path old-mode new-mode status additions deletions patch warning]} files]
                      (str (if stat
                             (str "+" (or additions "?") "  -" (or deletions "?") "  "
                                  (when (not= old-path new-path) (str old-path " => ")) new-path
                                  (when new-mode (str "  mode " old-mode " => " new-mode)))
                             (str "diff --git a/" old-path " b/" new-path
                                  (when new-mode
                                    (case status
                                      :added (str "\nnew file mode " new-mode)
                                      :removed (str "\ndeleted file mode " old-mode)
                                      (str "\nold mode " old-mode "\nnew mode " new-mode)))
                                  "\n--- " (if (= status :added) "/dev/null" (str "a/" old-path))
                                  "\n+++ " (if (= status :removed) "/dev/null" (str "b/" new-path))))
                           (when warning (str (if stat "  " "\n") "WARNING: " warning))
                           (when (seq patch) (str "\n" (str/replace patch #"\n$" ""))))))))

(defn- hunk-lines
  "Index text lines by their old and new coordinates, ignoring file headers and EOF markers."
  [patch]
  ;; old and new are nil outside a hunk. Hosts send one file's patch, starting at its first
  ;; @@ header; a row that fits none of the hunk prefixes ends the hunk, so text between hunks
  ;; never gets coordinates. "\ No newline at end of file" follows a line but is not one, so it
  ;; moves neither counter.
  (loop [[row & more] (str/split-lines (or patch "")), old nil, new nil, lines []]
    (if row
      (if-let [[_ a _ b] (re-find hunk-header row)]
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
  (str (display-path file) ":" (when line (str "new " line))
       (when (and line old-line) ", ") (when old-line (str "old " old-line))))

(defn resolve-lines
  "Find each pin and its code, filling in the old coordinate for context lines.
  clean-code scrubs host secrets and escapes terminal controls in the preview."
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
                                            " with --file " (display-path new-path))))
                            ;; Strip only the diff marker, preserving indentation and blank lines.
                            (merge comment (dissoc pin :row)
                                   {:old-path old-path :new-path new-path
                                    :code (clean-code (subs (:row pin) 1))}))))
                      files)
                (u/fail! u/exit-error (str (location comment) " is outside the available diff"))))
          comments)))
