(ns taskdock.repos
  "Repo resources: git checkouts found under :git-repos-under (see `config/repo-dirs`).

  Two rules set them apart from other resources:
  - `session end` keeps a repo lock while its item is still in progress for the session
    (taskdock.commands/session-end), because the clone may hold uncommitted changes.
  - Freeing a repo lock runs `git status` in it and prints a reminder when the clone is not fit
    to hand over. Only a reminder: formatters leave unrelated changes, so refusing would
    misfire. git is optional: if it is missing or fails, the check is skipped without a word.

  Changed tracked files always give a reminder. Untracked files only do when they are new:
  many clones hold old ones that belong to nobody here, and a reminder on every release would
  teach agents to ignore it, or to delete files that are not theirs. So taking a repo lock
  writes a snapshot of the untracked files to <locks>/.repo-status/<name>.edn, one file per
  repo, overwritten by the next take. It lives beside the lock and not in it, because a lock
  file is never changed after it is made."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

;; The git command. Tests bind it to a missing program to check that taskdock works without git.
(def ^:dynamic *git* "git")

(defn parse-status
  "The output of `git status --porcelain -z` -> {:tracked? changed tracked files?
  :untracked #{path}}. Entries are `XY path`, each ended by a NUL."
  [out]
  (loop [[e & more] (remove str/blank? (str/split (str out) #"\u0000"))
         r {:tracked? false :untracked #{}}]
    (cond
      (nil? e) r
      (str/starts-with? e "?? ") (recur more (update r :untracked conj (subs e 3)))
      ;; A rename or copy has its old path as an extra entry, without the XY prefix. Skip it:
      ;; it could look like anything.
      (re-find #"^(?:[RC].|.[RC]) " e) (recur (rest more) (assoc r :tracked? true))
      :else (recur more (assoc r :tracked? true)))))

(defn status
  "The state of the checkout at dir (see `parse-status`), or nil when git is missing or fails:
  no locking behaviour depends on this answer."
  [dir]
  (try
    ;; --untracked-files=all: by default git shows an untracked folder as one line, which would
    ;; hide a new file in an old untracked folder. -z: paths come unquoted.
    (let [r (p/shell {:out :string :err :string :continue true} *git* "-C" (str dir)
                     "status" "--porcelain" "-z" "--untracked-files=all")]
      (when (zero? (:exit r)) (parse-status (:out r))))
    ;; A missing git program throws here, before any exit code.
    (catch Exception _ nil)))

;; ------------------------------------------------------------- snapshots

(defn snapshot-path
  "The snapshot file of repo n. The folder starts with a dot, so it is never taken for a lock."
  [locks-dir n]
  (fs/path locks-dir ".repo-status" (str n ".edn")))

(defn snapshot!
  "Just after taking the locks names: record the untracked files of each repo among them. take is
  the take id in the lock files; it ties a snapshot to that one acquisition. Never throws: the
  locks are held by now, and a missing snapshot only makes the reminder less precise."
  [locks-dir dirs names take]
  (doseq [n names
          :let [d (get dirs n)
                s (when d (status d))]
          :when s]
    (try (fsx/atomic-write! (snapshot-path locks-dir n)
                            (pr-str {:take take :untracked (vec (sort (:untracked s)))}))
         (catch Exception _ nil))))

(defn- read-snapshot
  "The untracked files recorded when lock l was taken, as a set. nil when there is no snapshot,
  or only one left by another acquisition."
  [locks-dir l]
  (try (let [s (some-> (fsx/read-text (snapshot-path locks-dir (:name l))) edn/read-string)]
         (when (and (:take l) (= (:take l) (:take s)))
           (set (:untracked s))))
       (catch Exception _ nil)))

;; ------------------------------------------------------------- reminders

(defn reminder
  "The reminder line for a repo with changed tracked files."
  [n]
  (str n ": uncommitted changes; commit or revert them before another session uses it"))

(defn- count-files [files adjective]
  (str (count files) " " adjective (if (= 1 (count files)) " file" " files")))

(defn new-files-reminder
  "The reminder line for untracked files that were not there when the lock was taken. Names the
  first three, so the agent can tell which are its own."
  [n files]
  (let [shown (take 3 (sort files))
        left (- (count files) (count shown))]
    (str n ": " (count-files files "new untracked") " ("
         ;; A file name may hold a line break; the reminder stays one line.
         (str/join ", " (map #(str/replace % #"\p{Cntrl}" "?") shown))
         (when (pos? left) (str " and " left " more"))
         "); commit or remove what you added before another session uses it")))

(defn unknown-files-line
  "The line for untracked files when no snapshot says which are new. It asks for nothing: they
  may belong to someone else."
  [n files]
  (str n ": " (count-files files "untracked") "; not known if new since the lock was taken"))

(defn check
  "What to say about each repo among locks (bodies from `lock/read-lock`), as {name [line]}.
  Call it before the locks are freed: afterwards the next session may already be changing the
  clone, or have replaced the snapshot. dirs is {name path}, from `config/repo-dirs`."
  [locks-dir dirs locks]
  (into {}
        (for [l locks
              :let [n (:name l)
                    d (get dirs n)
                    s (when d (status d))]
              :when s
              :let [old (read-snapshot locks-dir l)
                    files (remove (or old #{}) (:untracked s))]]
          [n (cond-> []
               (:tracked? s) (conj (reminder n))
               (seq files) (conj (if old (new-files-reminder n files) (unknown-files-line n files))))])))

(defn remind!
  "After freeing the locks names: print on stderr what `check` found for them. A lock that was
  not freed after all is left out."
  [found names]
  (doseq [n names, line (get found n)]
    (u/warn! line)))
