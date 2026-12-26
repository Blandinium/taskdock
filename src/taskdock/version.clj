(ns taskdock.version
  "The version in use, for bug reports: `taskdock --version` and the first line of `doctor`.

  taskdock runs from a git checkout and has no release numbers, so its version is the commit of
  the checkout that holds this source file, wherever the command runs. Only those two commands
  read git; every other command stays as fast as it was."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.repos :as repos]))

;; *file* is only bound while the namespace loads, so keep it for later.
(def ^:private this-file *file*)

(defn- source-root
  "The checkout that holds the running source: src/taskdock/version.clj -> <repo>. Symlinks are
  resolved, as in bin/taskdock. nil when the source is not a plain file (a jar)."
  []
  (try (-> this-file fs/real-path fs/parent fs/parent fs/parent)
       (catch Exception _ nil)))

;; A git hook sets these for the repository it runs in. Left in place, they would make git mix
;; that repository into the answer about this checkout. --git-dir and --work-tree override
;; GIT_DIR and GIT_WORK_TREE.
(def ^:private hook-env #{"GIT_INDEX_FILE" "GIT_OBJECT_DIRECTORY" "GIT_COMMON_DIR"})

(defn- git-out
  "The trimmed output of a git command about the checkout at root, or nil when it fails or is not
  finished by the deadline."
  [root deadline & args]
  (let [{:keys [exit out]}
        (apply repos/run-git deadline {:env (into {} (remove (comp hook-env key)) (System/getenv))}
               ;; The explicit --git-dir stops git from searching the parent folders: a copy of
               ;; taskdock without git data may lie inside some other repository. It may name a
               ;; file, as `.git` is in a git worktree.
               "-C" (str root) (str "--git-dir=" (fs/path root ".git")) (str "--work-tree=" root)
               ;; No refresh of the index on disk: these commands only read.
               "--no-optional-locks" args)]
    (when (= 0 exit) (str/trim out))))

(defn info
  "The version of the checkout at root (default: the one that holds the running source), as
  {:commit short-sha :date commit-date :modified changed-tracked-files? :babashka version}.
  :commit and :date are nil without git data: no git program, or a copy that is no checkout.
  :modified is nil when git could not tell. Never throws."
  ([] (info (source-root)))
  ([root]
   (merge
    {:commit nil :date nil :modified nil :babashka (System/getProperty "babashka.version")}
    (try
      (when (and root (fs/exists? (fs/path root ".git")))
        (let [end (repos/deadline)
              ;; log.showSignature would print a signature check before the line.
              head (git-out root end "-c" "log.showSignature=false"
                            "show" "-s" "--date=short" "--format=%h %cd" "HEAD")
              [_ commit date] (re-matches #"(\S+) (\S+)" (or head ""))]
          (when commit
            ;; Untracked files do not count: taskdock's own code only loads one after a change to
            ;; a tracked file.
            (let [changes (git-out root end "status" "--porcelain" "--untracked-files=no")]
              {:commit commit :date date :modified (when changes (not= "" changes))}))))
      ;; A missing git program throws.
      (catch Exception _ nil)))))

(defn line
  "The version info as one line: `taskdock e5a7876 (2026-12-22), babashka 1.13.232`."
  [{:keys [commit date modified babashka]}]
  (str "taskdock "
       (if commit
         (str commit " (" date
              (case modified true ", uncommitted changes" false "" ", changes not checked") ")")
         "unknown")
       ", babashka " babashka))

(defn version
  "`taskdock --version`."
  [_ctx]
  (let [v (info)]
    {:text (line v) :data v}))
