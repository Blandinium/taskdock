(ns taskdock.repos
  "Repo resources: git checkouts found under :git-repos-under (see `config/repo-dirs`).

  Two rules set them apart from other resources:
  - `session end` keeps a repo lock while its item is still in progress for the session
    (taskdock.commands/session-end), because the clone may hold uncommitted changes.
  - Freeing a repo lock runs `git status --porcelain` in it and prints a reminder when it has
    uncommitted changes. Only a reminder: formatters leave unrelated changes, so refusing would
    misfire. git is optional: if it is missing or fails, the check is skipped without a word."
  (:require [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.util :as u]))

;; The git command. Tests bind it to a missing program to check that taskdock works without git.
(def ^:dynamic *git* "git")

(defn dirty?
  "true when the checkout at dir has uncommitted changes; false when it is clean, and also when
  git is missing or fails: no locking behaviour depends on this answer."
  [dir]
  (try
    (let [r (p/shell {:out :string :err :string :continue true} *git* "-C" (str dir) "status" "--porcelain")]
      (and (zero? (:exit r)) (not (str/blank? (:out r)))))
    ;; A missing git program throws here, before any exit code.
    (catch Exception _ false)))

(defn reminder
  "The reminder line for a dirty repo lock."
  [n]
  (str n ": uncommitted changes; commit or revert them before another session uses it"))

(defn remind!
  "After freeing the locks names: one reminder line on stderr for each repo among them with
  uncommitted changes. dirs is {name path}, from `config/repo-dirs`. Returns the names it
  reminded about."
  [dirs names]
  (vec (for [n names
             :let [d (get dirs n)]
             :when (and d (dirty? d))]
         (do (u/warn! (reminder n)) n))))
