(ns taskdock.batch.skills
  "Resolve an operator's external skill root and check it across worker attempts.
  Only its canonical path and a content fingerprint belong in a run."
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [taskdock.batch.git :as git]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as store]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]
            [taskdock.worker :as worker])
  (:import [java.io OutputStream]
           [java.security DigestInputStream MessageDigest]))

(defn resolve-dir!
  "Resolve config relative to the workspace and a CLI override relative to the caller."
  [ws opts pool]
  (when-some [raw (get opts :skills-dir (get-in ws [:config :agent :skills-dir]))]
    (policy/check! (and (string? raw) (not (str/blank? raw)) (not (re-find #"[\p{Cntrl}]" raw)))
                   "--skills-dir requires a single-line path")
    (let [base (if (contains? opts :skills-dir) (or config/*cwd* (fs/cwd)) (:root ws))
          ;; Resolve links before ".." so the CLI and the worker see the same folder.
          dir (try (let [p (fs/path (fsx/expand-home raw))]
                     (str (fs/real-path (if (fs/absolute? p) p (fs/path base p)))))
                   (catch Exception _ nil))]
      (policy/check! (and dir (fs/directory? dir) (not (re-find #"[\p{Cntrl}]" dir)))
                     "--skills-dir must be an existing directory")
      (doseq [agent pool] (worker/validate-skills! agent dir []))
      (let [skills (fs/path dir ".agents" "skills")]
        (policy/check! (and (fs/directory? skills)
                            (some #(fs/regular-file? (fs/path % "SKILL.md")) (fs/list-dir skills)))
                       "--skills-dir must contain .agents/skills/<name>/SKILL.md"))
      dir)))

(defn- file-digest [path]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (with-open [in (DigestInputStream. (io/input-stream (fs/file path)) digest)]
      (.transferTo in (OutputStream/nullOutputStream)))
    (.encodeToString (java.util.Base64/getEncoder) (.digest digest))))

(defn- entry [path]
  ;; Don't follow links out of the trusted tree, or open special files such as pipes.
  (when (fs/sym-link? path) (u/fail! u/exit-error "unexpected link"))
  [(str (fs/file-name path))
   (when-not (u/windows?) (sort (map str (fs/posix-file-permissions path))))
   (cond
     (= ".git" (str (fs/file-name path)))
     (git/git (fs/parent path) "status" "--porcelain=v2" "--branch" "--untracked-files=no")
     (fs/directory? path) (mapv entry (sort (fs/list-dir path)))
     (fs/regular-file? path) (file-digest path)
     :else (u/fail! u/exit-error "unexpected file type"))])

(defn- fingerprint [dir]
  ;; Status alone misses ignored files and successive edits to an already
  ;; dirty file. Use Git only for its own metadata (HEAD, branch and index).
  (try
    (when (= dir (str (fs/real-path dir)))
      (git/with-local-reads #(u/text-digest (pr-str (entry (fs/path dir))))))
    (catch Exception _ nil)))

(defn validate-roots!
  "Recheck writable roots on resume too. An existing ancestor may now be a link."
  [ws pool {dir :skills-dir :keys [worktree-dir items]}]
  (let [checkouts (mapcat #(or (:reviews %) [%]) (vals items))
        roots (remove nil? (concat [(store/folder) worktree-dir] (mapcat (juxt :repo :worktree) checkouts)))]
    (doseq [agent pool]
      (worker/validate-skills! agent dir roots))
    (doseq [path (map git/canonicalize-existing-prefix roots)]
      (policy/check! (not (or (fs/starts-with? path dir) (fs/starts-with? dir path)))
                     "--skills-dir must be separate from checkouts, worktrees and run storage"))
    (doseq [path [(:root ws) (:locks-dir ws)]]
      (policy/check! (not (fs/starts-with? (git/canonicalize-existing-prefix path) dir))
                     "--skills-dir cannot contain the workspace or locks"))))

(defn plan!
  "Validate placement and save a fingerprint before any worker can change the folder."
  [ws pool {dir :skills-dir :as plan}]
  (when dir
    (validate-roots! ws pool plan)
    (let [digest (fingerprint dir)]
      (policy/check! digest "cannot verify --skills-dir. Use readable files and directories without symlinks")
      {:skills-dir dir :skills-digest digest})))

(defn check!
  "Fail closed on a changed or inaccessible skill tree. Never restore user files."
  [{:keys [skills-dir skills-digest]}]
  (when skills-dir
    (when-not (and skills-digest (= skills-digest (fingerprint skills-dir)))
      (let [message "skills directory changed or cannot be verified. Inspect it before retrying"]
        (u/fail! u/exit-error message {::worker/failure message})))))
