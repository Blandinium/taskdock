(ns taskdock.batch-test-util
  "Shared Git, workspace, checkpoint, and fake-worker fixtures for batch test namespaces."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [taskdock.config :as config]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]))

(defn check-git-guidance
  "Check the metadata instructions shared by all repository worker attempts."
  [prompt]
  (is (str/includes? prompt "Do not read the .git file or directory directly"))
  (is (str/includes? prompt "git status"))
  (is (str/includes? prompt "git rev-parse")))

(defn git [& args]
  (str/trim (:out (apply p/shell {:dir config/*cwd* :out :string} "git" args))))

(defn git-init! []
  (git "init" "-q")
  (git "config" "user.name" "alice")
  (git "config" "user.email" "alice@example.com")
  (git "config" "commit.gpgsign" "false")
  (git "checkout" "-q" "-b" "feature")
  (git "commit" "--allow-empty" "-qm" "initial"))

(defn setup! []
  (git-init!)
  (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})]
    (add! root "first" "--resources" "repo" "--field" "Batch=test")
    (add! root "second" "--resources" "repo" "--field" "Batch=test" "--waits-on" "T1")
    root))

(defn command [root & args]
  (apply run-cli "agent" "--root" root args))

(defn start [root agent & args]
  (apply command root "run" agent "--branch" "feature" "--items" "T1-T2" args))

(defn latest [root]
  (first (json/parse-string (:out (command root "runs" "--json")) true)))

(defn newest [root]
  (last (json/parse-string (:out (command root "runs" "--json")) true)))

(defn finished-count [run]
  (get-in run [:counts :finished]))

(defn item-by [run item-id]
  (get-in run [:items (keyword item-id) :execution :by]))

(defn report [root id]
  (let [r (command root "report" id "--json" "-q")]
    (is (zero? (:exit r)) r)
    (json/parse-string (:out r) true)))

(defn resume-draft
  "Read a preview and check the isolated workspace and runner state for writes,
  including hidden queue entries, locks, stop requests and ticket note drafts."
  [root id & flags]
  (let [snapshot #(into {} (for [dir [root (config/state-dir)]
                                 path (fs/glob dir "**" {:hidden true})
                                 :when (not= ".git" (str (fs/file-name path)))]
                             [path [(fs/last-modified-time path)
                                    (when (fs/regular-file? path) (slurp (str path)))]]))
        before (snapshot)
        r (with-redefs [worker/run (fn [& _] (is false "draft launched a worker"))]
            (apply command root "resume" "draft" id "--json" flags))]
    (is (zero? (:exit r)) r)
    (is (= before (snapshot)) "draft must leave local state untouched")
    (json/parse-string (:out r) true)))

(defn ready []
  (str "READY " (git "rev-parse" "HEAD") " verified"))

(defn failing-origin! []
  ;; Allow ls-remote on the actual destination, failing only the push.
  (let [remote (tu/temp-dir)]
    (git "init" "--bare" "-q" remote)
    (git "remote" "add" "origin" remote)
    (git "config" "remote.origin.receivepack" "missing-receive-pack")
    remote))

(defn write! [file text]
  (let [path (fs/path config/*cwd* file)]
    (fs/create-dirs (fs/parent path))
    (spit (str path) text)))

(defn content [file] (slurp (str (fs/path config/*cwd* file))))

(defn bare-origin! []
  (let [remote (tu/temp-dir)]
    (git "init" "--bare" "-q" remote)
    (git "remote" "add" "origin" remote)
    remote))

(defn interrupt!
  "Start a run whose first worker edits the checkout and is then killed with the runner:
  the checkpoint still says running, and nothing was committed. Returns the run id."
  [root grants edit!]
  (let [path #(str (fs/path (config/state-dir) "runs" (str % ".edn")))
        snapshot (atom nil)]
    (with-redefs [worker/run (fn [{:keys [id on-start]} _]
                               (when on-start
                                 (on-start {:pid (u/pid) :start "1970-01-01T00:00:00Z"
                                            :host (u/hostname) :pid-ns (u/pid-namespace)}))
                               (edit!)
                               (reset! snapshot (slurp (path id)))
                               (u/fail! 1 "killed"))]
      (is (= 1 (:exit (start root "codex" "--grant" grants)))))
    (let [id (:id (latest root))]
      (spit (path id) @snapshot)
      id)))

(defn tracked-files! []
  (write! "staged.txt" "old")
  (write! "unstaged.txt" "old")
  (git "add" "staged.txt" "unstaged.txt")
  (git "commit" "-qm" "files"))

(defn partial-work! []
  (write! "staged.txt" "new")
  (git "add" "staged.txt")
  (write! "unstaged.txt" "new")
  (write! "assets/my scene.bin" "\u0000\u0001binary"))

(def partial-paths ["staged.txt" "unstaged.txt" "assets/my scene.bin"])

(defn path-in-dir? [p dir-name]
  (boolean (some #{dir-name} (map str (fs/components p)))))

(defn set-done-at! [root done-at]
  (let [cfile (str (fs/path root "config.edn"))]
    (spit cfile (pr-str (assoc (config/read-edn-file cfile) :done-at done-at)))))

(defn init-git-repo!
  "Initialize a fresh Git repository at dir on branch (default \"feature\") with one commit."
  ([dir] (init-git-repo! dir "feature"))
  ([dir branch]
   (fs/create-dirs dir)
   (let [g (fn [& args]
             (str/trim (:out (apply p/shell {:dir (str dir) :out :string} "git" args))))]
     (g "init" "-q")
     (g "config" "user.name" "alice")
     (g "config" "user.email" "alice@example.com")
     (g "config" "commit.gpgsign" "false")
     (g "checkout" "-q" "-b" branch)
     (g "commit" "--allow-empty" "-qm" "initial")
     (str (fs/canonicalize dir)))))

(defn git-in [dir & args]
  (str/trim (:out (apply p/shell {:dir (str dir) :out :string} "git" args))))

(defn ready-in [dir]
  (str "READY " (git-in dir "rev-parse" "HEAD") " verified"))

(defn clone-remote!
  "Clone an existing bare remote into clone-dir and configure git user identity."
  [remote-dir clone-dir]
  (git-in (fs/parent clone-dir) "clone" "-q" (str remote-dir) (str clone-dir))
  (git-in clone-dir "config" "user.name" "alice")
  (git-in clone-dir "config" "user.email" "alice@example.com")
  (git-in clone-dir "config" "commit.gpgsign" "false")
  (str (fs/canonicalize clone-dir)))

(defn init-bare-and-clone!
  "Create a bare remote with initial branch `default-branch`, clone it to `clone-dir`, and
  configure git user identity + origin/HEAD."
  ([remote-dir clone-dir] (init-bare-and-clone! remote-dir clone-dir "main"))
  ([remote-dir clone-dir default-branch]
   (fs/create-dirs remote-dir)
   (git-in remote-dir "init" "--bare" "-q")
   (git-in remote-dir "symbolic-ref" "HEAD" (str "refs/heads/" default-branch))
   (let [seed (tu/temp-dir)]
     (git-in seed "init" "-q")
     (git-in seed "config" "user.name" "alice")
     (git-in seed "config" "user.email" "alice@example.com")
     (git-in seed "config" "commit.gpgsign" "false")
     (git-in seed "checkout" "-q" "-b" default-branch)
     (spit (str (fs/path seed "README.md")) "init\n")
     (git-in seed "add" "README.md")
     (git-in seed "commit" "-qm" "initial")
     (git-in seed "remote" "add" "origin" (str remote-dir))
     (git-in seed "push" "-q" "origin" default-branch))
   (clone-remote! remote-dir clone-dir)))
