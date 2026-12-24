(ns taskdock.batch-test
  "End-to-end batch commands with local repositories and a substitute for Codex."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.batch :as batch]
            [taskdock.config :as config]
            [taskdock.test-util :as tu :refer [run-cli add!]]))

(defn- git [& args]
  (str/trim (:out (apply p/shell {:dir config/*cwd* :out :string} "git" args))))

(defn- setup! []
  (git "init" "-q")
  (git "config" "user.name" "alice")
  (git "config" "user.email" "alice@example.com")
  (git "config" "commit.gpgsign" "false")
  (git "checkout" "-q" "-b" "feature")
  (git "commit" "--allow-empty" "-qm" "initial")
  (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})]
    (add! root "first" "--resources" "repo" "--field" "Batch=test")
    (add! root "second" "--resources" "repo" "--field" "Batch=test" "--waits-on" "T1")
    root))

(defn- command [root & args]
  (apply run-cli "agent" "--root" root args))

(defn- start [root & args]
  (apply command root "run" "codex" "--branch" "feature" "--items" "T1-T2" args))

(defn- latest [root]
  (first (json/parse-string (:out (command root "runs" "--json")) true)))

(defn- ready []
  (str "READY " (git "rev-parse" "HEAD") " verified"))

(deftest preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "codex" "--branch" "feature" %&)
            r (draft "--grant" "commit,push" "--where" "Batch=test" "--no-mr" "--reasoning" "high" "--json")]
        (is (= 0 (:exit r)) r)
        (is (= ["T1" "T2"] (:items (json/parse-string (:out r) true))))
        (is (nil? (latest root)))
        (is (= 1 (:exit (draft "--grant" "commit" "--items" "T2,T1"))))
        (is (= 1 (:exit (draft "--grant" "commit" "--items" "T1,T3"))))
        (is (= 1 (:exit (draft "--grant" "push" "--items" "T1"))))
        (is (= 1 (:exit (draft "--grant" "commit,deploy" "--items" "T1"))))
        (is (= 1 (:exit (start root "--grant" "commit" "-q"))))
        (add! root "later" "--not-before" "2099-01-01" "--field" "Batch=later")
        (doseq [selection [["--items" "T3"] ["--where" "Batch=later"]]]
          (is (str/includes? (:err (apply draft "--grant" "commit" selection)) "T3 is not ready: not before 2099-01-01")))
        (is (nil? (latest root)))))))

(deftest pause-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            workers (atom [])]
        (with-redefs [batch/codex
                      (fn [{:keys [id by]} prompt]
                        (swap! workers conj by)
                        (is (str/includes? prompt "Granted:** commit ("))
                        (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
                        (when (= 1 (count @workers))
                          (is (zero? (:exit (command root "stop" id)))))
                        (ready))]
          (let [r (start root "--grant" "commit")
                {:keys [status id index]} (latest root)]
            (is (zero? (:exit r)) r)
            (is (= ["paused" 1] [status index]))
            (is (= 1 (count @workers)))
            (is (zero? (:exit (command root "resume" id))))
            (is (= "done" (:status (latest root))))
            (is (= 2 (count (set @workers))))
            (is (= 1 (:exit (command root "resume" id))))
            (is (= 2 (count @workers)))))))))

(deftest open-questions
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            workers (atom 0)
            edit! #(is (zero? (:exit (run-cli "edit" "--root" root "T2" "--needs" % "--by" "alice"))))
            run-id #(:id (latest root))]
        (edit! "Which API version?")
        (is (zero? (:exit (run-cli "answer" "--root" root "T2" "--text" "v2" "--by" "alice"))))
        (let [r (start root "--grant" "commit")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "taskdock edit T2 --needs \"None known\"")))
        (edit! "None known")
        (with-redefs [batch/codex (fn [_ _]
                                    (when (= 1 (swap! workers inc)) (edit! "Which port?"))
                                    (ready))]
          (let [r (start root "--grant" "commit")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "T2 has questions")))
          (is (= 1 @workers))
          (is (fs/exists? (fs/path root "open" "T2.md")) "not claimed")
          (is (= 1 (:exit (command root "resume" (run-id)))))
          (is (= 1 @workers))
          (edit! "None known")
          (is (zero? (:exit (command root "resume" (run-id)))))
          (is (= [2 "done"] [@workers (:status (latest root))])))))))

(deftest question-on-a-claimed-item
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            workers (atom 0)
            path (str (fs/path root "in-progress" "T1.md"))
            swap-text! #(spit path (str/replace (slurp path) %1 %2))]
        (with-redefs [batch/codex (fn [_ _] (swap! workers inc) "BLOCKED which port?")]
          (is (= 1 (:exit (start root "--grant" "commit"))))
          (let [{:keys [id]} (latest root)]
            (swap-text! "None known" "Which port?")
            (let [r (command root "resume" id)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) (str "set the field to \"None known\" in " path))))
            (is (= 1 @workers) "the retry stops before the worker")
            (swap-text! "Which port?" "None known")
            (with-redefs [batch/codex (fn [_ _] (ready))]
              (is (zero? (:exit (command root "resume" id)))))))))))

(deftest failed-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            attempts (atom 0)]
        (with-redefs [batch/codex (fn [_ _] (swap! attempts inc) "READY 123 wrong")]
          (is (= 1 (:exit (start root "--grant" "commit"))))
          (is (= 1 @attempts))
          (is (= "failed" (:status (latest root))))
          (is (fs/exists? (fs/path root "open" "T2.md")))
          (is (fs/exists? (fs/path root "in-progress" "T1.md"))))
        (with-redefs [batch/codex (fn [_ _] (ready))]
          (let [r (command root "resume" (:id (latest root)))]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))))))))

(deftest retry-after-commit
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            checkpoint (git "rev-parse" "HEAD")
            prompts (atom [])]
        (with-redefs [batch/codex (fn [_ _]
                                    (git "commit" "-qm" "partial" "--allow-empty")
                                    "BLOCKED tests need a service")]
          (is (= 1 (:exit (start root "--grant" "commit")))))
        (let [partial-sha (git "rev-parse" "HEAD")
              id (:id (latest root))]
          (with-redefs [batch/codex (fn [_ prompt] (swap! prompts conj prompt) (ready))]
            ;; Commits that do not build on the checkpoint are still refused.
            (git "checkout" "-q" "--orphan" "other")
            (git "commit" "--allow-empty" "-qm" "unrelated")
            (git "branch" "-qf" "feature" "other")
            (git "checkout" "-q" "feature")
            (is (str/includes? (:err (command root "resume" id)) "local HEAD changed since checkpoint"))
            (is (empty? @prompts))
            (git "reset" "-q" "--hard" partial-sha)
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= [true false] (mapv #(str/includes? % (str "left commits after " checkpoint)) @prompts))))))))))

(deftest closed-by-hand-before-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (git "remote" "set-url" "--push" "origin" (str (fs/path remote "missing")))
        (with-redefs [batch/codex (fn [_ _]
                                    (git "commit" "-qm" "change" "--allow-empty")
                                    (ready))]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,push")))))
        (let [{:keys [id by]} (latest root)]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" by "T1" "--result" "closed by hand"))))
          (is (str/includes? (:err (command root "resume" id)) "git push failed"))
          (is (= 0 (:index (latest root))))
          (git "remote" "set-url" "--push" "origin" remote)
          (let [r (command root "resume" id)]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest retry-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            sessions (atom 0)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (git "remote" "set-url" "--push" "origin" (str (fs/path remote "missing")))
        (with-redefs [batch/codex (fn [_ prompt]
                                    (is (str/includes? prompt "Granted:** commit, push ("))
                                    (swap! sessions inc)
                                    (git "commit" "-qm" "change" "--allow-empty")
                                    (ready))]
          (let [r (start root "--grant" "commit" "--grant" "push")]
            (is (str/includes? (:err r) "git push failed") r)
            (is (= 1 @sessions))
            (is (= 0 (:index (latest root)))))
          (git "remote" "set-url" "--push" "origin" remote)
          (let [r (command root "resume" (:id (latest root)))]
            (is (zero? (:exit r)) r)
            (is (= 2 @sessions))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest codex-command
  (tu/with-isolated-config
    (let [process p/process
          message "Work on this item only.\nNo questions."]
      (with-redefs [p/process
                    (fn [opts & args]
                      (is (= ["codex" "exec" "--approve-for-me" "-c" "model_reasoning_effort=\"high\"" "-o"]
                             (take 6 args)))
                      (is (= "-" (last args)))
                      ;; Exercise stdin and the final-message file without starting Codex.
                      (process opts "bb" "-e" "(spit (first *command-line-args*) (slurp *in*))" (nth args 6)))]
        (is (= message (batch/codex {:repo config/*cwd* :reasoning "high"} message)))))))

(deftest dirty-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (with-redefs [batch/codex (fn [_ _]
                                    (spit (str (fs/path config/*cwd* "untracked")) "unfinished")
                                    (ready))]
          (let [r (start root "--grant" "commit")]
            (is (str/includes? (:err r) "working tree has changes") r)
            (is (= 0 (:index (latest root))))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))
