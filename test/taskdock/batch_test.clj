(ns taskdock.batch-test
  "End-to-end batch commands with local repositories and fake Codex and OpenCode workers."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.config :as config]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.worker :as worker]))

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

(defn- start [root agent & args]
  (apply command root "run" agent "--branch" "feature" "--items" "T1-T2" args))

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
        (is (= 1 (:exit (start root "codex" "--grant" "commit" "-q"))))
        (add! root "later" "--not-before" "2099-01-01" "--field" "Batch=later")
        (doseq [selection [["--items" "T3"] ["--where" "Batch=later"]]]
          (is (str/includes? (:err (apply draft "--grant" "commit" selection)) "T3 is not ready: not before 2099-01-01")))
        (is (nil? (latest root)))))))

(deftest opencode-preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "opencode" "--branch" "feature"
                          "--grant" "commit" "--items" "T1-T2" %&)
            result (draft "--json")]
        (is (zero? (:exit result)) result)
        (is (= {:agent "opencode" :items ["T1" "T2"]}
               (select-keys (json/parse-string (:out result) true) [:agent :items])))
        (is (str/includes? (:err (draft "--reasoning" "high")) "--reasoning"))
        (is (str/includes? (:err (start root "opencode" "--grant" "commit" "--reasoning" "high")) "--reasoning"))
        (is (= 1 (:exit (start root "unknown" "--grant" "commit"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest pause-resume
  (when (fs/which "git")
    (doseq [agent ["codex" "opencode"]]
      (tu/with-isolated-config
        (let [root (setup!)
              workers (atom [])]
          (with-redefs [worker/run
                        (fn [{:keys [id by] :as batch} prompt]
                          (is (= agent (:agent batch)))
                          (is (str/starts-with? by (str agent "-")))
                          (swap! workers conj by)
                          (is (str/includes? prompt "Granted:** commit ("))
                          (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
                          (when (= 1 (count @workers))
                            (is (zero? (:exit (command root "stop" id)))))
                          (ready))]
            (let [r (start root agent "--grant" "commit")
                  {:keys [status id index]} (latest root)]
              (is (zero? (:exit r)) r)
              (is (= agent (:agent (latest root))))
              (is (= ["paused" 1] [status index]))
              (is (= 1 (count @workers)))
              (git "checkout" "-qb" "wrong")
              (is (str/includes? (:err (command root "resume" id)) "expected checked-out branch feature"))
              (is (= 1 (count @workers)))
              (git "checkout" "-q" "feature")
              (is (zero? (:exit (command root "resume" id))))
              (is (= "done" (:status (latest root))))
              (is (= 2 (count (set @workers))))
              (is (= 1 (:exit (command root "resume" id))))
              (is (= 2 (count @workers))))))))))

(deftest failed-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            attempts (atom 0)]
        (with-redefs [worker/run (fn [_ _] (swap! attempts inc) "READY 123 wrong")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit"))))
          (is (= 1 @attempts))
          (is (= "failed" (:status (latest root))))
          (is (fs/exists? (fs/path root "open" "T2.md")))
          (is (fs/exists? (fs/path root "in-progress" "T1.md"))))
        (with-redefs [worker/run (fn [_ _] (ready))]
          (let [r (command root "resume" (:id (latest root)))]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))))))))

(deftest retry-after-commit
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            checkpoint (git "rev-parse" "HEAD")
            prompts (atom [])]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "-qm" "partial" "--allow-empty")
                                   "BLOCKED tests need a service")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
        (let [partial-sha (git "rev-parse" "HEAD")
              id (:id (latest root))]
          (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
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
        (with-redefs [worker/run (fn [_ _]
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
    (doseq [agent ["codex" "opencode"]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (tu/temp-dir)
              sessions (atom 0)]
          (git "init" "--bare" "-q" remote)
          (git "remote" "add" "origin" remote)
          (git "remote" "set-url" "--push" "origin" (str (fs/path remote "missing")))
          (with-redefs [worker/run (fn [batch prompt]
                                     (is (= agent (:agent batch)))
                                     (is (str/includes? prompt "Granted:** commit, push ("))
                                     (swap! sessions inc)
                                     (git "commit" "-qm" "change" "--allow-empty")
                                     (ready))]
            (let [r (start root agent "--grant" "commit" "--grant" "push")]
              (is (str/includes? (:err r) "git push failed") r)
              (is (= 1 @sessions))
              (is (= 0 (:index (latest root)))))
            (git "remote" "set-url" "--push" "origin" remote)
            (let [r (command root "resume" (:id (latest root)))]
              (is (zero? (:exit r)) r)
              (is (= 2 @sessions))
              (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))))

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
        (is (= message (worker/run {:agent "codex" :repo config/*cwd* :reasoning "high"} message)))))))

(defn- step [id text reason]
  (str/join "\n" (map json/generate-string
                      [{:type "step_start" :part {:messageID id}}
                       {:type "text" :part {:messageID id :text text}}
                       {:type "step_finish" :part {:messageID id :reason reason}}])))

(defn- fake-opencode [reply]
  (let [process p/process]
    (fn [opts & args]
      (if (= "git" (first args))
        (apply process opts args)
        (do
          (is (= ["opencode" "run" "--standalone" "--format" "json"] args))
          (is (= config/*cwd* (:dir opts)))
          (let [[out exit] (reply (:in opts))]
            (process (assoc opts :extra-env {"EVENTS" out}) "bb" "-e"
                     "(slurp *in*) (println (System/getenv \"EVENTS\"))
                      (when (= \"1\" (first *command-line-args*))
                        (throw (ex-info \"failed\" {:babashka/exit 1})))" (str exit))))))))

(deftest opencode-command
  (tu/with-isolated-config
    (let [batch {:agent "opencode" :repo config/*cwd*}
          answer "READY 123 verified"
          success (step "last" answer "stop")]
      (doseq [[out exit] [[success 1]
                          [(str success "\n{\"type\":\"error\"}") 0]
                          [(str success "\ninvalid") 0]
                          [(step "first" answer "tool-calls") 0]
                          [(step "last" answer "length") 0]
                          [(str success "\n{\"type\":\"step_start\"}") 0]
                          ["" 0]]]
        (with-redefs [p/process (fake-opencode (constantly [out exit]))]
          (is (thrown-with-msg? Exception #"opencode run failed" (worker/run batch "test"))))))))

(deftest opencode-failure-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            reply (fn [prompt]
                    (swap! calls conj prompt)
                    [(str (step "progress" (ready) "tool-calls") "\n"
                          (json/generate-string {:type "tool_use" :part {:output (ready)}}) "\n"
                          (step "final" (if (= 1 (count @calls)) "BLOCKED tests failed" (ready)) "stop")) 0])]
        (with-redefs [p/process (fake-opencode reply)]
          (is (= 1 (:exit (start root "opencode" "--grant" "commit"))))
          (let [{:keys [id by status]} (latest root)]
            (is (= "failed" status))
            (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
            (is (fs/exists? (fs/path root "open" "T2.md")))
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r))
            (is (= "done" (:status (latest root))))
            (is (= 3 (count @calls)))
            (is (every? #(str/starts-with? % (str "Handle only T1 as " by)) (take 2 @calls)))
            (is (str/starts-with? (last @calls) "Handle only T2 as opencode-"))))))))

(deftest dirty-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (with-redefs [worker/run (fn [_ _]
                                   (spit (str (fs/path config/*cwd* "untracked")) "unfinished")
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit")]
            (is (str/includes? (:err r) "working tree has changes") r)
            (is (= 0 (:index (latest root))))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))
