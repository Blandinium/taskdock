(ns taskdock.batch-test
  "End-to-end batch commands with local repositories and fake Codex, Claude Code, Copilot, OpenCode and Antigravity workers."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch :as batch]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.githost.write :as mr-write]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

(defn- git [& args]
  (str/trim (:out (apply p/shell {:dir config/*cwd* :out :string} "git" args))))

(defn- git-init! []
  (git "init" "-q")
  (git "config" "user.name" "alice")
  (git "config" "user.email" "alice@example.com")
  (git "config" "commit.gpgsign" "false")
  (git "checkout" "-q" "-b" "feature")
  (git "commit" "--allow-empty" "-qm" "initial"))

(defn- setup! []
  (git-init!)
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

(defn- finished-count [run]
  (get-in run [:counts :finished]))

(defn- item-by [run item-id]
  (get-in run [:items (keyword item-id) :execution :by]))

(defn- report [root id]
  (let [r (command root "report" id "--json" "-q")]
    (is (zero? (:exit r)) r)
    (json/parse-string (:out r) true)))

(defn- ready []
  (str "READY " (git "rev-parse" "HEAD") " verified"))

(deftest preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "codex" "--branch" "feature" %&)
            r (draft "--grant" "commit,push" "--where" "Batch=test" "--no-mr" "--reasoning" "high" "--json")
            text (:out (draft "--grant" "commit,push" "--where" "Batch=test" "--no-mr" "--reasoning" "high"))]
        (is (= 0 (:exit r)) r)
        (is (= ["T1" "T2"] (:order (json/parse-string (:out r) true))))
        (is (str/includes? text "ITEM  MODE/CHECKOUT  LOCKS  GRANTS  BRANCH  BASE  MR  END-STATE  TITLE"))
        (is (str/includes? text "T1  shared-branch  repo  commit,push  feature  -  no  done  first"))
        (is (nil? (latest root)))
        (is (= 1 (:exit (draft "--grant" "commit" "--items" "T2,T1"))))
        (is (= 1 (:exit (draft "--grant" "commit" "--items" "T1,T3"))))
        (is (= 1 (:exit (draft "--grant" "push" "--items" "T1"))))
        (is (= 1 (:exit (draft "--grant" "commit,merge" "--items" "T1"))))
        (is (= 0 (:exit (draft "--grant" "commit,deploy" "--items" "T1"))))
        (is (= 1 (:exit (start root "codex" "--grant" "commit" "-q"))))
        (is (nil? (latest root)))))))

(deftest filtered-priority-order
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "codex" "--branch" "feature" "--grant" "commit" %&)
            priority #(is (zero? (:exit (run-cli "set" "--root" root %1 "priority" %2))))
            items #(:order (json/parse-string (:out (draft "--where" "Batch=test" "--json")) true))
            expected ["T3" "T10" "T1" "T4" "T2"]
            calls (atom [])]
        (priority "T2" "high")
        (is (= ["T1" "T2"] (items)))
        (doseq [n (range 3 11)]
          (add! root (str "item " n) "--field" (if (#{3 4 10} n) "Batch=test" "Batch=other")
                "--field" (if (= n 4) "priority=normal" "priority=high")))
        ;; T2 competes on priority only once T1, which it waits on, is placed.
        (is (= ["T3" "T10" "T1" "T2" "T4"] (items)))
        (priority "T2" "low")
        (is (= expected (items)))
        ;; A wait outside the batch still refuses it.
        (is (zero? (:exit (run-cli "depend" "--root" root "T4" "--on" "T5"))))
        (is (str/includes? (:err (draft "--where" "Batch=test")) "T4 needs T5 earlier in the batch"))
        (is (zero? (:exit (run-cli "depend" "--root" root "T4" "--off" "T5"))))
        (is (= ["T1" "T2" "T3"] (:order (json/parse-string (:out (draft "--items" "T1-T3" "--json")) true))))
        (with-redefs [worker/run (fn [{:keys [id item]} _]
                                   (swap! calls conj item)
                                   (when (= 1 (count @calls))
                                     (is (zero? (:exit (command root "stop" id)))))
                                   (ready))]
          (is (zero? (:exit (command root "run" "codex" "--branch" "feature" "--grant" "commit" "--where" "Batch=test"))))
          (is (= ["T3"] @calls))
          (priority "T2" "high")
          (is (zero? (:exit (command root "resume" (:id (latest root))))))
          (is (= expected @calls)))))))

(deftest deferred-selection
  (when (fs/which "git")
    (doseq [date ["2099-01-01" "2099-01-01T09:30:15"]]
      (tu/with-isolated-config
        (let [root (setup!)
              calls (atom 0)
              set-date #(is (zero? (:exit (run-cli "set" "--root" root %1 "not-before" %2))))
              draft #(apply command root "run" "draft" "codex" "--branch" "feature" "--grant" "commit" %&)
              filtered #(command root "run" "codex" "--branch" "feature" "--grant" "commit" "--where" "Batch=test")]
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
            (set-date "T1" date)
            (is (str/includes? (:err (filtered)) "T2 needs T1 earlier in the batch"))
            (set-date "T2" date)
            (doseq [r [(draft "--where" "Batch=test") (filtered)]]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "no items selected")))
            (set-date "T1" "2000-01-01")
            (doseq [r [(draft "--items" "T1-T2") (start root "codex" "--grant" "commit")]]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) (str "T2 is not ready: not before " date))))
            (is (zero? @calls))
            (is (nil? (latest root)))
            (is (= ["T1"] (:order (json/parse-string (:out (draft "--where" "Batch=test" "--json")) true))))
            (is (zero? (:exit (filtered))))
            (is (= 1 @calls))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))

(deftest postponed-during-run
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom 0)]
        (with-redefs [worker/run (fn [_ _]
                                   (when (= 1 (swap! calls inc))
                                     (is (zero? (:exit (run-cli "set" "--root" root "T2" "not-before" "2099-01-01")))))
                                   (ready))]
          (let [r (command root "run" "codex" "--branch" "feature" "--grant" "commit" "--where" "Batch=test")]
            (is (= u/exit-unavailable (:exit r)))
            (is (str/includes? (:err r) "T2 is not ready: not before 2099-01-01"))
            (is (= [1 "waiting" 1] [@calls (:status (latest root)) (finished-count (latest root))]))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))

(deftest copilot-preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "copilot" "--branch" "feature"
                          "--grant" "commit" "--items" "T1-T2" %&)
            result (draft "--json")]
        (is (zero? (:exit result)) result)
        (is (= {:agent "copilot" :order ["T1" "T2"]}
               (select-keys (json/parse-string (:out result) true) [:agent :order])))
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (doseq [r [(draft "--reasoning" "high")
                     (start root "copilot" "--grant" "commit" "--reasoning" "high")]]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "--reasoning is not supported for copilot"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest opencode-preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(apply command root "run" "draft" "opencode" "--branch" "feature"
                          "--grant" "commit" "--items" "T1-T2" %&)
            result (draft "--json")]
        (is (zero? (:exit result)) result)
        (is (= {:agent "opencode" :order ["T1" "T2"]}
               (select-keys (json/parse-string (:out result) true) [:agent :order])))
        (is (str/includes? (:err (draft "--reasoning" "high")) "--reasoning"))
        (is (str/includes? (:err (start root "opencode" "--grant" "commit" "--reasoning" "high")) "--reasoning"))
        (is (= 1 (:exit (start root "unknown" "--grant" "commit"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest claude-preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(command root "run" "draft" %1 "--branch" "feature" "--grant" "commit"
                            "--items" "T1-T2" "--json" "--reasoning" %2)
            result (draft "claude" "max")]
        (is (zero? (:exit result)) result)
        (is (= {:agent "claude" :order ["T1" "T2"] :reasoning "max"}
               (select-keys (json/parse-string (:out result) true) [:agent :order :reasoning])))
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (doseq [r [(draft "codex" "max")
                     (draft "claude" "extreme")
                     (start root "claude" "--grant" "commit" "--reasoning" "extreme")]]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "bad --reasoning"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest antigravity-preview
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            draft #(command root "run" "draft" "antigravity" "--branch" "feature" "--grant" "commit"
                            "--items" "T1-T2" "--json" "--reasoning" %)
            result (draft "max")]
        (is (zero? (:exit result)) result)
        (is (= {:agent "antigravity" :order ["T1" "T2"] :reasoning "max"}
               (select-keys (json/parse-string (:out result) true) [:agent :order :reasoning])))
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (doseq [r [(draft "extreme")
                     (start root "antigravity" "--grant" "commit" "--reasoning" "extreme")]]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "bad --reasoning"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest pause-resume
  (when (fs/which "git")
    (doseq [agent ["codex" "claude" "copilot" "opencode" "antigravity"]]
      (tu/with-isolated-config
        (let [root (setup!)
              claim cmd/claim
              workers (atom [])]
          (with-redefs [cmd/claim
                        (fn [{:keys [by] :as ctx}]
                          ;; The first claim could otherwise infer the agent from the id.
                          (is (= agent (:agent (session/read-session by))))
                          (claim ctx))
                        worker/run
                        (fn [{:keys [id by] :as batch} prompt]
                          (is (= agent (:agent batch)))
                          (is (str/starts-with? by (str agent "-")))
                          (let [r (run-cli "session" "list" "--root" root "--json")
                                rows (json/parse-string (:out r) true)
                                row (first (filter #(= by (:id %)) rows))]
                            (is (= [agent "live"] [(:agent row) (:state row)])))
                          (swap! workers conj by)
                          (is (str/includes? prompt "Granted:** commit ("))
                          (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
                          (when (= 1 (count @workers))
                            (is (zero? (:exit (command root "stop" id)))))
                          (ready))]
            (let [r (start root agent "--grant" "commit")
                  run (latest root)
                  {:keys [status id]} run]
              (is (zero? (:exit r)) r)
              (is (= agent (:agent run)))
              (is (= ["paused" 1] [status (finished-count run)]))
              (is (= ["done" "pending"] (mapv :outcome (:attempts (report root id)))))
              (is (= 1 (count @workers)))
              (git "checkout" "-qb" "wrong")
              (is (str/includes? (:err (command root "resume" id)) "expected checked-out branch feature"))
              (is (= 1 (count @workers)))
              (git "checkout" "-q" "feature")
              (is (zero? (:exit (command root "resume" id))))
              (is (= "done" (:status (latest root))))
              (is (= 2 (count (set @workers))))
              (let [{:keys [status attempts]} (report root id)]
                (is (= "done" status))
                (is (= ["T1" "T2" "T2"] (mapv :item attempts)))
                (is (= ["done" "failed" "done"] (mapv :outcome attempts)))
                (is (= [0 0 1] (mapv :retry attempts)))
                (is (= @workers (distinct (keep :by attempts))))
                (doseq [by @workers]
                  (let [owner (session/read-session by)]
                    (is (= [agent :ended] [(:agent owner) (:state owner)]))
                    (is (= [root] (mapv :root (:workspaces owner))))))
                (is (every? #(<= (:started %) (:ended %)) attempts)))
              (is (= 1 (:exit (command root "resume" id))))
              (is (= 2 (count @workers))))))))))

(deftest old-report
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (str (random-uuid))
          dir (fs/create-dirs (fs/path (config/state-dir) "runs"))
          path (str (fs/path dir (str id ".edn")))
          old (pr-str {:workspace root :id id :agent "codex" :items ["T1" "T2"]
                       :index 1 :status :failed :by "alice" :ready {:summary "private"}})]
      (spit path old)
      (let [[past current] (:attempts (report root id))]
        (is (= ["unknown" "failed"] (mapv :outcome [past current])))
        (is (= "alice" (:by current)))
        (is (every? nil? (map current [:retry :session :started :ended :verification])))
        (is (not (str/includes? (str current) "private"))))
      (is (= old (slurp path)))
      (is (= 1 (:exit (command (tu/make-ws {}) "report" id)))))))

(deftest interrupted-report
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            snapshot (atom nil)
            path #(str (fs/path (config/state-dir) "runs" (str % ".edn")))]
        (with-redefs [worker/run (fn [{:keys [id on-start]} _]
                                   (when on-start
                                     (on-start {:pid (u/pid) :start "1970-01-01T00:00:00Z"
                                                :host (u/hostname) :pid-ns (u/pid-namespace)}))
                                   (reset! snapshot (slurp (path id)))
                                   "BLOCKED tests failed")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
        (let [id (:id (latest root))]
          ;; Restore the checkpoint left by an abrupt exit during the worker.
          (spit (path id) @snapshot)
          (with-redefs [u/pid-alive? (constantly false)]
            (is (= "interrupted" (:status (report root id)))))
          (with-redefs [worker/run (fn [_ _] (ready))]
            (is (zero? (:exit (command root "resume" id)))))
          (let [rows (:attempts (report root id))]
            (is (= ["interrupted" "done" "done"] (mapv :outcome rows)))
            (is (nil? (:ended (first rows))))))))))

(deftest open-questions
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            workers (atom 0)
            edit! #(is (zero? (:exit (run-cli "edit" "--root" root "T2" "--needs" % "--by" "alice"))))
            run-id #(:id (latest root))]
        (edit! "Which API version?")
        (is (zero? (:exit (run-cli "answer" "--root" root "T2" "--text" "v2" "--by" "alice"))))
        (let [r (start root "codex" "--grant" "commit")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "taskdock edit T2 --needs \"None known\"")))
        (edit! "None known")
        (with-redefs [worker/run (fn [_ _]
                                   (when (= 1 (swap! workers inc)) (edit! "Which port?"))
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit")]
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
        (with-redefs [worker/run (fn [_ _] (swap! workers inc) "BLOCKED which port?")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit"))))
          (let [{:keys [id]} (latest root)]
            (swap-text! "None known" "Which port?")
            (let [r (command root "resume" id)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) (str "set the field to \"None known\" in " path))))
            (is (= 1 @workers) "the retry stops before the worker")
            (swap-text! "Which port?" "None known")
            (with-redefs [worker/run (fn [_ _] (ready))]
              (is (zero? (:exit (command root "resume" id)))))))))))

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

(deftest deferred-after-failure
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom 0)]
        (with-redefs [worker/run (fn [_ _] (if (= 1 (swap! calls inc)) "BLOCKED service down" (ready)))]
          (is (= 1 (:exit (start root "codex" "--grant" "commit"))))
          (let [resume #(command root "resume" (:id (latest root)))]
            (is (zero? (:exit (run-cli "set" "--root" root "T1" "not-before" "2099-01-01"))))
            (let [r (resume)]
              (is (= u/exit-unavailable (:exit r)))
              (is (str/includes? (:err r) "not before 2099-01-01")))
            (is (= [1 "waiting" 0] [@calls (:status (latest root)) (finished-count (latest root))]))
            (is (zero? (:exit (run-cli "unset" "--root" root "T1" "not-before"))))
            (is (zero? (:exit (resume))))
            (is (= 3 @calls))))))))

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
              (is (= [true false] (mapv #(str/includes? % (str checkpoint ".." partial-sha)) @prompts))))))))))

(deftest recover-crashed-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            base (git "rev-parse" "HEAD")
            ref "refs/heads/feature"
            file (fs/path config/*cwd* "change")]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _]
                                   (spit (str file) "work")
                                   (git "add" "change")
                                   (git "commit" "-qm" "work")
                                   (u/fail! 1 "worker crashed"))]
          (is (str/includes? (:err (command root "run" "codex" "--branch" "feature"
                                            "--items" "T1" "--grant" "commit,push")) "worker crashed")))
        (let [sha (git "rev-parse" "HEAD")
              id (:id (latest root))
              resume #(command root "resume" id)
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ prompt]
                                     (swap! calls inc)
                                     (is (str/includes? prompt (str base ".." (git "rev-parse" "HEAD"))))
                                     (is (str/includes? prompt "BLOCKED if any change is unrelated"))
                                     (if (= sha (git "rev-parse" "HEAD")) (ready) "BLOCKED unrelated change"))]
            (git "checkout" "-qb" "other")
            (is (str/includes? (:err (resume)) "expected checked-out branch feature"))
            (git "commit" "--allow-empty" "-qm" "remote change")
            (git "checkout" "-q" "feature")
            (git "config" "status.showUntrackedFiles" "no")
            (let [extra (fs/path config/*cwd* "extra")]
              (spit (str extra) "unrelated")
              (is (str/includes? (:err (resume)) "working tree has changes"))
              (git "add" "extra")
              (git "commit" "-qm" "unrelated"))
            (git "push" "-q" "origin" (str "other:" ref))
            (is (str/includes? (:err (resume)) "remote branch changed since checkpoint"))
            (is (zero? @calls))
            (git "--git-dir" remote "update-ref" "-d" ref)
            ;; Even a fast-forward from the checkpoint can contain unrelated work.
            (is (str/includes? (:err (resume)) "BLOCKED: unrelated change"))
            (is (= 1 @calls))
            (is (empty? (git "ls-remote" "origin" ref)))
            (git "reset" "-q" "--hard" sha)
            (with-redefs [cmd/done (fn [& _] (u/fail! 1 "interrupted after push"))]
              (is (str/includes? (:err (resume)) "interrupted after push")))
            (is (= sha (git "--git-dir" remote "rev-parse" ref)))
            ;; A second push would fail, even if it sent the same commit.
            (git "config" "remote.origin.receivepack" "missing-receive-pack")
            (is (zero? (:exit (resume))))
            (is (= 2 @calls))
            (is (= sha (git "rev-parse" "HEAD")))
            (is (= "done" (:status (latest root))))))))))

(defn- failing-origin! []
  ;; Allow ls-remote on the actual destination, failing only the push.
  (let [remote (tu/temp-dir)]
    (git "init" "--bare" "-q" remote)
    (git "remote" "add" "origin" remote)
    (git "config" "remote.origin.receivepack" "missing-receive-pack")
    remote))

(deftest push-destination
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            fetch (tu/temp-dir)
            push (tu/temp-dir)
            calls (atom 0)]
        (doseq [repo [fetch push]] (git "init" "--bare" "-q" repo))
        (git "remote" "add" "origin" fetch)
        (git "remote" "set-url" "--push" "origin" push)
        (git "remote" "set-url" "--push" "--add" "origin" fetch)
        (with-redefs [worker/run (fn [_ _] (swap! calls inc) (git "commit" "--allow-empty" "-qm" "change") (ready))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit,push")) "exactly one push URL"))
          (is (zero? @calls))
          (git "config" "--replace-all" "remote.origin.pushurl" push)
          (let [r (start root "codex" "--grant" "commit,push")]
            (is (zero? (:exit r)) r)
            (is (= 2 @calls))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" push "rev-parse" "refs/heads/feature")))
            (is (empty? (git "ls-remote" "origin" "refs/heads/feature"))))
          ;; The fetch repo still has no branch. The push repo now has a
          ;; different head, which must stop the run before claiming T3.
          (git "commit" "--allow-empty" "-qm" "local only")
          (add! root "third" "--resources" "repo")
          (let [r (command root "run" "codex" "--branch" "feature" "--items" "T3" "--grant" "commit,push")]
            (is (str/includes? (:err r) "local and remote branch heads differ") r)
            (is (= 2 @calls))
            (is (fs/exists? (fs/path root "open" "T3.md")))))))))

(deftest changed-item-after-failed-push
  (when (fs/which "git")
    (doseq [change [:reclaim :edit :answer]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (failing-origin!)
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ prompt]
                                     (swap! prompts conj prompt)
                                     (git "commit" "--allow-empty" "-qm" "change")
                                     (ready))]
            (is (str/includes? (:err (command root "run" "codex" "--branch" "feature"
                                              "--items" "T1" "--grant" "commit,push")) "git push failed"))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              (if (= :answer change)
                (is (zero? (:exit (run-cli "answer" "--root" root "--by" by "T1" "--text" "Use v2"))))
                (do
                  (is (zero? (:exit (run-cli "release" "--root" root "--by" by "T1"))))
                  (when (= :edit change)
                    (is (zero? (:exit (run-cli "edit" "--root" root "T1" "--done" "Use v2")))))))
              (git "config" "--unset" "remote.origin.receivepack")
              ;; Plain resume stops with exit 4 on stale :ready digest mismatch.
              (let [plain (command root "resume" id)]
                (is (= u/exit-manual (:exit plain)) (pr-str [change plain]))
                (is (str/includes? (:err plain) "changed since verification"))
                (is (str/includes? (:err plain) "--retry-item T1"))
                (is (= 1 (count @prompts)) change))
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= 2 (count @prompts)) change)
                (when (not= :reclaim change)
                  (is (str/includes? (last @prompts) "Use v2")))
                (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))))

(deftest changed-item-after-successful-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            done cmd/done
            calls (atom 0)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _] (swap! calls inc) (git "commit" "--allow-empty" "-qm" "change") (ready))]
          ;; An answer arrives after the push, just before done takes its write lock.
          (with-redefs [cmd/done (fn [ctx check]
                                   (is (zero? (:exit (run-cli "answer" "--root" root "--by" (:by ctx)
                                                              "T1" "--text" "Use v2"))))
                                   (done ctx check))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,push")]
              (is (str/includes? (:err r) "changed since verification") r)
              (is (fs/exists? (fs/path root "in-progress" "T1.md")))))
          (let [id (:id (latest root))
                plain (command root "resume" id)]
            (is (= u/exit-manual (:exit plain)) plain)
            (is (str/includes? (:err plain) "--retry-item T1"))
            (is (= 1 @calls)))
          (let [r (command root "resume" (:id (latest root)) "--retry-item" "T1")]
            (is (zero? (:exit r)) r)
            (is (= 2 @calls))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest closed-by-hand-before-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (failing-origin!)]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "-qm" "change" "--allow-empty")
                                   (ready))]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,push")))))
        (let [run (latest root)
              id (:id run)
              by (item-by run "T1")]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" by "T1" "--result" "closed by hand"))))
          (is (str/includes? (:err (command root "resume" id)) "git push failed"))
          (is (= 0 (finished-count (latest root))))
          (git "config" "--unset" "remote.origin.receivepack")
          (let [r (command root "resume" id)]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest finished-by-hand-without-result
  (when (fs/which "git")
    (doseq [finish [["done" "T1" "--result" "closed by hand"] ["drop" "T1" "--result" "not needed"]]]
      (tu/with-isolated-config
        (let [root (setup!)
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _]
                                     (git "commit" "--allow-empty" "-qm" "partial")
                                     "BLOCKED needs a decision")]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")
                r (apply run-cli (concat finish ["--root" root "--by" by]))]
            (is (zero? (:exit r)) r)
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (git "checkout" "-qb" "wrong")
              (is (str/includes? (:err (command root "resume" id)) "expected checked-out branch feature"))
              (git "checkout" "-q" "feature")
              (let [r (command root "resume" id)]
                (is (zero? (:exit r)) r)
                (is (str/includes? (:err r) "skipped"))))
            (let [done-run (latest root)]
              (is (= ["done" 2] [(:status done-run) (finished-count done-run)])))
            (is (= 1 (count @prompts)))
            (is (str/starts-with? (first @prompts) "Handle only T2"))
            (is (not (str/includes? (first @prompts) "left commits after")))))))))

(deftest finished-by-hand-with-unpushed-commits
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "--allow-empty" "-qm" "partial")
                                   "BLOCKED needs a decision")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit,push")))))
        (let [run (latest root)
              id (:id run)
              by (item-by run "T1")]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" by "T1" "--result" "closed by hand"))))
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "change") (ready))]
            (is (str/includes? (:err (command root "resume" id)) "Push its commits or remove them"))
            (is (= 0 (finished-count (latest root))))
            (is (empty? (git "ls-remote" "origin" "refs/heads/feature")) "never pushes unverified work")
            (git "push" "-q" "origin" "feature")
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))))

(deftest retry-push
  (when (fs/which "git")
    (doseq [agent ["codex" "claude" "copilot" "opencode" "antigravity"]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (failing-origin!)
              sessions (atom 0)]
          (with-redefs [worker/run (fn [batch prompt]
                                     (is (= agent (:agent batch)))
                                     (is (str/includes? prompt "Granted:** commit ("))
                                     (is (not (str/includes? prompt "Granted:** commit, push")))
                                     (swap! sessions inc)
                                     (git "commit" "-qm" "change" "--allow-empty")
                                     (ready))]
            (let [r (start root agent "--grant" "commit" "--grant" "push")]
              (is (str/includes? (:err r) "git push failed") r)
              (is (= 1 @sessions))
              (is (= 0 (finished-count (latest root)))))
            (git "config" "--unset" "remote.origin.receivepack")
            (let [r (command root "resume" (:id (latest root)))]
              (is (zero? (:exit r)) r)
              (is (= 2 @sessions))
              (let [[failed resumed] (:attempts (report root (:id (latest root))))]
                (is (= "git push failed" (:failure failed)))
                (is (= (:sha failed) (:sha resumed)))
                (is (= "reused verified result" (:verification resumed)))
                (is (nil? (:session resumed))))
              (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))))

(deftest resume-rechecks-old-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (failing-origin!)]
        (with-redefs [worker/run (fn [_ _] (ready))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit,push")) "git push failed")))
        (let [id (:id (latest root))
              path (fs/path (config/state-dir) "runs" (str id ".edn"))
              old (assoc-in (config/read-edn-file path) [:items "T1" :execution :ready :summary]
                            "[ tests=failed ] private")]
          (spit (str path) (pr-str old))
          (git "config" "--unset" "remote.origin.receivepack")
          (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
            (is (str/includes? (:err (command root "resume" id)) "BLOCKED: tests failed"))
            (is (zero? (finished-count (latest root))))
            (is (empty? (git "ls-remote" "origin")))))))))

(deftest resume-after-push-rechecks-old-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (failing-origin!)
            pushed #(git "--git-dir" remote "rev-parse" "refs/heads/feature")]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "-qm" "change" "--allow-empty")
                                   (ready))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit,push")) "git push failed")))
        ;; An older runner that pushed its commit, then stopped before it closed the item.
        (git "config" "--unset" "remote.origin.receivepack")
        (git "push" "-q" "origin" "feature")
        (let [id (:id (latest root))
              sha (git "rev-parse" "HEAD")
              path (fs/path (config/state-dir) "runs" (str id ".edn"))
              calls (atom 0)]
          (is (= sha (pushed)))
          (spit (str path) (pr-str (assoc-in (config/read-edn-file path)
                                             [:items "T1" :execution :ready :summary]
                                             "[tests=unknown] private")))
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)))
          (is (= 2 @calls) "the worker runs again for T1, then for T2")
          (is (= "done" (:status (latest root))))
          (is (= sha (pushed))))))))

(deftest codex-command
  (tu/with-isolated-config
    (let [process p/process
          thread (str (random-uuid))
          session (atom nil)
          message "Work on this item only.\nNo questions."]
      (with-redefs [p/process
                    (fn [opts & args]
                      (is (= :discard (:err opts)))
                      (is (= ["codex" "exec" "--approve-for-me" "-c" "model_reasoning_effort=\"high\"" "-o"]
                             (take 6 args)))
                      (is (= "-" (last args)))
                      ;; Exercise stdin and the final-message file without starting Codex.
                      (is (= "--json" (nth args 7)))
                      (process opts "bb" "-e" "(spit (first *command-line-args*) (slurp *in*))
                                               (println \"plain text warning {\")
                                               (println (second *command-line-args*))
                                               (println \"[unfinished\")"
                               (nth args 6) (json/generate-string {:type "thread.started" :thread_id thread})))]
        (is (= message (worker/run {:agent "codex" :repo config/*cwd* :reasoning "high"
                                    :on-session #(reset! session %)} message)))
        (is (= thread @session))))))

(defn- lines [& events]
  (str/join "\n" (map json/generate-string events)))

(defn- copilot-message [text]
  {:type "assistant.message" :data {:content text :toolRequests []}})

(def ^:private copilot-success {:type "result" :exitCode 0})

(defn- copilot-output [& events]
  (str "(slurp *in*) (println " (pr-str (apply lines events)) ")"))

(defn- fake-copilot [script]
  (let [process p/process]
    (fn [opts & args]
      (if (= "git" (first args))
        (apply process opts args)
        (do
          (is (= ["copilot" "-s" "--output-format" "json" "--no-ask-user" "--allow-all"
                  "--deny-tool=shell(git push)" "--trust-folder"] args))
          (is (= [config/*cwd* :discard] [(:dir opts) (:err opts)]))
          (process opts "bb" "-e"
                   (str "(binding [*out* *err*] (println \"private error\")) " (script (:in opts)))))))))

(deftest copilot-batch
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            sessions {"T1" (str (random-uuid)) "T2" (str (random-uuid))}
            answer (ready)
            script (fn [prompt]
                     (swap! calls conj (second (re-find #"^Handle only (T\d+) as copilot-" prompt)))
                     (copilot-output
                      {:type "session.start" :data {:sessionId (sessions (peek @calls))}}
                      {:type "assistant.message" :data {:content "I'll check that file first."
                                                        :toolRequests [{:name "view"}]}}
                      {:type "tool.execution_complete" :data {:result {:content "BLOCKED tests failed"}}}
                      {:type "assistant.turn_start"}
                      (copilot-message answer)
                      {:type "assistant.turn_end"}
                      copilot-success))]
        (with-redefs [p/process (fake-copilot script)]
          (let [r (start root "copilot" "--grant" "commit")]
            (is (zero? (:exit r)) r)
            (is (= ["T1" "T2"] @calls))
            (is (= (mapv sessions @calls) (mapv :session (:attempts (report root (:id (latest root)))))))))))))

(deftest copilot-session-on-retry
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            first-id (str (random-uuid))
            retry-id (str (random-uuid))
            failed (str (copilot-output {:type "session.start" :data {:sessionId first-id}})
                        " (System/exit 7)")
            resumed (copilot-output {:type "session.start" :agentId "child" :data {:sessionId (str (random-uuid))}}
                                    {:type "session.start" :data {:sessionId "private invalid ID"}}
                                    (copilot-message (ready))
                                    (assoc copilot-success :sessionId retry-id))]
        (with-redefs [p/process (fake-copilot (constantly failed))]
          (is (= 1 (:exit (command root "run" "copilot" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
        (let [id (:id (latest root))]
          (is (str/includes? (:out (command root "report" id)) first-id))
          (with-redefs [p/process (fake-copilot (constantly resumed))]
            (is (zero? (:exit (command root "resume" id)))))
          (let [attempts (:attempts (report root id))]
            (is (= ["failed" "done"] (mapv :outcome attempts)))
            (is (= [first-id retry-id] (mapv :session attempts)))
            (is (apply = (map :by attempts)))))))))

(deftest copilot-command
  (tu/with-isolated-config
    (let [batch {:agent "copilot" :repo config/*cwd*
                 :on-session (fn [_] (is false "no session ID in these events"))}
          prompt "A private prompt.\nSecond line."
          echo (pr-str '(do (println (cheshire.core/generate-string
                                      {:type "assistant.message" :data {:content (slurp *in*)}}))
                            (println (cheshire.core/generate-string {:type "result" :exitCode 0}))))
          good (copilot-message "READY 123 private")
          success (copilot-output good copilot-success)]
      (with-redefs [p/process (fake-copilot (constantly echo))]
        (is (= prompt (worker/run batch prompt))))
      (let [blocked "BLOCKED tests failed"
            out (copilot-output good (copilot-message blocked) copilot-success)]
        (with-redefs [p/process (fake-copilot (constantly out))]
          (is (= blocked (worker/run batch prompt)))))
      (let [chunk (fn [i text] (update (copilot-message text) :data assoc
                                       :apiCallId "call-1" :chunkIndex i :chunkCount 2))
            error {:type "session.error" :data {:errorType "hook" :message "private"}}
            tool #(assoc-in % [:data :toolRequests] [{:name "view"}])]
        (testing "an error that Copilot recovered from does not fail the run"
          (doseq [out [(copilot-output error good copilot-success)
                       (copilot-output good error copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (= "READY 123 private" (worker/run batch prompt))))))
        (testing "chunks of one response are joined, separate responses are not"
          (doseq [out [(copilot-output (chunk 0 "READY 123 ") (chunk 1 "private") copilot-success)
                       (copilot-output (chunk 0 "READY 123 private") (chunk 1 "") copilot-success)
                       (copilot-output (copilot-message "Working.") (chunk 0 "READY 123 ")
                                       (chunk 1 "private") copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (= "READY 123 private" (worker/run batch prompt))))))
        (testing "a tool call in any chunk means the response is not an answer"
          (doseq [out [(copilot-output (tool (chunk 0 "READY 123 ")) (chunk 1 "private") copilot-success)
                       (copilot-output (chunk 0 "READY 123 ") (tool (chunk 1 "private")) copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (thrown-with-msg? Exception #"missing final answer" (worker/run batch prompt)))))))
      (doseq [[script expected]
              [[(str success " (System/exit 7)") "with exit 7"]
               [(copilot-output good {:type "result" :exitCode 1}) "unsuccessful result"]
               [(copilot-output copilot-success good copilot-success) "unexpected output after result"]
               [(copilot-output good {:type "session.error"} {:type "result" :exitCode 1}) "session error"]
               [(copilot-output good {:type "session.error"}) "session error"]
               [(str (copilot-output {:type "session.error"}) " (System/exit 7)") "with exit 7: session error"]
               [(copilot-output good) "missing final answer"]
               [(copilot-output good (copilot-message " ") copilot-success) "missing final answer"]
               [(copilot-output good {:type "assistant.turn_start"} copilot-success) "missing final answer"]
               [(copilot-output (assoc good :agentId "child") copilot-success) "missing final answer"]
               [(copilot-output (assoc-in good [:data :toolRequests] [{:name "view"}]) copilot-success)
                "missing final answer"]
               [(str success " (println \"private output\")") "invalid JSON"]
               [(str success " (.write System/out 255) (.flush System/out)") "unreadable output"]]]
        (with-redefs [p/process (fake-copilot (constantly script))]
          (let [e (try (worker/run batch prompt) nil (catch Exception e e))]
            (is (str/includes? (ex-message e) expected))
            (is (= (ex-message e) (::worker/failure (ex-data e))))
            (is (not (str/includes? (str e (ex-data e)) "private")))))))))

(defn- antigravity-response
  ([index text] (antigravity-response index "DONE" text))
  ([index state text]
   {:event "step_update"
    :step_update (cond-> {:step_index index :state state :step_type "agent_response"}
                   (some? text) (assoc :text_delta text))}))

(defn- antigravity-success [& [fields]]
  {:event "result" :result (merge {:status "SUCCESS" :response ""} fields)})

(defn- antigravity-output [& events]
  (str "(slurp *in*) (println " (pr-str (apply lines events)) ")"))

(defn- fake-antigravity
  ([script] (fake-antigravity [] script))
  ([flags script]
   (let [process p/process]
     (fn [opts & args]
       (if (= "git" (first args))
         (apply process opts args)
         (do
           (is (= (concat ["agy" "--input-format" "stream-json" "--output-format" "stream-json"
                           "--mode" "auto" "--disable-slash-commands"] flags)
                  args))
           (is (= [config/*cwd* nil] [(:dir opts) (:err opts)]))
           (let [payload (json/parse-string (:in opts) true)]
             (is (= "user" (:event payload)))
             (is (string? (get-in payload [:message :content])))
             (process opts "bb" "-e"
                      (str "(binding [*out* *err*] (println \"private error\")) "
                           (script (get-in payload [:message :content])))))))))))

(deftest antigravity-batch
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            sessions {"T1" (str (random-uuid)) "T2" (str (random-uuid))}
            answer (ready)
            half (subs answer 0 10)
            rest-answer (subs answer 10)
            script (fn [prompt]
                     (swap! calls conj (second (re-find #"^Handle only (T\d+) as antigravity-" prompt)))
                     (let [cid (sessions (peek @calls))]
                       (antigravity-output
                        {:event "init" :conversation_id cid :init {:permission_mode "request-review"}}
                        {:event "step_update" :step_update {:conversation_id cid :step_index 0
                                                            :state "DONE" :step_type "user_input"}}
                        (antigravity-response 1 "I'll check that file first.\n")
                        {:event "step_update"
                         :step_update {:conversation_id cid :step_index 2 :state "DONE" :step_type "tool"
                                       :tool_name "run_command"
                                       :tool_info {:output "BLOCKED tests failed"}}}
                        (antigravity-response 3 "ACTIVE" half)
                        (antigravity-response 3 "DONE" (str rest-answer "\n"))
                        {:event "step_update" :step_update {:conversation_id cid :step_index 4
                                                            :state "DONE" :step_type "checkpoint"}}
                        (antigravity-success {:conversation_id cid
                                              :response (str "I'll check that file first.\n" answer "\n")}))))]
        (with-redefs [p/process (fake-antigravity script)]
          (let [r (start root "antigravity" "--grant" "commit")]
            (is (zero? (:exit r)) r)
            (is (= ["T1" "T2"] @calls))
            (is (= (mapv sessions @calls) (mapv :session (:attempts (report root (:id (latest root)))))))))))))

(deftest antigravity-session-on-retry
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            first-id (str (random-uuid))
            retry-id (str (random-uuid))
            failed (str (antigravity-output {:event "init" :conversation_id first-id})
                        " (System/exit 7)")
            resumed (antigravity-output {:event "init" :conversation_id "private invalid ID"}
                                        (antigravity-response 1 (ready))
                                        (antigravity-success {:conversation_id retry-id}))]
        (with-redefs [p/process (fake-antigravity (constantly failed))]
          (is (= 1 (:exit (command root "run" "antigravity" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
        (let [id (:id (latest root))]
          (is (str/includes? (:out (command root "report" id)) first-id))
          (with-redefs [p/process (fake-antigravity (constantly resumed))]
            (is (zero? (:exit (command root "resume" id)))))
          (let [attempts (:attempts (report root id))]
            (is (= ["failed" "done"] (mapv :outcome attempts)))
            (is (= [first-id retry-id] (mapv :session attempts)))
            (is (apply = (map :by attempts)))))))))

(deftest antigravity-command
  (tu/with-isolated-config
    (let [batch {:agent "antigravity" :repo config/*cwd*
                 :on-session (fn [_] (is false "no session ID in these events"))}
          prompt "A private prompt.\nSecond line."
          echo (pr-str '(let [msg (cheshire.core/parse-string (slurp *in*) true)
                              text (get-in msg [:message :content])]
                          (println (cheshire.core/generate-string
                                    {:event "step_update"
                                     :step_update {:step_index 1 :state "DONE" :step_type "agent_response"
                                                   :text_delta text}}))
                          (println (cheshire.core/generate-string
                                    {:event "result" :result {:status "SUCCESS" :response text}}))))
          good (antigravity-response 1 "READY 123 private")
          success (antigravity-output good (antigravity-success {:response "READY 123 private"}))]
      (with-redefs [p/process (fake-antigravity (constantly echo))]
        (is (= prompt (worker/run batch prompt))))
      (with-redefs [p/process (fake-antigravity ["--effort" "max"] (constantly echo))]
        (is (= prompt (worker/run (assoc batch :reasoning "max") prompt))))
      (testing "chunks of one response are joined, separate responses replace earlier ones"
        (doseq [out [(antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 ")
                                         (antigravity-response 1 "DONE" "private\n")
                                         (antigravity-success))
                     (antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 private")
                                         (antigravity-response 1 "DONE" nil)
                                         {:event "step_update" :step_update {:step_index 2 :state "DONE"
                                                                             :step_type "checkpoint"}}
                                         (antigravity-success))
                     (antigravity-output (antigravity-response 1 "Working.")
                                         (antigravity-response 2 "ACTIVE" "READY 123 ")
                                         (antigravity-response 2 "DONE" "private")
                                         (antigravity-success))]]
          (with-redefs [p/process (fake-antigravity (constantly out))]
            (is (= "READY 123 private" (worker/run batch prompt))))))
      (doseq [[script expected]
              [[(str success " (System/exit 7)") "with exit 7"]
               [(antigravity-output good {:event "result" :result {:status "ERROR" :error "private provider message"}})
                "status ERROR"]
               [(antigravity-output good {:event "result" :result {:status "CANCELED"}}) "status CANCELED"]
               [(antigravity-output good {:event "result" :result {:status "WAITING"}}) "status WAITING"]
               [(antigravity-output good {:event "result" :result {:status "private_status"}}) "unsuccessful result"]
               [(antigravity-output {:event "result" :result {:status "ERROR" :error "private"}}
                                    good (antigravity-success)) "status ERROR"]
               [(antigravity-output good (antigravity-success) good) "unexpected output after result"]
               [(antigravity-output good) "missing final answer"]
               [(antigravity-output (antigravity-response 1 " \n") (antigravity-success)) "missing final answer"]
               [(antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 private") (antigravity-success))
                "missing final answer"]
               [(antigravity-output good (antigravity-response 2 "ACTIVE" "partial") (antigravity-success))
                "missing final answer"]
               [(antigravity-output good
                                    {:event "step_update" :step_update {:step_index 2 :state "DONE" :step_type "tool"}}
                                    (antigravity-success {:response "READY 123 private"}))
                "missing final answer"]
               [(antigravity-output {:event "step_update"
                                     :step_update {:state "DONE" :step_type "agent_response" :text_delta "READY 123"}}
                                    (antigravity-success))
                "missing final answer"]
               [(str success " (println \"private output\")") "invalid JSON"]
               [(str success " (.write System/out 255) (.flush System/out)") "unreadable output"]]]
        (with-redefs [p/process (fake-antigravity (constantly script))]
          (let [e (try (worker/run batch prompt) nil (catch Exception e e))]
            (is (str/includes? (ex-message e) expected) (ex-message e))
            (is (= (ex-message e) (::worker/failure (ex-data e))))
            (is (not (str/includes? (str e (ex-data e)) "private")))))))))

(deftest antigravity-needs-auto-mode
  (tu/with-isolated-config
    (let [expected "antigravity run failed: auto mode is unavailable"
          warning (str "warning: --mode auto is not available: user namespaces are disabled "
                       "(private reason); continuing in the default mode.")
          good (antigravity-response 1 "READY 123 verified")
          success (antigravity-output good (antigravity-success {:response "READY 123 verified"}))
          run-bounded (fn [batch script]
                        (let [started (atom nil)
                              fake (fake-antigravity (constantly script))]
                          (with-redefs [p/process (fn [opts & args]
                                                    (let [proc (apply fake opts args)]
                                                      (reset! started proc)
                                                      proc))]
                            (let [fut (future
                                        (try [:ok (worker/run batch "test")]
                                             (catch Exception e [:err e])))]
                              (try
                                (let [res (deref fut 15000 ::timeout)]
                                  (is (not= ::timeout res) "worker did not finish promptly")
                                  [res @started])
                                (finally
                                  (when (and @started (p/alive? @started))
                                    (p/destroy-tree @started)
                                    (deref fut 5000 nil))))))))]
      (testing "warning on stderr fails even after a valid SUCCESS response and exit 0"
        (doseq [script [(str "(binding [*out* *err*] (println " (pr-str warning) ") (flush)) "
                             success)
                        ;; Stdout finishes first; stderr warning arrives after and must still win.
                        (str success " (flush) (.close System/out) (Thread/sleep 50) "
                             "(binding [*out* *err*] (println " (pr-str warning) ") (flush))")
                        ;; Malformed UTF-8 before the warning must not hide it.
                        (str "(.write System/err (byte-array [(byte -1) (byte -2) (byte 10)])) "
                             "(binding [*out* *err*] (println " (pr-str warning) ") (flush)) "
                             success)]]
          (let [id (str (random-uuid))
                saved (atom nil)
                with-init (str "(println " (pr-str (lines {:event "init" :conversation_id id
                                                           :init {:permission_mode "request-review"}})) ") "
                               "(flush) " script)
                [[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*
                                             :on-session #(reset! saved %)} with-init)]
            (is (= :err kind) (pr-str val))
            (when (= :err kind)
              (is (= expected (ex-message val)))
              (is (= expected (::worker/failure (ex-data val))))
              (is (not (str/includes? (str (ex-message val) (ex-data val)) "private")))
              (is (not (str/includes? (str (ex-message val) (ex-data val)) "namespaces"))))
            (is (= id @saved)))))
      (testing "warning stops a running worker promptly and still saves its session ID"
        (let [id (str (random-uuid))
              saved (atom nil)
              script (str "(println " (pr-str (lines {:event "init" :conversation_id id
                                                      :init {:permission_mode "request-review"}})) ") "
                          "(flush) "
                          "(binding [*out* *err*] (println " (pr-str warning) ") (flush)) "
                          "(Thread/sleep 60000)")
              [[kind val] proc] (run-bounded {:agent "antigravity" :repo config/*cwd*
                                              :on-session #(reset! saved %)} script)]
          (is (= :err kind) (pr-str val))
          (when (= :err kind)
            (is (= expected (ex-message val)))
            (is (= expected (::worker/failure (ex-data val))))
            (is (not (str/includes? (str (ex-message val) (ex-data val)) "private"))))
          (is (= id @saved))
          (is (and proc (not (p/alive? proc))))))
      (testing "large stderr output without the warning is drained and succeeds"
        (let [script (str "(let [chunk (str (apply str (repeat 1023 \"x\")) \"\\n\")] "
                          "  (binding [*out* *err*] (dotimes [_ 1024] (print chunk)) (flush))) "
                          success)
              [[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*} script)]
          (is (= [:ok "READY 123 verified"] [kind val]))))
      (testing "malformed UTF-8, mid-line warning text on stderr, and warning text on stdout succeed"
        (doseq [script [(str "(.write System/err (byte-array [(byte -1) (byte -2) (byte 10)])) "
                             "(.flush System/err) " success)
                        (str "(binding [*out* *err*] "
                             "(println " (pr-str (str "note: " warning)) ") "
                             "(println " (pr-str (str " " warning)) ") "
                             "(flush)) " success)
                        (antigravity-output
                         {:event "step_update"
                          :step_update {:step_index 0 :state "DONE" :step_type "tool"
                                        :tool_name "run_command"
                                        :tool_info {:output warning}}}
                         (antigravity-response 1 warning)
                         (antigravity-response 2 "READY 123 verified")
                         (antigravity-success {:response (str warning "\nREADY 123 verified")}))]]
          (let [[[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*} script)]
            (is (= [:ok "READY 123 verified"] [kind val]))))))))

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
            (process (update opts :env #(merge (or % (into {} (System/getenv))) {"EVENTS" out})) "bb" "-e"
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

(deftest opencode-provider-retry
  (tu/with-isolated-config
    (let [answer "READY 123 verified"
          events (str/join "\n" (map json/generate-string
                                     [{:type "step_start" :part {:messageID "m"}}
                                      {:type "retry" :messageID "m" :error {:type "provider.rate-limit"}}
                                      {:type "text" :part {:messageID "m" :text answer}}
                                      {:type "step_finish" :part {:messageID "m" :reason "stop"}}]))]
      (with-redefs [p/process (fake-opencode (constantly [events 0]))]
        (is (= answer (worker/run {:agent "opencode" :repo config/*cwd*} "test")))))))

(deftest opencode-diagnostics
  (tu/with-isolated-config
    (let [error #(json/generate-string {:type "error" :error {:type % :message "private provider message"}})
          success (step "last" "READY 123 verified" "stop")]
      (doseq [[out exit expected]
              [[success 1 "exit 1"]
               [(error "provider.auth") 1 "exit 1: provider.auth"]
               [(str (error "provider.no-route") "\n" success) 0 "provider.no-route"]
               [(error "private-type") 0 "unknown error"]
               ["private invalid output" 0 "invalid JSON"]
               ["" 0 "missing final answer"]]]
        (with-redefs [p/process (fake-opencode (constantly [out exit]))]
          (let [message (try (worker/run {:agent "opencode" :repo config/*cwd*} "private prompt")
                             (catch Exception e (ex-message e)))]
            (is (str/includes? message expected) message)
            (is (not (str/includes? message "private")))))))))

(defn- fake-claude
  "Stand in for the claude CLI: check argv, print the events, then exit. The prompt arrives on
  stdin and is echoed as the last result when out is nil."
  [flags out exit]
  (let [process p/process]
    (fn [opts & args]
      (is (= (concat ["claude" "-p" "--output-format" "stream-json" "--verbose"
                      "--permission-mode" "auto" "--permission-prompts" "none"] flags)
             args))
      (is (= [config/*cwd* :discard] [(:dir opts) (:err opts)]))
      (process (update opts :env #(merge (or % (into {} (System/getenv))) {"EVENTS" (or out "")})) "bb" "-e"
               (pr-str '(let [in (slurp *in*)
                              out (System/getenv "EVENTS")]
                          (println (if (seq out)
                                     out
                                     "{\"type\":\"system\",\"subtype\":\"init\",\"permissionMode\":\"auto\"}"))
                          (when-not (seq out)
                            (println (cheshire.core/generate-string
                                      {:type "result" :subtype "success" :is_error false :result in})))
                          (System/exit (parse-long (first *command-line-args*)))))
               (str exit)))))

(defn- result-event [text & [fields]]
  (merge {:type "result" :subtype "success" :is_error false :result text} fields))

(def ^:private claude-init {:type "system" :subtype "init" :permissionMode "auto"})

(deftest claude-command
  (tu/with-isolated-config
    (let [message "Work on this item only.\nNo questions."
          batch {:agent "claude" :repo config/*cwd*}]
      (with-redefs [p/process (fake-claude [] nil 0)]
        (is (= message (worker/run batch message))))
      (with-redefs [p/process (fake-claude ["--effort" "max"] nil 0)]
        (is (= message (worker/run (assoc batch :reasoning "max") message)))))))

(deftest claude-last-result
  (tu/with-isolated-config
    (let [id (str (random-uuid))
          init (assoc claude-init :session_id id)
          answer "READY 123 verified"]
      (doseq [[first-text last-text] [["WAITING" answer] [answer "WAITING"]]]
        (let [sessions (atom [])
              out (lines init (result-event first-text {:session_id id})
                         init (result-event last-text {:session_id id}))]
          (with-redefs [p/process (fake-claude [] out 0)]
            (is (= last-text (worker/run {:agent "claude" :repo config/*cwd*
                                          :on-session #(swap! sessions conj %)} "test")))
            (is (= [id] @sessions))))))))

(deftest claude-diagnostics
  (tu/with-isolated-config
    (let [good (result-event "READY 123 private")
          api-error (result-event "private provider message" {:is_error true :api_error_status 404})]
      (doseq [[out exit expected]
              [[(lines good) 1 "claude run failed with exit 1"]
               [(lines api-error) 1 "exit 1: API status 404"]
               [(lines api-error) 0 "claude run failed: API status 404"]
               [(lines good api-error) 0 "API status 404"]
               ;; A background command can start another turn after an error.
               [(lines api-error claude-init good) 0 "claude run failed: API status 404"]
               [(lines (assoc api-error :api_error_status "private")) 0 "error result"]
               [(lines (dissoc good :is_error)) 0 "error result"]
               [(lines (assoc good :subtype "private_subtype")) 0 "error result"]
               [(lines (result-event " ")) 0 "missing final answer"]
               [(lines (result-event {:text "private"})) 0 "missing final answer"]
               ;; READY in assistant text or tool output is not an answer.
               [(lines {:type "assistant" :message {:content [{:type "text" :text "READY 123 private"}]}}
                       {:type "user" :message {:content [{:type "tool_result" :content "READY 123 private"}]}})
                0 "missing final answer"]
               [(str (lines good) "\nprivate invalid output") 0 "invalid JSON"]]]
        (with-redefs [p/process (fake-claude [] (str (lines claude-init) "\n" out) exit)]
          (let [message (try (worker/run {:agent "claude" :repo config/*cwd*} "private prompt")
                             (catch Exception e (ex-message e)))]
            (is (str/includes? message expected) message)
            (is (not (str/includes? message "private")))))))))

(deftest claude-needs-auto-mode
  (tu/with-isolated-config
    (let [process p/process
          good (result-event "READY 123 private")
          manual {:type "system" :subtype "status" :permissionMode "default"}
          run #(try (worker/run {:agent "claude" :repo config/*cwd*} "test")
                    (catch Exception e (ex-message e)))]
      ;; Claude 2.1.358 first reports auto, then the real mode in a status event.
      (doseq [events [[claude-init manual good]
                      [(assoc claude-init :permissionMode "default") good]
                      [(dissoc claude-init :permissionMode) good]
                      [claude-init good (assoc claude-init :permissionMode "default") good]]]
        (let [started (atom nil)]
          ;; This worker would go on for a minute: the runner must kill it.
          (with-redefs [p/process (fn [opts & _]
                                    (reset! started
                                            (process opts "bb" "-e"
                                                     "(println (first *command-line-args*)) (Thread/sleep 60000)"
                                                     (apply lines events))))]
            (let [begin (System/nanoTime)
                  message (run)]
              (is (str/includes? message "auto mode is unavailable") message)
              (is (not (str/includes? message "private")))
              (is (< (/ (- (System/nanoTime) begin) 1e9) 30))
              (is (not (p/alive? @started)))))))
      (with-redefs [p/process (fake-claude [] (lines good) 0)]
        (is (str/includes? (run) "auto mode was not confirmed"))))))

(deftest claude-stops-before-a-slow-save
  (tu/with-isolated-config
    (let [process p/process
          id (str (random-uuid))
          init (assoc claude-init :session_id id)
          run (fn [events on-session]
                (let [started (promise)]
                  (with-redefs [p/process (fn [opts & _]
                                            (let [proc (process opts "bb" "-e"
                                                                "(println (first *command-line-args*)) (Thread/sleep 60000)"
                                                                (apply lines events))]
                                              (deliver started proc)
                                              proc))]
                    (try (worker/run {:agent "claude" :repo config/*cwd*
                                      :on-session #(on-session @started %)} "test")
                         (catch Exception e (ex-message e))))))]
      ;; The mode can be wrong in the event that has the ID, or in the one after it.
      (doseq [events [[(assoc init :permissionMode "default")]
                      [init {:type "system" :subtype "status" :permissionMode "default"}]]]
        (let [saved (atom nil)
              ;; This save only finishes once the worker is dead, or after 20 seconds.
              message (run events (fn [proc id]
                                    (let [dead? (.waitFor ^Process (:proc proc) 20
                                                          java.util.concurrent.TimeUnit/SECONDS)]
                                      (reset! saved [id dead?]))))]
          (is (str/includes? message "auto mode is unavailable") message)
          (is (= [id true] @saved) "killed during the save, which still completes")))
      (let [message (run [init] (fn [_ _] (throw (ex-info "private path" {}))))]
        (is (str/includes? message "could not save the session") message)
        (is (not (str/includes? message "private")))))))

(deftest worker-stop-reasons
  (when (fs/which "git")
    (doseq [[answer expected]
            [["BLOCKED tests failed" "BLOCKED: tests failed"]
             ["BLOCKED tests failed token=private" "BLOCKED: other blocker"]
             ["READY private" "malformed worker reply"]
             [(str "READY " (apply str (repeat 40 "0")) " private") "verification failed"]
             [nil "opencode run failed with exit 1: provider.auth"]]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (tu/temp-dir)
              calls (atom 0)
              reply (fn [_]
                      (swap! calls inc)
                      [(str (step "first" "private transcript" "tool-calls") "\n"
                            (if answer (step "last" answer "stop")
                                (json/generate-string {:type "error" :error {:type "provider.auth"
                                                                             :message "private"}})))
                       (if answer 0 1)])]
          (git "init" "--bare" "-q" remote)
          (git "remote" "add" "origin" remote)
          (with-redefs [p/process (fake-opencode reply)]
            (let [r (start root "opencode" "--grant" "commit,push")
                  run (latest root)
                  {:keys [id failure status]} run
                  state (slurp (str (fs/path (config/state-dir) "runs" (str id ".edn"))))
                  listing (:out (command root "runs"))
                  detail (report root id)]
              (is (= [1 "failed" 0 1] [(:exit r) status (finished-count run) @calls]))
              (is (str/includes? (:err r) failure))
              (is (str/includes? listing (str "0/2  feature  0/1/1  " failure)))
              (is (str/includes? failure expected))
              (is (str/includes? failure (str "agent resume " id)))
              (is (str/includes? (-> detail :attempts first :failure) expected))
              (is (not (str/includes? (str r state listing detail) "private")))
              (is (empty? (git "ls-remote" "origin")))
              (is (fs/exists? (fs/path root "in-progress" "T1.md")))
              (is (fs/exists? (fs/path root "open" "T2.md"))))))))))

(deftest refuse-failed-or-invalid-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            answer (atom nil)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _] (str "READY " (git "rev-parse" "HEAD") " " @answer))]
          (doseq [[reply reason] [["[tests=failed] private" "BLOCKED: tests failed"]
                                  ["[ tests=failed ] private" "BLOCKED: tests failed"]
                                  ["[ tests=passed ] private" "malformed worker reply"]
                                  ["[tests=passed] private [tests=failed]" "BLOCKED: tests failed"]
                                  ["[tests=unknown] private" "malformed worker reply"]
                                  ["[tests=passed]" "malformed worker reply"]]]
            (reset! answer reply)
            (let [r (if-let [id (:id (latest root))]
                      (command root "resume" id)
                      (start root "codex" "--grant" "commit,push"))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) reason))
              (is (not (str/includes? (:err r) "private")))
              (is (zero? (finished-count (latest root))))
              (is (empty? (git "ls-remote" "origin"))))))))))

(deftest test-markers-allow-prose-about-tests
  (doseq [[outcome summary] [[:passed "[tests=passed] Fix the [tests] heading in the docs"]
                             [:not-run "[tests=not-run] Rename [tests/unit]"]
                             [nil "Fix the [tests] heading"]
                             [:failed "[tests=passed] private [tests=failed]"]
                             [:failed "[tests=passed] private [\ttests = failed ]"]
                             [:failed "[\u00a0tests=failed ] private"]
                             [:malformed "tests=failed private"]
                             [:malformed "  [ tests ] private"]
                             [:malformed "[tests=passed] private [ tests=unknown ]"]
                             [:malformed "[tests=passed] private [tests=not-run]"]
                             [:malformed "[tests] private"]
                             [:malformed "private [tests failed]"]
                             [:malformed "private [tests=passed]"]]]
    (is (= outcome (#'batch/test-outcome summary)) summary)))

(deftest worker-test-results-need-an-explicit-marker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (is (str/includes? prompt "[tests=passed]"))
                                   (is (str/includes? prompt "[tests=not-run]"))
                                   (if (= "T1" item)
                                     (str (ready) ", only 2 of 8 tests passed")
                                     (str "READY " (git "rev-parse" "HEAD") " [tests=not-run] reviewed docs")))]
          (is (zero? (:exit (start root "codex" "--grant" "commit"))))
          (is (= ["clean HEAD" "clean HEAD; worker: tests not run"]
                 (mapv :verification (:attempts (report root (:id (latest root))))))))))))

(deftest opencode-failure-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            reply (fn [prompt]
                    (swap! calls conj prompt)
                    [(str (json/generate-string {:type "step_start" :sessionID (str "ses_example0" (count @calls))}) "\n"
                          (step "progress" (ready) "tool-calls") "\n"
                          (json/generate-string {:type "tool_use" :part {:output (ready)}}) "\n"
                          (step "final" (if (= 1 (count @calls)) "BLOCKED tests failed"
                                            (str "READY " (git "rev-parse" "HEAD")
                                                 " [tests=passed] private")) "stop")) 0])]
        (with-redefs [p/process (fake-opencode reply)]
          (is (= 1 (:exit (start root "opencode" "--grant" "commit"))))
          (let [run (latest root)
                {:keys [id status]} run
                by (item-by run "T1")]
            (is (= "failed" status))
            (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
            (is (fs/exists? (fs/path root "open" "T2.md")))
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r))
            (is (= "done" (:status (latest root))))
            (is (nil? (:failure (latest root))))
            (is (= 3 (count @calls)))
            (let [detail (report root id)
                  text (:out (command root "report" id))
                  [failed resumed] (:attempts detail)]
              (is (= "ses_example01" (:session failed)))
              (is (= "ses_example02" (:session resumed)))
              (is (= by (:by failed) (:by resumed)))
              (let [[first-claim retry-claim] (map #(item/field (item/parse %) "Claimed") @calls)]
                (is (some? first-claim))
                (is (= first-claim retry-claim)))
              (is (= (git "rev-parse" "HEAD") (:sha resumed)))
              (is (= "clean HEAD; worker: tests passed" (:verification resumed)))
              (is (str/includes? text "BLOCKED: tests failed"))
              (is (str/includes? text "ses_example02"))
              (is (not (str/includes? (str detail text) "private"))))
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
            (is (= 0 (finished-count (latest root))))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))

(defn- write! [file text]
  (let [path (fs/path config/*cwd* file)]
    (fs/create-dirs (fs/parent path))
    (spit (str path) text)))

(defn- content [file] (slurp (str (fs/path config/*cwd* file))))

(defn- bare-origin! []
  (let [remote (tu/temp-dir)]
    (git "init" "--bare" "-q" remote)
    (git "remote" "add" "origin" remote)
    remote))

(defn- interrupt!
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

(defn- tracked-files! []
  (write! "staged.txt" "old")
  (write! "unstaged.txt" "old")
  (git "add" "staged.txt" "unstaged.txt")
  (git "commit" "-qm" "files"))

(defn- partial-work! []
  (write! "staged.txt" "new")
  (git "add" "staged.txt")
  (write! "unstaged.txt" "new")
  (write! "assets/my scene.bin" "\u0000\u0001binary"))

(def ^:private partial-paths ["staged.txt" "unstaged.txt" "assets/my scene.bin"])

(deftest recover-interrupted-work
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            remote (bare-origin!)
            base (git "rev-parse" "HEAD")
            ref "refs/heads/feature"
            id (interrupt! root "commit,push" partial-work!)
            before (git "status" "--porcelain")
            prompts (atom [])]
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (swap! prompts conj [item prompt])
                                   (when (= "T1" item)
                                     (apply git "add" partial-paths)
                                     (git "commit" "-qm" "finished"))
                                   (ready))]
          ;; Plain resume keeps refusing, also a second time, and says how to go on.
          (dotimes [_ 2]
            (let [r (command root "resume" id)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "working tree has changes"))
              (is (str/includes? (:err r) (str "agent resume " id " --recover-worktree T1")))))
          (is (empty? @prompts))
          (is (= before (git "status" "--porcelain")))
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (zero? (:exit r)) r)))
        (is (= ["T1" "T2"] (map first @prompts)))
        (let [[[_ recovery] [_ later]] @prompts]
          (doseq [line ["M  \"staged.txt\"" " M \"unstaged.txt\"" "?? \"assets/my scene.bin\""]]
            (is (str/includes? recovery (str "\n" line "\n"))))
          (is (str/includes? recovery "check it against T1"))
          (is (not (str/includes? later "uncommitted changes"))))
        (is (= ["interrupted" "failed" "failed" "done" "done"]
               (mapv :outcome (:attempts (report root id)))))
        (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" ref)))
        (is (= (set partial-paths)
               (set (str/split-lines (git "diff" "--name-only" base "HEAD")))))))))

(deftest recovery-keeps-unrelated-work
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            _ (bare-origin!)
            id (interrupt! root "commit,push" #(do (partial-work!) (write! "notes.txt" "mine")))
            recover #(command root "resume" id "--recover-worktree" "T1")
            before (git "status" "--porcelain")
            unpushed? #(empty? (git "ls-remote" "origin"))]
        (with-redefs [worker/run (fn [_ prompt]
                                   (is (str/includes? prompt "?? \"notes.txt\""))
                                   "BLOCKED unrelated change")]
          (let [r (recover)]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "BLOCKED: unrelated change"))
            (is (str/includes? (:err r) "Move out what does not belong to T1"))
            (is (str/includes? (:err r) (str id " --recover-worktree T1")))))
        (is (= before (git "status" "--porcelain")))
        (is (= "mine" (content "notes.txt")))
        ;; A worker that commits its part but leaves a change behind is not done.
        (with-redefs [worker/run (fn [_ _]
                                   (apply git "add" partial-paths)
                                   (git "commit" "-qm" "finished")
                                   (ready))]
          (is (str/includes? (:err (recover)) "verification failed: working tree has changes")))
        (is (= "mine" (content "notes.txt")))
        ;; Neither is one that gets a clean tree by throwing a change away.
        (with-redefs [worker/run (fn [_ _]
                                   (fs/delete (fs/path config/*cwd* "notes.txt"))
                                   (ready))]
          (let [r (recover)]
            (is (str/includes? (:err r) "the commits leave out changes"))
            (is (str/includes? (:err r) "\"notes.txt\""))
            (is (not (str/includes? (str (report root id)) "notes.txt")))))
        (is (unpushed?))
        (is (zero? (finished-count (latest root))))))))

(deftest recovery-keeps-other-checks
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            _ (bare-origin!)
            base (git "rev-parse" "HEAD")
            id (interrupt! root "commit,push" partial-work!)
            before (git "status" "--porcelain")
            refused (fn [message]
                      (let [r (command root "resume" id "--recover-worktree" "T1")]
                        (is (= 1 (:exit r)))
                        (is (str/includes? (:err r) message) r)))]
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (git "checkout" "-qb" "other")
          (refused "expected checked-out branch feature")
          (git "checkout" "-q" "feature")
          ;; Another history on the branch, with the changes still in place.
          (let [orphan (git "commit-tree" "-m" "unrelated" "HEAD^{tree}")]
            (git "update-ref" "refs/heads/feature" orphan)
            (refused "local HEAD changed since checkpoint")
            (git "push" "-q" "origin" (str orphan ":refs/heads/feature"))
            (git "update-ref" "refs/heads/feature" base)
            (refused "remote branch changed since checkpoint")))
        (is (= before (git "status" "--porcelain")))))))

(deftest recovery-is-for-the-interrupted-item-only
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            id (interrupt! root "commit" partial-work!)
            workers (atom [])
            refused #(let [r (command root "resume" id "--recover-worktree" "T2")]
                       (is (= 1 (:exit r)))
                       (is (str/includes? (:err r) "No worker was interrupted on T2") r))]
        ;; Changes that appear between the items are nobody's interrupted work.
        (with-redefs [cmd/session-end (let [end cmd/session-end]
                                        (fn [ctx] (write! "late.txt" "mine") (end ctx)))
                      worker/run (fn [{:keys [item]} _]
                                   (swap! workers conj item)
                                   (apply git "add" partial-paths)
                                   (git "commit" "-qm" "finished")
                                   (ready))]
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "working tree has changes"))))
        (is (= [["T1"] 1] [@workers (finished-count (latest root))]))
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (refused)
          (refused))
        (is (= "mine" (content "late.txt")))
        (fs/delete (fs/path config/*cwd* "late.txt"))
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (swap! workers conj item)
                                   (ready))]
          (is (zero? (:exit (command root "resume" id)))))
        (is (= ["T1" "T2"] @workers))))))

;; ------------------------------------------------- a workspace inside the checkout

(defn- inside-ws!
  "A workspace at dir in the checkout (\"\" for the checkout itself) with two items. how says what
  Git knows of it: :tracked, :untracked or :ignored. Returns its root."
  [dir how]
  (git-init!)
  (let [root (str (if (= "" dir) config/*cwd* (fs/path config/*cwd* dir)))
        prompt (str (fs/path (tu/temp-dir) "prompt.txt"))
        cfile (str (fs/path root "config.edn"))
        ok! #(is (zero? (:exit %)) %)]
    (ok! (run-cli "init" root "--prefix" "T" "--force"))
    (spit cfile (pr-str (assoc (read-string (slurp cfile)) :resources {:static ["repo"]})))
    ;; tu/add! would put its prompt file in the checkout.
    (spit prompt "Do it")
    (doseq [title ["first" "second"]]
      (ok! (run-cli "add" "--root" root "--title" title "--prompt-file" prompt "--resources" "repo")))
    (write! "src/code.txt" "old")
    (git "add" "src")
    (case how
      :tracked (git "add" "-A")
      :untracked nil
      :ignored (spit (str (fs/path config/*cwd* ".git" "info" "exclude")) (str "/" dir "/\n")))
    (git "commit" "-qm" "files")
    root))

(defn- commit-work!
  "A worker that edits one code file and commits it by name."
  [{:keys [item]} _]
  (let [file (str "src/" item ".txt")]
    (write! file "work")
    (git "add" file)
    (git "commit" "-qm" item)
    (ready)))

(defn- both-done? [root]
  (= #{"T1.md" "T2.md"} (set (map (comp str fs/file-name) (fs/glob (fs/path root "done") "**.md")))))

(deftest workspace-inside-the-checkout
  (when (fs/which "git")
    (doseq [how [:tracked :untracked :ignored]]
      (tu/with-isolated-config
        (let [root (inside-ws! "todo" how)
              prompts (atom [])]
          ;; A pointer to the workspace is taskdock's own file too.
          (write! ".taskdock.edn" "{:root \"todo\"}")
          (with-redefs [worker/run (fn [batch prompt] (swap! prompts conj prompt) (commit-work! batch prompt))]
            (let [r (start root "codex" "--grant" "commit")]
              (is (zero? (:exit r)) (pr-str [how r]))))
          (is (both-done? root) (str how))
          (is (= 2 (count @prompts)))
          (doseq [p @prompts]
            (is (str/includes? p "\"todo\", \".taskdock.edn\""))
            (is (str/includes? p "by name, never with git add -A"))))))))

(deftest pushed-commits-leave-out-the-workspace
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (inside-ws! "todo" :tracked)
            remote (bare-origin!)
            base (git "rev-parse" "HEAD")]
        (with-redefs [worker/run commit-work!]
          (let [r (start root "codex" "--grant" "commit,push")]
            (is (zero? (:exit r)) r)))
        (is (both-done? root))
        (is (= #{"src/T1.txt" "src/T2.txt"}
               (set (str/split-lines (git "--git-dir" remote "diff" "--name-only" base "feature")))))
        (is (str/includes? (git "status" "--porcelain") "todo/") "the runner did not commit the moves")))))

(deftest resume-after-own-moves-stopped-the-run
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (inside-ws! "todo" :tracked)]
        ;; Without its list of own files the runner stops on its own claim, as older versions did.
        (with-redefs [batch/own-paths (constantly [])
                      worker/run (fn [& _] (is false "no worker may start"))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit")) "working tree has changes")))
        (is (fs/exists? (fs/path root "in-progress" "T1.md")))
        (with-redefs [worker/run commit-work!]
          (let [r (command root "resume" (:id (latest root)))]
            (is (zero? (:exit r)) r)))
        (is (both-done? root))))))

(deftest code-changes-still-stop-the-run
  (when (fs/which "git")
    (doseq [[dir how] [["todo" :tracked] ["todo" :untracked] ["" :tracked]]
            file ["src/code.txt" "src/new file.txt"]]
      (tu/with-isolated-config
        (let [root (inside-ws! dir how)
              clean! #(if (= file "src/code.txt") (git "checkout" "--" file) (fs/delete (fs/path config/*cwd* file)))
              stopped (fn [r]
                        (is (= 1 (:exit r)))
                        (is (str/includes? (:err r) "working tree has changes") r)
                        (is (str/includes? (:err r) (str "uncommitted changes: " (pr-str file) "\n")) r))]
          (write! file "changed")
          (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
            (stopped (start root "codex" "--grant" "commit")))
          (is (nil? (latest root)))
          (clean!)
          (with-redefs [worker/run (fn [_ _] (write! file "changed") (ready))]
            (stopped (start root "codex" "--grant" "commit")))
          (is (= 0 (finished-count (latest root))))
          (let [text (:out (command root "report" (:id (latest root))))]
            (is (str/includes? text "working tree has changes"))
            (is (not (str/includes? text file)))))))))

(deftest many-changes-are-counted
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (inside-ws! "todo" :untracked)]
        (doseq [n (range 1 8)] (write! (str "new" n) "x"))
        (let [err (:err (start root "codex" "--grant" "commit"))]
          (is (str/includes? err "\"new5\" and 2 more"))
          (is (not (str/includes? err "new6"))))))))

(deftest workspace-is-the-checkout
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (inside-ws! "" :tracked)]
        (with-redefs [worker/run (fn [batch prompt]
                                   ;; Another session can write to a ticket during the run.
                                   (write! "writes.log" "{}\n")
                                   (commit-work! batch prompt))]
          (let [r (start root "codex" "--grant" "commit")]
            (is (zero? (:exit r)) r)))
        (is (both-done? root))))))

(deftest locks-folder-inside-the-checkout
  (when (fs/which "git")
    (doseq [[locks own] [["../locks" ["todo" "locks" ".taskdock.edn"]]
                         ;; The checkout as locks folder must not hide the code.
                         [".." ["todo" ".taskdock.edn"]]]]
      (tu/with-isolated-config
        (let [root (inside-ws! "todo" :ignored)
              cfile (str (fs/path root "config.edn"))]
          (spit cfile (pr-str (assoc (read-string (slurp cfile)) :locks-dir locks)))
          (is (= own (#'batch/own-paths {:repo config/*cwd* :workspace root})))
          (when (= locks "../locks")
            (with-redefs [worker/run commit-work!]
              (let [r (start root "codex" "--grant" "commit")]
                (is (zero? (:exit r)) r)))))))))

(deftest checkout-behind-a-symlink
  (when (and (fs/which "git") (not (tu/windows?)))
    (tu/with-isolated-config
      (let [link (str (fs/path (tu/temp-dir) "link"))]
        (fs/create-sym-link link config/*cwd*)
        ;; Git reports the real path of the checkout; the workspace path keeps the link.
        (binding [config/*cwd* link]
          (let [root (inside-ws! "todo" :tracked)]
            (is (str/starts-with? root link))
            (with-redefs [worker/run commit-work!]
              (let [r (start root "codex" "--grant" "commit")]
                (is (zero? (:exit r)) r)))
            (is (both-done? root))))))))

;; ------------------------------------------------- Phase 2a: DAG checkpoint, pure derivation & recovery

(deftest derive-item-status-and-shared-branch-head-gating
  (let [repo "/tmp/repo"
        base-item (fn [id & [overrides]]
                    (merge {:id id
                            :mode :shared-branch
                            :checkout "app"
                            :repo repo
                            :branch "feature"
                            :grants #{:commit}
                            :locks ["app"]
                            :execution {:stage :pending :by nil :ready nil}
                            :publication {:stage :pending :pushed-sha nil}
                            :completion {:stage :pending :target-state nil}
                            :history []}
                           overrides))
        items {"T1" (base-item "T1")
               "T2" (base-item "T2")
               "T3" (base-item "T3")}
        cursor {:repo repo :branch "feature" :push? false :order ["T1" "T2" "T3"]
                :head "aaa111" :upstream nil}
        sbs {repo cursor}
        now (java.time.LocalDateTime/of 2026 12 29 12 0)
        derive (fn [m]
                 (batch/derive-item-status
                  (merge {:run-id "run-1"
                          :items items
                          :shared-branches sbs
                          :unmet-waits []
                          :now now
                          :git-state {:branch "feature" :head "aaa111" :dirty? false :descends-cursor? true}
                          :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{}}}
                         m)))]
    (testing "shared-branch cursor head advances past :done, :blocked and :skipped"
      (is (= "T1" (batch/shared-branch-head-id items cursor)))
      (is (= "T2" (batch/shared-branch-head-id
                   (assoc-in items ["T1" :completion :stage] :done) cursor)))
      (is (= "T3" (batch/shared-branch-head-id
                   (-> items
                       (assoc-in ["T1" :completion :stage] :blocked)
                       (assoc-in ["T2" :completion :stage] :skipped))
                   cursor)))
      (is (nil? (batch/shared-branch-head-id
                 (-> items
                     (assoc-in ["T1" :completion :stage] :done)
                     (assoc-in ["T2" :completion :stage] :skipped)
                     (assoc-in ["T3" :completion :stage] :done))
                 cursor))))

    (testing "shared-branch-paused? is derived from whether cursor head is :failed"
      (is (true? (batch/shared-branch-paused? items cursor {"T1" {:status :failed} "T2" {:status :waiting}})))
      (is (false? (batch/shared-branch-paused? items cursor {"T1" {:status :runnable} "T2" {:status :waiting}})))
      (is (false? (batch/shared-branch-paused? items cursor {"T1" {:status :waiting} "T2" {:status :waiting}})))
      ;; State drift on an earlier :done item keeps it as cursor head and pauses the branch.
      (let [done-items (assoc-in items ["T1" :completion :stage] :done)
            live-map {"T1" {:id "T1" :state :open} "T2" {:id "T2" :state :open}}]
        (is (= "T1" (batch/shared-branch-head-id done-items cursor live-map)))
        (is (= {:status :waiting :reason :waiting-branch}
               (select-keys (derive {:items done-items
                                     :item-facts (done-items "T2")
                                     :live-item (live-map "T2")
                                     :live-items live-map})
                            [:status :reason])))
        (is (true? (batch/shared-branch-paused? done-items cursor
                                                {"T1" {:status :failed} "T2" {:status :waiting}}
                                                live-map)))))

    (testing "active item derives :running"
      (is (= :running (:status (derive {:item-facts (items "T1")
                                        :live-item {:id "T1" :state :in-progress}
                                        :active? true})))))

    (testing "cursor head item is :runnable; later items on the shared branch are :waiting (:waiting-branch)"
      (is (= {:status :runnable :action :run-item}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open}})
                          [:status :action])))
      (is (= {:status :waiting :reason :waiting-branch}
             (select-keys (derive {:item-facts (items "T2")
                                   :live-item {:id "T2" :state :open}
                                   ;; Even when the shared checkout is dirty, T2 waits behind T1.
                                   :git-state {:branch "feature" :head "aaa111" :dirty? true
                                               :dirty-paths [[" M" "a.txt"]] :descends-cursor? true}})
                          [:status :reason]))))

    (testing "waiting sub-reasons: :blocked, :waiting-on-dep, :waiting-external"
      (is (= {:status :waiting :reason :blocked}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :blocked}})
                          [:status :reason])))
      (is (= {:status :waiting :reason :waiting-on-dep}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open}
                                   :unmet-waits [{:id "T9" :state :open}]})
                          [:status :reason])))
      (is (= {:status :waiting :reason :waiting-external}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open :not-before "2099-01-01"}})
                          [:status :reason]))))

    (testing "recovery obligations: dirty tree, claimed-by-other, Needs from the user, stale :ready, state drift"
      (let [interrupted-t1 (assoc-in (items "T1") [:execution :stage] :worker-started)
            dirty-git {:branch "feature" :head "aaa111" :dirty? true
                       :dirty-paths [[" M" "x.clj"]] :descends-cursor? true}
            d-fail (derive {:item-facts interrupted-t1 :live-item {:id "T1" :state :in-progress :claimed-by nil}
                            :git-state dirty-git})
            d-ok (derive {:item-facts interrupted-t1 :live-item {:id "T1" :state :in-progress :claimed-by nil}
                          :git-state dirty-git :resume-opts {:recover-worktree #{"T1"} :retry-item #{} :skip-item #{}}})]
        (is (= [:failed :dirty-worktree u/exit-error] [(:status d-fail) (:reason d-fail) (:exit d-fail)]))
        (is (= [:runnable :run-item true] [(:status d-ok) (:action d-ok) (:recover? d-ok)])))

      (let [claimed (derive {:item-facts (assoc-in (items "T1") [:execution :by] "codex-1")
                             :live-item {:id "T1" :state :in-progress :claimed-by "other-session"}})]
        (is (= [:failed :claimed-by-other] [(:status claimed) (:reason claimed)])))

      (let [needs (derive {:item-facts (items "T1")
                           :live-item {:id "T1" :state :open :needs "Which API?" :path "/tmp/T1.md"}})]
        (is (= [:failed :needs-from-user] [(:status needs) (:reason needs)])))

      (let [verified-t1 (assoc (items "T1") :execution {:stage :verified :by "codex-1"
                                                        :ready {:sha "bbb222" :summary "ok" :work-digest "d1"}})
            stale (derive {:item-facts verified-t1
                           :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                           :live-work-digest "d2"})
            retried (derive {:item-facts verified-t1
                             :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                             :live-work-digest "d2"
                             :resume-opts {:recover-worktree #{} :retry-item #{"T1"} :skip-item #{}}})]
        (is (= [:failed :stale-ready u/exit-manual] [(:status stale) (:reason stale) (:exit stale)]))
        (is (= [:runnable :retry-item] [(:status retried) (:action retried)])))

      (doseq [stage [:done :skipped :blocked]]
        (let [drifted-t1 (assoc-in (items "T1") [:completion :stage] stage)
              d (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}})
              d-skip (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}
                              :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{"T1"}}})
              d-retry (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}
                               :resume-opts {:recover-worktree #{} :retry-item #{"T1"} :skip-item #{}}})]
          (is (= [:failed :state-drift u/exit-manual] [(:status d) (:reason d) (:exit d)]) stage)
          (is (= [:runnable :skip-item] [(:status d-skip) (:action d-skip)]) stage)
          (is (= [:runnable :retry-item] [(:status d-retry) (:action d-retry)]) stage))))

    (testing "derive-terminal-status covers :done, :paused, :waiting, :failed (exit 1 & exit 4)"
      (is (= {:status :done :exit u/exit-ok}
             (batch/derive-terminal-status ["T1" "T2"]
                                           {"T1" {:status :finished} "T2" {:status :finished}} false)))
      (is (= {:status :paused :exit u/exit-ok}
             (batch/derive-terminal-status ["T1" "T2"]
                                           {"T1" {:status :finished} "T2" {:status :runnable}} true)))
      (is (= {:status :waiting :exit u/exit-unavailable}
             (batch/derive-terminal-status ["T1" "T2"]
                                           {"T1" {:status :finished} "T2" {:status :waiting}} false)))
      (is (= {:status :failed :exit u/exit-error}
             (batch/derive-terminal-status ["T1" "T2"]
                                           {"T1" {:status :failed :exit u/exit-error} "T2" {:status :waiting}} true)))
      (is (= {:status :failed :exit u/exit-manual}
             (batch/derive-terminal-status ["T1" "T2"]
                                           {"T1" {:status :failed :exit u/exit-manual} "T2" {:status :waiting}} false))))))

(deftest externally-blocked-then-unblocked-preserves-obligations
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            id (interrupt! root "commit" partial-work!)
            by (item-by (latest root) "T1")
            ckpt-path (fs/path (config/state-dir) "runs" (str id ".edn"))]
        ;; Externally block the interrupted dirty item.
        (is (zero? (:exit (run-cli "block" "--root" root "--by" by "T1" "--reason" "waiting on infra"))))
        ;; Resume sees T1 is blocked -> :waiting (exit 2), preserving :execution facts intact!
        (let [r (command root "resume" id)]
          (is (= u/exit-unavailable (:exit r)) r)
          (is (= "waiting" (:status (latest root)))))
        (let [saved (config/read-edn-file ckpt-path)]
          (is (= :worker-started (get-in saved [:items "T1" :execution :stage])))
          (is (= by (get-in saved [:items "T1" :execution :by]))))
        ;; Unblock T1 -> plain resume automatically re-derives dirty-worktree obligation!
        (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
        (with-redefs [worker/run (fn [& _] (is false "must not start worker without --recover-worktree"))]
          (let [r (command root "resume" id)]
            (is (= u/exit-error (:exit r)) r)
            (is (str/includes? (:err r) "working tree has changes"))
            (is (str/includes? (:err r) "--recover-worktree T1"))))
        ;; Passing --recover-worktree T1 recovers the dirty files and completes the run.
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (when (= "T1" item)
                                     (apply git "add" partial-paths)
                                     (git "commit" "-qm" "recovered"))
                                   (ready))]
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))))))))

(deftest state-drift-recovery
  (when (fs/which "git")
    (testing "reopening a completed item fails with exit 4 and clears on restore, --skip-item, or --retry-item"
      (doseq [resolution [:restore :skip :retry]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo")
                calls (atom [])]
            (with-redefs [worker/run (fn [{:keys [id item]} _]
                                       (swap! calls conj item)
                                       (when (= "T1" item)
                                         (git "commit" "--allow-empty" "-qm" "t1")
                                         (is (zero? (:exit (command root "stop" id)))))
                                       (ready))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature"
                                         "--items" "T1,T2" "--grant" "commit")))))
            (let [id (:id (latest root))
                  done-file (first (fs/glob (fs/path root "done") "**/T1.md"))
                  open-file (fs/path root "open" "T1.md")]
              (is (some? done-file))
              ;; Simulate reopening T1 back to open/ (state drift).
              (fs/move done-file open-file)
              (with-redefs [worker/run (fn [& _] (is false "no worker on state drift"))]
                (let [r (command root "resume" id)]
                  (is (= u/exit-manual (:exit r)) (pr-str [resolution r]))
                  (is (str/includes? (:err r) "was done in this run but is now open"))))
              (case resolution
                :restore
                (do
                  (fs/move open-file done-file)
                  (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
                    (let [r (command root "resume" id)]
                      (is (zero? (:exit r)) r)
                      (is (= ["T1" "T2"] @calls))
                      (is (= "done" (:status (latest root)))))))

                :skip
                ;; Pause on T2 once to verify a subsequent plain resume does NOT re-trigger
                ;; state drift on the explicitly skipped T1.
                (with-redefs [worker/run (fn [{:keys [item]} _]
                                           (swap! calls conj item)
                                           (if (= 2 (count @calls)) "BLOCKED needs a decision" (ready)))]
                  (let [r (command root "resume" id "--skip-item" "T1")]
                    (is (= 1 (:exit r)) r)
                    (is (fs/exists? open-file) "T1 stays open in workspace"))
                  (let [r (command root "resume" id)]
                    (is (zero? (:exit r)) r)
                    (is (fs/exists? open-file) "T1 still open in workspace")
                    (is (= "done" (:status (latest root))))
                    (is (= 2 (finished-count (latest root))))))

                :retry
                (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
                  (let [r (command root "resume" id "--retry-item" "T1")]
                    (is (zero? (:exit r)) r)
                    (is (= ["T1" "T1" "T2"] @calls))
                    (is (= "done" (:status (latest root))))))))))))))

(deftest waiting-on-external-dependency-then-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])]
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (swap! calls conj item)
                                   (when (= "T1" item)
                                     (add! root "external blocker")
                                     (is (zero? (:exit (run-cli "depend" "--root" root "T2" "--on" "T3")))))
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit")
                run (latest root)]
            (is (= u/exit-unavailable (:exit r)) r)
            (is (str/includes? (:err r) "T2 waits on T3"))
            (is (= "waiting" (:status run)))
            (is (= 1 (finished-count run)))
            (is (= ["T1"] @calls))
            ;; Plain resume while T3 is still open remains :waiting (exit 2).
            (let [r2 (command root "resume" (:id run))]
              (is (= u/exit-unavailable (:exit r2)) r2)
              (is (= ["T1"] @calls)))
            ;; Finish T3 externally, then resume completes T2.
            (is (zero? (:exit (run-cli "claim" "--root" root "--by" "alice-1" "T3"))))
            (is (zero? (:exit (run-cli "done" "--root" root "--by" "alice-1" "T3" "--result" "done"))))
            (let [r3 (command root "resume" (:id run))]
              (is (zero? (:exit r3)) r3)
              (is (= "done" (:status (latest root))))
              (is (= ["T1" "T2"] @calls)))))))))

(deftest resume-flags-and-skip-item
  (when (fs/which "git")
    (tu/with-isolated-config
      (git-init!)
      (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
            _ (add! root "first" "--resources" "repo")
            _ (add! root "second" "--resources" "repo")
            base (git "rev-parse" "HEAD")
            calls (atom [])]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "--allow-empty" "-qm" "unverified")
                                   "BLOCKED needs a decision")]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature"
                                   "--items" "T1,T2" "--grant" "commit")))))
        (let [id (:id (latest root))]
          (testing "unknown IDs and conflicting flag combinations are refused"
            (doseq [args [["resume" id "--skip-item" "T99"]
                          ["resume" id "--retry-item" "T99"]
                          ["resume" id "--recover-worktree" "T99"]]]
              (let [r (apply command root args)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "not in run"))))
            (let [r (command root "resume" id "--skip-item" "T1" "--retry-item" "T1")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "cannot combine --skip-item with --retry-item")))
            (let [r (command root "resume" id "--skip-item" "T1" "--recover-worktree" "T1")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "cannot combine --skip-item with --recover-worktree"))))

          (testing "--skip-item on :shared-branch refuses unverified commits ahead of cursor :head"
            (let [r (command root "resume" id "--skip-item" "T1")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "unverified commits ahead of checkpoint"))))

          (testing "after resetting HEAD to cursor, --skip-item releases locks without changing T1's state and runs T2"
            (git "reset" "-q" "--hard" base)
            (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
              (let [r (command root "resume" id "--skip-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= ["T2"] @calls))
                (is (= "done" (:status (latest root))))
                (is (= 2 (finished-count (latest root))))
                ;; T1 remains in-progress in the workspace, and its lock was released.
                (is (fs/exists? (fs/path root "in-progress" "T1.md")))
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))))))))))

(deftest draft-runs-report-and-exclusive-lock
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            entered (promise)
            release (promise)]
        ;; Verify exclusive OS .lock refuses a concurrent resume while a run is active.
        (with-redefs [worker/run (fn [{:keys [id item]} _]
                                   (when (= "T1" item)
                                     (deliver entered id)
                                     @release)
                                   (ready))]
          (let [fut (future (start root "codex" "--grant" "commit"))
                id (deref entered 10000 nil)]
            (is (some? id))
            (try
              (let [r (command root "resume" id)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "run already active")))
              (finally
                (deliver release true)))
            (is (zero? (:exit (deref fut 15000 nil))))))

        (let [id (:id (latest root))
              runs-text (:out (command root "runs"))
              report-text (:out (command root "report" id))
              ckpt-path (fs/path (config/state-dir) "runs" (str id ".edn"))]
          ;; agent runs format: RUN-ID  STATUS  FINISHED/TOTAL  TARGET-SUMMARY  ACTIVE/WAITING/FAILED
          (is (str/includes? runs-text (str id "  done  2/2  feature  0/0/0")))
          ;; agent report columns without worktrees.
          (is (str/includes? report-text
                             "ITEM  CHECKOUT  BRANCH  MR  RETRY  OUTCOME  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE"))
          ;; agent report works strictly offline even if items and git repo are gone.
          (fs/delete-tree (fs/path root "done"))
          (let [r (command root "report" id "--json" "-q")]
            (is (zero? (:exit r)) r)
            (let [data (json/parse-string (:out r) true)]
              (is (= "done" (:status data)))
              (is (= ["feature" "feature"] (mapv :branch (:attempts data))))))
          ;; When any item has :worktree, report includes the WORKTREE column.
          (let [saved (config/read-edn-file ckpt-path)]
            (spit (str ckpt-path) (pr-str (assoc-in saved [:items "T1" :worktree] "/tmp/wt/T1")))
            (let [wt-report (:out (command root "report" id))]
              (is (str/includes? wt-report
                                 "ITEM  CHECKOUT  BRANCH  WORKTREE  MR  RETRY  OUTCOME  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE"))
              (is (str/includes? wt-report "/tmp/wt/T1")))))))))

;; ------------------------------------------------- Phase 2b: 3-state :completing & :done-at enforcement

(defn- path-in-dir? [p dir-name]
  (boolean (some #{dir-name} (map str (fs/components p)))))

(defn- set-done-at! [root done-at]
  (let [cfile (str (fs/path root "config.edn"))]
    (spit cfile (pr-str (assoc (config/read-edn-file cfile) :done-at done-at)))))

(deftest done-at-policy-helpers-and-classify-completing
  (testing "target-completion-state matches all 5 policies across commit, push, open-mr, and :no-repo"
    (let [code-commit {:mode :shared-branch :grants #{:commit}}
          code-push {:mode :shared-branch :grants #{:commit :push}}
          code-mr {:mode :own-branch :grants #{:commit :push :open-mr}}
          no-repo {:mode :no-repo :grants #{}}]
      (doseq [[policy expected]
              [[:commit [:done :done :done :done]]
               [:push [:blocked :done :done :done]]
               [:mr-open [:blocked :blocked :done :done]]
               [:mr-merged [:blocked :blocked :blocked :done]]
               [:manual [:blocked :blocked :blocked :blocked]]]]
        (is (= expected
               (mapv #(batch/target-completion-state policy %) [code-commit code-push code-mr no-repo]))
            policy))))

  (testing "blocked-reason-text matches Section 5 table verbatim and never leaks worker summary"
    (let [mk (fn [mode grants]
               {:mode mode :branch "feature" :grants grants
                :execution {:ready {:sha "abc123" :summary "private worker prose"}}
                :publication {:mr {:ref "org/repo!7"}}})]
      (is (= "abc123 on feature; push manually"
             (batch/blocked-reason-text :push (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; push and open MR manually"
             (batch/blocked-reason-text :mr-open (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; open MR manually"
             (batch/blocked-reason-text :mr-open (mk :shared-branch #{:commit :push}))))
      (is (= "abc123 on feature; push, open MR and wait for merge"
             (batch/blocked-reason-text :mr-merged (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; open MR and wait for merge"
             (batch/blocked-reason-text :mr-merged (mk :shared-branch #{:commit :push}))))
      (is (= "waiting for merge of org/repo!7 (abc123)"
             (batch/blocked-reason-text :mr-merged (mk :own-branch #{:commit :push :open-mr}))))
      (is (= "abc123 on feature; confirm Done when and close manually"
             (batch/blocked-reason-text :manual (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; confirm Done when and close manually"
             (batch/blocked-reason-text :manual (mk :shared-branch #{:commit :push}))))
      (is (= "MR opened (org/repo!7, abc123); confirm Done when and close manually"
             (batch/blocked-reason-text :manual (mk :own-branch #{:commit :push :open-mr}))))
      (is (= "completed; confirm Done when and close manually"
             (batch/blocked-reason-text :manual (mk :no-repo #{}))))
      (is (not (str/includes? (batch/blocked-reason-text :manual (mk :shared-branch #{:commit})) "private")))))

  (testing "done-at-warning covers all 5 policies with exact blocked and transitive dependent counts"
    (let [mk-items (fn [grants]
                     {"T1" {:id "T1" :mode :shared-branch :grants grants}
                      "T2" {:id "T2" :mode :shared-branch :grants grants}
                      "T3" {:id "T3" :mode :shared-branch :grants grants}
                      "T4" {:id "T4" :mode :shared-branch :grants grants}
                      "T5" {:id "T5" :mode :shared-branch :grants grants}})
          order ["T1" "T2" "T3" "T4" "T5"]
          live {"T1" {:id "T1" :waits []}
                "T2" {:id "T2" :waits []}
                "T3" {:id "T3" :waits []}
                "T4" {:id "T4" :waits ["T1"]}
                "T5" {:id "T5" :waits ["T4"]}}
          no-deps (into {} (map (fn [id] [id {:id id :waits []}])) order)]
      (is (nil? (batch/done-at-warning :commit order (mk-items #{:commit}) live)))
      (is (nil? (batch/done-at-warning :push order (mk-items #{:commit :push}) live)))
      (is (= "warning: done-at is push, but this run does not push.\n3 items will be blocked after committing. 2 dependent items will wait for manual completion."
             (batch/done-at-warning :push order (mk-items #{:commit}) live)))
      (is (= "warning: done-at is mr-open, but this run cannot open MRs.\n3 items will be blocked after committing. 2 dependent items will wait for manual completion."
             (batch/done-at-warning :mr-open order (mk-items #{:commit}) live)))
      (is (= "warning: done-at is mr-open, but this run cannot open MRs.\n3 items will be blocked after pushing. 2 dependent items will wait for manual completion."
             (batch/done-at-warning :mr-open order (mk-items #{:commit :push}) live)))
      (is (= "warning: done-at is mr-merged, but this run cannot open MRs.\n3 items will be blocked after pushing. 2 dependent items will wait for manual completion."
             (batch/done-at-warning :mr-merged order (mk-items #{:commit :push}) live)))
      ;; :mr-merged with open-mr and :manual: no warning without dependents, warning with dependents.
      (let [mr-items (into {} (map (fn [id] [id {:id id :mode :own-branch :grants #{:commit :push :open-mr}}])) order)]
        (is (nil? (batch/done-at-warning :mr-merged order mr-items no-deps)))
        (is (str/includes? (batch/done-at-warning :mr-merged order mr-items live)
                           "3 items will be blocked waiting for merge. 2 dependent items will wait for manual completion.")))
      (is (nil? (batch/done-at-warning :manual order (mk-items #{:commit :push}) no-deps)))
      (is (str/includes? (batch/done-at-warning :manual order (mk-items #{:commit :push}) live)
                         "3 items will be blocked for manual confirmation. 2 dependent items will wait for manual completion."))))

  (testing "classify-completing distinguishes all 3 states, external finish, external block, and digest drift"
    (let [mk-facts (fn [target-state]
                     {:id "T1"
                      :execution {:stage :verified :by "codex-1"
                                  :ready {:sha "aaa111" :summary "ok" :work-digest "d1"}}
                      :completion {:stage :completing :target-state target-state}})]
      ;; State 1
      (is (= :state-1-ready (batch/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "codex-1"} "d1")))
      (is (= :state-1-stale (batch/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "codex-1"} "d2")))
      (is (= :manual-reconciliation (batch/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "other"} "d1")))
      ;; :done State 2 & State 3 & errors
      (is (= :state-2-rewrite (batch/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result nil :phase "working"} "d1")))
      (is (= :manual-reconciliation (batch/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result nil :phase "working"} "d2")))
      (is (= :state-3-cleanup (batch/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result "2026-12-30: ok" :phase nil} "d1")))
      (is (= :manual-reconciliation (batch/classify-completing (mk-facts :done) {:state :blocked :claimed-by nil} "d1")))
      ;; :blocked State 2 (even with historical Blocked by from prior unblock) & State 3 & external finish
      (is (= :state-2-rewrite (batch/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by "codex-1" :blocked-by "2026-12-28: old (unblocked 2026-12-29)"} "d1")))
      (is (= :manual-reconciliation (batch/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by "codex-1" :blocked-by "old"} "d2")))
      (is (= :state-3-cleanup (batch/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by nil :blocked-by "2026-12-30: new"} "d2")))
      (is (= :external-after-block (batch/classify-completing (mk-facts :blocked) {:state :done :result "2026-12-30: manual"} "d2")))
      (is (= :external-after-block (batch/classify-completing (mk-facts :blocked) {:state :dropped :result "2026-12-30: dropped"} "d2")))
      (is (= :manual-reconciliation (batch/classify-completing (mk-facts :blocked) {:state :open} "d1"))))))

(deftest completing-3-state-crash-recovery-done
  (when (fs/which "git")
    (testing "State 1 (before move), State 2 (after move before rewrite), and State 3 (after rewrite before cleanup) for cmd/done"
      (doseq [boundary [:state-1 :state-2 :state-3]]
        (tu/with-isolated-config
          (let [root (setup!)
                calls (atom [])
                orig-move fsx/move!
                orig-rewrite @#'files/rewrite-path!
                orig-end cmd/session-end
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (ready))]
            (with-redefs [worker/run worker-fn
                          fsx/move! (if (= :state-1 boundary)
                                      (fn [src dst]
                                        (if (path-in-dir? dst "done")
                                          (u/fail! 1 "crash before move")
                                          (orig-move src dst)))
                                      orig-move)
                          files/rewrite-path! (if (= :state-2 boundary)
                                                (fn [p f]
                                                  (if (path-in-dir? p "done")
                                                    (u/fail! 1 "crash before rewrite")
                                                    (orig-rewrite p f)))
                                                orig-rewrite)
                          cmd/session-end (if (= :state-3 boundary)
                                            (fn [_]
                                              (u/fail! 1 "crash before cleanup"))
                                            orig-end)]
              (let [r (start root "codex" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [boundary r]))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
                  ws (config/load-workspace root {} nil)
                  t1-before (files/get-item! ws "T1")]
              (is (= {:stage :completing :target-state :done} (get-in ckpt [:items "T1" :completion])) boundary)
              (case boundary
                :state-1
                (do
                  (is (= :in-progress (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))))

                :state-2
                (do
                  (is (= :done (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (nil? (:result t1-before)))
                  (is (some? (:phase t1-before)))
                  (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))))

                :state-3
                (do
                  (is (= :done (:state t1-before)))
                  (is (some? (:result t1-before)))
                  (is (nil? (:phase t1-before)))
                  (is (= :live (:state (session/read-session by))))))
              ;; Resume without injected crash: recovers T1 cleanly without re-running T1's worker, then finishes T2.
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) (pr-str [boundary r]))))
              (let [t1-after (files/get-item! ws "T1")
                    done-run (latest root)]
                (is (= ["T1" "T2"] @calls) (str boundary ": T1 worker must not re-run"))
                (is (= :done (:state t1-after)) boundary)
                (is (some? (:result t1-after)) boundary)
                (is (nil? (:phase t1-after)) boundary)
                (is (= :ended (:state (session/read-session by))) boundary)
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)) boundary)
                (is (= "done" (:status done-run)) boundary)
                (is (= 2 (finished-count done-run)) boundary)))))))

    (testing "external block during :done completion fails with exit 4 (distinct from runner block)"
      (tu/with-isolated-config
        (let [root (setup!)
              orig-move fsx/move!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        fsx/move! (fn [src dst]
                                    (if (path-in-dir? dst "done")
                                      (u/fail! 1 "crash before move")
                                      (orig-move src dst)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")]
            (is (zero? (:exit (run-cli "block" "--root" root "--by" by "T1" "--reason" "blocked by human"))))
            (with-redefs [worker/run (fn [& _] (is false "no worker on manual reconciliation"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "completing as done"))))))))

    (testing "concurrent edit in State 2 for :done fails with exit 4"
      (tu/with-isolated-config
        (let [root (setup!)
              orig-rewrite @#'files/rewrite-path!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        files/rewrite-path! (fn [p f]
                                              (if (path-in-dir? p "done")
                                                (u/fail! 1 "crash before rewrite")
                                                (orig-rewrite p f)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))
                done-file (first (fs/glob (fs/path root "done") "**/T1.md"))]
            (is (some? done-file))
            (spit (str done-file) (str (slurp (str done-file)) "\nConcurrent edit\n"))
            (let [r (command root "resume" id)]
              (is (= u/exit-manual (:exit r)) r)
              (is (str/includes? (:err r) "completing as done")))))))))

(deftest completing-3-state-crash-recovery-block-including-previously-unblocked
  (when (fs/which "git")
    (testing "State 1, State 2, and State 3 for cmd/block on a previously unblocked item"
      (doseq [boundary [:state-1 :state-2 :state-3]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]} :done-at :push}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo")
                ;; Block and unblock T1 so it carries a historical `Blocked by: ... (unblocked YYYY-MM-DD)` line.
                _ (is (zero? (:exit (run-cli "block" "--root" root "T1" "--reason" "earlier blocker"))))
                _ (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
                calls (atom [])
                t1-sha (atom nil)
                orig-move fsx/move!
                orig-rewrite @#'files/rewrite-path!
                orig-end cmd/session-end
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (when (= "T1" item) (reset! t1-sha (git "rev-parse" "HEAD")))
                            (ready))]
            (with-redefs [worker/run worker-fn
                          fsx/move! (if (= :state-1 boundary)
                                      (fn [src dst]
                                        (if (path-in-dir? dst "blocked")
                                          (u/fail! 1 "crash before move")
                                          (orig-move src dst)))
                                      orig-move)
                          files/rewrite-path! (if (= :state-2 boundary)
                                                (fn [p f]
                                                  (if (path-in-dir? p "blocked")
                                                    (u/fail! 1 "crash before rewrite")
                                                    (orig-rewrite p f)))
                                                orig-rewrite)
                          cmd/session-end (if (= :state-3 boundary)
                                            (fn [_] (u/fail! 1 "crash before cleanup"))
                                            orig-end)]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [boundary r]))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
                  ws (config/load-workspace root {} nil)
                  t1-before (files/get-item! ws "T1")]
              (is (= :completing (get-in ckpt [:items "T1" :completion :stage])) boundary)
              (is (= :blocked (get-in ckpt [:items "T1" :completion :target-state])) boundary)
              (case boundary
                :state-1
                (do
                  (is (= :in-progress (:state t1-before)))
                  (is (= by (:claimed-by t1-before))))

                :state-2
                ;; Key invariant: T1 ALREADY has a non-nil historical Blocked by line!
                (do
                  (is (= :blocked (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (str/includes? (:blocked-by t1-before) "earlier blocker (unblocked "))
                  (is (some? (:phase t1-before)))
                  (is (some? (:granted t1-before))))

                :state-3
                (do
                  (is (= :blocked (:state t1-before)))
                  (is (nil? (:claimed-by t1-before)))
                  (is (str/includes? (:blocked-by t1-before) (str @t1-sha " on feature; push manually")))
                  (is (= :live (:state (session/read-session by))))))
              ;; Resume recovers T1 cleanly, advances cursor so independent T2 runs and stacks, and exits 2 (:waiting).
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (= u/exit-unavailable (:exit r)) (pr-str [boundary r]))))
              (let [t1-after (files/get-item! ws "T1")
                    t2-after (files/get-item! ws "T2")
                    waiting-run (latest root)]
                (is (= ["T1" "T2"] @calls) (str boundary ": T1 worker must not re-run; T2 runs after cursor advance"))
                (is (= :blocked (:state t1-after)) boundary)
                (is (nil? (:claimed-by t1-after)) boundary)
                (is (nil? (:phase t1-after)) boundary)
                (is (nil? (:granted t1-after)) boundary)
                (is (str/includes? (:blocked-by t1-after) (str @t1-sha " on feature; push manually")) boundary)
                (is (not (str/includes? (:blocked-by t1-after) "earlier blocker")) boundary)
                (is (= :blocked (:state t2-after)) boundary)
                (is (= :ended (:state (session/read-session by))) boundary)
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)) boundary)
                (is (= "waiting" (:status waiting-run)) boundary)))))))

    (testing "external :done and :dropped after runner :blocked during :completing"
      (doseq [[ext-cmd expected-stage] [[["done" "T1" "--result" "pushed manually"] :done]
                                        [["drop" "T1" "--result" "dropped manually"] :skipped]]]
        (tu/with-isolated-config
          (let [root (setup!)
                _ (set-done-at! root :push)
                calls (atom [])
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (ready))]
            (with-redefs [worker/run worker-fn
                          cmd/session-end (fn [_] (u/fail! 1 "crash before cleanup"))]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              (is (zero? (:exit (apply run-cli (concat ext-cmd ["--root" root])))))
              (set-done-at! root :commit)
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) (pr-str [ext-cmd r]))))
              (let [ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                (is (= expected-stage (get-in ckpt [:items "T1" :completion :stage])) ext-cmd)
                (is (= :ended (:state (session/read-session by))) ext-cmd)
                (is (= ["T1" "T2"] @calls) ext-cmd)
                (is (= "done" (:status (latest root))) ext-cmd)))))))

    (testing "concurrent edit in State 2 for :blocked fails with exit 4"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (set-done-at! root :push)
              orig-rewrite @#'files/rewrite-path!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        files/rewrite-path! (fn [p f]
                                              (if (path-in-dir? p "blocked")
                                                (u/fail! 1 "crash before rewrite")
                                                (orig-rewrite p f)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))
                blocked-file (fs/path root "blocked" "T1.md")]
            (is (fs/exists? blocked-file))
            (spit (str blocked-file) (str (slurp (str blocked-file)) "\nConcurrent edit\n"))
            (let [r (command root "resume" id)]
              (is (= u/exit-manual (:exit r)) r)
              (is (str/includes? (:err r) "completing as blocked")))))))

    (testing "concurrent edit in State 1 for :blocked fails with exit 4 (:stale-ready) and resolves with --retry-item"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (set-done-at! root :push)
              orig-move fsx/move!
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (git "commit" "--allow-empty" "-qm" "work") (ready))
                        fsx/move! (fn [src dst]
                                    (if (path-in-dir? dst "blocked")
                                      (u/fail! 1 "crash before move")
                                      (orig-move src dst)))]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")]
            (is (zero? (:exit (run-cli "answer" "--root" root "--by" by "T1" "--text" "extra detail"))))
            (let [plain (command root "resume" id)]
              (is (= u/exit-manual (:exit plain)) plain)
              (is (str/includes? (:err plain) "--retry-item T1"))
              (is (= 1 @calls)))
            (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
              (let [retried (command root "resume" id "--retry-item" "T1")]
                (is (= u/exit-unavailable (:exit retried)) retried)
                (is (= 2 @calls))
                (is (fs/exists? (fs/path root "blocked" "T1.md")))))))))))

(deftest done-at-policies-end-to-end
  (when (fs/which "git")
    (testing "draft END-STATE and mismatch warnings across all 5 policies with commit and commit,push"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (add! root "third" "--resources" "repo")
              draft (fn [done-at grants]
                      (set-done-at! root done-at)
                      (command root "run" "draft" "codex" "--branch" "feature"
                               "--items" "T1,T3,T2" "--grant" grants))]
          ;; :commit -> done, no warning
          (let [r (draft :commit "commit")]
            (is (zero? (:exit r)) r)
            (is (str/blank? (:err r)))
            (is (str/includes? (:out r) "no  done  first")))
          ;; :push + commit -> blocked + warning naming 2 blocked items and 1 dependent item
          (let [r (draft :push "commit")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is push, but this run does not push"))
            (is (str/includes? (:err r) "2 items will be blocked after committing. 1 dependent item will wait for manual completion.")))
          ;; :push + commit,push -> done, no warning
          (let [r (draft :push "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/blank? (:err r)))
            (is (str/includes? (:out r) "no  done  first")))
          ;; :mr-open + commit,push -> blocked + warning
          (let [r (draft :mr-open "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is mr-open, but this run cannot open MRs"))
            (is (str/includes? (:err r) "2 items will be blocked after pushing. 1 dependent item will wait for manual completion.")))
          ;; :mr-merged + commit,push -> blocked + warning
          (let [r (draft :mr-merged "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is mr-merged, but this run cannot open MRs")))
          ;; :manual + commit,push -> blocked + warning because T2 waits on T1
          (let [r (draft :manual "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is manual"))
            (is (str/includes? (:err r) "1 dependent item will wait for manual completion."))))))

    (testing "lower :done-at (:commit) with commit,push still pushes and verifies before closing done"
      (tu/with-isolated-config
        (let [root (setup!)
              remote (bare-origin!)]
          (set-done-at! root :commit)
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (git "commit" "--allow-empty" "-qm" item)
                                     (ready))]
            (let [r (start root "codex" "--grant" "commit,push")]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= (git "rev-parse" "HEAD")
                     (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))

    (testing "higher :done-at blocks with exact reason, pushes when granted, advances shared-branch cursor for independent item, holds dependent waiting, then resumes after manual close"
      (doseq [[policy grants push? expected-fragment]
              [[:push "commit" false "; push manually"]
               [:mr-open "commit" false "; push and open MR manually"]
               [:mr-open "commit,push" true "; open MR manually"]
               [:mr-merged "commit,push" true "; open MR and wait for merge"]
               [:manual "commit,push" true "; confirm Done when and close manually"]]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]} :done-at policy}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo" "--waits-on" "T1")
                _ (add! root "third" "--resources" "repo")
                remote (when push? (bare-origin!))
                calls (atom [])
                shas (atom {})]
            (with-redefs [worker/run (fn [{:keys [item]} _]
                                       (swap! calls conj item)
                                       (git "commit" "--allow-empty" "-qm" item)
                                       (let [s (git "rev-parse" "HEAD")]
                                         (swap! shas assoc item s)
                                         (str "READY " s " verified")))]
              ;; Order: T1 (independent), T3 (independent), T2 (waits on T1).
              (let [r (command root "run" "codex" "--branch" "feature"
                               "--items" "T1,T3,T2" "--grant" grants)
                    run (latest root)
                    id (:id run)
                    ws (config/load-workspace root {} nil)]
                (is (= u/exit-unavailable (:exit r)) (pr-str [policy grants r]))
                ;; T1 and independent T3 both ran and stacked; dependent T2 waited.
                (is (= ["T1" "T3"] @calls) (pr-str [policy grants]))
                (is (= "waiting" (:status run)) (pr-str [policy grants]))
                (is (= 0 (finished-count run)) (pr-str [policy grants]))
                (is (= 3 (get-in run [:counts :waiting])) (pr-str [policy grants]))
                (is (str/includes? (:out (command root "runs")) (str id "  waiting  0/3  feature  0/3/0")))
                ;; Locks released and both T1 and T3 are in blocked/ with expected reason text.
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))
                (doseq [item-id ["T1" "T3"]]
                  (let [it (files/get-item! ws item-id)]
                    (is (= :blocked (:state it)) (pr-str [policy item-id]))
                    (is (nil? (:claimed-by it)) (pr-str [policy item-id]))
                    (is (str/includes? (:blocked-by it) (str (@shas item-id) " on feature" expected-fragment)) (pr-str [policy item-id]))))
                (is (= :open (:state (files/get-item! ws "T2"))))
                ;; If push was granted, commits were pushed and verified before blocking.
                (when push?
                  (is (= (@shas "T3") (git "--git-dir" remote "rev-parse" "refs/heads/feature")) (pr-str [policy grants])))
                ;; Report shows :blocked outcomes for T1 and T3, :pending for T2.
                (let [rep (report root id)]
                  (is (= ["blocked" "blocked" "pending"] (mapv :outcome (:attempts rep))) (pr-str [policy grants])))
                ;; Manually close T1 and T3, switch :done-at to :commit -> live config takes effect on resume!
                (is (zero? (:exit (run-cli "done" "--root" root "T1" "--result" "manually closed"))))
                (is (zero? (:exit (run-cli "done" "--root" root "T3" "--result" "manually closed"))))
                (set-done-at! root :commit)
                (let [r2 (command root "resume" id)
                      final-run (latest root)
                      ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                  (is (zero? (:exit r2)) (pr-str [policy grants r2]))
                  (is (= ["T1" "T3" "T2"] @calls) (pr-str [policy grants]))
                  (is (= "done" (:status final-run)) (pr-str [policy grants]))
                  (is (= 3 (finished-count final-run)) (pr-str [policy grants]))
                  (is (= :done (get-in ckpt [:items "T1" :completion :stage])))
                  (is (= :done (get-in ckpt [:items "T3" :completion :stage])))
                  (is (= :done (get-in ckpt [:items "T2" :completion :stage])))
                  (is (= :done (:state (files/get-item! ws "T2")))))))))))

    (testing "state drift when a runner-blocked item is externally unblocked back to open"
      (tu/with-isolated-config
        (let [root (setup!)]
          (set-done-at! root :push)
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))]
            (is (= u/exit-unavailable (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))]
            (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
            (with-redefs [worker/run (fn [& _] (is false "must not run worker on state drift"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "T1 was blocked in this run but is now open"))))
            ;; Changing :done-at to :commit and retrying T1 completes the whole run cleanly.
            (set-done-at! root :commit)
            (with-redefs [worker/run (fn [_ _] (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))))))))

;; ------------------------------------------------- Phase 3: Uniform --grant, worker env/liveness & side-effect recovery

(deftest uniform-grant-and-gate-classification
  (when (fs/which "git")
    (tu/with-isolated-config
      (git-init!)
      (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                       :gates {:approval [:commit :push :open-mr :deploy :ticket-create
                                                          :ticket-note :ticket-update :mr-comment
                                                          :merge :add-item :move-item :force-push
                                                          :break-lock :bypass-checks :secrets
                                                          {:id :custom-sync :desc "custom sync"}]
                                               :grantable [:commit :push :open-mr :deploy :ticket-create
                                                           :ticket-note :ticket-update :mr-comment
                                                           :merge :add-item :move-item :force-push
                                                           :break-lock :bypass-checks :secrets
                                                           :custom-sync]
                                               :forbidden []}}})
            _ (add! root "first" "--resources" "repo")
            _ (add! root "second" "--resources" "repo")
            _ (add! root "third" "--resources" "repo")
            ws (config/load-workspace root {} nil)
            draft #(apply command root "run" "draft" "codex" "--branch" "feature" "--items" "T1-T2" %&)
            run-cmd #(apply command root "run" "codex" "--branch" "feature" "--items" "T1-T2" %&)]

        (testing "per-item overrides, ranges, default+override, and repeated bare union"
          (let [r (draft "--grant" "T1=commit" "--grant" "T2=commit,deploy")
                j (json/parse-string (:out (draft "--grant" "T1=commit" "--grant" "T2=commit,deploy" "--json")) true)]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "T1  shared-branch  repo  commit  feature"))
            (is (str/includes? (:out r) "T2  shared-branch  repo  commit,deploy  feature"))
            (is (= ["commit"] (get-in j [:items :T1 :grants])))
            (is (= ["commit" "deploy"] (get-in j [:items :T2 :grants]))))
          ;; Run-wide default combined with per-item override + identical repeat allowed.
          (let [r (draft "--grant" "commit" "--grant" "T2=commit,custom-sync" "--grant" "T2=commit,custom-sync" "--json")
                j (json/parse-string (:out r) true)]
            (is (zero? (:exit r)) r)
            (is (= ["commit"] (get-in j [:items :T1 :grants])))
            (is (= ["commit" "custom-sync"] (get-in j [:items :T2 :grants]))))
          ;; Range override and repeated bare union.
          (let [r1 (draft "--grant" "T1-T2=commit,deploy" "--json")
                r2 (draft "--grant" "commit" "--grant" "deploy" "--json")]
            (is (zero? (:exit r1)) r1)
            (is (zero? (:exit r2)) r2)
            (is (= (get-in (json/parse-string (:out r1) true) [:items :T1 :grants])
                   (get-in (json/parse-string (:out r2) true) [:items :T1 :grants])
                   ["commit" "deploy"]))))

        (testing "error cases: missing grant, unknown item ID, conflicting overrides, none mixed with gates"
          (doseq [[args expected]
                  [[[] "missing required --grant"]
                   [["--grant" "T1=commit"] "no --grant specified for T2"]
                   [["--grant" "commit" "--grant" "T3=commit"] "not in batch"]
                   [["--grant" "T1=commit" "--grant" "T1=commit,deploy" "--grant" "T2=commit"] "conflicting --grant"]
                   [["--grant" "commit,none"] "none cannot be combined"]
                   [["--grant" "none" "--grant" "commit"] "cannot combine --grant none"]
                   [["--grant" "commit" "--grant" "none"] "cannot combine --grant none"]
                   [["--grant" "T1=commit,none" "--grant" "T2=commit"] "none cannot be combined"]]]
            (let [r (apply draft args)]
              (is (= 1 (:exit r)) (pr-str [args r]))
              (is (str/includes? (:err r) expected) (pr-str [args r])))))

        (testing "unconditionally refused gates are rejected even when workspace overrides :forbidden and :grantable"
          (doseq [g ["merge" "add-item" "move-item" "approve-mr" "force-push" "break-lock" "bypass-checks" "secrets"]]
            (let [r-draft (draft "--grant" (str "commit," g))
                  r-start (run-cmd "--grant" (str "commit," g))]
              (is (= 1 (:exit r-draft)) (pr-str [g r-draft]))
              (is (= 1 (:exit r-start)) (pr-str [g r-start]))
              (is (str/includes? (:err r-draft) g) (pr-str [g r-draft])))))

        (testing "mixed push policy on the same shared branch is refused in draft and start"
          (doseq [r [(draft "--grant" "T1=commit" "--grant" "T2=commit,push")
                     (run-cmd "--grant" "T1=commit" "--grant" "T2=commit,push")]]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "mixed push grants on shared branch") r)))

        (testing "mode compatibility: repo requires commit, open-mr requires own-branch+push and refuses --no-mr, no-repo refuses repo gates"
          (is (thrown-with-msg? Exception #"require commit"
                                (batch/check-item-grants! ws {:id "T1" :mode :shared-branch :grants #{:deploy}} false)))
          (is (thrown-with-msg? Exception #"requires --branch-per-item"
                                (batch/check-item-grants! ws {:id "T1" :mode :shared-branch :grants #{:commit :push :open-mr}} false)))
          (is (thrown-with-msg? Exception #"requires push"
                                (batch/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :open-mr}} false)))
          (is (thrown-with-msg? Exception #"cannot combine --no-mr with open-mr"
                                (batch/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr}} true)))
          (is (nil? (batch/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr}} false)))
          (doseq [g [:commit :push :open-mr]]
            (is (thrown-with-msg? Exception #"repo-only gate"
                                  (batch/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{g}} false)) g))
          (is (nil? (batch/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{}} false)))
          (is (nil? (batch/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{:deploy :ticket-note}} false))))

        (testing "worker-grants, class-2 and class-3 classification"
          (is (= #{:commit} (batch/worker-grants #{:commit :push :open-mr})))
          (is (= #{} (batch/class-2-worker-grants #{:commit :push :deploy})))
          (is (= #{:ticket-create :mr-comment}
                 (batch/class-2-worker-grants #{:commit :push :ticket-create :mr-comment :deploy})))
          (is (= #{:deploy :custom-sync}
                 (batch/class-3-worker-grants #{:commit :push :open-mr :ticket-note :deploy :custom-sync}))))

        (testing "live gate recheck on resume rejects revoked gates"
          (with-redefs [worker/run (fn [_ _] "BLOCKED needs a decision")]
            (is (= 1 (:exit (run-cmd "--grant" "T1=commit,deploy" "--grant" "T2=commit")))))
          (let [id (:id (latest root))
                cfile (str (fs/path root "config.edn"))]
            (spit cfile (pr-str (assoc-in (config/read-edn-file cfile) [:gates :grantable] [:commit])))
            (let [r (command root "resume" id "--retry-item" "T1")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "not grantable: deploy") r))))))))

(deftest worker-only-granted-and-dynamic-prompt
  (when (fs/which "git")
    (tu/with-isolated-config
      (git-init!)
      (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                       :gates {:grantable [:commit :push :deploy :ticket-create :ticket-note]}}})
            _ (add! root "first" "--resources" "repo")
            _ (add! root "second" "--resources" "repo")
            remote (bare-origin!)
            ws (config/load-workspace root {} nil)
            seen (atom {})]
        (testing "writes/item-grants returns empty set for Granted: none (...)"
          (let [doc (-> (item/parse "### T1 - x\n- **Granted:** none (2026-12-30: agent run --grant none)\n"))]
            (is (= #{} (writes/item-grants {:doc doc})))))

        (testing "push never appears in Granted: on disk, and per-item worker grants are isolated and reflected in prompts"
          (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                     (let [it (files/get-item! ws item)
                                           raw-granted (item/field (:doc it) "Granted")]
                                       (swap! seen assoc item {:granted raw-granted
                                                               :parsed (writes/item-grants it)
                                                               :prompt prompt}))
                                     (git "commit" "--allow-empty" "-qm" item)
                                     (ready))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2"
                             "--grant" "T1=commit,push" "--grant" "T2=commit,push,deploy,ticket-create")]
              (is (zero? (:exit r)) r)))
          (is (= #{:commit} (get-in @seen ["T1" :parsed])))
          (is (not (str/includes? (get-in @seen ["T1" :granted]) "push")))
          (is (= #{:commit :deploy :ticket-create} (get-in @seen ["T2" :parsed])))
          (is (not (str/includes? (get-in @seen ["T2" :granted]) "push")))
          ;; Prompts reflect only each item's own worker-authorized gates and runner boundaries.
          (let [p1 (get-in @seen ["T1" :prompt])
                p2 (get-in @seen ["T2" :prompt])]
            (is (str/includes? p1 "Only local scoped commits are authorized for you"))
            (is (not (str/includes? p1 "deploy")))
            (is (not (str/includes? p1 "--item T1")))
            (is (str/includes? p1 "Do not include taskdock item IDs in commit messages or MR text"))
            (is (str/includes? p1 "claim, grant, done, block, release"))
            (is (str/includes? p2 "Authorized worker gates for this item: local commit, deploy, ticket-create"))
            (is (str/includes? p2 "always pass --item T2"))
            (is (str/includes? p2 "Authorized external gates: deploy")))
          ;; Push still succeeded via runner.
          (is (= (git "rev-parse" "HEAD")
                 (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))

(deftest sanitized-worker-env-and-spawn-tracking
  (testing "worker/build-env strips inherited Taskdock vars, sets one workspace var, and gates TASKDOCK_BY on Class 2"
    (let [parent {"PATH" "/usr/bin"
                  "HOME" "/home/alice"
                  "TASKDOCK_BY" "alice-parent"
                  "TASKDOCK_ROOT" "/wrong/root"
                  "TASKDOCK_WORKSPACE" "wrong-ws"}]
      ;; Unregistered workspace + commit,push,deploy -> TASKDOCK_ROOT only, NO TASKDOCK_BY.
      (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name nil
                                          :by "codex-1" :grants #{:commit :push :deploy :open-mr}})]
        (is (= "/usr/bin" (get env "PATH")))
        (is (= "/real/ws" (get env "TASKDOCK_ROOT")))
        (is (not (contains? env "TASKDOCK_WORKSPACE")))
        (is (not (contains? env "TASKDOCK_BY"))))
      ;; Registered workspace + Class 2 grant -> TASKDOCK_WORKSPACE only + TASKDOCK_BY.
      (doseq [g [:mr-comment :ticket-create :ticket-note :ticket-update]]
        (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name "myws"
                                            :by "codex-1" :grants #{:commit g}})]
          (is (= "myws" (get env "TASKDOCK_WORKSPACE")) g)
          (is (not (contains? env "TASKDOCK_ROOT")) g)
          (is (= "codex-1" (get env "TASKDOCK_BY")) g)))
      ;; Case-insensitive stripping on Windows.
      (with-redefs [u/windows? (constantly true)]
        (let [win-parent {"Path" "C:\\bin" "taskdock_by" "alice" "Taskdock_Root" "C:\\wrong" "TASKDOCK_WORKSPACE" "other"}
              env (worker/build-env win-parent {:workspace "C:\\ws" :workspace-name nil
                                                :by "codex-1" :grants #{:commit}})]
          (is (= "C:\\ws" (get env "TASKDOCK_ROOT")))
          (is (= #{"Path" "TASKDOCK_ROOT"} (set (keys env))))))))

  (when (fs/which "git")
    (testing "end-to-end: worker spawn passes sanitized :env and persists then clears :worker-proc"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-note]}}})
              _ (add! root "first" "--resources" "repo")
              _ (add! root "second" "--resources" "repo")
              captured (atom [])
              ckpt-during (atom {})
              process p/process
              answer (ready)]
          ;; Register workspace for T1 check? First run unregistered, then test registered below.
          (with-redefs [p/process
                        (fn [opts & args]
                          (if (= "git" (first args))
                            (apply process opts args)
                            (let [item-id (second (re-find #"^Handle only (T\d+) as " (:in opts)))
                                  gate (fs/create-temp-file)
                                  _ (fs/delete-if-exists gate)
                                  proc (process opts "bb" "-e"
                                                (str "(while (not (babashka.fs/exists? " (pr-str (str gate)) ")) (Thread/sleep 10)) "
                                                     (copilot-output (copilot-message answer) copilot-success)))]
                              (swap! captured conj {:item item-id :env (:env opts)})
                              ;; Wait deterministically until :on-start writes :worker-proc, then release the worker.
                              (future
                                (try
                                  (tu/wait-until 5000
                                                 #(when-let [run (latest root)]
                                                    (let [ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))
                                                          exec (get-in ckpt [:items item-id :execution])]
                                                      (when (integer? (get-in exec [:worker-proc :pid]))
                                                        (swap! ckpt-during assoc item-id exec)
                                                        true))))
                                  (finally
                                    (spit (str gate) "go"))))
                              proc)))]
            (let [r (command root "run" "copilot" "--branch" "feature" "--items" "T1,T2"
                             "--grant" "T1=commit" "--grant" "T2=commit,ticket-note")]
              (is (zero? (:exit r)) r)))
          (let [by-item (into {} (map (juxt :item :env) @captured))
                e1 (get by-item "T1")
                e2 (get by-item "T2")
                ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id (latest root)) ".edn")))]
            ;; Unregistered workspace -> TASKDOCK_ROOT set, TASKDOCK_WORKSPACE unset.
            (is (= root (get e1 "TASKDOCK_ROOT")))
            (is (not (contains? e1 "TASKDOCK_WORKSPACE")))
            (is (not (contains? e1 "TASKDOCK_BY")))
            ;; T2 has Class 2 ticket-note -> TASKDOCK_BY set to T2's runner session!
            (is (= root (get e2 "TASKDOCK_ROOT")))
            (is (= (get-in ckpt [:items "T2" :execution :by]) (get e2 "TASKDOCK_BY")))
            ;; While running, :worker-proc was persisted; after exit, cleared and :worker-exited? true.
            (doseq [item-id ["T1" "T2"]]
              (is (integer? (get-in @ckpt-during [item-id :worker-proc :pid])) item-id)
              (is (= (u/hostname) (get-in @ckpt-during [item-id :worker-proc :host])) item-id)
              (is (= (u/pid-namespace) (get-in @ckpt-during [item-id :worker-proc :pid-ns])) item-id)
              (is (nil? (get-in ckpt [:items item-id :execution :worker-proc])) item-id)
              (is (true? (get-in ckpt [:items item-id :execution :worker-exited?])) item-id)))))

      (testing "registered workspace sets TASKDOCK_WORKSPACE instead of TASKDOCK_ROOT"
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:name "myreg" :config {:resources {:static ["repo"]}}})
                _ (add! root "first" "--resources" "repo")
                captured (atom nil)
                process p/process
                answer (ready)]
            (with-redefs [p/process
                          (fn [opts & args]
                            (if (= "git" (first args))
                              (apply process opts args)
                              (do
                                (reset! captured (:env opts))
                                (process opts "bb" "-e"
                                         (copilot-output (copilot-message answer) copilot-success)))))]
              (let [r (command root "run" "copilot" "--branch" "feature" "--items" "T1" "--grant" "commit")]
                (is (zero? (:exit r)) r)))
            (is (= "myreg" (get @captured "TASKDOCK_WORKSPACE")))
            (is (not (contains? @captured "TASKDOCK_ROOT")))
            (is (not (contains? @captured "TASKDOCK_BY")))))))))

(deftest worker-liveness-gate
  (when (fs/which "git")
    (testing "live worker refuses resume, --retry-item, --recover-worktree, and --skip-item with exit 1 printing PID"
      (tu/with-isolated-config
        (let [root (setup!)
              ckpt-path #(fs/path (config/state-dir) "runs" (str % ".edn"))
              ;; Spawn a real sleeping child process in an empty dir (avoiding repo bb.edn).
              sleeper (p/process {:dir (tu/temp-dir) :out :discard :err :discard :shutdown p/destroy-tree}
                                 "bb" "-e" "(Thread/sleep 30000)")
              _ (is (p/alive? sleeper))
              live-pid (.pid ^Process (:proc sleeper))
              live-start (u/process-start live-pid)]
          (try
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [id (:id (latest root))
                  p (ckpt-path id)
                  saved (config/read-edn-file p)]
              ;; Simulate runner killed while worker process is still alive.
              (spit (str p) (pr-str (-> saved
                                        (assoc :status :running :pid 999999999)
                                        (assoc-in [:items "T1" :execution :stage] :worker-started)
                                        (assoc-in [:items "T1" :execution :worker-exited?] false)
                                        (assoc-in [:items "T1" :execution :worker-proc]
                                                  {:pid live-pid :start live-start
                                                   :host (u/hostname) :pid-ns (u/pid-namespace)}))))
              (with-redefs [worker/run (fn [& _] (is false "must not start worker while old worker is alive"))]
                (doseq [args [["resume" id]
                              ["resume" id "--retry-item" "T1"]
                              ["resume" id "--recover-worktree" "T1"]
                              ["resume" id "--skip-item" "T1"]]]
                  (let [r (apply command root args)]
                    (is (= u/exit-error (:exit r)) (pr-str [args r]))
                    (is (str/includes? (:err r) (str live-pid)) (pr-str [args r]))
                    (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                        "locks must remain held while worker is alive")))))
            ;; Stop the surviving worker; now resume sees it is dead and finishes cleanly!
            (p/destroy-tree sleeper)
            @sleeper
            (with-redefs [worker/run (fn [_ _] (ready))]
              (let [r (command root "resume" (:id (latest root)))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))
            (finally
              (when (p/alive? sleeper) (p/destroy-tree sleeper)))))))

    (testing "uncertain liveness (nil :worker-proc, different :host, or different :pid-ns) refuses with exit 4 until --retry-item ID"
      (doseq [[label worker-proc]
              [[:missing-proc nil]
               [:different-host {:pid 12345 :start "2026-01-01T00:00:00Z"
                                 :host "other-host.example.com" :pid-ns (u/pid-namespace)}]
               [:different-pid-ns {:pid 12345 :start "2026-01-01T00:00:00Z"
                                   :host (u/hostname) :pid-ns "pid:[9999999999]"}]]]
        (tu/with-isolated-config
          (let [root (setup!)
                ckpt-path #(fs/path (config/state-dir) "runs" (str % ".edn"))]
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [id (:id (latest root))
                  p (ckpt-path id)
                  saved (config/read-edn-file p)]
              (spit (str p) (pr-str (-> saved
                                        (assoc :status :running :pid 999999999)
                                        (assoc-in [:items "T1" :execution :stage] :worker-started)
                                        (assoc-in [:items "T1" :execution :worker-exited?] false)
                                        (assoc-in [:items "T1" :execution :worker-proc] worker-proc))))
              (with-redefs [worker/run (fn [& _] (is false "no worker before --retry-item"))]
                (doseq [args [["resume" id]
                              ["resume" id "--recover-worktree" "T1"]
                              ["resume" id "--skip-item" "T1"]]]
                  (let [r (apply command root args)]
                    (is (= u/exit-manual (:exit r)) (pr-str [label args r]))
                    (is (str/includes? (:err r) "--retry-item T1") (pr-str [label args r]))
                    (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                        "locks must not be released on uncertain liveness"))))
              (with-redefs [worker/run (fn [_ _] (ready))]
                (let [r (command root "resume" id "--retry-item" "T1")]
                  (is (zero? (:exit r)) (pr-str [label r]))
                  (is (= "done" (:status (latest root))) label))))))))))

(deftest post-worker-ticket-create-writes-log-verification
  (when (fs/which "git")
    (testing "confirmed and partial ticket-create entries advance work-digest and complete cleanly"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create]}}})
              _ (add! root "first" "--resources" "repo")
              ws (config/load-workspace root {} nil)]
          (with-redefs [worker/run (fn [{:keys [by item]} _]
                                     (let [it (files/get-item! ws item)]
                                       ;; First confirmed create + second partial create (links failed after create).
                                       (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-10"
                                                                 :gate :ticket-create :basis :grant
                                                                 :change {:op :create :title "secret title 1"}})
                                       (cmd/add-related! ws item ["PROJ-10"] {:claim it})
                                       (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-11"
                                                                 :gate :ticket-create :basis :grant
                                                                 :change {:op :create :title "secret title 2" :partial true}})
                                       (cmd/add-related! ws item ["PROJ-11"] {:claim (files/get-item! ws item)}))
                                     (ready))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,ticket-create")]
              (is (zero? (:exit r)) r)
              (let [done-it (files/get-item! ws "T1")]
                (is (= :done (:state done-it)))
                (is (= "PROJ-10, PROJ-11" (item/field (:doc done-it) "Related")))))))))

    (testing "unconfirmed create, unconfirmed-links, missing link, unrelated edit, or corrupted writes.log fails with exit 4"
      (doseq [[label grants worker-action expected]
              [[:unconfirmed "commit,ticket-create"
                (fn [ws by item]
                  (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref nil
                                            :gate :ticket-create :basis :grant
                                            :change {:op :create :unconfirmed true}}))
                "unconfirmed ticket create"]
               [:unconfirmed-links "commit,ticket-create"
                (fn [ws by item]
                  (let [it (files/get-item! ws item)]
                    (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-20"
                                              :gate :ticket-create :basis :grant
                                              :change {:op :create :unconfirmed-links [{:kind "relates" :ref "PROJ-1"}]}})
                    (cmd/add-related! ws item ["PROJ-20"] {:claim it})))
                "unconfirmed ticket create"]
               [:missing-related-link "commit,ticket-create"
                (fn [ws by item]
                  (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-21"
                                            :gate :ticket-create :basis :grant
                                            :change {:op :create :title "t"}}))
                "missing from Related:"]
               [:unrelated-edit-with-create "commit,ticket-create"
                (fn [ws by item]
                  (let [it (files/get-item! ws item)]
                    (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-22"
                                              :gate :ticket-create :basis :grant
                                              :change {:op :create :title "t"}})
                    (cmd/add-related! ws item ["PROJ-22"] {:claim it})
                    (spit (:path it) (str (slurp (:path it)) "\nSneaky body edit\n"))))
                "beyond confirmed ticket-create links"]
               [:edit-without-grant "commit"
                (fn [ws _by item]
                  (let [it (files/get-item! ws item)]
                    (spit (:path it) (str (slurp (:path it)) "\nUnauthorized edit\n"))))
                "without ticket-create grant"]
               [:malformed-writes-log "commit,ticket-create"
                (fn [ws _by _item]
                  (spit (str (writes/audit-path ws)) "{not-json\n"))
                "malformed JSON"]
               [:truncated-writes-log "commit,ticket-create"
                (fn [ws _by _item]
                  (spit (str (writes/audit-path ws)) ""))
                "truncated below saved offset"]]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                           :gates {:grantable [:commit :ticket-create]}}})
                _ (add! root "first" "--resources" "repo")
                ws (config/load-workspace root {} nil)]
            ;; Seed writes.log for truncation test so pre-worker offset > 0.
            (when (= :truncated-writes-log label)
              (writes/append-audit! ws {:time (u/utc-str) :by "earlier" :item "T0" :gate :ticket-note
                                        :change {:op :note}}))
            (with-redefs [worker/run (fn [{:keys [by item]} _]
                                       (worker-action ws by item)
                                       (ready))]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" grants)]
                (is (= u/exit-manual (:exit r)) (pr-str [label r]))
                (is (str/includes? (:err r) expected) (pr-str [label r]))
                (is (= :in-progress (:state (files/get-item! ws "T1"))) label)))))))))

(deftest side-effect-retry-gating-class-2-and-class-3
  (when (fs/which "git")
    (testing "Class 2 (ticket-create) with flushed writes.log: plain resume refuses with metadata only, --retry-item passes metadata to prompt"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create :ticket-note]}}})
              _ (add! root "first" "--resources" "repo")
              ws (config/load-workspace root {} nil)
              prompts (atom [])]
          (with-redefs [worker/run (fn [{:keys [by item]} _]
                                     (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-77"
                                                               :gate :ticket-create :basis :grant
                                                               :approval "SECRET_APPROVAL_TOKEN"
                                                               :change {:op :create :title "SECRET_TICKET_TITLE"}})
                                     (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-78"
                                                               :gate :ticket-note :basis :grant
                                                               :change {:op :note :first-line "SECRET_NOTE_BODY"
                                                                        :unconfirmed true}})
                                     "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,ticket-create,ticket-note")))))
          (let [id (:id (latest root))]
            ;; Plain resume refuses (exit 4) with structured metadata only, NEVER leaking secrets!
            (with-redefs [worker/run (fn [& _] (is false "must not auto-retry Class 2"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "- gate=ticket-create op=create ref=PROJ-77 status=confirmed"))
                (is (str/includes? (:err r) "- gate=ticket-note op=note ref=PROJ-78 status=unconfirmed"))
                (is (str/includes? (:err r) "--retry-item T1"))
                (is (not (str/includes? (:err r) "SECRET_")))))
            ;; --retry-item T1 succeeds and passes ONLY structured metadata into replacement worker prompt.
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (= 1 (count @prompts)))
                (let [p (first @prompts)]
                  (is (str/includes? p "- gate=ticket-create op=create ref=PROJ-77 status=confirmed"))
                  (is (str/includes? p "- gate=ticket-note op=note ref=PROJ-78 status=unconfirmed"))
                  (is (str/includes? p "Reconcile live state on the server"))
                  (is (not (str/includes? p "SECRET_"))))))))))

    (testing "Class 2 with 0 flushed writes.log entries AND dirty worktree requires BOTH --retry-item and --recover-worktree"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create]}}})
              _ (add! root "first" "--resources" "repo")
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _]
                                     (write! "dirty.txt" "partial")
                                     "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,ticket-create")))))
          (let [id (:id (latest root))]
            (with-redefs [worker/run (fn [& _] (is false "no worker until both flags given"))]
              ;; Plain resume -> exit 4, warns 0 entries + crashed before flushing + both flags.
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "no audit entry was recorded in writes.log"))
                (is (str/includes? (:err r) "ticket-create"))
                (is (str/includes? (:err r) "before flushing writes.log"))
                (is (str/includes? (:err r) "--retry-item T1 --recover-worktree T1")))
              ;; Only --recover-worktree -> still exit 4 (needs --retry-item).
              (let [r (command root "resume" id "--recover-worktree" "T1")]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "--retry-item T1")))
              ;; Only --retry-item -> exit 1 (still needs --recover-worktree).
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (= u/exit-error (:exit r)) r)
                (is (str/includes? (:err r) "--recover-worktree T1"))))
            ;; Both --retry-item and --recover-worktree -> runs replacement worker with BOTH prompts!
            (with-redefs [worker/run (fn [_ prompt]
                                       (swap! prompts conj prompt)
                                       (git "add" "dirty.txt")
                                       (git "commit" "-qm" "finish dirty work")
                                       (ready))]
              (let [r (command root "resume" id "--retry-item" "T1" "--recover-worktree" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (let [p (first @prompts)]
                  (is (str/includes? p "No audit entries were recorded in writes.log"))
                  (is (str/includes? p "?? \"dirty.txt\"")))))))))

    (testing "Class 3 (deploy and custom workspace gate): plain resume refuses (exit 4), --retry-item warns replacement worker"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:approval [:commit :deploy {:id :custom-sync :desc "sync"}]
                                                 :grantable [:commit :deploy :custom-sync]}}})
              _ (add! root "first" "--resources" "repo")
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _] "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,deploy,custom-sync")))))
          (let [id (:id (latest root))]
            (with-redefs [worker/run (fn [& _] (is false "must not auto-retry Class 3"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "custom-sync, deploy"))
                (is (str/includes? (:err r) "--retry-item T1"))))
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (str/includes? (first @prompts) "external grants (custom-sync, deploy)"))
                (is (str/includes? (first @prompts) "Verify current external state before repeating"))))))))

    (testing "Class 3 failure before :worker-started auto-retries cleanly (Class 1)"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
              _ (add! root "first" "--resources" "repo")
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
            ;; Inject dirty file BEFORE first worker starts so it fails in work! before :worker-started.
            (write! "pre.txt" "x")
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,deploy"))))
            ;; Fail after start? No, start failed before checkpointing; test failure during acquire/pre-worker!
            (fs/delete (fs/path config/*cwd* "pre.txt")))
          ;; Run with failing remote before :worker-started.
          (let [remote (bare-origin!)]
            (git "commit" "--allow-empty" "-qm" "ahead")
            (git "push" "-q" "origin" "feature")
            (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,deploy")))))
            ;; Verify pure derivation: :stage :acquired with :deploy auto-retries as :runnable!
            (let [d (batch/derive-item-status
                     {:run-id "r1"
                      :item-facts {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature"
                                   :grants #{:commit :deploy}
                                   :execution {:stage :acquired :by "codex-1" :ready nil}
                                   :publication {:stage :pending}
                                   :completion {:stage :pending}}
                      :items {"T1" {:id "T1" :completion {:stage :pending}}}
                      :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1"] :head "aaa"}}
                      :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                      :live-items {"T1" {:id "T1" :state :in-progress :claimed-by "codex-1"}}
                      :unmet-waits []
                      :git-state {:branch "feature" :head "aaa" :dirty? false :descends-cursor? true}
                      :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{}}})]
              (is (= :runnable (:status d)))
              (is (false? (:side-effect-retry? d))))
            (is (some? remote))))))))

;; ------------------------------------------------- Phase 4a: Multi-checkout, :no-repo & decoupled effective locks

(defn- init-git-repo!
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

(defn- git-in [dir & args]
  (str/trim (:out (apply p/shell {:dir (str dir) :out :string} "git" args))))

(defn- ready-in [dir]
  (str "READY " (git-in dir "rev-parse" "HEAD") " verified"))

(deftest checkout-resolution-and-validation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            backend (init-git-repo! (fs/path repos-parent "backend"))
            backend-other (init-git-repo! (fs/path repos-parent "backend-other"))
            frontend (init-git-repo! (fs/path repos-parent "frontend"))
            unregistered (init-git-repo! (tu/temp-dir))
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]
                                                   :git-repos-under [repos-parent]}}})
            ;; T1: explicit Checkout: backend + Resources: staging-1
            _ (add! root "api work" "--checkout" "backend" "--resources" "staging-1")
            ;; T2: legacy unique repo resource in Resources: frontend (no Checkout:)
            _ (add! root "ui work" "--resources" "frontend")
            ;; T3: explicit Checkout: none
            _ (add! root "docs audit" "--checkout" "none" "--resources" "staging-1")
            ;; T4: ambiguous 2 repo resources in Resources: (no Checkout:)
            _ (add! root "ambiguous" "--resources" "backend,frontend")
            ;; T5: Resources: none, no Checkout:
            _ (add! root "plain item")
            ;; T6: Checkout: backend with Branch: set
            _ (add! root "has branch" "--checkout" "backend" "--branch" "feat/x")
            ;; T7: Checkout: none with Base: set
            _ (add! root "no-repo base" "--checkout" "none" "--base" "origin/main")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))
            start-cmd (fn [& args] (apply command root "run" "codex" args))]

        (testing "directory-independent resolution: same invocation from different cwds produces identical checkouts"
          (let [plan-from (fn [cwd]
                            (binding [config/*cwd* (str cwd)]
                              (let [r (draft "--branch" "feature" "--items" "T1,T2" "--grant" "commit" "--json")]
                                (is (zero? (:exit r)) (pr-str [cwd r]))
                                (json/parse-string (:out r) true))))
                from-outside (plan-from outside)
                from-backend (plan-from backend)
                from-frontend (plan-from frontend)]
            (is (= (:items from-outside) (:items from-backend) (:items from-frontend)))
            (is (= backend (get-in from-outside [:items :T1 :repo])))
            (is (= "backend" (get-in from-outside [:items :T1 :checkout])))
            (is (= frontend (get-in from-outside [:items :T2 :repo])))
            (is (= "frontend" (get-in from-outside [:items :T2 :checkout])))))

        (testing "Layer 1 --checkout overrides: ranges, case-insensitivity, none, and fast-fail validation"
          (binding [config/*cwd* outside]
            (let [r (draft "--branch" "feature" "--items" "T1-T2,T5"
                           "--checkout" "T1-T2=BACKEND-OTHER" "--checkout" "T5=none"
                           "--grant" "T1-T2=commit" "--grant" "T5=none" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= backend-other (get-in j [:items :T1 :repo])))
              (is (= "backend-other" (get-in j [:items :T1 :checkout])))
              (is (= backend-other (get-in j [:items :T2 :repo])))
              (is (= "no-repo" (get-in j [:items :T5 :mode])))
              (is (nil? (get-in j [:items :T5 :repo]))))
            ;; Error cases fail fast in both draft and start.
            (doseq [[args expected]
                    [[["--branch" "feature" "--items" "T1" "--checkout" "T1" "--grant" "commit"]
                      "bad --checkout"]
                     [["--branch" "feature" "--items" "T1" "--checkout" "T2=backend" "--grant" "commit"]
                      "not in batch"]
                     [["--branch" "feature" "--items" "T1" "--checkout" "T99=backend" "--grant" "commit"]
                      "not in batch"]
                     [["--branch" "feature" "--items" "T1" "--checkout" "T1=backend" "--checkout" "T1=frontend" "--grant" "commit"]
                      "conflicting --checkout"]
                     [["--branch" "feature" "--items" "T1" "--checkout" (str "T1=" unregistered) "--grant" "commit"]
                      "unknown checkout"]
                     [["--branch" "feature" "--items" "T1" "--checkout" "T1=nosuchrepo" "--grant" "commit"]
                      "unknown checkout"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r])))))))

        (testing "--no-repo conflict checks"
          (binding [config/*cwd* outside]
            (doseq [args [["--no-repo" "--branch" "feature" "--items" "T3" "--grant" "none"]
                          ["--no-repo" "--items" "T3" "--checkout" "T3=backend" "--grant" "none"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) "--no-repo") (pr-str [args r])))))
            ;; --no-repo combined with --checkout ID=none is allowed.
            (let [r (draft "--no-repo" "--items" "T3" "--checkout" "T3=none" "--grant" "none" "--json")]
              (is (zero? (:exit r)) r)
              (is (= "no-repo" (:strategy (json/parse-string (:out r) true)))))))

        (testing "Layer 3 ambiguous 2+ repo resources refused for repo items, exempt for :no-repo"
          (binding [config/*cwd* outside]
            (doseq [f [draft start-cmd]]
              (let [r (f "--branch" "feature" "--items" "T4" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "multiple repo resources") r)))
            ;; Disambiguated via --checkout -> succeeds.
            (let [r (draft "--branch" "feature" "--items" "T4" "--checkout" "T4=backend" "--grant" "commit" "--json")]
              (is (zero? (:exit r)) r)
              (is (= ["backend" "frontend"] (get-in (json/parse-string (:out r) true) [:items :T4 :locks]))))
            ;; Exempt when --no-repo or --checkout T4=none, and keeps BOTH repo resources locked!
            (doseq [args [["--no-repo" "--items" "T4" "--grant" "none" "--json"]
                          ["--items" "T4" "--checkout" "T4=none" "--grant" "none" "--json"]]]
              (let [r (apply draft args)
                    j (json/parse-string (:out r) true)]
                (is (zero? (:exit r)) (pr-str [args r]))
                (is (= "no-repo" (get-in j [:items :T4 :mode])))
                (is (= ["backend" "frontend"] (get-in j [:items :T4 :locks])))))))

        (testing "Layer 4 cwd fallback and never silently assuming :no-repo"
          ;; Standing in configured repo `backend` -> resolves to backend and locks `backend`!
          (binding [config/*cwd* backend]
            (let [r (draft "--branch" "feature" "--items" "T5" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= backend (get-in j [:items :T5 :repo])))
              (is (= "backend" (get-in j [:items :T5 :checkout])))
              (is (= ["backend"] (get-in j [:items :T5 :locks])))))
          ;; Standing in an unregistered Git repo -> resolves to unregistered, :checkout nil, :locks [].
          (binding [config/*cwd* unregistered]
            (let [r (draft "--branch" "feature" "--items" "T5" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= unregistered (get-in j [:items :T5 :repo])))
              (is (nil? (get-in j [:items :T5 :checkout])))
              (is (= [] (get-in j [:items :T5 :locks])))))
          ;; Standing in a non-Git dir with --branch -> fails fast.
          (binding [config/*cwd* outside]
            (let [r (draft "--branch" "feature" "--items" "T5" "--grant" "commit")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "not a Git repository") r)))
          ;; Without --branch on T5 (Resources: none, no Checkout:) -> NEVER assumes :no-repo!
          (binding [config/*cwd* outside]
            (doseq [f [draft start-cmd]]
              (let [r (f "--items" "T5" "--grant" "none")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "require --branch NAME") r)))))

        (testing "missing --branch refused for repo items; Branch:/Base: refused on :shared-branch and :no-repo"
          (binding [config/*cwd* outside]
            (doseq [[args expected]
                    [[["--items" "T1" "--grant" "commit"] "require --branch NAME"]
                     [["--items" "T1,T3" "--grant" "T1=commit" "--grant" "T3=none"] "require --branch NAME"]
                     [["--branch" "feature" "--items" "T6" "--grant" "commit"] "cannot be used with --branch"]
                     [["--items" "T7" "--grant" "none"] "repo-free and cannot set Base"]
                     [["--branch" "feature" "--items" "T7" "--grant" "none"] "repo-free and cannot set Base"]
                     [["--no-repo" "--items" "T6" "--grant" "none"] "repo-free and cannot set Branch"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r])))))))))))

(deftest effective-locks-and-checkout-substitution
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            backend (init-git-repo! (fs/path repos-parent "backend"))
            backend-other (init-git-repo! (fs/path repos-parent "backend-other"))
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                   :git-repos-under [repos-parent]}}})
            ;; T1: modern item with Checkout: backend + Resources: staging-1
            _ (add! root "modern" "--checkout" "backend" "--resources" "staging-1")
            ;; T2: legacy item with Resources: backend, staging-1 (no Checkout:)
            _ (add! root "legacy" "--resources" "backend,staging-1")]
        (binding [config/*cwd* outside]
          (testing "modern Checkout: substitution locks backend-other + staging-1 (NOT backend) with no warning"
            (let [r (command root "run" "draft" "codex" "--branch" "feature"
                             "--items" "T1" "--checkout" "T1=backend-other" "--grant" "commit")
                  j (json/parse-string
                     (:out (command root "run" "draft" "codex" "--branch" "feature"
                                    "--items" "T1" "--checkout" "T1=backend-other" "--grant" "commit" "--json"))
                     true)]
              (is (zero? (:exit r)) r)
              (is (str/blank? (:err r)) "no legacy warning when substituting Checkout:")
              (is (= ["staging-1" "backend-other"] (get-in j [:items :T1 :locks])))
              (is (= backend-other (get-in j [:items :T1 :repo]))))
            ;; Verify at runtime: hold `backend` externally while T1 runs on `backend-other`!
            (is (zero? (:exit (run-cli "lock" "take" "backend" "--root" root "--by" "external-1"))))
            (let [seen-locks (atom nil)]
              (with-redefs [worker/run (fn [{:keys [repo]} _]
                                         (is (= backend-other repo))
                                         (reset! seen-locks
                                                 (set (map :name (json/parse-string
                                                                  (:out (run-cli "lock" "list" "--root" root "--json"))
                                                                  true))))
                                         (ready-in backend-other))]
                (let [r (command root "run" "codex" "--branch" "feature"
                                 "--items" "T1" "--checkout" "T1=backend-other" "--grant" "commit")]
                  (is (zero? (:exit r)) r)
                  (is (= #{"backend" "backend-other" "staging-1"} @seen-locks)))))
            (is (zero? (:exit (run-cli "lock" "release" "backend" "--root" root "--by" "external-1")))))

          (testing "legacy Resources: substitution keeps backend locked alongside backend-other and warns in draft"
            (let [r (command root "run" "draft" "codex" "--branch" "feature"
                             "--items" "T2" "--checkout" "T2=backend-other" "--grant" "commit")
                  j (json/parse-string
                     (:out (command root "run" "draft" "codex" "--branch" "feature"
                                    "--items" "T2" "--checkout" "T2=backend-other" "--grant" "commit" "--json"))
                     true)]
              (is (zero? (:exit r)) r)
              (is (str/includes? (:err r) "backend") r)
              (is (str/includes? (:err r) "move it to Checkout:") r)
              (is (= ["backend" "staging-1" "backend-other"] (get-in j [:items :T2 :locks])))
              (is (= backend-other (get-in j [:items :T2 :repo])))
              (is (some? backend)))))))))

(deftest multi-checkout-shared-branch-and-push-collisions
  (when (fs/which "git")
    (testing "multi-checkout shared-branch run: failure on repo A pauses repo A (and items sharing retained locks) while repo B continues"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              frontend (init-git-repo! (fs/path repos-parent "frontend"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              _ (add! root "backend 1" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "backend 2" "--checkout" "backend")
              _ (add! root "frontend free" "--checkout" "frontend")
              _ (add! root "frontend needs staging" "--checkout" "frontend" "--resources" "staging-1")
              calls (atom [])
              fail-t1? (atom true)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (swap! calls conj [item repo])
                                       (if (and (= "T1" item) @fail-t1?)
                                         "BLOCKED tests failed"
                                         (do
                                           (git-in repo "commit" "--allow-empty" "-qm" item)
                                           (ready-in repo))))]
              ;; T1 fails on backend (retaining backend + staging-1) -> T2 paused on backend,
              ;; T3 on frontend (disjoint locks) succeeds, T4 on frontend (needs retained staging-1) stays pending!
              (let [r (command root "run" "codex" "--branch" "feature"
                               "--items" "T1,T2,T3,T4" "--grant" "commit")
                    run (latest root)
                    id (:id run)
                    ws (config/load-workspace root {} nil)]
                (is (= 1 (:exit r)) r)
                (is (= [["T1" backend] ["T3" frontend]] @calls))
                (is (= "failed" (:status run)))
                (is (= "feature" (:target run)))
                (is (= 1 (finished-count run)))
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :open (:state (files/get-item! ws "T2"))))
                (is (= :done (:state (files/get-item! ws "T3"))))
                (is (= :open (:state (files/get-item! ws "T4"))))
                ;; T1 still holds both backend and staging-1.
                (let [held (set (map :name (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))]
                  (is (= #{"backend" "staging-1"} held)))
                ;; Fix T1 and resume -> T1 reuses its already-held locks, then T2 and T4 complete!
                (reset! fail-t1? false)
                (let [r2 (command root "resume" id)]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status (latest root))))
                  (is (= 4 (finished-count (latest root))))
                  (is (= [["T1" backend] ["T3" frontend] ["T1" backend] ["T2" backend] ["T4" frontend]] @calls)))))))))

    (testing "multi-clone :shared-branch push collision check"
      (testing "normalize-push-url unifies equivalent remote URLs and distinguishes different repos"
        (let [tmp (tu/temp-dir)
              bare (fs/path tmp "origin.git")
              _ (git-in tmp "init" "--bare" "-q" (str bare))]
          (is (= (batch/normalize-push-url tmp "https://github.com/org/repo.git")
                 (batch/normalize-push-url tmp "git@github.com:org/repo.git")
                 (batch/normalize-push-url tmp "ssh://git@github.com:22/org/repo/")
                 (batch/normalize-push-url tmp "https://user:secret@GITHUB.COM:443/org/repo")))
          (is (not= (batch/normalize-push-url tmp "https://github.com/alice/repo.git")
                    (batch/normalize-push-url tmp "https://github.com/bob/repo.git")))
          (is (= (batch/normalize-push-url tmp (str bare))
                 (batch/normalize-push-url tmp (str bare "/"))
                 (batch/normalize-push-url tmp (str "file://" bare))))))

      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              clone-a (init-git-repo! (fs/path repos-parent "clone-a"))
              clone-b (init-git-repo! (fs/path repos-parent "clone-b"))
              remote-shared (tu/temp-dir)
              remote-other (tu/temp-dir)
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (git-in remote-shared "init" "--bare" "-q")
              _ (git-in remote-other "init" "--bare" "-q")
              _ (git-in clone-a "remote" "add" "origin" remote-shared)
              _ (git-in clone-b "remote" "add" "origin" (str remote-shared "/"))
              _ (add! root "a work" "--checkout" "clone-a")
              _ (add! root "b work" "--checkout" "clone-b")]
          (binding [config/*cwd* outside]
            ;; Same push URL -> rejected in both draft and start!
            (doseq [args [["run" "draft" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit,push"]
                          ["run" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit,push"]]]
              (let [r (apply command root args)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "same remote branch feature") r)))
            ;; Pushing only one clone is allowed.
            (let [r (command root "run" "draft" "codex" "--branch" "feature"
                             "--items" "T1,T2" "--grant" "T1=commit,push" "--grant" "T2=commit")]
              (is (zero? (:exit r)) r))
            ;; Distinct remotes -> allowed and pushes each clone to its own remote!
            (git-in clone-b "remote" "set-url" "origin" remote-other)
            (is (zero? (:exit (command root "run" "draft" "codex" "--branch" "feature"
                                       "--items" "T1,T2" "--grant" "commit,push"))))
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (git-in repo "commit" "--allow-empty" "-qm" item)
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch" "feature"
                               "--items" "T1,T2" "--grant" "commit,push")]
                (is (zero? (:exit r)) r)
                (is (= (git-in clone-a "rev-parse" "HEAD")
                       (git-in remote-shared "rev-parse" "refs/heads/feature")))
                (is (= (git-in clone-b "rev-parse" "HEAD")
                       (git-in remote-other "rev-parse" "refs/heads/feature")))))))))))

(deftest no-repo-and-mixed-runs
  (when (fs/which "git")
    (testing "codex CLI passes --skip-git-repo-check when :no-repo? is true"
      (tu/with-isolated-config
        (let [process p/process
              captured-args (atom nil)
              scratch (tu/temp-dir)]
          (with-redefs [p/process
                        (fn [opts & args]
                          (reset! captured-args (vec args))
                          (let [out-idx (.indexOf (vec args) "-o")]
                            (process opts "bb" "-e" "(spit (first *command-line-args*) \"READY done\")"
                                     (nth args (inc out-idx)))))]
            (is (= "READY done" (worker/run {:agent "codex" :repo scratch :no-repo? true} "do task")))
            (is (some #{"--skip-git-repo-check"} @captured-args))))))

    (testing "pure :no-repo run from a non-Git dir: scratch dir lifecycle, prompt, no-SHA READY, failure isolation & runs target=no-repo"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}
                                         :gates {:grantable [:commit :push :open-mr :deploy :ticket-create]}}})
              _ (add! root "audit 1" "--checkout" "none" "--resources" "staging-1")
              _ (add! root "audit 2" "--checkout" "none" "--resources" "staging-1")
              _ (add! root "audit 3" "--checkout" "none" "--waits-on" "T1")
              ws (config/load-workspace root {} nil)
              seen (atom [])
              fail-t1? (atom true)]
          (binding [config/*cwd* outside]
            ;; Repo-only gates are refused on :no-repo items without silent dropping.
            (doseq [g ["commit" "push" "open-mr"]]
              (let [r (command root "run" "draft" "codex" "--items" "T1" "--grant" g)]
                (is (= 1 (:exit r)) (pr-str [g r]))
                (is (str/includes? (:err r) "repo-only gate") (pr-str [g r]))))
            ;; Draft succeeds without --branch when every item is :no-repo.
            (let [d (command root "run" "draft" "codex" "--items" "T1,T2,T3" "--grant" "none")]
              (is (zero? (:exit d)) d)
              (is (str/includes? (:out d) "T1  no-repo  staging-1  none  -  -  no  done  audit 1")))
            ;; Run: T1 fails leaving a file in its scratch dir -> keeps claim, RELEASES staging-1!
            ;; Independent T2 immediately takes staging-1 and finishes :done; T3 waits on T1.
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} prompt]
                                       (swap! seen conj {:item item :repo repo :no-repo? no-repo?
                                                         :prompt prompt :existing (vec (map #(str (fs/file-name %)) (fs/list-dir repo)))})
                                       (spit (str (fs/path repo "artifact.txt")) "tmp")
                                       (cond
                                         (and (= "T1" item) @fail-t1?) "BLOCKED service unavailable"
                                         (= "T1" item) "READY [tests=passed] audited T1 cleanly"
                                         :else "READY finished without sha"))]
              (let [r (command root "run" "codex" "--items" "T1,T2,T3" "--grant" "none")
                    run (latest root)
                    id (:id run)]
                (is (= 1 (:exit r)) r)
                (is (= ["T1" "T2"] (mapv :item @seen)))
                (is (every? :no-repo? @seen))
                ;; Scratch dir for completed T2 was removed; T1's claim stays, but staging-1 is FREE!
                (is (not (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T2"))))
                (is (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1" "artifact.txt")))
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :done (:state (files/get-item! ws "T2"))))
                (is (= :open (:state (files/get-item! ws "T3"))))
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                    "locks must be released on :no-repo failure")
                ;; Prompt checks.
                (let [p1 (:prompt (first @seen))]
                  (is (str/includes? p1 "isolated scratch directory (not a Git checkout)"))
                  (is (str/includes? p1 (str (fs/path root "AGENTS.md"))))
                  (is (str/includes? p1 "No write gates are authorized"))
                  (is (str/includes? p1 "READY <summary>")))
                ;; `agent runs` TARGET-SUMMARY is `no-repo`.
                (is (= "no-repo" (:target run)))
                (is (str/includes? (:out (command root "runs")) (str id "  failed  1/3  no-repo")))
                ;; Resume: T1's scratch dir is cleaned fresh before retry, T1 & T3 finish :done!
                (reset! fail-t1? false)
                (let [r2 (command root "resume" id)]
                  (is (zero? (:exit r2)) r2)
                  (is (str/includes? (:err r2) "retrying no-repo item in a fresh scratch directory"))
                  (is (= [] (:existing (nth @seen 2))) "scratch dir must be wiped fresh before retry")
                  (is (= "done" (:status (latest root))))
                  (is (= 3 (finished-count (latest root))))
                  (is (not (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1"))))
                  (is (not (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T3"))))
                  (is (str/includes? (:result (files/get-item! ws "T1")) "[tests=passed] audited T1 cleanly")))))))))

    (testing ":no-repo rejects blank/malformed READY and [tests=failed], cleans scratch dir on --skip-item, and blocks under :done-at :manual"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              _ (add! root "bad reply" "--checkout" "none" "--resources" "staging-1")
              _ (add! root "manual check" "--checkout" "none")
              ws (config/load-workspace root {} nil)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo "leftover.txt")) "x")
                                       "READY   ")]
              (let [r (command root "run" "codex" "--items" "T1" "--grant" "none")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "malformed worker reply") r)))
            (let [id (:id (latest root))]
              (is (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1" "leftover.txt")))
              ;; --skip-item cleans up scratch dir and finishes run :done.
              (let [r (command root "resume" id "--skip-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (not (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1"))))))
            ;; :done-at :manual moves :no-repo item to blocked with standardized reason.
            (set-done-at! root :manual)
            (with-redefs [worker/run (fn [_ _] "READY [tests=not-run] checked manually")]
              (let [r (command root "run" "codex" "--items" "T2" "--grant" "none")]
                (is (= u/exit-unavailable (:exit r)) r)
                (is (= :blocked (:state (files/get-item! ws "T2"))))
                (is (str/includes? (:blocked-by (files/get-item! ws "T2"))
                                   "completed; confirm Done when and close manually"))))))))

    (testing "mixed repo + :no-repo run (--grant commit,push --grant T2=none) with TARGET-SUMMARY=mixed"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              remote (tu/temp-dir)
              outside (tu/temp-dir)
              _ (git-in remote "init" "--bare" "-q")
              _ (git-in backend "remote" "add" "origin" remote)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :done-at :push}})
              _ (add! root "code change" "--checkout" "backend")
              _ (add! root "release checklist" "--checkout" "none" "--waits-on" "T1")]
          (binding [config/*cwd* outside]
            ;; Without per-item override for T2, repo gates on :no-repo item fail fast!
            (let [bad (command root "run" "draft" "codex" "--branch" "feature"
                               "--items" "T1,T2" "--grant" "commit,push")]
              (is (= 1 (:exit bad)) bad)
              (is (str/includes? (:err bad) "T2: repo-only gate") bad))
            ;; With --grant commit,push --grant T2=none: both succeed; T2 closes :done even under :done-at :push!
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (if no-repo?
                                         "READY checklist verified"
                                         (do
                                           (git-in repo "commit" "--allow-empty" "-qm" item)
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch" "feature"
                               "--items" "T1,T2" "--grant" "commit,push" "--grant" "T2=none")
                    run (latest root)
                    id (:id run)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= "mixed" (:target run)))
                (is (str/includes? (:out (command root "runs")) (str id "  done  2/2  mixed  0/0/0")))
                (is (= (git-in backend "rev-parse" "HEAD")
                       (git-in remote "rev-parse" "refs/heads/feature")))))))))))

(deftest resume-live-pending-locks-and-decoupled-acquire
  (when (fs/which "git")
    (testing "live :pending lock re-derivation on resume preserves planned checkout override and updates Resources"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              backend-other (init-git-repo! (fs/path repos-parent "backend-other"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]
                                                     :git-repos-under [repos-parent]}}})
              _ (add! root "first" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "second" "--checkout" "backend" "--resources" "staging-1")
              locks-during-t2 (atom nil)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [id item repo]} _]
                                       (when (= "T1" item)
                                         (is (zero? (:exit (command root "stop" id)))))
                                       (when (= "T2" item)
                                         (is (= backend-other repo))
                                         (reset! locks-during-t2
                                                 (set (map :name (json/parse-string
                                                                  (:out (run-cli "lock" "list" "--root" root "--json"))
                                                                  true)))))
                                       (ready-in repo))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature"
                                         "--items" "T1,T2" "--checkout" "T2=backend-other" "--grant" "commit"))))
              (let [id (:id (latest root))]
                (is (= "paused" (:status (latest root))))
                ;; Edit T2's live Resources while paused!
                (is (zero? (:exit (run-cli "resource" "T2" "--root" root "--add" "staging-2" "--remove" "staging-1"))))
                (let [r (command root "resume" id)
                      ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (= ["staging-2" "backend-other"] (get-in ckpt [:items "T2" :locks])))
                  (is (= #{"staging-2" "backend-other"} @locks-during-t2))
                  (is (some? backend)))))))))

    (testing "already-held lock detection on resume: partial holds refused (exit 1), full or empty holds succeed"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              _ (add! root "first" "--checkout" "backend" "--resources" "staging-1")]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              ;; Release only staging-1 -> by holds backend but not staging-1 -> partial hold refused!
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" by))))
              (with-redefs [worker/run (fn [& _] (is false "must not start worker on partial lock hold"))]
                (let [r (command root "resume" id)]
                  (is (= 1 (:exit r)) r)
                  (is (str/includes? (:err r) "holds backend but not staging-1") r)))
              ;; Release backend too -> by holds 0 locks -> resume takes both all-or-nothing and succeeds!
              (is (zero? (:exit (run-cli "lock" "release" "backend" "--root" root "--by" by))))
              (with-redefs [worker/run (fn [{:keys [repo]} _] (ready-in repo))]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (some? backend)))))))))

    (testing "stop-vs-acquire race releases just-taken locks and pauses without claiming or creating a session"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
              orig-take lock/take!
              ws (config/load-workspace root {} nil)]
          (binding [config/*cwd* outside]
            (with-redefs [lock/take!
                          (fn [locks-dir names body opts]
                            (let [res (orig-take locks-dir names body opts)]
                              ;; Simulate `agent stop` arriving right as locks are acquired.
                              (when-let [run (latest root)]
                                (fsx/create-exclusive! (fs/path (config/state-dir) "runs" (str (:id run) ".stop")) ""))
                              res))
                          worker/run (fn [& _] (is false "must not start worker after stop"))]
              (let [r (command root "run" "codex" "--items" "T1" "--grant" "none")
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "paused" (:status run)))
                (is (= :open (:state (files/get-item! ws "T1"))) "item must not be claimed when stopped")
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                    "locks must be released immediately on stop")
                (is (empty? (session/all-sessions))
                    "no orphan session file may be created when stopped before claim")))))))))

;; ------------------------------------------------- Phase 4b: Lock-decoupled --parallel N scheduler

(deftest parallel-flag-validation-and-resume
  (when (fs/which "git")
    (testing "--parallel validates 1..20 in draft and start, rejects 0, negative, >20 and non-integers"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws)
              _ (add! root "one" "--checkout" "none")]
          (binding [config/*cwd* outside]
            (doseq [bad ["0" "-1" "21" "abc" "1.5"]
                    sub [["run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" bad]
                         ["run" "codex" "--items" "T1" "--grant" "none" "--parallel" bad]]]
              (let [r (apply command root sub)]
                (is (= 1 (:exit r)) (pr-str [bad sub r]))))
            (doseq [ok ["1" "2" "20"]]
              (let [r (command root "run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" ok)
                    j (json/parse-string
                       (:out (command root "run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" ok "--json"))
                       true)]
                (is (zero? (:exit r)) r)
                (is (str/includes? (:out r) (str "parallel=" ok)))
                (is (= (parse-long ok) (:parallel j)))))))))

    (testing ":parallel is saved in checkpoint and honored on agent resume"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws)
              _ (add! root "first" "--checkout" "none")
              _ (add! root "second" "--checkout" "none" "--waits-on" "T1")
              _ (add! root "third" "--checkout" "none" "--waits-on" "T1")
              t2-started (promise)
              t3-started (promise)]
          (binding [config/*cwd* outside]
            ;; Pause right after T1 completes; T2 and T3 wait on T1 so only T1 runs first.
            (with-redefs [worker/run (fn [{:keys [id item]} _]
                                       (when (= "T1" item)
                                         (is (zero? (:exit (command root "stop" id)))))
                                       "READY done")]
              (let [r (command root "run" "codex" "--items" "T1,T2,T3" "--grant" "none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= "paused" (:status (latest root))))
                (is (= 2 (:parallel (latest root))))))
            ;; On resume, T2 and T3 must run truly concurrently (both reach barrier before either finishes).
            (let [id (:id (latest root))]
              (with-redefs [worker/run (fn [{:keys [item]} _]
                                         (case item
                                           "T2" (do (deliver t2-started true)
                                                    (is (deref t3-started 10000 false) "T3 must run concurrently with T2 on resume"))
                                           "T3" (do (deliver t3-started true)
                                                    (is (deref t2-started 10000 false) "T2 must run concurrently with T3 on resume")))
                                         "READY done")]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (= 3 (finished-count (latest root)))))))))))))

(deftest parallel-external-lock-contention
  (testing "--parallel 2: T1/T2 waiting on external staging-1/staging-2 do not block T3/T4, dequeue when full, keep FIFO since-ms, and complete on release"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "needs s2" "--checkout" "none" "--resources" "staging-2")
            _ (add! root "ready 3" "--checkout" "none")
            _ (add! root "ready 4" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-2" "--root" root "--by" "ext-2"))))
            t3-in (promise)
            t4-in (promise)
            release-t34 (promise)
            t1-first-ms (atom nil)
            orig-enqueue queue/enqueue!
            started (atom [])]
        (binding [config/*cwd* outside]
          (with-redefs [queue/enqueue! (fn [ld ms by body]
                                         (when (and (= "T1" (:item body)) (nil? @t1-first-ms))
                                           (reset! t1-first-ms ms))
                                         (orig-enqueue ld ms by body))
                        worker/run (fn [{:keys [item]} _]
                                     (swap! started conj item)
                                     (case item
                                       "T3" (do (deliver t3-in true)
                                                (deref release-t34 15000 nil))
                                       "T4" (do (deliver t4-in true)
                                                (deref release-t34 15000 nil))
                                       nil)
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2,T3,T4"
                                           "--grant" "none" "--parallel" "2"))]
              ;; T3 and T4 must BOTH start concurrently while T1 and T2 hold 0 locks and 0 slots.
              (is (deref t3-in 10000 false) "T3 started immediately despite T1/T2 waiting")
              (is (deref t4-in 10000 false) "T4 started concurrently with T3")
              ;; Because active == 2 == parallel, T1 and T2's queue entries MUST be dequeued!
              (is (tu/wait-until 5000 #(empty? (tu/queue-files locks-dir)))
                  "waiting entries must be dequeued while active == parallel")
              (is (some? @t1-first-ms) "T1 recorded its original since-ms")
              ;; External session takes staging-1 without yielding while runner is full!
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [ext-r (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-free")]
                (is (zero? (:exit ext-r)) (str "external session must not be starved while runner is full: " (:err ext-r))))
              ;; Also enqueue a late external waiter after T1's original timestamp; when T1 re-enqueues
              ;; after T3/T4 finish, T1 must sort AHEAD of ext-late (preserving its original since-ms).
              (let [ext-late (queue/enqueue! locks-dir (+ @t1-first-ms 5000) "ext-late"
                                             {:resources ["staging-1"] :workspace "w" :item "EXT"})]
                (try
                  ;; Release T3 and T4 -> worker completion wakes scheduler immediately and T1/T2 re-enqueue!
                  (deliver release-t34 true)
                  (is (tu/wait-until 10000
                                     #(let [es (queue/entries locks-dir)]
                                        (and (some (fn [e] (= "T1" (:item e))) es)
                                             (some (fn [e] (= "T2" (:item e))) es))))
                      "T1 and T2 re-enqueued after T3/T4 freed slots")
                  (let [t1-entry (first (filter #(= "T1" (:item %)) (queue/entries locks-dir)))]
                    (is (= @t1-first-ms (:ms t1-entry)) "T1 preserved its original FIFO since-ms")
                    (is (< (:ms t1-entry) (:ms ext-late)) "T1 stays ahead of later external waiter"))
                  ;; Release external locks -> T1 and T2 acquire (T1 ahead of ext-late!) and finish!
                  (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-free"))))
                  (is (zero? (:exit (run-cli "lock" "release" "staging-2" "--root" root "--by" "ext-2"))))
                  (let [r (deref run-fut 15000 :hung)]
                    (is (not= :hung r))
                    (is (zero? (:exit r)) r)
                    (is (= "done" (:status (latest root))))
                    (is (= 4 (finished-count (latest root))))
                    (is (= #{"T3" "T4"} (set (take 2 @started))) "T3 and T4 ran first")
                    (is (= #{"T1" "T2"} (set (drop 2 @started))) "T1 and T2 ran after external locks freed"))
                  (finally
                    (queue/dequeue! ext-late))))))))))

  (testing "--parallel 1: T1 waiting on external staging-1 does not block ready T2"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "ready 2" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)
            order (atom [])]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (swap! order conj item)
                                     (when (= "T2" item)
                                       (deliver t2-in true)
                                       (deref release-t2 15000 nil))
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2"
                                           "--grant" "none" "--parallel" "1"))]
              (is (deref t2-in 10000 false) "T2 must run immediately even under --parallel 1")
              (is (tu/wait-until 5000 #(empty? (tu/queue-files locks-dir)))
                  "T1 dequeued while active == 1")
              (deliver release-t2 true)
              ;; Wait until T1 re-enqueues and sleeps on staging-1, then release staging-1.
              (is (tu/wait-until 10000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 re-enqueued after T2 finished")
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [r (deref run-fut 15000 :hung)]
                (is (not= :hung r))
                (is (zero? (:exit r)) r)
                (is (= ["T2" "T1"] @order))
                (is (= "done" (:status (latest root)))))))))))

  (testing "worker completion wakes a sleeping shared watcher immediately (well below safety-wake-ms)"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "runs fast" "--checkout" "none")
            _ (add! root "waits on T2" "--checkout" "none" "--waits-on" "T2")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)
            t3-in (promise)]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (case item
                                       "T2" (do (deliver t2-in true)
                                                (deref release-t2 15000 nil))
                                       "T3" (deliver t3-in true)
                                       nil)
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2,T3"
                                           "--grant" "none" "--parallel" "2"))]
              ;; T1 waits on staging-1 (1 free slot -> watcher is armed!), T2 is active, T3 waits on T2.
              (is (deref t2-in 10000 false))
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir))))
              ;; Let the shared watcher arm, then finish T2 -> T2 cancels the watcher and T3 starts right away!
              (Thread/sleep 300)
              (let [t0 (System/currentTimeMillis)]
                (deliver release-t2 true)
                (is (deref t3-in 10000 false) "T3 must start promptly after T2 finishes")
                (is (< (- (System/currentTimeMillis) t0) 10000) "woke watcher immediately"))
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [r (deref run-fut 15000 :hung)]
                (is (not= :hung r))
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))))))))

(deftest parallel-serialization-and-concurrency
  (when (fs/which "git")
    (testing "items sharing a resource lock serialize even under --parallel 2"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
              _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
              in-flight (atom 0)
              max-in-flight (atom 0)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [_ _]
                                       (let [n (swap! in-flight inc)]
                                         (swap! max-in-flight max n)
                                         (Thread/sleep 150)
                                         (swap! in-flight dec))
                                       "READY done")]
              (let [r (command root "run" "codex" "--items" "T1,T2" "--grant" "none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= 1 @max-in-flight) "overlapping lock items must never run concurrently")))))))

    (testing "items targeting the same checkout serialize even without configured repo locks"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (add! root "third" "--resources" "none")
              _ (add! root "fourth" "--resources" "none")
              in-flight (atom 0)
              max-in-flight (atom 0)]
          (with-redefs [worker/run (fn [{:keys [repo]} _]
                                     (let [n (swap! in-flight inc)]
                                       (swap! max-in-flight max n)
                                       (Thread/sleep 150)
                                       (swap! in-flight dec))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T3,T4"
                             "--grant" "commit" "--parallel" "2")]
              (is (zero? (:exit r)) r)
              (is (= 1 @max-in-flight) "same execution directory must serialize"))))))

    (testing "items targeting different checkouts (and mixed repo + :no-repo) run truly concurrently under --parallel 2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              frontend (init-git-repo! (fs/path repos-parent "frontend"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "backend task" "--checkout" "backend")
              _ (add! root "frontend task" "--checkout" "frontend")
              _ (add! root "no-repo task" "--checkout" "none")
              b-in (promise)
              f-in (promise)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (case item
                                         "T1" (do (deliver b-in true)
                                                  (is (deref f-in 10000 false) "frontend must overlap with backend"))
                                         "T2" (do (deliver f-in true)
                                                  (is (deref b-in 10000 false) "backend must overlap with frontend"))
                                         nil)
                                       (if no-repo?
                                         "READY done"
                                         (do
                                           (git-in repo "commit" "--allow-empty" "-qm" item)
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2,T3"
                               "--grant" "commit" "--grant" "T3=none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (= 3 (finished-count (latest root))))
                (is (some? backend))
                (is (some? frontend))))))))))

(deftest agent-stop-while-waiting-on-external-locks
  (testing "agent stop while T1 waits on external lock and T2 is active: dequeues T1, leaves no orphan session, finishes T2, records :paused"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            ws (config/load-workspace root {} nil)
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "active 2" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (when (= "T2" item)
                                       (deliver t2-in true)
                                       (deref release-t2 15000 nil))
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2"
                                           "--grant" "none" "--parallel" "2"))]
              (is (deref t2-in 10000 false) "T2 active")
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 queued on staging-1")
              (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
                ;; Request stop: watcher wakes via .stop, T1 dequeues immediately while T2 is still running!
                (is (zero? (:exit (command root "stop" run-id))))
                (is (tu/wait-until 10000 #(empty? (tu/queue-files locks-dir)))
                    "T1 queue entry must be removed immediately on agent stop")
                ;; Now let active T2 finish cleanly.
                (deliver release-t2 true)
                (let [r (deref run-fut 15000 :hung)
                      run (latest root)
                      runner-sessions (remove #(= "ext-1" (:id %)) (session/all-sessions))]
                  (is (not= :hung r))
                  (is (zero? (:exit r)) r)
                  (is (= "paused" (:status run)))
                  (is (= :open (:state (files/get-item! ws "T1"))))
                  (is (= :done (:state (files/get-item! ws "T2"))))
                  (is (empty? (tu/queue-files locks-dir)))
                  ;; Only T2 ever created a runner session file (and it is ended); T1 left zero orphan sessions!
                  (is (= 1 (count runner-sessions)) (pr-str runner-sessions))
                  (is (= :ended (:state (first runner-sessions))))))))))))

  (testing "agent stop while sleeping exclusively on external lock wakes immediately with zero session files"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            ws (config/load-workspace root {} nil)
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [& _] (is false "worker must not start"))]
            (let [run-fut (future (command root "run" "codex" "--items" "T1"
                                           "--grant" "none" "--parallel" "1"))]
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 queued on staging-1")
              (Thread/sleep 300)
              (let [t0 (System/currentTimeMillis)
                    run-id (:id (latest root))]
                (is (zero? (:exit (command root "stop" run-id))))
                (let [r (deref run-fut 10000 :hung)
                      elapsed (- (System/currentTimeMillis) t0)]
                  (is (not= :hung r))
                  (is (zero? (:exit r)) r)
                  (is (< elapsed 5000) (str "stop woke watcher after " elapsed " ms"))
                  (is (= "paused" (:status (latest root))))
                  (is (= :open (:state (files/get-item! ws "T1"))))
                  (is (empty? (tu/queue-files locks-dir)))
                  (is (empty? (remove #(= "ext-1" (:id %)) (session/all-sessions)))
                      "stopped waiter left zero runner session files"))))))))))

(deftest no-contention-run-does-not-require-file-watcher
  (testing "run with no external lock contention succeeds even when watch/waiter returns nil"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "third" "--checkout" "none" "--waits-on" "T1")]
        (binding [config/*cwd* outside]
          (with-redefs [watch/waiter (constantly nil)
                        worker/run (fn [_ _] "READY done")]
            (let [r (command root "run" "codex" "--items" "T1,T2,T3"
                             "--grant" "none" "--parallel" "2")]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= 3 (finished-count (latest root))))))))))

  (testing "external lock contention fails cleanly with missing-tool-message and cleans up queue entries when watch/waiter returns nil"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))]
        (binding [config/*cwd* outside]
          (with-redefs [watch/waiter (constantly nil)
                        worker/run (fn [& _] (is false "must not run"))]
            (let [r (command root "run" "codex" "--items" "T1" "--grant" "none" "--parallel" "1")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "cannot wait:") r)
              (is (empty? (tu/queue-files locks-dir)) "queue entry cleaned up in finally"))))))))

;; ------------------------------------------------- Phase 5: --branch-per-item & clean-failure continuation

(defn- clone-remote!
  "Clone an existing bare remote into clone-dir and configure git user identity."
  [remote-dir clone-dir]
  (git-in (fs/parent clone-dir) "clone" "-q" (str remote-dir) (str clone-dir))
  (git-in clone-dir "config" "user.name" "alice")
  (git-in clone-dir "config" "user.email" "alice@example.com")
  (git-in clone-dir "config" "commit.gpgsign" "false")
  (str (fs/canonicalize clone-dir)))

(defn- init-bare-and-clone!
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

(deftest branch-per-item-strategy-validation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            backend (init-git-repo! (fs/path repos-parent "backend") "main")
            unregistered (init-git-repo! (tu/temp-dir) "main")
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                       :gates {:grantable [:commit :push :open-mr]}}})
            _ (add! root "plain repo task" "--checkout" "backend")
            _ (add! root "explicit branch" "--checkout" "backend" "--branch" "feat/explicit")
            _ (add! root "explicit base" "--checkout" "backend" "--base" "main")
            _ (add! root "no-repo task" "--checkout" "none")
            _ (add! root "no-repo with branch" "--checkout" "none" "--branch" "feat/bad")
            _ (add! root "no-repo with base" "--checkout" "none" "--base" "main")
            _ (add! root "cwd fallback task")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))
            start-cmd (fn [& args] (apply command root "run" "codex" args))]
        (binding [config/*cwd* outside]
          (testing "strategy flags and item Branch:/Base: require explicit --branch-per-item"
            (doseq [[args expected]
                    [[["--branch" "main" "--branch-per-item" "--items" "T1" "--grant" "commit"]
                      "cannot combine --branch and --branch-per-item"]
                     [["--no-repo" "--branch-per-item" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--branch-prefix" "feat/" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--base" "main" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--branch-prefix" "feat/" "--items" "T1" "--grant" "commit"]
                      "--branch-prefix requires --branch-per-item"]
                     [["--branch" "main" "--branch-prefix" "feat/" "--items" "T1" "--grant" "commit"]
                      "--branch-prefix requires --branch-per-item"]
                     [["--base" "main" "--items" "T1" "--grant" "commit"]
                      "--base requires --branch-per-item"]
                     [["--branch" "main" "--base" "main" "--items" "T1" "--grant" "commit"]
                      "--base requires --branch-per-item"]
                     [["--items" "T1" "--grant" "commit"]
                      "require --branch NAME or --branch-per-item"]
                     ;; Item Branch:/Base: NEVER implicitly activate --branch-per-item.
                     [["--items" "T2" "--grant" "commit"]
                      "sets Branch which requires --branch-per-item"]
                     [["--items" "T3" "--grant" "commit"]
                      "sets Base which requires --branch-per-item"]
                     [["--branch" "main" "--items" "T2" "--grant" "commit"]
                      "sets Branch which requires --branch-per-item"]
                     [["--branch" "main" "--items" "T3" "--grant" "commit"]
                      "sets Base which requires --branch-per-item"]
                     ;; Item Branch:/Base: refused on :no-repo items even inside a mixed --branch-per-item run.
                     [["--branch-per-item" "--base" "main" "--items" "T1,T5"
                       "--grant" "T1=commit" "--grant" "T5=none"]
                      "T5 is repo-free and cannot set Branch"]
                     [["--branch-per-item" "--base" "main" "--items" "T1,T6"
                       "--grant" "T1=commit" "--grant" "T6=none"]
                      "T6 is repo-free and cannot set Base"]
                     ;; open-mr guards.
                     [["--branch" "main" "--items" "T1" "--grant" "commit,push,open-mr"]
                      "open-mr requires --branch-per-item"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,open-mr"]
                      "open-mr requires push"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr" "--no-mr"]
                      "cannot combine --no-mr with open-mr"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr"]
                      "open-mr requires :git-host :adapter"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r]))))))

          (testing "draft output columns for --branch-per-item and Layer 4 cwd fallback"
            (let [r (draft "--branch-per-item" "--base" "main" "--branch-prefix" "feat/"
                           "--items" "T1,T4" "--grant" "T1=commit" "--grant" "T4=none")
                  j (json/parse-string
                     (:out (draft "--branch-per-item" "--base" "main" "--branch-prefix" "feat/"
                                  "--items" "T1,T4" "--grant" "T1=commit" "--grant" "T4=none" "--json"))
                     true)]
              (is (zero? (:exit r)) r)
              (is (str/includes? (:out r) "own-branch/backend"))
              (is (str/includes? (:out r) "feat/plain-repo-task"))
              (is (str/includes? (:out r) "main"))
              (is (= "own-branch" (:strategy j)))
              (is (= "feat/plain-repo-task" (get-in j [:items :T1 :branch])))
              (is (= "main" (get-in j [:items :T1 :base])))
              (is (= backend (get-in j [:items :T1 :repo]))))
            ;; Layer 4 cwd fallback activates under --branch-per-item.
            (binding [config/*cwd* unregistered]
              (let [r (draft "--branch-per-item" "--base" "main" "--items" "T7" "--grant" "commit" "--json")
                    j (json/parse-string (:out r) true)]
                (is (zero? (:exit r)) r)
                (is (= unregistered (get-in j [:items :T7 :repo])))
                (is (nil? (get-in j [:items :T7 :checkout])))
                (is (= "cwd-fallback-task" (get-in j [:items :T7 :branch])))))))))))

(deftest branch-per-item-naming-and-deduplication
  (when (fs/which "git")
    (testing "ticket refs, title slugging, version tags, empty-slug refusal, --branch-prefix, and check-ref-format"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              ;; T1: single Jira ticket + version tag stripped
              _ (add! root "Fix: Handle empty response (W01, 9.1)" "--checkout" "backend" "--related" "PROJ-123")
              ;; T2: single GitHub ticket
              _ (add! root "Add retry logic" "--checkout" "backend" "--related" "org/repo#42")
              ;; T3: single Redmine ticket + non-ASCII title -> ticket slug alone
              _ (add! root "日本語タイトル (W02)" "--checkout" "backend" "--related" "#99")
              ;; T4: multiple tickets -> title slug only
              _ (add! root "Unify cache (9.1)" "--checkout" "backend" "--related" "PROJ-123" "--related" "PROJ-456")
              ;; T5: no ticket -> title slug only
              _ (add! root "Clean up logs" "--checkout" "backend")
              ;; T6, T7, T8: empty slug cases (punctuation, non-ASCII, version-tag only)
              _ (add! root "!!! --- ???" "--checkout" "backend")
              _ (add! root "日本語のみ" "--checkout" "backend")
              _ (add! root "(W01)" "--checkout" "backend")
              ;; T9: explicit Branch override (not prefixed by --branch-prefix)
              _ (add! root "日本語のみ" "--checkout" "backend" "--branch" "custom/manual-branch")
              ;; T10, T11, T12: invalid explicit Branch names
              _ (add! root "bad dots" "--checkout" "backend" "--branch" "bad..name")
              _ (add! root "bad head" "--checkout" "backend" "--branch" "HEAD")
              _ (add! root "bad dash" "--checkout" "backend" "--branch" "-leading-dash")
              draft (fn [& args] (apply command root "run" "draft" "codex" "--branch-per-item" "--base" "main" args))
              start-cmd (fn [& args] (apply command root "run" "codex" "--branch-per-item" "--base" "main" args))]
          (binding [config/*cwd* outside]
            (let [r (draft "--branch-prefix" "fix/" "--items" "T1-T5,T9" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "fix/proj-123-fix-handle-empty-response" (get-in j [:items :T1 :branch])))
              (is (= "fix/org-repo-42-add-retry-logic" (get-in j [:items :T2 :branch])))
              (is (= "fix/99" (get-in j [:items :T3 :branch])))
              (is (= "fix/unify-cache" (get-in j [:items :T4 :branch])))
              (is (= "fix/clean-up-logs" (get-in j [:items :T5 :branch])))
              (is (= "custom/manual-branch" (get-in j [:items :T9 :branch]))))
            ;; Empty slug refused in both draft and start — never falls back to T6/T7/T8 or bare prefix.
            (doseq [id ["T6" "T7" "T8"]
                    f [draft start-cmd]
                    extra [[] ["--branch-prefix" "fix/"]]]
              (let [r (apply f (concat extra ["--items" id "--grant" "commit"]))]
                (is (= 1 (:exit r)) (pr-str [id extra r]))
                (is (str/includes? (:err r) "empty title slug") (pr-str [id extra r]))
                (is (str/includes? (:err r) "Branch:") (pr-str [id extra r]))))
            ;; Invalid --branch-prefix refused upfront in draft and start.
            (doseq [bad ["bad..prefix/" "-bad/" "feat//"]
                    f [draft start-cmd]]
              (let [r (f "--branch-prefix" bad "--items" "T5" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [bad r]))
                (is (str/includes? (:err r) "invalid --branch-prefix") (pr-str [bad r]))))
            ;; Invalid explicit Branch: refused in draft and start.
            (doseq [id ["T10" "T11" "T12"]
                    f [draft start-cmd]]
              (let [r (f "--items" id "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [id r]))
                (is (str/includes? (:err r) "invalid Branch name") (pr-str [id r]))))
            ;; Existing local branch refused in draft and start.
            (git-in backend "branch" "fix/clean-up-logs" "main")
            (doseq [f [draft start-cmd]]
              (let [r (f "--branch-prefix" "fix/" "--items" "T5" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "local branch already exists: fix/clean-up-logs") r)))))))

    (testing "60-char truncation-safe -N dedup across --git-common-dir and publication identity, and NO collision across distinct forks"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-shared (tu/temp-dir)
              remote-fork (tu/temp-dir)
              clone-a (init-bare-and-clone! remote-shared (fs/path repos-parent "clone-a") "main")
              ;; clone-b: independent clone pushing to the SAME remote-shared!
              clone-b (clone-remote! remote-shared (fs/path repos-parent "clone-b"))
              ;; clone-fork: independent clone pushing to a DIFFERENT remote-fork!
              clone-fork (init-bare-and-clone! remote-fork (fs/path repos-parent "clone-fork") "main")
              ;; wt-a: linked worktree of clone-a (shares --git-common-dir with clone-a!)
              wt-a-path (fs/path repos-parent "wt-a")
              _ (git-in clone-a "worktree" "add" "-q" "-b" "wt-seed" (str wt-a-path) "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              long-title "Implement an extraordinarily verbose feature name that clearly exceeds sixty characters"
              ;; T1, T2, T3: same long title on clone-a, wt-a (shared --git-common-dir), and clone-b (shared push URL).
              _ (add! root long-title "--checkout" "clone-a")
              _ (add! root long-title "--checkout" "wt-a")
              _ (add! root long-title "--checkout" "clone-b")
              ;; T4: same long title on clone-fork (distinct git-common-dir AND distinct push URL -> NO collision!).
              _ (add! root long-title "--checkout" "clone-fork")
              ;; T5, T6, T7: collision with an explicit Branch: name in the same identity group.
              _ (add! root "same task" "--checkout" "clone-a")
              _ (add! root "same task" "--checkout" "clone-a")
              _ (add! root "explicit clash" "--checkout" "clone-a" "--branch" "same-task-2")
              ;; T8, T9, T10: duplicate explicit Branch: tests.
              _ (add! root "dup 1" "--checkout" "clone-a" "--branch" "shared-explicit")
              _ (add! root "dup 2" "--checkout" "clone-b" "--branch" "shared-explicit")
              _ (add! root "dup 3" "--checkout" "clone-fork" "--branch" "shared-explicit")
              draft (fn [& args] (apply command root "run" "draft" "codex" "--branch-per-item" "--base" "origin/main" args))]
          (binding [config/*cwd* outside]
            (let [r (draft "--items" "T1,T2,T3,T4" "--grant" "commit,push" "--json")
                  j (json/parse-string (:out r) true)
                  b1 (get-in j [:items :T1 :branch])
                  b2 (get-in j [:items :T2 :branch])
                  b3 (get-in j [:items :T3 :branch])
                  b4 (get-in j [:items :T4 :branch])]
              (is (zero? (:exit r)) r)
              (is (<= (count b1) 60) b1)
              (is (<= (count b2) 60) b2)
              (is (<= (count b3) 60) b3)
              (is (str/ends-with? b2 "-2") b2)
              (is (str/ends-with? b3 "-3") b3)
              (is (not (str/includes? b2 "--2")) b2)
              (is (not (str/includes? b3 "--3")) b3)
              (is (= 3 (count (set [b1 b2 b3]))))
              ;; clone-fork pushes to a different remote -> does NOT collide with clone-a/wt-a/clone-b!
              (is (= b1 b4)))
            ;; Generated names avoid colliding with explicit Branch: in the same identity group (T7 reserves same-task-2).
            (let [r (draft "--items" "T5,T6,T7" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "same-task" (get-in j [:items :T5 :branch])))
              (is (= "same-task-3" (get-in j [:items :T6 :branch])))
              (is (= "same-task-2" (get-in j [:items :T7 :branch]))))
            ;; Duplicate explicit Branch: across independent clones pushing to the SAME remote is rejected.
            (let [r (draft "--items" "T8,T9" "--grant" "commit,push")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "duplicate Branch name shared-explicit") r))
            ;; Duplicate explicit Branch: across independent clones pushing to DIFFERENT forks is allowed!
            (let [r (draft "--items" "T8,T10" "--grant" "commit,push" "--json")]
              (is (zero? (:exit r)) r))
            ;; Without :push, clone-a and clone-b have distinct git-common-dir and no publication identity -> allowed!
            (let [r (draft "--items" "T8,T9" "--grant" "commit" "--json")]
              (is (zero? (:exit r)) r))
            ;; Existing remote branch on push URL is refused before creating local branch or launching worker.
            (git-in clone-a "push" "-q" "origin" "HEAD:refs/heads/same-task")
            (with-redefs [worker/run (fn [& _] (is false "must not start worker when remote branch exists"))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "origin/main"
                               "--items" "T5" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "remote branch already exists: same-task") r)
                ;; Local branch was never created!
                (is (not (zero? (:exit (p/sh {:dir clone-a} "git" "show-ref" "--verify" "--quiet" "refs/heads/same-task")))))
                (is (some? clone-b))
                (is (some? clone-fork))))))))))

(deftest branch-per-item-base-resolution-and-fetch-push-separation
  (when (fs/which "git")
    (testing "base ref precedence (--base > Base: > origin/HEAD), missing origin/HEAD refusal, and offline commit-only run"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-a (tu/temp-dir)
              remote-b (tu/temp-dir)
              repo-a (init-bare-and-clone! remote-a (fs/path repos-parent "repo-a") "main")
              repo-b (init-bare-and-clone! remote-b (fs/path repos-parent "repo-b") "master")
              offline-repo (init-git-repo! (fs/path repos-parent "offline") "trunk")
              _ (git-in offline-repo "tag" "v1.0")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "uses origin head a" "--checkout" "repo-a")
              _ (add! root "uses origin head b" "--checkout" "repo-b")
              _ (add! root "uses item base" "--checkout" "repo-a" "--base" "main")
              _ (add! root "offline local base" "--checkout" "offline" "--base" "v1.0")
              _ (add! root "offline no base" "--checkout" "offline")]
          (binding [config/*cwd* outside]
            ;; Multi-repo origin/HEAD resolution: repo-a -> origin/main, repo-b -> origin/master; T3 uses Base: main.
            (let [r (command root "run" "draft" "codex" "--branch-per-item"
                             "--items" "T1,T2,T3" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "origin/main" (get-in j [:items :T1 :base])))
              (is (= "origin/master" (get-in j [:items :T2 :base])))
              (is (= "main" (get-in j [:items :T3 :base]))))
            ;; Explicit --base overrides both item Base: and origin/HEAD.
            (let [r (command root "run" "draft" "codex" "--branch-per-item" "--base" "origin/main"
                             "--items" "T1,T3" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "origin/main" (get-in j [:items :T1 :base])))
              (is (= "origin/main" (get-in j [:items :T3 :base]))))
            ;; Missing origin/HEAD with no --base and no Base: fails cleanly in draft and start.
            (doseq [sub [["run" "draft" "codex" "--branch-per-item" "--items" "T5" "--grant" "commit"]
                         ["run" "codex" "--branch-per-item" "--items" "T5" "--grant" "commit"]]]
              (let [r (apply command root sub)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "origin/HEAD is not set") r)
                (is (str/includes? (:err r) "git remote set-head origin -a") r)))
            ;; Offline commit-only run with local tag Base: v1.0 works with ZERO remotes configured!
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (is (= "feat/offline-local-base" branch))
                                       (spit (str (fs/path repo "work.txt")) "hello\n")
                                       (git-in repo "add" "work.txt")
                                       (git-in repo "commit" "-qm" "add work")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--branch-prefix" "feat/"
                               "--items" "T4" "--grant" "commit")
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= "feat/*" (:target run)))
                (is (= (git-in offline-repo "rev-parse" "v1.0^{commit}")
                       (git-in offline-repo "rev-parse" "feat/offline-local-base^")))
                (is (some? repo-a))
                (is (some? repo-b))))))))

    (testing "separate fetch URL and push URL: fetches base from fetch URL, checks and pushes to push URL via TASKDOCK_PUSH_URL"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              fetch-remote (tu/temp-dir)
              push-remote (tu/temp-dir)
              _ (git-in push-remote "init" "--bare" "-q")
              work (init-bare-and-clone! fetch-remote (fs/path repos-parent "work") "main")
              ;; Configure separate push URL on origin.
              _ (git-in work "remote" "set-url" "--push" "origin" push-remote)
              ;; Advance fetch-remote/main via a separate clone so runtime fetch MUST pull from fetch-remote!
              upstream-clone (tu/temp-dir)
              _ (git-in (fs/parent upstream-clone) "clone" "-q" fetch-remote upstream-clone)
              _ (git-in upstream-clone "config" "user.name" "alice")
              _ (git-in upstream-clone "config" "user.email" "alice@example.com")
              _ (git-in upstream-clone "config" "commit.gpgsign" "false")
              _ (spit (str (fs/path upstream-clone "upstream.txt")) "from fetch-remote\n")
              _ (git-in upstream-clone "add" "upstream.txt")
              _ (git-in upstream-clone "commit" "-qm" "upstream update")
              _ (git-in upstream-clone "push" "-q" "origin" "main")
              expected-base (git-in fetch-remote "rev-parse" "refs/heads/main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "separate urls" "--checkout" "work")
              _ (add! root "already on push remote" "--checkout" "work")]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (is (= "separate-urls" branch))
                                       (is (fs/exists? (fs/path repo "upstream.txt"))
                                           "base must be fetched from fetch URL before creating branch")
                                       (is (= expected-base (git-in repo "rev-parse" "HEAD")))
                                       (spit (str (fs/path repo "change.txt")) "pushed\n")
                                       (git-in repo "add" "change.txt")
                                       (git-in repo "commit" "-qm" "my change")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1" "--grant" "commit,push")
                    run (latest root)
                    pushed-sha (git-in push-remote "rev-parse" "refs/heads/separate-urls")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= "own-branch" (:target run)))
                (is (= (git-in work "rev-parse" "refs/heads/separate-urls") pushed-sha))
                ;; fetch-remote must NOT have received the pushed branch!
                (is (not (zero? (:exit (p/sh {:dir fetch-remote} "git" "show-ref" "--verify" "--quiet"
                                             "refs/heads/separate-urls")))))))
            ;; Remote branch existing ONLY on push-remote (checked via TASKDOCK_PUSH_URL) is refused!
            (git-in work "push" "-q" push-remote "HEAD:refs/heads/already-on-push-remote")
            (with-redefs [worker/run (fn [& _] (is false "must not start worker when push remote already has branch"))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "remote branch already exists: already-on-push-remote") r)))
            ;; Multiple push URLs on origin are refused in draft when :push is granted.
            (add! root "multi push url" "--checkout" "work")
            (let [push-remote-2 (tu/temp-dir)]
              (git-in push-remote-2 "init" "--bare" "-q")
              (git-in work "remote" "set-url" "--add" "--push" "origin" push-remote-2)
              (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T3" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "origin must have exactly one push URL") r)))))))))

(deftest branch-per-item-dependent-items-and-resume-updated-base
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            remote (tu/temp-dir)
            backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                       :done-at :mr-merged}})
            ws (config/load-workspace root {} nil)
            _ (add! root "first feature" "--checkout" "backend" "--base" "origin/main")
            _ (add! root "second feature" "--checkout" "backend" "--base" "origin/main" "--waits-on" "T1")]
        (binding [config/*cwd* outside]
          ;; Accepted in draft (with done-at warning).
          (let [d (command root "run" "draft" "codex" "--branch-per-item"
                           "--items" "T1,T2" "--grant" "commit,push")]
            (is (zero? (:exit d)) d)
            (is (str/includes? (:err d) "done-at is mr-merged")))
          ;; Run: T1 commits, pushes, blocks awaiting merge; T2 stays :waiting (exit 2).
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (is (= "T1" item) "T2 must not run while T1 is blocked")
                                     (spit (str (fs/path repo "t1.txt")) "feature 1\n")
                                     (git-in repo "add" "t1.txt")
                                     (git-in repo "commit" "-qm" "implement T1")
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item"
                             "--items" "T1,T2" "--grant" "commit,push")
                  run (latest root)]
              (is (= u/exit-unavailable (:exit r)) r)
              (is (= "waiting" (:status run)))
              (is (= :blocked (:state (files/get-item! ws "T1"))))
              (is (= :open (:state (files/get-item! ws "T2"))))
              (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                      "refs/heads/first-feature"))))))
          ;; Simulate squash-merge of T1 onto origin/main (new SHA, different from T1's branch commit)
          ;; and close T1 as :done.
          (let [merger (tu/temp-dir)]
            (git-in (fs/parent merger) "clone" "-q" remote merger)
            (git-in merger "config" "user.name" "alice")
            (git-in merger "config" "user.email" "alice@example.com")
            (git-in merger "config" "commit.gpgsign" "false")
            (spit (str (fs/path merger "t1.txt")) "feature 1 squashed\n")
            (git-in merger "add" "t1.txt")
            (git-in merger "commit" "-qm" "squash merge T1")
            (git-in merger "push" "-q" "origin" "main"))
          (let [updated-main (git-in remote "rev-parse" "refs/heads/main")
                run-id (:id (latest root))]
            (is (zero? (:exit (run-cli "unblock" "T1" "--root" root))))
            (is (zero? (:exit (run-cli "claim" "T1" "--root" root "--by" "human-1"))))
            (is (zero? (:exit (run-cli "done" "T1" "--root" root "--by" "human-1" "--result" "squash merged"))))
            ;; Switch done-at to :push so T2 closes :done once pushed.
            (set-done-at! root :push)
            ;; agent resume fetches updated origin/main and runs T2 from updated-main!
            (with-redefs [worker/run (fn [{:keys [item repo branch]} _]
                                       (is (= "T2" item))
                                       (is (= "second-feature" branch))
                                       (is (= updated-main (git-in repo "rev-parse" "HEAD"))
                                           "T2 must branch from fetched squash-merged origin/main")
                                       (is (= "feature 1 squashed\n" (slurp (str (fs/path repo "t1.txt")))))
                                       (spit (str (fs/path repo "t2.txt")) "feature 2\n")
                                       (git-in repo "add" "t2.txt")
                                       (git-in repo "commit" "-qm" "implement T2")
                                       (ready-in repo))]
              (let [r (command root "resume" run-id)
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (= updated-main (git-in backend "rev-parse" "refs/heads/second-feature^")))
                (is (= (git-in backend "rev-parse" "refs/heads/second-feature")
                       (git-in remote "rev-parse" "refs/heads/second-feature")))))))))))

(deftest branch-per-item-ancestry-verification-and-amended-resume
  (when (fs/which "git")
    (testing "strict ancestry checks: sha == base-sha rejected, rebase off base rejected, own-path commit rejected"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              _ (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "no commit task" "--checkout" "backend")
              _ (add! root "rebase off base" "--checkout" "backend")
              _ (add! root "commit own path" "--checkout" "backend")]
          (binding [config/*cwd* outside]
            ;; 1. Worker replies READY <base-sha> with zero new commits -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo]} _] (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "no new commits over base") r)))
            ;; 2. Worker resets/rebases onto an orphan commit off base-sha -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (git-in repo "checkout" "-q" "--orphan" "tmp-orphan")
                                       (git-in repo "commit" "--allow-empty" "-qm" "orphan")
                                       (git-in repo "branch" "-f" branch "HEAD")
                                       (git-in repo "checkout" "-q" branch)
                                       (git-in repo "branch" "-D" "tmp-orphan")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T2" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "HEAD does not descend from base") r)))
            ;; 3. Worker commits a taskdock own-path (.taskdock.edn) -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo ".taskdock.edn")) "{}\n")
                                       (git-in repo "add" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "accidental taskdock file")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T3" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "worker committed taskdock files") r)))))))

    (testing "interrupted :own-branch commit amended by user before agent resume refreshes :before-sha and accepts sha == before-sha"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "amendable work" "--checkout" "backend")
              first-sha (atom nil)
              seen-prompt (atom nil)]
          (binding [config/*cwd* outside]
            ;; Worker 1 commits C1 on amendable-work, then fails cleanly with BLOCKED tests failed.
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo "app.txt")) "v1\n")
                                       (git-in repo "add" "app.txt")
                                       (git-in repo "commit" "-qm" "draft commit")
                                       (reset! first-sha (git-in repo "rev-parse" "HEAD"))
                                       "BLOCKED tests failed")]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)))
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              ;; User amends the interrupted worker's commit C1 -> C1' (still descending from base-sha!).
              (spit (str (fs/path backend "app.txt")) "v1-fixed\n")
              (git-in backend "add" "app.txt")
              (git-in backend "commit" "--amend" "-qm" "amended commit")
              (let [amended-sha (git-in backend "rev-parse" "HEAD")]
                (is (not= @first-sha amended-sha))
                ;; Replacement worker verifies amended-sha without creating a new commit (sha == refreshed before-sha!).
                (with-redefs [worker/run (fn [{:keys [repo]} prompt]
                                           (reset! seen-prompt prompt)
                                           (is (= amended-sha (git-in repo "rev-parse" "HEAD")))
                                           (str "READY " amended-sha " [tests=passed] verified amended commit"))]
                  (let [r (command root "resume" run-id)
                        run (latest root)
                        ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (zero? (:exit r)) r)
                    (is (= "done" (:status run)))
                    (is (= amended-sha (get-in ckpt [:items "T1" :execution :before-sha])))
                    (is (= amended-sha (get-in ckpt [:items "T1" :execution :ready :sha])))
                    (is (str/includes? @seen-prompt "Review every commit and diff in"))))))
            ;; If user instead rebased the branch off base-sha before resume, resume refuses it cleanly.
            (add! root "rebased off base on resume" "--checkout" "backend")
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main"
                                       "--items" "T2" "--grant" "commit")))))
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              (git-in backend "checkout" "-q" "--orphan" "tmp-rebased")
              (git-in backend "commit" "--allow-empty" "-qm" "unrelated root")
              (git-in backend "branch" "-f" "rebased-off-base-on-resume" "HEAD")
              (git-in backend "checkout" "-q" "rebased-off-base-on-resume")
              (git-in backend "branch" "-D" "tmp-rebased")
              (with-redefs [worker/run (fn [& _] (is false "must not start worker when branch no longer descends from base"))]
                (let [r (command root "resume" run-id)]
                  (is (= 1 (:exit r)) r)
                  (is (str/includes? (:err r) "no longer descends from base") r))))))))))

(deftest branch-per-item-clean-failure-continuation-vs-dirty-pausing
  (when (fs/which "git")
    (testing "clean failure releases all locks so independent T2 in the SAME checkout continues while dependent T3 waits"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "fails cleanly" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "independent same repo" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "depends on T1" "--checkout" "backend" "--waits-on" "T1")
              ran (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (swap! ran conj item)
                                       (if (= "T1" item)
                                         "BLOCKED tests failed"
                                         (do
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "finish " item))
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1,T2,T3" "--grant" "commit")
                    run (latest root)
                    locks (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)]
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= ["T1" "T2"] @ran) "independent T2 ran immediately after T1 failed cleanly")
                (is (= :in-progress (:state (files/get-item! ws "T1"))) "T1 kept its claim")
                (is (= :done (:state (files/get-item! ws "T2"))) "T2 finished cleanly on its own branch")
                (is (= :open (:state (files/get-item! ws "T3"))) "dependent T3 stayed waiting")
                (is (empty? locks) "T1 released ALL locks (backend and staging-1) on clean failure")
                (is (= "independent-same-repo" (git-in backend "branch" "--show-current")))))
            ;; Resume: T1 re-acquires locks, switches back to fails-cleanly, finishes, then T3 runs and finishes!
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              (with-redefs [worker/run (fn [{:keys [item repo branch]} _]
                                         (swap! ran conj item)
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "finish " item " on " branch))
                                         (ready-in repo))]
                (let [r (command root "resume" run-id)
                      run (latest root)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status run)))
                  (is (= ["T1" "T2" "T1" "T3"] @ran))
                  (is (= 3 (finished-count run))))))))))

    (testing "dirty failure retains all locks and pauses only that checkout + lock-conflicting items while disjoint items continue"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              frontend (init-git-repo! (fs/path repos-parent "frontend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              ;; T1: backend + staging-1 (will fail DIRTY!)
              _ (add! root "dirty fail" "--checkout" "backend" "--resources" "staging-1")
              ;; T2: same checkout backend (must be paused!)
              _ (add! root "paused same repo" "--checkout" "backend")
              ;; T3: frontend + staging-1 (must be paused because T1 retained staging-1!)
              _ (add! root "paused shared lock" "--checkout" "frontend" "--resources" "staging-1")
              ;; T4: frontend only (disjoint -> MUST continue!)
              _ (add! root "disjoint frontend" "--checkout" "frontend")
              ;; T5: :no-repo (disjoint -> MUST continue!)
              _ (add! root "disjoint no-repo" "--checkout" "none")
              ran (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (swap! ran conj item)
                                       (cond
                                         (= "T1" item)
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "uncommitted\n")
                                           "BLOCKED tests failed")

                                         no-repo?
                                         "READY done"

                                         :else
                                         (do
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" item)
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1-T5" "--grant" "T1-T4=commit" "--grant" "T5=none")
                    run (latest root)
                    locks (set (map :name (json/parse-string
                                           (:out (run-cli "lock" "list" "--root" root "--json"))
                                           true)))]
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= "mixed" (:target run)))
                (is (= ["T1" "T4" "T5"] @ran) "T4 and T5 continued while T2 and T3 paused")
                (is (= #{"backend" "staging-1"} locks) "T1 retained ALL locks on dirty failure")
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :open (:state (files/get-item! ws "T2"))))
                (is (= :open (:state (files/get-item! ws "T3"))))
                (is (= :done (:state (files/get-item! ws "T4"))))
                (is (= :done (:state (files/get-item! ws "T5"))))
                ;; T2 and T3 must NOT have bogus failure entries in report!
                (let [rep (report root (:id run))]
                  (is (= ["pending"] (mapv :outcome (filter #(= "T2" (:item %)) (:attempts rep)))))
                  (is (= ["pending"] (mapv :outcome (filter #(= "T3" (:item %)) (:attempts rep))))))))
            ;; Plain resume refuses dirty tree and asks for --recover-worktree T1.
            (let [run-id (:id (latest root))
                  plain (command root "resume" run-id)]
              (is (= 1 (:exit plain)) plain)
              (is (str/includes? (:err plain) "--recover-worktree T1") plain)
              ;; Resume with --recover-worktree T1 recovers wip.txt, completes T1, and then runs T2 and T3!
              (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                         (swap! ran conj item)
                                         (if (= "T1" item)
                                           (do
                                             (git-in repo "add" "wip.txt")
                                             (git-in repo "commit" "-qm" "recover wip")
                                             (ready-in repo))
                                           (do
                                             (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                             (git-in repo "add" (str item ".txt"))
                                             (git-in repo "commit" "-qm" item)
                                             (ready-in repo))))]
                (let [r (command root "resume" run-id "--recover-worktree" "T1")
                      run (latest root)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status run)))
                  (is (= 5 (finished-count run)))
                  (is (= ["T1" "T4" "T5" "T1" "T2" "T3"] @ran))
                  (is (some? backend))
                  (is (some? frontend)))))))))))

;; ------------------------------------------------- Phase 6b: Runner-opened MRs & crash-safe MR recovery

(def ^:private fake-mr-users {21 "alice" 22 "bob" 23 "carol"})

(defn- fake-mr-server
  "Stateful fake GitHub / GitLab HTTP server for batch open-mr tests.
  State atom keys:
  - :mrs        vector of stored MR maps (raw host format)
  - :next-num   next MR/PR number (default 12)
  - :head-sha   override head SHA returned on created/read MRs (or function of branch)
  - :post-mode  nil (201) | :422 | :503 | :503-after-create | :reject-reviewers | :drop-reviewer
  - :verify-fail? when true, GET detail returns mismatched title
  - :before-post  optional (fn [] ...) called on POST before handling"
  [kind state {:keys [uri method query json]}]
  (let [gitlab? (= :gitlab kind)
        project (if gitlab? "/api/v4/projects/group%2Fproject" "/api/v3/repos/owner/repo")
        list-path (str project (if gitlab? "/merge_requests" "/pulls"))
        params (tu/query-params query)
        head-sha-for (fn [branch]
                       (let [h (:head-sha @state)]
                         (cond
                           (fn? h) (h branch)
                           (string? h) h
                           :else "0123456789abcdef0123456789abcdef01234567")))
        build-mr (fn [num body]
                   (if gitlab?
                     (let [title (:title body)
                           draft? (str/starts-with? (str title) "Draft: ")
                           asgn (mapv (fn [id] {:id id :username (fake-mr-users id)}) (:assignee_ids body))
                           revs (cond->> (mapv (fn [id] {:id id :username (fake-mr-users id)}) (:reviewer_ids body))
                                  (= :drop-reviewer (:post-mode @state)) (take 1)
                                  true vec)]
                       {:iid num
                        :state "opened"
                        :title title
                        :description (str/trimr (or (:description body) ""))
                        :draft draft?
                        :source_branch (:source_branch body)
                        :target_branch (:target_branch body)
                        :source_project_id 6
                        :target_project_id 6
                        :sha (head-sha-for (:source_branch body))
                        :web_url (str "https://example.com/group/project/-/merge_requests/" num)
                        :assignees asgn
                        :reviewers revs})
                     {:number num
                      :node_id (str "PR_" num)
                      :state "open"
                      :title (:title body)
                      :body (:body body)
                      :draft (boolean (:draft body))
                      :html_url (str "https://example.com/owner/repo/pull/" num)
                      :head {:ref (:head body)
                             :sha (head-sha-for (:head body))
                             :repo {:full_name "owner/repo"}}
                      :base {:ref (:base body)
                             :repo {:full_name "owner/repo"}}
                      :assignees []
                      :requested_reviewers []}))]
    (cond
      ;; User lookups
      (= [uri method] ["/api/v4/users" :get])
      (let [u (str/lower-case (or (get params "username") ""))
            matches (into [] (keep (fn [[id nm]]
                                     (when (= u nm) {:id id :username nm})))
                          fake-mr-users)]
        [200 matches])

      (and (not gitlab?) (= method :get) (str/starts-with? uri "/api/v3/users/"))
      (let [u (str/lower-case (last (str/split uri #"/")))
            id (some (fn [[i nm]] (when (= u nm) i)) fake-mr-users)]
        (if id [200 {:id id :login u :type "User"}] [404 {}]))

      ;; Project / repo metadata
      (= [uri method] [project :get])
      [200 {:id 6 :default_branch "main"}]

      ;; List MRs / PRs (used by open-target and reconcile-open!)
      (= [uri method] [list-path :get])
      (let [st-filter (get params "state")
            src-filter (if gitlab?
                         (get params "source_branch")
                         (some-> (get params "head") (str/split #":" 2) second))
            tgt-filter (if gitlab? (get params "target_branch") (get params "base"))
            rows (filterv (fn [mr]
                            (let [mr-src (if gitlab? (:source_branch mr) (get-in mr [:head :ref]))
                                  mr-tgt (if gitlab? (:target_branch mr) (get-in mr [:base :ref]))
                                  mr-open? (if gitlab? (= "opened" (:state mr)) (= "open" (:state mr)))]
                              (and (or (nil? src-filter) (= src-filter mr-src))
                                   (or (nil? tgt-filter) (= tgt-filter mr-tgt))
                                   (or (nil? st-filter) (= "all" st-filter)
                                       (and (#{"open" "opened"} st-filter) mr-open?)))))
                          (or (:mrs @state) []))]
        [200 rows])

      ;; Create MR / PR
      (= [uri method] [list-path :post])
      (do
        (when-let [f (:before-post @state)] (f))
        (case (:post-mode @state)
          :422 [422 {:message "Validation failed"}]
          :503 [503 {:message "Service unavailable"}]
          :503-after-create
          (let [num (or (:next-num @state) 12)
                mr (build-mr num json)]
            (swap! state #(-> % (update :mrs (fnil conj []) mr) (assoc :next-num (inc num))))
            [503 {:message "Gateway timeout after create"}])
          (let [num (or (:next-num @state) 12)
                mr (build-mr num json)]
            (swap! state #(-> % (update :mrs (fnil conj []) mr) (assoc :next-num (inc num))))
            [201 mr])))

      ;; GitHub assignees follow-up PATCH /issues/:num
      (and (not gitlab?) (= method :patch)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote project) "/issues/(\\d+)")) uri))
      (let [num (parse-long (last (str/split uri #"/")))]
        (swap! state update :mrs
               (fn [mrs]
                 (mapv #(if (= num (:number %))
                          (assoc % :assignees (mapv (fn [u] {:login u}) (:assignees json)))
                          %)
                       mrs)))
        [200 {}])

      ;; GitHub reviewers follow-up POST /pulls/:num/requested_reviewers
      (and (not gitlab?) (= method :post)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote list-path) "/(\\d+)/requested_reviewers")) uri))
      (if (= :reject-reviewers (:post-mode @state))
        [422 {:message "Reviewer rejected"}]
        (let [[_ num-s] (re-find #"/pulls/(\d+)/requested_reviewers$" uri)
              num (parse-long num-s)]
          (swap! state update :mrs
                 (fn [mrs]
                   (mapv #(if (= num (:number %))
                            (assoc % :requested_reviewers (mapv (fn [u] {:login u}) (:reviewers json)))
                            %)
                         mrs)))
          [200 {}]))

      ;; Single MR / PR GET (used by verify-mr!)
      (and (= method :get)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote list-path) "/(\\d+)")) uri))
      (let [num (parse-long (last (str/split uri #"/")))
            mr (some #(when (= num (if gitlab? (:iid %) (:number %))) %) (:mrs @state))]
        (if mr
          (let [live-mr (if (fn? (:head-sha @state))
                          (if gitlab?
                            (assoc mr :sha (head-sha-for (:source_branch mr)))
                            (assoc-in mr [:head :sha] (head-sha-for (get-in mr [:head :ref]))))
                          mr)]
            [200 (cond-> live-mr
                   (:verify-fail? @state) (assoc :title "Tampered title on host"))])
          [404 {}]))

      :else [404 {}])))

(defn- host-cfg-for
  "Build :git-host config map for a fake server on kind (:github | :gitlab)."
  [kind srv]
  (if (= :gitlab kind)
    {:adapter :gitlab :base-url (:url srv)}
    {:adapter :github :base-url (str (:url srv) "/api/v3") :token-env "PATH"}))

(defn- fake-remote-url-for
  "Build the HTTP remote URL matching fake server `srv` and `kind`."
  [kind srv]
  (str (:url srv) (if (= :gitlab kind) "/group/project.git" "/owner/repo.git")))

(deftest mr-open-flags-and-offline-validation
  (when (fs/which "git")
    (testing "MR flags require --branch-per-item and open-mr, validate usernames offline, and check :git-host URLs & target derivation"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-a (tu/temp-dir)
              remote-b (tu/temp-dir)
              repo-a (init-bare-and-clone! remote-a (fs/path repos-parent "repo-a") "main")
              repo-b (init-bare-and-clone! remote-b (fs/path repos-parent "repo-b") "master")
              _ (git-in repo-a "tag" "v1.0")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit :push :open-mr]}
                                         :git-host {:adapter :github}
                                         :done-at :mr-open}})
              _ (add! root "first task" "--checkout" "repo-a")
              _ (add! root "second task" "--checkout" "repo-b")
              _ (add! root "local base task" "--checkout" "repo-a" "--base" "v1.0")
              _ (add! root "no-repo task" "--checkout" "none")
              draft (fn [& args] (apply command root "run" "draft" "codex" args))
              start-cmd (fn [& args] (apply command root "run" "codex" args))]
          ;; Point repo-a and repo-b at GitHub URLs (testing default github.com + HTTPS fetch / SSH push!).
          (git-in repo-a "remote" "set-url" "origin" "https://github.com/owner/repo-a.git")
          (git-in repo-a "remote" "set-url" "--push" "origin" "git@github.com:owner/repo-a.git")
          (git-in repo-b "remote" "set-url" "origin" "ssh://git@github.com/owner/repo-b.git")
          (binding [config/*cwd* outside]
            ;; 1. Flag validation in both draft and start.
            (doseq [[args expected]
                    [[["--branch" "main" "--target" "main" "--items" "T1" "--grant" "commit"] "--target requires --branch-per-item"]
                     [["--branch" "main" "--mr-draft" "--items" "T1" "--grant" "commit"] "--mr-draft requires --branch-per-item"]
                     [["--branch" "main" "--reviewer" "alice" "--items" "T1" "--grant" "commit"] "--reviewer requires --branch-per-item"]
                     [["--branch" "main" "--assignee" "alice" "--items" "T1" "--grant" "commit"] "--assignee requires --branch-per-item"]
                     [["--no-repo" "--mr-draft" "--items" "T4" "--grant" "none"] "cannot combine --no-repo"]
                     [["--no-repo" "--target" "main" "--items" "T4" "--grant" "none"] "cannot combine --no-repo"]
                     [["--target" "main" "--items" "T1" "--grant" "commit"] "--target requires --branch-per-item"]
                     ;; MR flags without open-mr granted
                     [["--branch-per-item" "--target" "main" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--mr-draft" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--reviewer" "alice" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--assignee" "alice" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     ;; --no-mr + open-mr
                     [["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr" "--no-mr"] "cannot combine --no-mr with open-mr"]
                     ;; Offline username syntax validation (GitHub forbids --)
                     [["--branch-per-item" "--reviewer" "bad--user" "--items" "T1" "--grant" "commit,push,open-mr"] "invalid github username for --reviewer"]
                     [["--branch-per-item" "--assignee" "-leading" "--items" "T1" "--grant" "commit,push,open-mr"] "invalid github username for --assignee"]
                     ;; Tag/local/SHA base without --target fails fast!
                     [["--branch-per-item" "--items" "T3" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]
                     [["--branch-per-item" "--base" (git-in repo-a "rev-parse" "HEAD") "--items" "T1" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]]]
              (doseq [run-fn [draft start-cmd]]
                (let [r (apply run-fn args)]
                  (is (= 1 (:exit r)) (str [args r]))
                  (is (str/includes? (:err r) expected) (str [args r])))))

            ;; 2. Valid multi-repo draft: per-repo target derivation (repo-a -> main, repo-b -> master),
            ;; HTTPS fetch + SSH push same-project allowed, END-STATE is done under :done-at :mr-open!
            (let [r (draft "--branch-per-item" "--mr-draft" "--reviewer" "alice,bob" "--assignee" "carol"
                           "--items" "T1,T2" "--grant" "commit,push,open-mr" "--json")
                  text (:out (draft "--branch-per-item" "--mr-draft" "--reviewer" "alice,bob" "--assignee" "carol"
                                    "--items" "T1,T2" "--grant" "commit,push,open-mr"))
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (true? (:mr j)))
              (is (= {:repo "owner/repo-a" :target "main" :draft? true
                      :reviewers ["alice" "bob"] :assignees ["carol"]}
                     (get-in j [:items :T1 :mr-config])))
              (is (= {:repo "owner/repo-b" :target "master" :draft? true
                      :reviewers ["alice" "bob"] :assignees ["carol"]}
                     (get-in j [:items :T2 :mr-config])))
              (is (= "done" (get-in j [:items :T1 :end-state])))
              (is (str/includes? text "draft->main"))
              (is (str/includes? text "draft->master")))

            ;; 3. Explicit --base origin/HEAD derives "main", not "HEAD"!
            (let [r (draft "--branch-per-item" "--base" "origin/HEAD" "--items" "T1"
                           "--grant" "commit,push,open-mr" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "main" (get-in j [:items :T1 :mr-config :target]))))

            ;; 4. Under :done-at :mr-merged, draft END-STATE is blocked!
            (set-done-at! root :mr-merged)
            (let [r (draft "--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "blocked" (get-in j [:items :T1 :end-state]))))

            ;; 5. Local --base v1.0 with explicit --target main succeeds checking ONLY origin push URL
            ;; (even when origin's fetch URL points to a different repo/fork!).
            (git-in repo-a "remote" "set-url" "origin" "https://github.com/upstream/other.git")
            (git-in repo-a "remote" "set-url" "--push" "origin" "git@github.com:fork/repo-a.git")
            (let [ok-local (draft "--branch-per-item" "--target" "main" "--items" "T3"
                                  "--grant" "commit,push,open-mr" "--json")
                  bad-remote (draft "--branch-per-item" "--items" "T1"
                                    "--grant" "commit,push,open-mr")]
              (is (zero? (:exit ok-local)) ok-local)
              (is (= "fork/repo-a" (get-in (json/parse-string (:out ok-local) true) [:items :T3 :mr-config :repo])))
              (is (= 1 (:exit bad-remote)) bad-remote)
              (is (str/includes? (:err bad-remote) "differ; open-mr requires same-project remotes")))

            ;; 6. Host mismatch (gitlab.com remote with :adapter :github) refused!
            (git-in repo-a "remote" "set-url" "origin" "https://gitlab.com/owner/repo-a.git")
            (git-in repo-a "remote" "set-url" "--push" "origin" "https://gitlab.com/owner/repo-a.git")
            (let [r (draft "--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "does not match configured :git-host")))

            ;; 7. GitLab nested group + custom SSH port + offline GitLab username validation + canonical
            ;; publication-identity branch deduplication across two independent clones!
            (let [clone1 (init-bare-and-clone! (tu/temp-dir) (fs/path repos-parent "gl-c1") "main")
                  clone2 (init-bare-and-clone! (tu/temp-dir) (fs/path repos-parent "gl-c2") "main")
                  gl-root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                                :gates {:grantable [:commit :push :open-mr]}
                                                :git-host {:adapter :gitlab :base-url "https://gitlab.example.com"}}})]
              (git-in clone1 "remote" "set-url" "origin" "https://gitlab.example.com/group/sub/project.git")
              (git-in clone1 "remote" "set-url" "--push" "origin" "ssh://git@gitlab.example.com:2222/group/sub/project.git")
              (git-in clone2 "remote" "set-url" "origin" "https://gitlab.example.com/group/sub/project.git")
              (add! gl-root "Same title" "--checkout" "gl-c1")
              (add! gl-root "Same title" "--checkout" "gl-c2")
              ;; GitLab username validation offline: trailing dot and double dot rejected.
              (let [bad-u (command gl-root "run" "draft" "codex" "--branch-per-item"
                                   "--reviewer" "bad..name" "--items" "T1" "--grant" "commit,push,open-mr")]
                (is (= 1 (:exit bad-u)) bad-u)
                (is (str/includes? (:err bad-u) "invalid gitlab username")))
              ;; Both clones map to canonical GitLab project group/sub/project -> branch deduplicates to same-title-2!
              (let [r (command gl-root "run" "draft" "codex" "--branch-per-item"
                               "--items" "T1,T2" "--grant" "commit,push,open-mr" "--json")
                    j (json/parse-string (:out r) true)]
                (is (zero? (:exit r)) r)
                (is (= "group/sub/project" (get-in j [:items :T1 :mr-config :repo])))
                (is (= "same-title" (get-in j [:items :T1 :branch])))
                (is (= "same-title-2" (get-in j [:items :T2 :branch])))))))))))

(defn- newest [root]
  (last (json/parse-string (:out (command root "runs" "--json")) true)))

(deftest mr-open-end-to-end-github-and-gitlab
  (when (fs/which "git")
    (doseq [kind [:github :gitlab]]
      (testing (str "end-to-end runner-opened MRs on " (name kind))
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                outside (tu/temp-dir)
                state (atom {:mrs [] :next-num 12
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (tu/with-fake-server [srv (partial fake-mr-server kind state)]
              (let [hcfg (host-cfg-for kind srv)
                    fake-url (fake-remote-url-for kind srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host hcfg
                                               :done-at :mr-open}})
                    ws (config/load-workspace root {} nil)
                    _ (add! root "Single commit feature (v1.0)" "--checkout" "backend")
                    _ (add! root "Multi commit feature" "--checkout" "backend")
                    _ (add! root "Blocked awaiting merge" "--checkout" "backend")
                    _ (add! root "Live grantable revoked" "--checkout" "backend")
                    ref-of #(if (= :gitlab kind) (str "group/project!" %) (str "owner/repo/pull/" %))
                    seen-granted (atom nil)]
                (binding [config/*cwd* outside]
                  (with-redefs [batch/mr-remote-urls! (fn [_ base-remote]
                                                        {:push-url fake-url
                                                         :fetch-url (when base-remote fake-url)})
                                worker/run (fn [{:keys [item repo]} _]
                                             ;; Verify open-mr is NEVER written to Granted: while worker runs!
                                             (reset! seen-granted (writes/item-grants (files/get-item! ws item)))
                                             (case item
                                               "T1"
                                               (do
                                                 (spit (str (fs/path repo "one.txt")) "hello\n")
                                                 (git-in repo "add" "one.txt")
                                                 (git-in repo "commit" "-qm" "Add single commit feature\n\nDetailed body line.")
                                                 (ready-in repo))

                                               "T2"
                                               (do
                                                 (spit (str (fs/path repo "a.txt")) "a\n")
                                                 (git-in repo "add" "a.txt")
                                                 (git-in repo "commit" "-qm" "First step\n\nStep one rationale.")
                                                 (spit (str (fs/path repo "b.txt")) "b\n")
                                                 (git-in repo "add" "b.txt")
                                                 (git-in repo "commit" "-qm" "Second step")
                                                 (ready-in repo))

                                               (do
                                                 (spit (str (fs/path repo (str item ".txt"))) "work\n")
                                                 (git-in repo "add" (str item ".txt"))
                                                 (git-in repo "commit" "-qm" (str "Implement " item))
                                                 (ready-in repo))))]
                    ;; 1. Single-commit + Multi-commit run under :done-at :mr-open with --mr-draft, --reviewer, --assignee!
                    (let [r (command root "run" "codex" "--branch-per-item" "--mr-draft"
                                     "--reviewer" "bob" "--assignee" "alice"
                                     "--items" "T1,T2" "--grant" "commit,push,open-mr")
                          run (newest root)
                          t1 (files/get-item! ws "T1")
                          t2 (files/get-item! ws "T2")
                          rep (report root (:id run))
                          rep-text (:out (command root "report" (:id run) "-q"))
                          audit-entries (writes/read-audit-since ws 0)
                          mr1 (first (:mrs @state))
                          mr2 (second (:mrs @state))]
                      (is (zero? (:exit r)) r)
                      (is (= "done" (:status run)))
                      (is (= #{:commit} @seen-granted) "open-mr and push must NEVER be written to Granted:")
                      (is (not (contains? (writes/item-grants t1) :open-mr)))
                      (is (= :done (:state t1)))
                      (is (= :done (:state t2)))
                      (is (str/includes? (:result t1) (ref-of 12)))
                      (is (= [(ref-of 12)] (item/related-entries (:related t1))))
                      (is (= [(ref-of 12)] (item/produced-mrs (:doc t1))))
                      ;; 1-commit MR text extraction
                      (is (= (if (= :gitlab kind) "Draft: Add single commit feature" "Add single commit feature")
                             (:title mr1)))
                      (is (= "Detailed body line." (if (= :gitlab kind) (:description mr1) (:body mr1))))
                      (is (true? (:draft mr1)))
                      ;; Multi-commit MR text extraction
                      (is (= (if (= :gitlab kind) "Draft: First step" "First step") (:title mr2)))
                      (let [desc2 (if (= :gitlab kind) (:description mr2) (:body mr2))]
                        (is (str/includes? desc2 "- First step"))
                        (is (str/includes? desc2 "Step one rationale."))
                        (is (str/includes? desc2 "- Second step")))
                      ;; Audit log recorded :approval basis for runner-owned open-mr
                      (is (= 2 (count audit-entries)))
                      (is (= ["open-mr" "open-mr"] (mapv :gate audit-entries)))
                      (is (= ["approval" "approval"] (mapv :basis audit-entries)))
                      (is (= ["agent run --grant open-mr" "agent run --grant open-mr"]
                             (mapv :approval audit-entries)))
                      (is (= [(ref-of 12) (ref-of 13)] (mapv :ref audit-entries)))
                      ;; agent report shows MR ref in text and JSON!
                      (is (str/includes? rep-text (ref-of 12)))
                      (is (str/includes? rep-text (ref-of 13)))
                      (is (= [(ref-of 12) (ref-of 13)] (mapv :mr (:attempts rep)))))

                    ;; 2. :done-at :mr-merged blocks item with "waiting for merge of <mr-ref> (<sha>)"!
                    (set-done-at! root :mr-merged)
                    (let [r (command root "run" "codex" "--branch-per-item"
                                     "--items" "T3" "--grant" "commit,push,open-mr")
                          run (newest root)
                          t3 (files/get-item! ws "T3")
                          sha3 (get-in run [:items :T3 :execution :ready :sha])]
                      (is (= u/exit-unavailable (:exit r)) r)
                      (is (= "waiting" (:status run)))
                      (is (= :blocked (:state t3)))
                      (is (str/includes? (:blocked-by t3)
                                         (str "waiting for merge of " (ref-of 14) " (" sha3 ")"))))

                    ;; 3. Live :grantable recheck inside check-gates (http/*before-write*) refuses POST!
                    (set-done-at! root :mr-open)
                    (let [mrs-before (count (:mrs @state))
                          audit-before (count (writes/read-audit-since ws 0))
                          cfg-path (fs/path root "config.edn")
                          orig-cfg (slurp (str cfg-path))
                          orig-plan-open mr-write/plan-open]
                      (with-redefs [mr-write/plan-open
                                    (fn [host args]
                                      (let [p (orig-plan-open host args)]
                                        ;; Revoke :open-mr from workspace :gates :grantable right
                                        ;; after plan-open, immediately before create-mr! sends POST!
                                        (let [m (read-string orig-cfg)]
                                          (spit (str cfg-path)
                                                (pr-str (assoc-in m [:gates :grantable] [:commit :push]))))
                                        p))]
                        (let [r (command root "run" "codex" "--branch-per-item"
                                         "--items" "T4" "--grant" "commit,push,open-mr")
                              run (newest root)
                              ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))]
                          (is (= 1 (:exit r)) r)
                          (is (str/includes? (:err r) "authorization changed") r)
                          (is (= mrs-before (count (:mrs @state))) "no MR created when live :grantable revoked")
                          (is (= audit-before (count (writes/read-audit-since ws 0))) "no audit entry on refused write")
                          (is (= :open-failed (get-in ckpt [:items "T4" :publication :stage])))
                          (is (some? backend)))))))))))))))

(deftest mr-open-crash-and-resume-state-machine
  (when (fs/which "git")
    (testing "confirmed 4xx (:open-failed) retries create on plain resume without re-running worker"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12 :post-mode :422
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Retryable 4xx MR" "--checkout" "backend")]
              (binding [config/*cwd* outside]
                (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo "f.txt")) "ok\n")
                                           (git-in repo "add" "f.txt")
                                           (git-in repo "commit" "-qm" "Add f")
                                           (ready-in repo))]
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T1" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        ckpt1 (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= 1 (:exit r1)) r1)
                    (is (= :open-failed (get-in ckpt1 [:items "T1" :publication :stage])))
                    (is (empty? (writes/read-audit-since ws 0)))
                    ;; Fix server to accept create -> plain resume creates MR without re-running worker!
                    (swap! state assoc :post-mode nil)
                    (let [r2 (command root "resume" run-id)
                          run2 (newest root)]
                      (is (zero? (:exit r2)) r2)
                      (is (= "done" (:status run2)))
                      (is (= 1 @worker-calls) "worker must NOT re-run on :open-failed resume")
                      (is (= ["owner/repo/pull/12"] (item/related-entries (:related (files/get-item! ws "T1"))))))))))))))

    (testing "uncertain :opening (503): 0 matches (plain exit 4; --retry-item creates without worker), 1 match (adopts & audits), conflicts (exit 4 even with --retry-item)"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12 :post-mode :503
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Uncertain zero match" "--checkout" "backend")
                  _ (add! root "Uncertain adopt match" "--checkout" "backend")
                  _ (add! root "Uncertain conflict" "--checkout" "backend")]
              (binding [config/*cwd* outside]
                (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [item repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Commit for " item))
                                           (ready-in repo))]
                  ;; Case A: 503 with 0 MRs created on host
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T1" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        ckpt1 (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (= :opening (get-in ckpt1 [:items "T1" :publication :stage])))
                    ;; Plain resume must NOT auto-create (zero POSTs) and stops with exit 4!
                    (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                          r2 (command root "resume" run-id)]
                      (is (= u/exit-manual (:exit r2)) r2)
                      (is (str/includes? (:err r2) "--retry-item T1"))
                      (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                          "plain resume in :opening must be strictly read-only"))
                    ;; Explicit --retry-item T1 retries MR create WITHOUT re-running worker!
                    (swap! state assoc :post-mode nil)
                    (let [r3 (command root "resume" run-id "--retry-item" "T1")]
                      (is (zero? (:exit r3)) r3)
                      (is (= 1 @worker-calls) "worker must NOT re-run on :opening --retry-item")
                      (is (= :done (:state (files/get-item! ws "T1"))))))

                  ;; Case B: 503 AFTER server created the MR -> plain resume adopts, audits, links, verifies, completes!
                  (swap! state assoc :post-mode :503-after-create)
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T2" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        posts-before (count (filter #(= :post (:method %)) @(:requests srv)))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (swap! state assoc :post-mode nil)
                    (let [r2 (command root "resume" run-id)
                          audit (writes/read-audit-since ws 0)]
                      (is (zero? (:exit r2)) r2)
                      (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                          "adopting existing MR sends zero POST requests")
                      (is (= 2 @worker-calls) "worker must NOT re-run when adopting")
                      (is (= :done (:state (files/get-item! ws "T2"))))
                      (is (some #(and (= "T2" (:item %)) (= "owner/repo/pull/13" (:ref %))
                                      (true? (get-in % [:change :adopted])))
                                audit)
                          "adopted MR must be audited in writes.log")))

                  ;; Case C: Conflict (>1 matches, closed match, SHA mismatch, partial fields) stops exit 4
                  ;; even with --retry-item T3!
                  (swap! state assoc :post-mode :503-after-create)
                  (let [r1 (command root "run" "codex" "--branch-per-item" "--reviewer" "bob"
                                    "--items" "T3" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        t3-mr (last (:mrs @state))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    ;; C1: Partial fields (missing reviewer "bob") -> conflict exit 4 even with --retry-item!
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "owner/repo/pull/14"))
                      (is (str/includes? (:err rc) "reviewers")))
                    ;; C2: Closed match -> conflict exit 4!
                    (swap! state update :mrs #(conj (pop %) (assoc t3-mr :state "closed" :requested_reviewers [{:login "bob"}])))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "closed")))
                    ;; C3: SHA mismatch -> conflict exit 4!
                    (swap! state update :mrs #(conj (pop %) (-> t3-mr
                                                                (assoc :requested_reviewers [{:login "bob"}])
                                                                (assoc-in [:head :sha] "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef"))))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "head SHA")))
                    ;; C4: Multiple matches -> conflict exit 4 naming both refs!
                    (swap! state update :mrs #(conj (pop %)
                                                    (assoc t3-mr :number 14 :requested_reviewers [{:login "bob"}])
                                                    (assoc t3-mr :number 15 :requested_reviewers [{:login "bob"}])))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "owner/repo/pull/14"))
                      (is (str/includes? (:err rc) "owner/repo/pull/15")))))))))))

    (testing "crash before and after link-mr! (:opened + :post-link-digest) and verify-mr! failure (:linked)"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)
              link-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :gitlab state)]
            (let [fake-url (fake-remote-url-for :gitlab srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :gitlab srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Crash before link" "--checkout" "backend")
                  _ (add! root "Crash after link" "--checkout" "backend")
                  _ (add! root "Concurrent edit during link" "--checkout" "backend")
                  _ (add! root "Verify failure retries verify only" "--checkout" "backend")
                  orig-link mr-write/link-mr!]
              (binding [config/*cwd* outside]
                (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [item repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Commit " item))
                                           (ready-in repo))]
                  ;; 1. Crash right BEFORE link-mr! (checkpoint has :opened + :post-link-digest, disk has pre-link digest)
                  (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "simulated crash before link" {:taskdock/exit 1})))]
                    (let [r1 (command root "run" "codex" "--branch-per-item"
                                      "--items" "T1" "--grant" "commit,push,open-mr")
                          run-id (:id (newest root))
                          ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                      (is (= 1 (:exit r1)) r1)
                      (is (= :opened (get-in ckpt [:items "T1" :publication :stage])))
                      (is (some? (get-in ckpt [:items "T1" :publication :post-link-digest])))))
                  (let [run-id (:id (newest root))
                        posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r2 (command root "resume" run-id)]
                    (is (zero? (:exit r2)) r2)
                    (is (= 1 @worker-calls) "worker must not re-run")
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv)))) "MR must not be re-created")
                    (is (= ["group/project!12"] (item/related-entries (:related (files/get-item! ws "T1"))))))

                  ;; 2. Crash right AFTER link-mr! wrote disk (checkpoint still has :opened + :post-link-digest)
                  (with-redefs [mr-write/link-mr! (fn [w it ref opts]
                                                    (swap! link-calls inc)
                                                    (orig-link w it ref opts)
                                                    (throw (ex-info "simulated crash after link" {:taskdock/exit 1})))]
                    (let [r1 (command root "run" "codex" "--branch-per-item"
                                      "--items" "T2" "--grant" "commit,push,open-mr")
                          run-id (:id (newest root))
                          ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                      (is (= 1 (:exit r1)) r1)
                      (is (= :opened (get-in ckpt [:items "T2" :publication :stage])))
                      (is (some? (get-in ckpt [:items "T2" :publication :post-link-digest])))))
                  (let [run-id (:id (newest root))
                        links-before @link-calls]
                    (with-redefs [mr-write/link-mr! (fn [& _] (swap! link-calls inc) (is false "must NOT re-link when disk matches :post-link-digest"))]
                      (let [r2 (command root "resume" run-id)]
                        (is (zero? (:exit r2)) r2)
                        (is (= links-before @link-calls))
                        (is (= 2 @worker-calls))
                        (is (= :done (:state (files/get-item! ws "T2")))))))

                  ;; 3. Unrelated concurrent edit while :opened with :post-link-digest stops exit 4!
                  (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "simulated crash before link" {:taskdock/exit 1})))]
                    (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                             "--items" "T3" "--grant" "commit,push,open-mr")))))
                  (let [run-id (:id (newest root))
                        t3-path (:path (files/get-item! ws "T3"))]
                    (spit (str t3-path) (str (slurp (str t3-path)) "\nunrelated concurrent edit\n"))
                    (let [r2 (command root "resume" run-id)]
                      (is (= u/exit-manual (:exit r2)) r2)
                      (is (str/includes? (:err r2) "changed unexpectedly while linking MR"))))

                  ;; 4. Failure at verify-mr! (:linked) retries verification ONLY (no worker, push, create, or link)!
                  (swap! state assoc :verify-fail? true)
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T4" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (= :linked (get-in ckpt [:items "T4" :publication :stage])))
                    (swap! state assoc :verify-fail? false)
                    (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                          w-before @worker-calls]
                      (with-redefs [mr-write/link-mr! (fn [& _] (is false "must not re-link from :linked"))
                                    mr-write/create-mr! (fn [& _] (is false "must not re-create from :linked"))]
                        (let [r2 (command root "resume" run-id)]
                          (is (zero? (:exit r2)) r2)
                          (is (= w-before @worker-calls))
                          (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv)))))
                          (is (= :done (:state (files/get-item! ws "T4")))))))))))))))))

(deftest mr-open-manual-closure-recovery
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            remote (tu/temp-dir)
            _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
            outside (tu/temp-dir)
            state (atom {:mrs [] :next-num 12
                         :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
        (tu/with-fake-server [srv (partial fake-mr-server :github state)]
          (let [fake-url (fake-remote-url-for :github srv)
                root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                           :gates {:grantable [:commit :push :open-mr]}
                                           :git-host (host-cfg-for :github srv)
                                           :done-at :mr-open}})
                ws (config/load-workspace root {} nil)
                _ (add! root "Closed before MR open" "--checkout" "backend")
                _ (add! root "Closed during opening" "--checkout" "backend")
                _ (add! root "Closed after MR open before link" "--checkout" "backend")]
            (binding [config/*cwd* outside]
              (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            worker/run (fn [{:keys [item repo]} _]
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "Commit " item))
                                         (ready-in repo))]
                ;; 1. Closed (:done) before MR open (:open-failed / :pushed): stops exit 4 naming branch & SHA;
                ;; --skip-item skips cleanly without sending POST!
                (swap! state assoc :post-mode :422)
                (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                         "--items" "T1" "--grant" "commit,push,open-mr"))))
                (let [run1 (newest root)
                      run-id (:id run1)
                      by1 (item-by run1 "T1")
                      sha1 (get-in run1 [:items :T1 :execution :ready :sha])]
                  (is (zero? (:exit (run-cli "done" "T1" "--root" root "--by" by1 "--result" "closed manually"))))
                  (swap! state assoc :post-mode nil)
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "closed-before-mr-open"))
                    (is (str/includes? (:err r1) sha1))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                        "must never open MR under closed item"))
                  (let [r2 (command root "resume" run-id "--skip-item" "T1")]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status (newest root))))))

                ;; 2. Closed (:done) during :opening -> read-only reconcile!
                (swap! state assoc :post-mode :503-after-create)
                (is (= u/exit-manual (:exit (command root "run" "codex" "--branch-per-item"
                                                     "--items" "T2" "--grant" "commit,push,open-mr"))))
                (let [run2 (newest root)
                      run-id (:id run2)
                      by2 (item-by run2 "T2")]
                  (is (zero? (:exit (run-cli "done" "T2" "--root" root "--by" by2 "--result" "closed manually"))))
                  (swap! state assoc :post-mode nil)
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "taskdock link T2 --mr owner/repo/pull/12"))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))))
                  ;; After user links MR manually, plain resume verifies read-only and finishes :done!
                  (is (zero? (:exit (run-cli "link" "T2" "--root" root "--mr" "owner/repo/pull/12"))))
                  (let [r2 (command root "resume" run-id)]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status (newest root))))))

                ;; 3. Closed (:done) after MR open before linking (:opened): stops exit 4 printing
                ;; `taskdock link T3 --mr owner/repo/pull/13`; after user links it, plain resume
                ;; verifies read-only against host and advances cleanly to :done!
                (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "crash before link" {:taskdock/exit 1})))]
                  (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                           "--items" "T3" "--grant" "commit,push,open-mr")))))
                (let [run3 (newest root)
                      run-id (:id run3)
                      by3 (item-by run3 "T3")]
                  (is (zero? (:exit (run-cli "done" "T3" "--root" root "--by" by3 "--result" "closed manually"))))
                  (let [r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "taskdock link T3 --mr owner/repo/pull/13")))
                  ;; User links MR manually -> digest on disk now differs from :ready :work-digest,
                  ;; yet plain agent resume verifies read-only against host and completes cleanly!
                  (is (zero? (:exit (run-cli "link" "T3" "--root" root "--mr" "owner/repo/pull/13"))))
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r2 (command root "resume" run-id)
                        final-run (newest root)]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status final-run)))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                        "manual closure recovery must be strictly read-only on host")
                    (is (empty? (lock/list-locks (:locks-dir ws))))))))))))))

;; ------------------------------------------------- Phase 7: Optional --branch-per-item --worktrees

(deftest worktrees-flags-effective-locks-and-legacy-warning
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            _ (init-git-repo! (fs/path repos-parent "backend") "main")
            _ (init-git-repo! (fs/path repos-parent "shared-lib") "main")
            outside (tu/temp-dir)
            custom-wt-dir (fs/path (tu/temp-dir) "my-worktrees")
            plain-file (fs/path (tu/temp-dir) "not-a-dir")
            _ (spit (str plain-file) "file")
            root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                   :git-repos-under [repos-parent]}}})
            ;; T1: Checkout: backend + Resources: staging-1 -> locks ONLY staging-1
            _ (add! root "checkout plus static" "--checkout" "backend" "--resources" "staging-1")
            ;; T2: Checkout: backend + Resources: shared-lib, staging-1 -> locks shared-lib, staging-1
            _ (add! root "checkout plus shared repo" "--checkout" "backend" "--resources" "shared-lib,staging-1")
            ;; T3: Legacy item (no Checkout:, Resources: backend, staging-1) -> keeps backend locked & warns
            _ (add! root "legacy repo in resources" "--resources" "backend,staging-1")
            ;; T4: :no-repo item in mixed run
            _ (add! root "no repo mixed" "--checkout" "none" "--resources" "staging-1")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))
            start-cmd (fn [& args] (apply command root "run" "codex" args))]
        (binding [config/*cwd* outside]
          (testing "flag validation in draft and start"
            (doseq [[args expected]
                    [[["--worktrees" "--items" "T1" "--grant" "commit"]
                      "--worktrees requires --branch-per-item"]
                     [["--branch" "main" "--worktrees" "--items" "T1" "--grant" "commit"]
                      "--worktrees requires --branch-per-item"]
                     [["--no-repo" "--worktrees" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--worktree-dir" (str custom-wt-dir) "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--branch-per-item" "--base" "main" "--worktree-dir" (str custom-wt-dir)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir requires --worktrees"]
                     [["--branch" "main" "--worktree-dir" (str custom-wt-dir)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir requires --worktrees"]
                     [["--branch-per-item" "--base" "main" "--worktrees" "--worktree-dir" "bad\nline"
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir must be a single line"]
                     [["--branch-per-item" "--base" "main" "--worktrees" "--worktree-dir" (str plain-file)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir is not a directory"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r]))))))

          (testing "effective locks omit Checkout: while preserving Resources:, and legacy Resources: warns in draft"
            (let [r (draft "--branch-per-item" "--base" "main" "--worktrees"
                           "--items" "T1,T2,T3,T4"
                           "--grant" "T1,T2,T3=commit" "--grant" "T4=none")
                  rj (draft "--branch-per-item" "--base" "main" "--worktrees"
                            "--items" "T1,T2,T3,T4"
                            "--grant" "T1,T2,T3=commit" "--grant" "T4=none" "--json")
                  j (json/parse-string (:out rj) true)]
              (is (zero? (:exit r)) r)
              (is (zero? (:exit rj)) rj)
              (is (true? (:worktrees j)))
              (is (= (str (fs/canonicalize (config/state-dir)) "/worktrees")
                     (str/replace (:worktree-dir j) "\\" "/")))
              ;; Draft header shows worktrees.
              (is (str/includes? (:out r) "worktrees="))
              ;; Effective locks match Section 4 table verbatim.
              (is (= ["staging-1"] (get-in j [:items :T1 :locks])))
              (is (= ["shared-lib" "staging-1"] (get-in j [:items :T2 :locks])))
              (is (= ["backend" "staging-1"] (get-in j [:items :T3 :locks])))
              (is (= ["staging-1"] (get-in j [:items :T4 :locks])))
              (is (nil? (get-in j [:items :T4 :worktree])))
              ;; Legacy warning emitted ONLY for T3, naming backend and suggesting Checkout:.
              (is (str/includes? (:err r) "T3 uses --worktrees, but backend is in Resources"))
              (is (str/includes? (:err r) "Checkout: backend"))
              (is (not (str/includes? (:err r) "T1 uses --worktrees")))
              (is (not (str/includes? (:err r) "T2 uses --worktrees")))))

          (testing "custom --worktree-dir places worktrees at <worktree-dir>/<run-id>/<item-id> without collision across runs"
            (let [seen-dirs (atom [])]
              (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                         (swap! seen-dirs conj [item repo])
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "work " item))
                                         (ready-in repo))]
                ;; Run 1 with T1
                (let [r1 (command root "run" "codex" "--branch-per-item" "--base" "main"
                                  "--worktrees" "--worktree-dir" (str custom-wt-dir)
                                  "--items" "T1" "--grant" "commit")
                      run1 (newest root)]
                  (is (zero? (:exit r1)) r1)
                  (is (= "done" (:status run1)))
                  (is (= (str (fs/path (fs/canonicalize custom-wt-dir) (:id run1) "T1"))
                         (second (first @seen-dirs)))))
                ;; Run 2 with T2 sharing the exact same custom --worktree-dir
                (let [r2 (command root "run" "codex" "--branch-per-item" "--base" "main"
                                  "--worktrees" "--worktree-dir" (str custom-wt-dir)
                                  "--items" "T2" "--grant" "commit")
                      run2 (newest root)]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status run2)))
                  (is (= (str (fs/path (fs/canonicalize custom-wt-dir) (:id run2) "T2"))
                         (second (second @seen-dirs))))
                  ;; Distinct run-id folders never collided, and clean runs removed both run-id dirs.
                  (is (not= (fs/parent (second (first @seen-dirs)))
                            (fs/parent (second (second @seen-dirs)))))
                  (is (not (fs/exists? (fs/path custom-wt-dir (:id run2))))))))))))))

(deftest worktrees-parallel-concurrency-and-resource-serialization
  (when (fs/which "git")
    (testing "two private worktrees in the same repo execute truly concurrently under --parallel 2 even while main checkout is dirty on another branch"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-base")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "parallel worktree one" "--checkout" "backend")
              _ (add! root "parallel worktree two" "--checkout" "backend")
              ;; Put main checkout on a DIFFERENT branch with UNCOMMITTED dirty changes!
              _ (git-in backend "checkout" "-qb" "human-wip")
              _ (spit (str (fs/path backend "human-dirty.txt")) "untouched dirty work\n")
              t1-in (promise)
              t2-in (promise)
              release (promise)
              worker-dirs (atom {})]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo branch]} _]
                                       (swap! worker-dirs assoc item repo)
                                       ;; Neither worker runs in the main checkout!
                                       (is (not= backend (str (fs/canonicalize repo))))
                                       ;; Verify no backend lock is held!
                                       (is (empty? (lock/list-locks (:locks-dir ws))))
                                       (case item
                                         "T1" (do (deliver t1-in true)
                                                  (is (true? (deref t2-in 8000 :timeout))
                                                      "T2 must enter concurrently with T1 in the same repo!")
                                                  (deliver release true))
                                         "T2" (do (deliver t2-in true)
                                                  (is (true? (deref t1-in 8000 :timeout))
                                                      "T1 must enter concurrently with T2 in the same repo!")
                                                  (is (true? (deref release 8000 :timeout)))))
                                       (spit (str (fs/path repo (str item ".txt"))) (str "from " branch "\n"))
                                       (git-in repo "add" (str item ".txt"))
                                       (git-in repo "commit" "-qm" (str "Implement " item))
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                               "--worktree-dir" (str wt-base) "--parallel" "2"
                               "--items" "T1,T2" "--grant" "commit,push")
                    run (newest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (not= (get @worker-dirs "T1") (get @worker-dirs "T2")))
                ;; Both branches pushed to remote!
                (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                        "refs/heads/parallel-worktree-one"))))
                (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                        "refs/heads/parallel-worktree-two"))))
                ;; Both worktrees and their <run-id> parent folder removed cleanly!
                (is (not (fs/exists? (get @worker-dirs "T1"))))
                (is (not (fs/exists? (get @worker-dirs "T2"))))
                (is (not (fs/exists? (fs/path wt-base (:id run)))))
                ;; Main checkout completely untouched: still on human-wip with human-dirty.txt!
                (is (= "human-wip" (git-in backend "branch" "--show-current")))
                (is (= "untouched dirty work\n" (slurp (str (fs/path backend "human-dirty.txt")))))))))))

    (testing "two worktrees sharing a declared Resources: lock still serialize under --parallel 2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              _ (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "shared static one" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "shared static two" "--checkout" "backend" "--resources" "staging-1")
              active (atom 0)
              max-active (atom 0)
              seen-locks (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (let [cur (swap! active inc)]
                                         (swap! max-active max cur)
                                         (swap! seen-locks conj (mapv :name (lock/list-locks (:locks-dir ws))))
                                         (try
                                           (Thread/sleep 80)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Finish " item))
                                           (ready-in repo)
                                           (finally
                                             (swap! active dec)))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--parallel" "2" "--items" "T1,T2" "--grant" "commit")
                    run (newest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 1 @max-active) "shared staging-1 lock must serialize both worktrees")
                (is (= [["staging-1"] ["staging-1"]] @seen-locks)
                    "only staging-1 is locked, never backend")))))))))

(deftest worktrees-concurrent-with-original-checkout-lock
  (when (fs/which "git")
    (testing "private worktree runs without waiting while an external session holds the original checkout's repo lock"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "worktree while checkout held" "--checkout" "backend" "--resources" "staging-1")
              ;; External interactive session holds the backend repo lock!
              _ (is (zero? (:exit (run-cli "lock" "take" "backend" "--root" root "--by" "ext-1"))))]
          (binding [config/*cwd* outside]
            ;; Stub watch/waiter to nil to prove ZERO waiting occurs on backend lock!
            (with-redefs [watch/waiter (constantly nil)
                          worker/run (fn [{:keys [repo]} _]
                                       (is (not= backend (str (fs/canonicalize repo))))
                                       (spit (str (fs/path repo "wt.txt")) "isolated\n")
                                       (git-in repo "add" "wt.txt")
                                       (git-in repo "commit" "-qm" "work in private worktree")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--items" "T1" "--grant" "commit")
                    run (newest root)
                    remaining-locks (lock/list-locks (:locks-dir ws))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= :done (:state (files/get-item! ws "T1"))))
                ;; External session's backend lock is completely untouched!
                (is (= [{:name "backend" :holder "ext-1"}]
                       (mapv #(select-keys % [:name :holder]) remaining-locks)))))))))))

(deftest worktrees-lifecycle-dirty-isolation-reporting-and-recovery
  (when (fs/which "git")
    (testing "dirty worktree is preserved, releases all held locks so same-repo sibling continues, reports WORKTREE column & JSON, and recovers cleanly via --recover-worktree"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-recover")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "dirty worktree fail" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "same repo sibling" "--checkout" "backend" "--resources" "staging-1")
              ran (atom [])]
          (binding [config/*cwd* outside]
            ;; T1 leaves uncommitted wip.txt and fails; T1 releases staging-1 so T2 runs immediately in its own worktree!
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (swap! ran conj item)
                                       (if (= "T1" item)
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "unfinished work\n")
                                           "BLOCKED tests failed")
                                         (do
                                           (spit (str (fs/path repo "t2.txt")) "done\n")
                                           (git-in repo "add" "t2.txt")
                                           (git-in repo "commit" "-qm" "finish T2")
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--worktree-dir" (str wt-base) "--items" "T1,T2" "--grant" "commit")
                    run (newest root)
                    run-id (:id run)
                    wt1 (get-in run [:items :T1 :worktree])
                    wt2 (get-in run [:items :T2 :worktree])
                    rep-text (:out (command root "report" run-id "-q"))
                    rep-json (report root run-id)]
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= ["T1" "T2"] @ran) "sibling T2 continued immediately after dirty T1 released staging-1")
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :done (:state (files/get-item! ws "T2"))))
                (is (empty? (lock/list-locks (:locks-dir ws))) "dirty worktree released ALL held locks")
                ;; T1's dirty worktree is preserved; T2's clean worktree was removed!
                (is (fs/exists? wt1))
                (is (not (fs/exists? wt2)))
                ;; Failure stderr names T1's exact worktree path and recovery command.
                (is (str/includes? (:err r) wt1))
                (is (str/includes? (:err r) "--recover-worktree T1"))
                ;; agent report shows WORKTREE column and :worktree JSON field!
                (is (str/includes? rep-text "WORKTREE"))
                (is (str/includes? rep-text wt1))
                (is (true? (:worktrees rep-json)))
                (is (= wt1 (get-in rep-json [:items :T1 :worktree])))
                (is (= wt1 (:worktree (first (:attempts rep-json)))))
                ;; Plain resume refuses dirty worktree and prints worktree path.
                (let [plain (command root "resume" run-id)]
                  (is (= 1 (:exit plain)) plain)
                  (is (str/includes? (:err plain) wt1))
                  (is (str/includes? (:err plain) "--recover-worktree T1")))
                ;; Resume with --recover-worktree T1 finishes in preserved worktree and removes it cleanly!
                (with-redefs [worker/run (fn [{:keys [item repo]} prompt]
                                           (is (= "T1" item))
                                           (is (= wt1 (str (fs/canonicalize repo))))
                                           (is (str/includes? prompt "wip.txt"))
                                           (is (= "unfinished work\n" (slurp (str (fs/path repo "wip.txt")))))
                                           (git-in repo "add" "wip.txt")
                                           (git-in repo "commit" "-qm" "recover T1")
                                           (ready-in repo))]
                  (let [res (command root "resume" run-id "--recover-worktree" "T1")
                        final-run (newest root)]
                    (is (zero? (:exit res)) res)
                    (is (= "done" (:status final-run)))
                    (is (= :done (:state (files/get-item! ws "T1"))))
                    (is (not (fs/exists? wt1)) "clean worktree removed after recovery completion")
                    (is (not (fs/exists? (fs/path wt-base run-id))) "empty run worktree dir removed")
                    (is (some? backend))))))))))

    (testing ":done-at :mr-merged removes clean worktree on :blocked, deleted worktree recreates on resume, and --skip-item never uses --force on dirty worktree"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-life")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :done-at :mr-merged}})
              ws (config/load-workspace root {} nil)
              _ (add! root "blocks awaiting merge" "--checkout" "backend")
              _ (add! root "recreated worktree on resume" "--checkout" "backend")
              _ (add! root "skip dirty worktree" "--checkout" "backend")
              _ (add! root "skip clean worktree" "--checkout" "backend")]
          (binding [config/*cwd* outside]
            ;; 1. :blocked under :done-at :mr-merged removes clean worktree!
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo "b.txt")) "blocked\n")
                                       (git-in repo "add" "b.txt")
                                       (git-in repo "commit" "-qm" "ready for merge")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                               "--worktree-dir" (str wt-base) "--items" "T1" "--grant" "commit,push")
                    run (newest root)
                    wt1 (get-in run [:items :T1 :worktree])]
                (is (= u/exit-unavailable (:exit r)) r)
                (is (= "waiting" (:status run)))
                (is (= :blocked (:state (files/get-item! ws "T1"))))
                (is (not (fs/exists? wt1)) "clean worktree must be removed when item moves to :blocked")))

            ;; 2. Manually deleted worktree (while local branch exists) is recreated cleanly on resume!
            (set-done-at! root :commit)
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                                       "--worktree-dir" (str wt-base) "--items" "T2" "--grant" "commit")))))
            (let [run2 (newest root)
                  wt2 (get-in run2 [:items :T2 :worktree])]
              (is (fs/exists? wt2))
              (fs/delete-tree wt2)
              (is (not (fs/exists? wt2)))
              (with-redefs [worker/run (fn [{:keys [repo]} _]
                                         (is (fs/exists? repo))
                                         (spit (str (fs/path repo "recreated.txt")) "back\n")
                                         (git-in repo "add" "recreated.txt")
                                         (git-in repo "commit" "-qm" "commit in recreated worktree")
                                         (ready-in repo))]
                (let [r (command root "resume" (:id run2))]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (newest root))))
                  (is (not (fs/exists? wt2))))))

            ;; 3. --skip-item leaves a dirty worktree on disk (with stderr warning) and removes a clean one!
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (when (= "T3" item)
                                         (spit (str (fs/path repo "dirty-skip.txt")) "keep me\n"))
                                       "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                                       "--worktree-dir" (str wt-base) "--items" "T3,T4" "--grant" "commit")))))
            (let [run3 (newest root)
                  wt3 (get-in run3 [:items :T3 :worktree])
                  wt4 (get-in run3 [:items :T4 :worktree])]
              (is (fs/exists? wt3))
              (is (fs/exists? wt4))
              (let [r (command root "resume" (:id run3) "--skip-item" "T3,T4")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (newest root))))
                (is (fs/exists? wt3) "dirty worktree must NEVER be force-removed on --skip-item")
                (is (str/includes? (:err r) wt3))
                (is (not (fs/exists? wt4)) "clean worktree must be removed on --skip-item")))))))

    (testing "mixed --branch-per-item --worktrees + :no-repo run works cleanly"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-mixed")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "repo in worktree" "--checkout" "backend")
              _ (add! root "no-repo in scratch" "--checkout" "none")
              seen (atom {})]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (swap! seen assoc item {:repo repo :no-repo? no-repo?})
                                       (if no-repo?
                                         "READY [tests=not-run] scratch done"
                                         (do
                                           (spit (str (fs/path repo "mixed.txt")) "ok\n")
                                           (git-in repo "add" "mixed.txt")
                                           (git-in repo "commit" "-qm" "mixed worktree commit")
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--worktree-dir" (str wt-base) "--parallel" "2"
                               "--items" "T1,T2" "--grant" "T1=commit" "--grant" "T2=none")
                    run (newest root)
                    rep (report root (:id run))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (not= backend (str (fs/canonicalize (get-in @seen ["T1" :repo])))))
                (is (true? (get-in @seen ["T2" :no-repo?])))
                (is (some? (get-in rep [:items :T1 :worktree])))
                (is (nil? (get-in rep [:items :T2 :worktree])))
                (is (not (fs/exists? (get-in rep [:items :T1 :worktree])))))))))

      (testing "relative and ~ --worktree-dir resolve to absolute paths, and --worktrees + open-mr extracts MR text from worktree and cleans up"
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                outside (tu/temp-dir)
                state (atom {:mrs [] :next-num 20
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (git-in backend "checkout" "-qb" "dirty-main")
            (spit (str (fs/path backend "local-wip.txt")) "untouched\n")
            (tu/with-fake-server [srv (partial fake-mr-server :github state)]
              (let [fake-url (fake-remote-url-for :github srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host (host-cfg-for :github srv)
                                               :done-at :mr-open}})
                    _ (add! root "worktree mr feature" "--checkout" "backend")]
                (binding [config/*cwd* outside]
                ;; Relative --worktree-dir resolves against cwd; ~ expands to home.
                  (let [rel-j (json/parse-string
                               (:out (command root "run" "draft" "codex" "--branch-per-item" "--worktrees"
                                              "--worktree-dir" "rel-wt" "--items" "T1" "--grant" "commit" "--json"))
                               true)
                        tilde-j (json/parse-string
                                 (:out (command root "run" "draft" "codex" "--branch-per-item" "--worktrees"
                                                "--worktree-dir" "~/wt-check" "--items" "T1" "--grant" "commit" "--json"))
                                 true)]
                    (is (= (str (fs/path (fs/canonicalize outside) "rel-wt")) (:worktree-dir rel-j)))
                    (is (fs/absolute? (:worktree-dir tilde-j)))
                    (is (not (str/starts-with? (:worktree-dir tilde-j) "~"))))
                ;; End-to-end --worktrees + open-mr extracts commit message from worktree and removes clean worktree!
                  (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                                worker/run (fn [{:keys [repo]} _]
                                             (is (not= backend (str (fs/canonicalize repo))))
                                             (spit (str (fs/path repo "feat.txt")) "mr work\n")
                                             (git-in repo "add" "feat.txt")
                                             (git-in repo "commit" "-qm" "Worktree MR subject\n\nWorktree MR body.")
                                             (ready-in repo))]
                    (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                                     "--worktree-dir" "rel-wt" "--items" "T1" "--grant" "commit,push,open-mr")
                          run (newest root)
                          wt (get-in run [:items :T1 :worktree])
                          mr (first (:mrs @state))]
                      (is (zero? (:exit r)) r)
                      (is (= "done" (:status run)))
                      (is (= "Worktree MR subject" (:title mr)))
                      (is (= "Worktree MR body." (:body mr)))
                      (is (not (fs/exists? wt)))
                      (is (= "dirty-main" (git-in backend "branch" "--show-current"))))))))))))))

;; ------------------------------------------------------------- Review regression tests

(deftest completing-state-1-failure-preserves-locks-and-resumes-across-modes
  (when (fs/which "git")
    (testing "transient cmd/done failure in :completing State 1 keeps locks and resumes cleanly on :own-branch (in-place & worktree) and :no-repo"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]
                                                     :static ["staging-1" "staging-2"]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "own branch state 1" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "no repo state 1" "--checkout" "none" "--resources" "staging-2")
              orig-done cmd/done
              fail-once (atom #{"T1" "T2"})]
          (with-redefs [worker/run (fn [{:keys [repo no-repo? item]} _]
                                     (if no-repo?
                                       "READY [tests=passed] no-repo ok"
                                       (do
                                         (spit (str (fs/path repo (str item ".txt"))) "work\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "Implement " item))
                                         (ready-in repo))))
                        cmd/done (fn [ctx & more]
                                   (let [id (first (:args ctx))]
                                     (if (contains? @fail-once id)
                                       (do (swap! fail-once disj id)
                                           (u/fail! u/exit-conflict "simulated transient write-lock busy"))
                                       (apply orig-done ctx more))))]
            (let [r1 (command root "run" "codex" "--branch-per-item" "--base" "main"
                              "--items" "T1,T2" "--grant" "T1=commit" "--grant" "T2=none")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              ;; Resume finishes State 1 without "lost resource lock" and without re-running workers.
              (with-redefs [worker/run (fn [& _] (is false "must not re-run worker during :completing State 1"))]
                (let [r2 (command root "resume" (:id run1))]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status (newest root))))
                  (is (= 2 (finished-count (newest root))))
                  ;; Empty scratch parent directory cleaned up on finalize.
                  (is (not (fs/exists? (fs/path (config/state-dir) "runs" (:id run1))))))))))

        (testing "deleted worktree in :completing State 1 still verifies branch ref and completes cleanly"
          (tu/with-isolated-config
            (let [repos-parent (tu/temp-dir)
                  remote (tu/temp-dir)
                  backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]
                                                         :static ["staging-1"]}
                                             :gates {:grantable [:commit]}}})
                  _ (add! root "worktree state 1 deleted" "--checkout" "backend" "--resources" "staging-1")
                  orig-done cmd/done
                  failed? (atom false)]
              (with-redefs [worker/run (fn [{:keys [repo]} _]
                                         (spit (str (fs/path repo "wt.txt")) "work\n")
                                         (git-in repo "add" "wt.txt")
                                         (git-in repo "commit" "-qm" "Worktree work")
                                         (ready-in repo))
                            cmd/done (fn [ctx & more]
                                       (if (compare-and-set! failed? false true)
                                         (u/fail! u/exit-conflict "simulated crash before move")
                                         (apply orig-done ctx more)))]
                (let [r1 (command root "run" "codex" "--branch-per-item" "--worktrees" "--base" "main"
                                  "--items" "T1" "--grant" "commit")
                      run1 (newest root)
                      wt (get-in run1 [:items :T1 :worktree])]
                  (is (= 1 (:exit r1)) r1)
                  (is (fs/exists? wt))
                ;; User removes worktree directory while item is in :completing State 1.
                  (fs/delete-tree wt)
                  (with-redefs [worker/run (fn [& _] (is false "must not re-run worker"))]
                    (let [r2 (command root "resume" (:id run1))]
                      (is (zero? (:exit r2)) r2)
                      (is (= "done" (:status (newest root))))
                    ;; Worktree metadata pruned so main checkout can check out the branch!
                      (let [branch (get-in run1 [:items :T1 :branch])]
                        (git-in backend "checkout" "-q" branch)
                        (is (= branch (git-in backend "branch" "--show-current")))))))))))))))

(deftest scheduler-exception-drains-active-workers-and-persists-failed-status
  (when (fs/which "git")
    (testing "watch/check-available! failure while T1 is active awaits T1 before releasing run lock and saves :status :failed"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:resources {:static ["r1" "r2"]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "active no-repo item" "--checkout" "none" "--resources" "r1")
              _ (add! root "contended no-repo item" "--checkout" "none" "--resources" "r2")
              ws (config/load-workspace root {} nil)
              _ (is (:ok (lock/try-take! (:locks-dir ws) ["r2"]
                                         (lock/render-body {:holder "ext-1" :item "EXT"}))))
              t1-started (promise)
              t1-release (promise)
              t1-finished (atom false)
              check-hit (promise)]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (when (= "T1" item)
                                       (deliver t1-started true)
                                       @t1-release
                                       (reset! t1-finished true)
                                       "READY [tests=passed] t1 finished cleanly"))
                        watch/check-available! (fn []
                                                 (deliver check-hit true)
                                                 ;; Release T1 slightly after the scheduler throws to prove
                                                 ;; execute! waits for T1 instead of returning early!
                                                 (future
                                                   (Thread/sleep 80)
                                                   (deliver t1-release true))
                                                 (u/fail! u/exit-error "simulated missing watcher"))]
            (let [r (command root "run" "codex" "--no-repo" "--parallel" "2"
                             "--items" "T1,T2" "--grant" "none")
                  run (newest root)
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))]
              (is (true? (deref t1-started 1000 false)))
              (is (true? (deref check-hit 1000 false)))
              (is (= 1 (:exit r)) r)
              (is (true? @t1-finished) "scheduler must drain active worker before returning and releasing .lock")
              (is (= :failed (:status ckpt)) "checkpoint must not remain stuck at :running")
              (is (nil? (:pid ckpt)))
              (is (some? (:failure ckpt)))
              (is (= :done (get-in ckpt [:items "T1" :completion :stage]))))))))))

(deftest intra-run-dependency-gate-and-move-race-protection
  (testing "derive-all treats active, missing-mid-move, and unpublished intra-run waits as unmet"
    (tu/with-isolated-config
      (let [root (tu/make-ws {:config {:gates {:grantable [:commit :push]}}})
            _ (add! root "prereq")
            _ (add! root "dependent" "--waits-on" "T1")
            ws (config/load-workspace root {} nil)
            run {:id "r-dep"
                 :workspace root
                 :order ["T1" "T2"]
                 :items {"T1" {:id "T1" :mode :no-repo :grants #{} :locks []
                               :execution {:stage :verified :by "codex-1"
                                           :ready {:sha nil :summary "ok" :work-digest "d1"}}
                               :publication {:stage :pending}
                               :completion {:stage :pending}}
                         "T2" {:id "T2" :mode :no-repo :grants #{} :locks []
                               :execution {:stage :pending :by nil :ready nil}
                               :publication {:stage :pending}
                               :completion {:stage :pending}}}
                 :shared-branches {}}
            derive-all #'batch/derive-all]
        ;; 1. T1 is live :done on disk, but intra-run :completion :stage is still :pending
        ;;    (e.g. manual closure awaiting :finish-verified-closed) -> T2 must wait!
        (is (zero? (:exit (run-cli "--root" root "--by" "alice" "claim" "T1"))))
        (is (zero? (:exit (run-cli "--root" root "--by" "alice" "done" "T1" "--result" "manual"))))
        (let [d (derive-all {:ws ws} ws run {} #{})]
          (is (= :waiting (get-in d ["T2" :status])))
          (is (= :waiting-on-dep (get-in d ["T2" :reason]))))
        ;; 2. T1 disappears from files/load-all mid-move while active -> T2 must still wait!
        (let [orig-load files/load-all]
          (with-redefs [files/load-all (fn [w] (vec (remove #(= "T1" (:id %)) (orig-load w))))]
            (let [d (derive-all {:ws ws} ws run {} #{"T1"})]
              (is (= :waiting (get-in d ["T2" :status])))
              (is (= :waiting-on-dep (get-in d ["T2" :reason]))))))
        ;; 3. Once T1 is finished in run and not active, T2 becomes runnable!
        (let [run-done (assoc-in run [:items "T1" :completion :stage] :done)
              d (derive-all {:ws ws} ws run-done {} #{})]
          (is (= :runnable (get-in d ["T2" :status]))))))))

(deftest verify-post-worker-exit4-not-bypassed-and-class2-unconfirmed-and-sticky-offset
  (when (fs/which "git")
    (testing "unauthorized item edit on Class-1 item persists :verify-failed so plain resume refuses (exit 4) until --retry-item"
      (tu/with-isolated-config
        (let [root (setup!)
              calls (atom 0)]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (swap! calls inc)
                                     (when (= 1 @calls)
                                       ;; Tamper with item Prompt without ticket-create grant.
                                       (let [p (fs/path root "in-progress" (str item ".md"))]
                                         (spit (str p) (str (slurp (str p)) "\nTampered line.\n"))))
                                     (spit (str (fs/path repo (str "c" @calls ".txt"))) "x\n")
                                     (git-in repo "add" (str "c" @calls ".txt"))
                                     (git-in repo "commit" "-qm" (str "Commit " @calls))
                                     (ready-in repo))]
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")
                  run1 (newest root)]
              (is (= 4 (:exit r1)) r1)
              (is (= 1 @calls))
              ;; Plain resume MUST fail exit 4 without launching a second worker!
              (let [r2 (command root "resume" (:id run1))]
                (is (= 4 (:exit r2)) r2)
                (is (= 1 @calls) "plain resume must not silently bypass exit-4 verify failure"))
              ;; Explicit --retry-item T1 retries and completes!
              (let [r3 (command root "resume" (:id run1) "--retry-item" "T1")]
                (is (zero? (:exit r3)) r3)
                (is (= 2 @calls))
                (is (= "done" (:status (newest root))))))))))

    (testing "verify-post-worker-item! rejects unconfirmed non-ticket-create writes (e.g. ticket-note) and repeated Class-2 crashes preserve earlier audit entries"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (let [cfile (str (fs/path root "config.edn"))]
                  (spit cfile (pr-str (assoc (config/read-edn-file cfile)
                                             :gates {:grantable [:commit :ticket-note]}))))
              ws (config/load-workspace root {} nil)
              attempt (atom 0)
              prompts (atom [])]
          (with-redefs [worker/run (fn [{:keys [by item repo]} p]
                                     (swap! prompts conj p)
                                     (let [n (swap! attempt inc)]
                                       (cond
                                         (= 1 n)
                                         (do
                                           (writes/append-audit! ws {:by by :item item :gate "ticket-note"
                                                                     :ref "PROJ-123"
                                                                     :change {:op "note" :unconfirmed true}})
                                           (spit (str (fs/path repo "n1.txt")) "x\n")
                                           (git-in repo "add" "n1.txt")
                                           (git-in repo "commit" "-qm" "Note attempt")
                                           (ready-in repo))

                                         (= 2 n)
                                         ;; Second attempt crashes before writing anything new to writes.log.
                                         (u/fail! u/exit-error "simulated crash on retry")

                                         :else
                                         (ready-in repo))))]
            ;; Attempt 1: unconfirmed ticket-note -> exit 4!
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1"
                              "--grant" "commit,ticket-note")
                  run1 (newest root)]
              (is (= 4 (:exit r1)) r1)
              (is (str/includes? (:err r1) "unconfirmed remote write") r1)
              ;; Attempt 2 via --retry-item crashes without writing to writes.log.
              (let [r2 (command root "resume" (:id run1) "--retry-item" "T1")]
                (is (= 1 (:exit r2)) r2))
              ;; Next plain resume MUST still report Attempt 1's PROJ-123 audit entry (via sticky :first-writes-log-offset)!
              (let [r3 (command root "resume" (:id run1))]
                (is (= 4 (:exit r3)) r3)
                (is (str/includes? (:err r3) "PROJ-123") r3)
                (is (not (str/includes? (:err r3) "no audit entry was recorded")) r3)))))))))

(deftest shared-branch-pause-skip-blocked-and-completing-state3-regressions
  (testing "classify-completing rejects :done State 3 when claimed-by or work-digest changed"
    (let [facts {:id "T1"
                 :execution {:stage :verified :by "codex-1"
                             :ready {:sha "aaa111" :summary "ok" :work-digest "d1"}}
                 :completion {:stage :completing :target-state :done}}]
      (is (= :state-3-cleanup
             (batch/classify-completing facts {:state :done :claimed-by "codex-1" :result "ok" :phase nil} "d1")))
      (is (= :manual-reconciliation
             (batch/classify-completing facts {:state :done :claimed-by "other" :result "ok" :phase nil} "d1")))
      (is (= :manual-reconciliation
             (batch/classify-completing facts {:state :done :claimed-by "codex-1" :result "ok" :phase nil} "d2")))))

  (testing "shared-branch-paused? checks only the cursor head and does not stall healthy T1 when trailing T2 is claimed elsewhere"
    (when (fs/which "git")
      (tu/with-isolated-config
        (let [root (setup!)
              seen (atom [])
              calls (atom 0)]
          ;; First run pauses after T1 fails once, then T2 is claimed by another session while T1 is healthy.
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (let [n (swap! calls inc)]
                                       (if (= 1 n)
                                         (u/fail! u/exit-error "transient T1 failure")
                                         (do
                                           (swap! seen conj item)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Work " item))
                                           (ready-in repo)))))]
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              ;; T2 is now claimed by another session, while T1 (cursor head) is healthy and runnable!
              (is (zero? (:exit (run-cli "--root" root "--by" "other-1" "claim" "T2"))))
              (let [r2 (command root "resume" (:id run1))
                    run2 (newest root)]
                (is (= 1 (:exit r2)) r2)
                (is (= ["T1"] @seen) "T1 must run before T2's claimed-elsewhere failure pauses the branch")
                (is (= "done" (get-in run2 [:items :T1 :completion :stage]))))))))))

  (testing "--skip-item drops a runner-blocked :shared-branch item instead of exiting 2 waiting"
    (when (fs/which "git")
      (tu/with-isolated-config
        (let [root (setup!)
              _ (let [cfile (str (fs/path root "config.edn"))]
                  (spit cfile (pr-str (assoc (config/read-edn-file cfile)
                                             :done-at :push
                                             :gates {:grantable [:commit]}))))]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work " item))
                                     (ready-in repo))]
            ;; T1 finishes as :blocked under :done-at :push with --grant commit.
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")
                  run1 (newest root)]
              (is (= 2 (:exit r1)) r1)
              (is (= "blocked" (get-in run1 [:items :T1 :completion :stage])))
              ;; --skip-item T1 must drop T1 from the run cleanly and finish :done!
              (let [r2 (command root "resume" (:id run1) "--skip-item" "T1")
                    run2 (newest root)]
                (is (zero? (:exit r2)) r2)
                (is (= "done" (:status run2)))
                (is (= "skipped" (get-in run2 [:items :T1 :completion :stage])))))))))))

(deftest inplace-own-branch-recover-worktree-after-prior-clean-failure
  (when (fs/which "git")
    (testing "T1 failing cleanly then T2 failing dirty on same checkout allows --recover-worktree T2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first clean fail" "--checkout" "backend")
              _ (add! root "second dirty fail" "--checkout" "backend")
              calls (atom {})]
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (let [n (get (swap! calls update item (fnil inc 0)) item)]
                                       (cond
                                         (= "T1" item)
                                         (u/fail! u/exit-error "clean failure on T1")

                                         (and (= "T2" item) (= 1 n))
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "partial\n")
                                           (u/fail! u/exit-error "interrupted dirty on T2"))

                                         :else
                                         (do
                                           (git-in repo "add" "wip.txt")
                                           (git-in repo "commit" "-qm" "Finish T2")
                                           (ready-in repo)))))]
            (let [r1 (command root "run" "codex" "--branch-per-item" "--base" "main"
                              "--items" "T1,T2" "--grant" "commit")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              (is (= 1 (get @calls "T1")))
              (is (= 1 (get @calls "T2")))
              ;; Skip T1 or keep T1 failed (T1 failed cleanly so T2 owns the dirty worktree):
              ;; resume with --recover-worktree T2 must recover T2 instead of deadlocking!
              (let [r2 (command root "resume" (:id run1) "--recover-worktree" "T2")
                    run2 (newest root)]
                (is (= 1 (:exit r2)) r2) ;; T1 still failed cleanly, T2 succeeded!
                (is (= 2 (get @calls "T2")) "T2 must run its recovery attempt")
                (is (= "done" (get-in run2 [:items :T2 :completion :stage])))))))))))

(deftest mr-recovery-mixed-dedup-prompt-validation-and-partial-reviewers
  (when (fs/which "git")
    (testing "prompt includes commit-message-to-MR guidance, post-create writes.log failure stays :opening and reconciles, and manual closure on :opening audits adoption"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              state (atom {:mrs [] :next-num 30
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              prompts (atom [])]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  _ (add! root "mr audit fail recover" "--checkout" "backend")
                  orig-append writes/append-audit!
                  fail-audit? (atom true)]
              (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            writes/append-audit! (fn [& args]
                                                   (if (compare-and-set! fail-audit? true false)
                                                     (throw (ex-info "disk full" {}))
                                                     (apply orig-append args)))
                            worker/run (fn [{:keys [repo]} p]
                                         (swap! prompts conj p)
                                         (spit (str (fs/path repo "f.txt")) "ok\n")
                                         (git-in repo "add" "f.txt")
                                         (git-in repo "commit" "-qm" "MR subject\n\nMR body.")
                                         (ready-in repo))]
                ;; Run 1: MR created on host, then writes.log fails -> exit 4, stays :opening!
                (let [r1 (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                  "--grant" "commit,push,open-mr")
                      run1 (newest root)]
                  (is (= 4 (:exit r1)) r1)
                  (is (= 1 (count (:mrs @state))))
                  (is (= "opening" (get-in run1 [:items :T1 :publication :stage])))
                  (is (str/includes? (first @prompts) "Make one clean commit whose subject and body will be used as the merge request title and description"))
                  ;; Resume adopts existing MR without creating a duplicate, audits it, links, and closes!
                  (with-redefs [worker/run (fn [& _] (is false "must not re-run worker"))]
                    (let [r2 (command root "resume" (:id run1))
                          run2 (newest root)
                          ws (config/load-workspace root {} nil)
                          audit (writes/read-audit-since ws 0)]
                      (is (zero? (:exit r2)) r2)
                      (is (= 1 (count (:mrs @state))) "no duplicate MR created")
                      (is (= "done" (:status run2)))
                      (is (some #(and (= "open" (get-in % [:change :op]))
                                      (true? (get-in % [:change :adopted])))
                                audit)))))))))))

    (testing "GitHub :reject-reviewers and GitLab :drop-reviewer partial reviewer failures stop with exit 4 on verify-mr!"
      (doseq [[kind hook-mode] [[:github :reject-reviewers] [:gitlab :drop-reviewer]]]
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                state (atom {:mrs [] :next-num 40 :post-mode hook-mode
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (tu/with-fake-server [srv (partial fake-mr-server kind state)]
              (let [fake-url (fake-remote-url-for kind srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host (host-cfg-for kind srv)
                                               :done-at :mr-open}})
                    _ (add! root "reviewer verify" "--checkout" "backend")]
                (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [repo]} _]
                                           (spit (str (fs/path repo "rv.txt")) "ok\n")
                                           (git-in repo "add" "rv.txt")
                                           (git-in repo "commit" "-qm" "Reviewer check")
                                           (ready-in repo))]
                  (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                   "--grant" "commit,push,open-mr" "--reviewer" "alice,bob")]
                    (is (= 4 (:exit r)) (str kind " " r))))))))))

    (testing "mixed open-mr and push-only items across two clones deduplicate branches, and offline checks reject unset origin/HEAD, bad --target, and GitLab sub-path mismatch"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              clone-a (init-bare-and-clone! remote (fs/path repos-parent "clone-a") "main")
              clone-b (let [p (str (fs/path repos-parent "clone-b"))]
                        (p/shell {:out :string :err :string} "git" "clone" "-q" remote p)
                        (git-in p "config" "user.name" "alice")
                        (git-in p "config" "user.email" "alice@example.com")
                        (git-in p "config" "commit.gpgsign" "false")
                        (str (fs/canonicalize p)))
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit :push :open-mr]}
                                         :git-host {:adapter :github}}})
              _ (add! root "same feature title" "--checkout" "clone-a")
              _ (add! root "same feature title" "--checkout" "clone-b")]
          ;; Case-insensitive path normalization on network push URLs:
          (is (= (batch/normalize-push-url clone-a "https://github.com/Org/Repo.git")
                 (batch/normalize-push-url clone-b "git@github.com:org/repo.git")))
          ;; Mixed open-mr + push-only across two independent clones of the same remote deduplicates (-2)!
          (with-redefs [batch/single-push-url! (fn [_] "https://github.com/org/repo.git")
                        batch/mr-remote-urls! (fn [_ br] {:push-url "https://github.com/org/repo.git"
                                                          :fetch-url (when br "https://github.com/org/repo.git")})]
            (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1,T2"
                             "--grant" "T1=commit,push,open-mr" "--grant" "T2=commit,push" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "same-feature-title" (get-in j [:items :T1 :branch])))
              (is (= "same-feature-title-2" (get-in j [:items :T2 :branch])))))
          ;; Invalid --target fails offline in draft.
          (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                           "--grant" "commit,push,open-mr" "--target" "bad..branch")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "invalid --target branch") r))
          ;; Explicit --base origin/HEAD when refs/remotes/origin/HEAD is unset fails offline.
          (git-in clone-a "remote" "set-head" "origin" "-d")
          (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                           "--base" "origin/HEAD" "--grant" "commit")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "origin/HEAD is not set") r)))))

    (testing "resume skips grant validation on already-finished items, swap-save! preserves atom on write error, and minor helpers behave cleanly"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:gates {:grantable [:commit :deploy]}}})
              _ (add! root "done item" "--checkout" "none")
              _ (add! root "pending item" "--checkout" "none")]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (if (= "T1" item)
                                       "READY [tests=passed] t1 done"
                                       (u/fail! u/exit-error "t2 failed")))]
            (let [r1 (command root "run" "codex" "--no-repo" "--items" "T1,T2"
                              "--grant" "T1=deploy" "--grant" "T2=none")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              (is (= "done" (get-in run1 [:items :T1 :completion :stage])))
              ;; Revoke :deploy from workspace :grantable before resuming T2!
              (let [cfile (str (fs/path root "config.edn"))]
                (spit cfile (pr-str (assoc (config/read-edn-file cfile) :gates {:grantable [:commit]}))))
              (with-redefs [worker/run (fn [_ _] "READY [tests=passed] t2 done")]
                (let [r2 (command root "resume" (:id run1))]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status (newest root)))))))))
        ;; swap-save! does not mutate run-atom if save! fails.
        (let [a (atom {:id "r1" :status :running})
              lk (Object.)]
          (with-redefs [batch/save! (fn [_] (throw (ex-info "disk full" {})))]
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"disk full"
                                  (#'batch/swap-save! a lk assoc :status :failed)))
            (is (= :running (:status @a)))))
        ;; classify-worker-liveness checks :worker-proc even when :worker-exited? is nil.
        (is (= :live (:state (batch/classify-worker-liveness
                              {:stage :worker-started :worker-exited? nil
                               :worker-proc {:pid 999 :start 1 :host "h" :pid-ns "ns"}}
                              {:host "h" :pid-ns "ns" :alive-fn (constantly true)}))))
        ;; sanitize-item-for-report does not inject :mr nil when :mr is absent.
        (let [s (#'batch/sanitize-item-for-report {:id "T1" :execution {:ready nil} :publication {:stage :pending} :history []})]
          (is (not (contains? (:publication s) :mr))))
        ;; item-counts reports 0 failed on :paused runs even with prior failed attempt on a blocked item.
        (let [counts (#'batch/item-counts {:status :paused :order ["T1"]
                                           :items {"T1" {:completion {:stage :pending}
                                                         :history [{:outcome :failed}]}}})]
          (is (= 0 (:failed counts)))
          (is (= 1 (:waiting counts))))))))

(deftest retry-reopened-own-branch-preserves-publication-history
  (when (fs/which "git")
    (testing "retrying an unblocked :own-branch item preserves :pushed-sha and existing MR, pushes follow-up commit, and verifies existing MR without duplicating it"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              state (atom {:mrs [] :next-num 55
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-merged}})
                  _ (add! root "reopened mr feature" "--checkout" "backend")
                  attempt (atom 0)]
              (with-redefs [batch/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            worker/run (fn [{:keys [repo]} _]
                                         (let [n (swap! attempt inc)]
                                           (spit (str (fs/path repo (str "step-" n ".txt"))) (str "v" n "\n"))
                                           (git-in repo "add" (str "step-" n ".txt"))
                                           (git-in repo "commit" "-qm" (str "Follow-up commit " n))
                                           (ready-in repo)))]
                ;; Run 1: pushes SHA-1, opens MR #55, blocks T1 under :done-at :mr-merged (exit 2 waiting).
                (let [r1 (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                  "--grant" "commit,push,open-mr")
                      run1 (newest root)
                      branch (get-in run1 [:items :T1 :branch])
                      sha1 (git-in remote "rev-parse" (str "refs/heads/" branch))]
                  (is (= 2 (:exit r1)) r1)
                  (is (= "blocked" (get-in run1 [:items :T1 :completion :stage])))
                  (is (= 1 (count (:mrs @state))))
                  ;; Reopen T1 (unblock) and retry it in the same run so the worker adds SHA-2.
                  (is (zero? (:exit (run-cli "--root" root "--by" "alice" "unblock" "T1"))))
                  ;; Update fake server's stored MR head SHA dynamically from remote on GET detail
                  ;; (verify-mr! checks the live head SHA on the host).
                  (let [r2 (command root "resume" (:id run1) "--retry-item" "T1")
                        run2 (newest root)
                        sha2 (git-in remote "rev-parse" (str "refs/heads/" branch))]
                    (is (= 2 (:exit r2)) r2)
                    (is (= 2 @attempt))
                    (is (not= sha1 sha2) "follow-up commit pushed to existing remote branch")
                    (is (= 1 (count (:mrs @state))) "existing MR reused without opening a duplicate")
                    (is (= sha2 (get-in run2 [:items :T1 :publication :pushed-sha])))
                    (is (= "verified" (get-in run2 [:items :T1 :publication :stage])))
                    (is (= "owner/repo/pull/55" (get-in run2 [:items :T1 :publication :mr :ref])))))))))))

    (testing "in-place --branch-per-item with --base HEAD resolves HEAD upfront so T2 does not branch from T1's commits"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              orig-head (git-in backend "rev-parse" "HEAD")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first from head" "--checkout" "backend")
              _ (add! root "second from head" "--checkout" "backend")]
          ;; Draft resolves --base HEAD to the concrete commit SHA upfront.
          (let [draft-j (json/parse-string
                         (:out (command root "run" "draft" "codex" "--branch-per-item"
                                        "--base" "HEAD" "--items" "T1,T2" "--grant" "commit" "--json"))
                         true)]
            (is (= orig-head (get-in draft-j [:items :T1 :base])))
            (is (= orig-head (get-in draft-j [:items :T2 :base]))))
          ;; Running T1 then T2 in-place starts BOTH branches from orig-head (T2 has no T1 files/commits).
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) (str item "\n"))
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work for " item))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item" "--base" "HEAD"
                             "--items" "T1,T2" "--grant" "commit")
                  run (newest root)
                  b1 (get-in run [:items :T1 :branch])
                  b2 (get-in run [:items :T2 :branch])]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status run)))
              (is (= orig-head (git-in backend "rev-parse" (str b1 "^"))))
              (is (= orig-head (git-in backend "rev-parse" (str b2 "^")))
                  "T2 must branch from original HEAD, not from T1's commit")
              (is (= "T2.txt" (git-in backend "diff" "--name-only" (str orig-head ".." b2))))))))

      (testing "check-no-own-paths-committed! rejects a taskdock file committed and deleted in a subsequent commit"
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                           :gates {:grantable [:commit]}}})
                _ (add! root "commit then delete taskdock file" "--checkout" "backend")]
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                     ;; Commit 1: accidentally commit .taskdock.edn alongside code.
                                       (spit (str (fs/path repo "app.txt")) "change\n")
                                       (spit (str (fs/path repo ".taskdock.edn")) "{:root \"/tmp/ws\"}\n")
                                       (git-in repo "add" "app.txt" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "Add app and stray .taskdock.edn")
                                     ;; Commit 2: delete .taskdock.edn so endpoint git diff is clean.
                                       (git-in repo "rm" "-q" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "Remove stray .taskdock.edn")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "worker committed taskdock files") r)))))))

    (testing "resource added to pending T2 while T1 runs (or racing with cmd/claim) is locked before T2 starts"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}
                                         :fairness :fifo
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first pending lock test" "--checkout" "none")
              _ (add! root "second pending lock test" "--checkout" "none")
              ws (config/load-workspace root {} nil)
              ;; Alice holds staging-1 before the batch starts.
              _ (is (:ok (lock/try-take! (:locks-dir ws) ["staging-1"]
                                         (lock/render-body {:holder "alice-1" :item "EXT"}))))
              t2-started (atom false)
              t2-held-locks (atom #{})
              orig-claim cmd/claim
              race-injected? (atom false)
              run-fut (future
                        (with-redefs [cmd/claim
                                      (fn [c]
                                        ;; On T2's first claim attempt (after lock/take! already succeeded,
                                        ;; while T2 is still :open), simulate a concurrent edit adding staging-2
                                        ;; right before cmd/claim to exercise post-claim rollback and :retry-acquire.
                                        (when (and (= "T2" (first (:args c)))
                                                   (compare-and-set! race-injected? false true))
                                          (let [p (fs/path root "open" "T2.md")]
                                            (spit (str p)
                                                  (str/replace (slurp (str p))
                                                               "- **Resources:** staging-1"
                                                               "- **Resources:** staging-1, staging-2"))))
                                        (orig-claim c))
                                      worker/run
                                      (fn [{:keys [item by]} _]
                                        (when (= "T1" item)
                                          ;; While T1 runs, add staging-1 to pending item T2!
                                          (is (zero? (:exit (run-cli "--root" root "--by" "alice-1"
                                                                     "resource" "T2" "--add" "staging-1")))))
                                        (when (= "T2" item)
                                          (reset! t2-started true)
                                          (reset! t2-held-locks
                                                  (into #{} (keep #(when (= by (:holder %)) (:name %)))
                                                        (lock/list-locks (:locks-dir ws)))))
                                        (str "READY [tests=passed] done " item))]
                          (command root "run" "codex" "--no-repo" "--items" "T1,T2" "--grant" "none")))]
          ;; Wait until T1 finishes and T2 enters the wait queue for staging-1.
          (is (tu/wait-until 10000 #(seq (queue/entries (:locks-dir ws))))
              "T2 must wait on Alice's staging-1 lock rather than bypassing it")
          (is (false? @t2-started) "T2 must not start while Alice holds staging-1")
          ;; Release Alice's lock -> T2 acquires staging-1, hits the staging-2 post-claim race,
          ;; rolls back cleanly, re-acquires both staging-1 and staging-2, and completes!
          (is (zero? (:exit (run-cli "--root" root "--by" "alice-1" "lock" "release" "staging-1"))))
          (let [r (deref run-fut 15000 :timeout)]
            (is (not= :timeout r))
            (is (zero? (:exit r)) r)
            (is (true? @t2-started))
            (is (true? @race-injected?))
            (is (= #{"staging-1" "staging-2"} @t2-held-locks)
                "T2 must hold both staging-1 and staging-2 while its worker runs")))))

    (testing "checkout-relative-base? recognizes HEAD/@ expressions including @{u} and @{-1}, and --base @{u} works across multiple items"
      (let [rel? #'batch/checkout-relative-base?]
        (doseq [expr ["HEAD" "HEAD~1" "HEAD^" "HEAD^2" "HEAD@{0}" "HEAD@{u}" "HEAD@{upstream}"
                      "@" "@~1" "@^" "@{u}" "@{upstream}" "@{push}" "@{-1}" "@{0}" "@{u}~1"]]
          (is (true? (rel? expr)) (str "expected checkout-relative: " expr)))
        (doseq [expr ["main" "origin/main" "origin/HEAD" "HEAD-fix" "release/v1" "abc1234"]]
          (is (false? (rel? expr)) (str "expected non-relative: " expr))))
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              orig-upstream (git-in backend "rev-parse" "@{u}")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first from upstream" "--checkout" "backend")
              _ (add! root "second from upstream" "--checkout" "backend")]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) (str item "\n"))
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work for " item))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item" "--base" "@{u}"
                             "--items" "T1,T2" "--grant" "commit")
                  run (newest root)
                  b1 (get-in run [:items :T1 :branch])
                  b2 (get-in run [:items :T2 :branch])]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status run)))
              (is (= orig-upstream (git-in backend "rev-parse" (str b1 "^"))))
              (is (= orig-upstream (git-in backend "rev-parse" (str b2 "^"))))
              (is (= "T2.txt" (git-in backend "diff" "--name-only" (str orig-upstream ".." b2)))))))))))
