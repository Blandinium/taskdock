(ns taskdock.batch-test
  "End-to-end tests for batch planning, sequential shared-branch execution, reporting, workspace-inside-checkout, multi-checkout, :no-repo runs, and --grant enforcement."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch-test-util :refer [check-git-guidance git git-init! setup! command start latest finished-count report ready write! bare-origin! set-done-at! init-git-repo! git-in ready-in]]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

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

(deftest shared-branch-preflight
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (str (fs/path (tu/temp-dir) "alice's $repos"))
            repo (init-git-repo! (fs/path parent "backend"))
            root (tu/make-ws {:config {:resources {:git-repos-under [parent]}}})
            file (str (fs/path repo "code.txt"))
            occupied (str (fs/path (tu/temp-dir) "other checkout"))
            missing "feat/alice's;$(echo)"
            inactive "fix/a&b"
            switch (str "git -C " (u/shell-quote repo) " switch ")
            invoke (fn [draft? branch]
                     (apply command root "run" (concat (when draft? ["draft"])
                                                       ["codex" "--items" "T1" "--branch" branch "--grant" "commit"])))
            snapshot #(vector (git-in repo "symbolic-ref" "HEAD")
                              (git-in repo "rev-parse" "HEAD")
                              (git-in repo "show-ref")
                              (git-in repo "status" "--porcelain")
                              (slurp file))
            calls (atom 0)]
        (add! root "first" "--checkout" "backend")
        (git-in repo "branch" inactive)
        (git-in repo "worktree" "add" "-qb" "busy" occupied)
        (spit file "keep this file")
        (git-in repo "add" "code.txt")
        (git-in repo "commit" "-qm" "add code")
        (with-redefs [worker/run (fn [& _] (swap! calls inc) (ready-in repo))]
          (let [before (snapshot)
                git-sh bgit/git-sh
                refused (fn [branch message hint]
                          (doseq [draft? [true false]]
                            (let [{:keys [exit err] :as r} (invoke draft? branch)]
                              (is (= 1 exit) r)
                              (is (str/includes? err (u/shell-quote repo)) r)
                              (is (str/includes? err (u/shell-quote branch)) r)
                              (is (str/includes? err message) r)
                              (if hint
                                (is (str/ends-with? err hint) r)
                                (is (not (str/includes? err " switch ")) r))
                              (is (not (str/includes? err "private diagnostic")) r)
                              (is (= before (snapshot))))))]
            (refused missing "If the current HEAD is the intended base"
                     (str switch "-c " (u/shell-quote missing)))
            (refused inactive "exists but is not checked out" (str switch (u/shell-quote inactive)))
            (refused "busy" (u/shell-quote (fs/unixify (fs/canonicalize occupied))) nil)
            (refused "bad name" "check-ref-format" nil)
            (refused "fix" "conflicts with" nil)
            (refused "busy/sub/topic" "conflicts with" nil)
            (doseq [[probe exit] [["branch" 1] ["for-each-ref" 0] ["for-each-ref" 128]]]
              (with-redefs [bgit/git-sh (fn [dir & args]
                                          (if (= probe (first (last args)))
                                            {:exit exit :out "" :err "private diagnostic"}
                                            (apply git-sh dir args)))]
                (refused inactive "could not verify" nil)))
            (is (zero? (:exit (invoke true "feature"))))
            (is (zero? @calls))
            (is (nil? (latest root)))
            (is (= before (snapshot)))
            (is (zero? (:exit (invoke false "feature"))))
            (is (= 1 @calls))
            (is (= before (snapshot)))))))))

(deftest shared-instructions-preflight
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          _ (add! root "first")
          config-file (fs/path root "config.edn")
          path (fs/path config/*cwd* "shared notes.md")
          invalid (fs/path config/*cwd* "invalid.txt")
          args ["codex" "--no-repo" "--items" "T1" "--grant" "none" "--instructions-file"]
          draft #(apply command root "run" "draft" (concat args %&))
          start-run #(apply command root "run" (conj args %))]
      (spit (str config-file) (pr-str (assoc (config/read-edn-file config-file) :locks-dir "new-locks")))
      (with-redefs [worker/run (fn [& _] (is false "unexpected worker"))]
        (spit (str path) "Private draft instructions")
        (let [text (draft "shared notes.md")
              data (draft path "--json")]
          (is (zero? (:exit text)) text)
          (is (zero? (:exit data)) data)
          (is (str/includes? (:out text) "shared-instructions=yes"))
          (is (:shared-instructions (json/parse-string (:out data) true)))
          (is (not (str/includes? (str text data) "Private draft instructions"))))
        (is (not (fs/exists? (fs/path root "new-locks"))))
        (is (= 1 (:exit (draft path "--instructions-file" path))))
        (spit (str path) " \n")
        (fs/write-bytes invalid (byte-array [(byte -1)]))
        (doseq [file ["missing.md" config/*cwd* path invalid]
                result [(draft file) (start-run file)]]
          (is (= 1 (:exit result)) result)
          (is (str/includes? (:err result) "--instructions-file")))
        (is (not (fs/exists? (fs/path (config/state-dir) "runs"))))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

(deftest shared-instructions-survive-resume
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          _ (add! root "first")
          _ (add! root "second" "--waits-on" "T1")
          ws (config/load-workspace root {} nil)
          path (str (fs/path config/*cwd* "shared.md"))
          instructions "Private batch guidance\n  Check \"café\".\n"
          seen (atom [])
          check-output (fn [exit result]
                         (is (= exit (:exit result)) result)
                         (is (not (str/includes? (str result) "Private batch guidance"))))]
      (spit path instructions :encoding "UTF-8")
      (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                 (swap! seen conj [item prompt])
                                 (if (< (count @seen) 3)
                                   "BLOCKED service unavailable"
                                   "READY [tests=passed] verified"))]
        (check-output 1 (command root "run" "codex" "--items" "T1-T2" "--no-repo" "--grant" "none"
                                 "--instructions-file" path "--json"))
        (let [id (:id (latest root))
              checkpoint (fs/path (config/state-dir) "runs" (str id ".edn"))]
          ;; Save the text once for the run, outside per-item facts and attempt history.
          (is (= 1 (count (re-seq #"Private batch guidance" (slurp (str checkpoint))))))
          (spit path "Replacement guidance")
          (check-output 1 (command root "resume" id))
          (fs/delete path)
          (check-output 0 (command root "resume" "draft" id "--json"))
          (check-output 0 (command root "resume" id "--json"))
          (doseq [args [["runs"] ["runs" "--json"] ["report" id "--full"] ["report" id "--json"]]]
            (check-output 0 (apply command root args)))))
      (is (= ["T1" "T1" "T1" "T2"] (mapv first @seen)))
      (doseq [[id prompt] @seen]
        (let [it (files/get-item! ws id)
              original (str "Prompt for " (:title it))]
          (is (= 1 (count (re-seq #"Private batch guidance" prompt))))
          (is (str/includes? prompt instructions))
          (is (not (str/includes? prompt "Replacement guidance")))
          (is (str/includes? prompt "No write gates are authorized"))
          (is (str/includes? prompt "READY [tests=passed]"))
          (is (str/includes? prompt "BLOCKED tests failed"))
          (is (str/includes? prompt original))
          (is (= original (item/prompt (:doc it))))
          (is (not (str/includes? (item/render (:doc it)) "Private batch guidance"))))))))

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

(deftest shared-branch-refuses-amend
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (bare-origin!)]
        (with-redefs [worker/run (fn [batch prompt]
                                   (is (str/includes? prompt "No amend or empty commits."))
                                   (commit-work! batch prompt)
                                   (git "commit" "--amend" "-qm" "changed")
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit,push")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "worker amended a commit on a shared branch") r)
            (is (empty? (git-in remote "branch" "--list")))))))))

(deftest shared-branch-detects-hidden-amends
  (when (fs/which "git")
    (doseq [scenario [:custom-action :reset :reset-before-resume]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (bare-origin!)
              initial (git "rev-parse" "HEAD")
              retry? (= scenario :reset-before-resume)]
          (with-redefs [worker/run
                        (fn [batch prompt]
                          (commit-work! batch prompt)
                          (p/shell {:dir config/*cwd* :extra-env {"GIT_REFLOG_ACTION" "custom"}}
                                   "git" "commit" "--amend" "-qm" "changed")
                          (when-not (= scenario :custom-action)
                            (let [amended (git "rev-parse" "HEAD")]
                              (git "reset" "--hard" initial)
                              (git "reset" "--hard" amended)))
                          (if retry? "BLOCKED tests failed" (ready)))]
            (let [first-run (start root "codex" "--grant" "commit,push")
                  r (if retry?
                      (with-redefs [worker/run (fn [& _] (ready))]
                        (command root "resume" (:id (latest root))))
                      first-run)]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "worker amended a commit") r)
              (is (empty? (git-in remote "branch" "--list"))))))))))

(deftest shared-branch-requires-reflog-coverage
  (when (fs/which "git")
    (doseq [disabled? [true false]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (bare-origin!)]
          (git "reflog" "expire" "--expire=all" "--all")
          (when disabled?
            ;; Existing log files keep receiving entries even after disabling logs.
            (fs/delete (fs/path config/*cwd* ".git" "logs" "refs" "heads" "feature"))
            (git "config" "core.logAllRefUpdates" "false"))
          (with-redefs [worker/run (fn [batch prompt]
                                     (commit-work! batch prompt)
                                     (git "commit" "--amend" "-qm" "changed")
                                     (ready))]
            (let [r (start root "codex" "--grant" "commit,push")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "without a reflog") r)
              (is (empty? (git-in remote "branch" "--list"))))))))))

(deftest shared-amend-after-manual-closure
  (when (fs/which "git")
    (doseq [legacy? [false true]]
      (tu/with-isolated-config
        (let [root (setup!)
              check bgit/check-shared-amends!
              calls (atom 0)
              message "worker amended a commit on a shared branch"]
          ;; Older runs first checked at publication, after saving :verified.
          (with-redefs [bgit/check-shared-amends! (fn [& args]
                                                    (when-not (and legacy? (= 1 (swap! calls inc)))
                                                      (apply check args)))
                        worker/run (fn [batch prompt]
                                     (commit-work! batch prompt)
                                     (git "commit" "--amend" "-qm" "changed")
                                     (ready))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")]
              (is (str/includes? (:err r) message) r)))
          (let [run (latest root)
                execution (get-in run [:items :T1 :execution])]
            (is (= legacy? (= "verified" (:stage execution))) execution)
            (is (zero? (:exit (run-cli "done" "--root" root "--by" (:by execution) "T1" "--result" "closed by hand"))))
            (let [r (command root "resume" (:id run))]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) message) r)
              (is (zero? (finished-count (latest root)))))))))))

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
                          (check-git-guidance prompt)
                          (is (str/includes? prompt "Granted:** commit ("))
                          (is (not (re-find #"(?m)^State:" prompt)))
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
                (is (= [0 0 1] (mapv :attempt attempts)))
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
        (is (every? nil? (map current [:attempt :session :started :ended :verification])))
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

(deftest draft-warns-about-user-decisions-in-prompts
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          request "Ask the user which gate applies."
          add-prompt! (fn [prompt]
                        (let [r (with-in-str prompt
                                  (run-cli "add" "--root" root "--title" "Check policy"
                                           "--prompt-file" "-" "--needs" "None known"))]
                          (is (zero? (:exit r)) r)))
          draft #(apply command root "run" "draft" "codex" "--no-repo" "--grant" "none"
                        "--items" "T4,T1,T2,T3" %&)]
      (add-prompt! (str "Read the private checklist. " request " " request))
      (add-prompt! (str "Examples:\n> " request "\n`" request "`\n"
                        "\"First check. " request "\"\n```text\n" request "\n```"))
      (add-prompt! "Which gate applies? Should we ask the user which gate applies?\nDo not ask the user.")
      (add-prompt! "Check the settings.\n- Please ask the user whether to enable retries.")
      (add-prompt! request) ; outside the selection
      (with-redefs [worker/run (fn [& _] (is false "draft launched a worker"))]
        (doseq [opts [[] ["--json"]]]
          (let [{:keys [exit out err]} (apply draft opts)]
            (is (zero? exit))
            (is (= ["T4" "T1"] (mapv second (re-seq #"warning: (T\d+) .*prompt" err))))
            (is (not (re-find #"private checklist|which gate applies|enable retries" (str out err))))
            (when (seq opts)
              (is (= ["T4" "T1" "T2" "T3"] (:order (json/parse-string out true)))))))
        (doseq [[id answer] [["T1" "Use the commit gate"] ["T4" "Enable retries"]]]
          (is (zero? (:exit (run-cli "answer" "--root" root id "--text" answer "--by" "alice")))))
        (let [{:keys [exit out err]} (draft)]
          (is (zero? exit))
          (is (str/blank? err))
          (is (not (str/includes? out "Use the commit gate"))))
        (testing "a recorded answer cannot clear structured needs"
          (is (zero? (:exit (run-cli "edit" "--root" root "T1" "--needs" "Which branch?"))))
          (let [{:keys [exit err]} (draft)]
            (is (= 1 exit))
            (is (str/includes? err "T1 has questions"))
            (is (str/includes? err "Which branch?"))))
        (is (nil? (latest root)))
        (is (fs/exists? (fs/path root "open" "T1.md")))))))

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
          (is (str/includes? (:err r) "Which API version?"))
          (is (str/includes? (:err r) "taskdock answer T2 --text"))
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

(deftest unanswered-questions-in-selection-order
  (when (fs/which "git")
    (doseq [[selection order] [[["--items" "T4,T1,T3,T2"] ["T4" "T1" "T3" "T2"]]
                               [["--where" "Batch=alpha"] ["T3" "T1" "T2" "T4"]]]]
      (testing (first selection)
        (tu/with-isolated-config
          (git-init!)
          (bare-origin!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
                workers (atom 0)
                args (into ["codex" "--branch" "feature" "--grant" "commit,push"] selection)
                draft #(apply command root "run" "draft" (conj args "--json"))
                run! #(apply command root "run" args)
                add-item! #(apply add! root %1 "--resources" "repo" "--field" "Batch=alpha" %&)]
            ;; T2's high priority only takes effect once T1 has been placed.
            (add-item! "base" "--needs" "Use streaming?")
            (add-item! "dependent" "--field" "priority=high" "--waits-on" "T1" "--needs" "Which timeout?")
            (add-item! "first by priority" "--field" "priority=high"
                       "--needs" "Target schema?" "--needs" "Backfill old rows?")
            (add-item! "ready")
            (add-item! "deferred" "--needs" "Deferred question?")
            (is (zero? (:exit (run-cli "set" "--root" root "T5" "not-before" "2099-01-01"))))
            (add! root "other batch" "--field" "Batch=beta" "--needs" "Other batch question?")
            (with-redefs [worker/run (fn [_ _] (swap! workers inc) (ready))]
              (let [{:keys [exit out err]} (draft)
                    started (run!)]
                (is (= 1 exit (:exit started)))
                (is (str/blank? out))
                (is (= err (:err started)))
                (is (= (remove #{"T4"} order) (map second (re-seq #"(T\d+) has questions" err))))
                (doseq [question ["Use streaming?" "Which timeout?" "Target schema?\n  - Backfill old rows?"]]
                  (is (str/includes? err question)))
                (is (zero? @workers))
                (is (nil? (latest root)))
                (is (str/blank? (git "ls-remote" "origin")))
                (doseq [id order]
                  (is (fs/exists? (fs/path root "open" (str id ".md")))))
                (doseq [id ["T1" "T2" "T3"]]
                  (is (str/includes? err (str "taskdock answer " id " --text")))
                  (is (str/includes? err (str "taskdock edit " id " --needs \"None known\"")))
                  (is (zero? (:exit (run-cli "answer" "--root" root id "--text" "Resolved" "--by" "alice"))))
                  (is (zero? (:exit (run-cli "edit" "--root" root id "--needs" "None known" "--by" "alice"))))))
              (let [preview (draft)]
                (is (zero? (:exit preview)) preview)
                (is (= order (:order (json/parse-string (:out preview) true)))))
              (is (zero? (:exit (run!))))
              (is (= 4 @workers)))))))))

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

(deftest scratch-outside-checkout
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            state (fs/path config/*cwd* "state")
            alias (when-not (tu/windows?)
                    (fs/create-sym-link (fs/path (tu/temp-dir) "alias") config/*cwd*))]
        (doseq [dir (cond-> [state] alias (conj (fs/path alias "state")))]
          (binding [config/*state-dir* dir]
            (let [draft (command root "run" "draft" "codex" "--branch" "feature"
                                 "--items" "T1" "--grant" "commit")]
              (is (= 1 (:exit draft)) draft)
              (is (str/includes? (:err draft) "TASKDOCK_STATE_DIR"))
              (is (not (fs/exists? state))))))))))

(deftest failed-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            attempts (atom 0)]
        (with-redefs [worker/run (fn [{:keys [scratch repo]} prompt]
                                   (swap! attempts inc)
                                   (is (fs/absolute? scratch))
                                   (is (not (fs/starts-with? (fs/real-path scratch) repo)))
                                   (is (str/includes? prompt (str "private scratch directory " scratch)))
                                   (is (str/includes? prompt "Never put these files in the checkout"))
                                   (when-not (tu/windows?)
                                     (is (= "rwx------" (fs/posix->str (fs/posix-file-permissions scratch)))))
                                   (spit (str (fs/path scratch "build.log")) "failed attempt")
                                   "READY 123 wrong")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit"))))
          (is (= 1 @attempts))
          (is (= "failed" (:status (latest root))))
          (is (fs/exists? (fs/path root "open" "T2.md")))
          (is (fs/exists? (fs/path root "in-progress" "T1.md"))))
        (let [id (:id (latest root))
              scratch (get-in (report root id) [:scratch :T1])]
          (is (= "failed attempt" (slurp (str (fs/path scratch "build.log")))))
          (with-redefs [worker/run (fn [{:keys [item] dir :scratch} _]
                                     (when (= "T1" item)
                                       (is (= scratch dir))
                                       (is (empty? (fs/list-dir dir))))
                                     (ready))]
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (not (fs/exists? scratch))))))))))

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
              (with-redefs [u/pid-alive? (constantly false)]
                (is (= "running" (:status (latest root)) (:status (report root id)))))
              (let [r (command root "resume" id)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "run already active")))
              ;; Check the actual OS lock after in-process inspection and resume.
              ;; A JVM can still report overlap after losing the lock on POSIX.
              (let [external #(tu/result (apply tu/spawn (tu/env) "agent" "--root" root %&))
                    runs (external "runs" "--json")
                    report (external "report" id "--json")
                    resume (external "resume" id)]
                (is (= "running" (:status (first (json/parse-string (:out runs) true)))
                       (:status (json/parse-string (:out report) true))))
                (is (= 1 (:exit resume)) resume)
                (is (str/includes? (:err resume) "run already active") resume))
              (finally
                (deliver release true)))
            (is (zero? (:exit (deref fut 15000 nil))))))

        (let [id (:id (latest root))
              runs-text (:out (command root "runs"))
              report-text (:out (command root "report" id "--full"))
              ckpt-path (fs/path (config/state-dir) "runs" (str id ".edn"))]
          ;; agent runs format: RUN-ID  STATUS  FINISHED/TOTAL  TARGET-SUMMARY  ACTIVE/WAITING/FAILED
          (is (str/includes? runs-text (str id "  done  2/2  feature  0/0/0")))
          ;; agent report columns without worktrees.
          (is (str/includes? report-text
                             "ITEM  CHECKOUT  BRANCH  ATTEMPT  OUTCOME  EXECUTOR  CLAIM-OWNER  SESSION  START  END  SHA  VERIFICATION  FAILURE"))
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
            (let [wt-report (:out (command root "report" id "--full"))]
              (is (str/includes? wt-report
                                 "ITEM  CHECKOUT  BRANCH  WORKTREE  ATTEMPT  OUTCOME  EXECUTOR  CLAIM-OWNER  SESSION  START  END  SHA  VERIFICATION  FAILURE"))
              (is (str/includes? wt-report "/tmp/wt/T1")))))))))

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
        (with-redefs [bgit/own-paths (constantly [])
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
          (is (= own (bgit/own-paths {:repo config/*cwd* :workspace root})))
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
          (is (= (bgit/normalize-push-url tmp "https://github.com/org/repo.git")
                 (bgit/normalize-push-url tmp "git@github.com:org/repo.git")
                 (bgit/normalize-push-url tmp "ssh://git@github.com:22/org/repo/")
                 (bgit/normalize-push-url tmp "https://user:secret@GITHUB.COM:443/org/repo")))
          (is (not= (bgit/normalize-push-url tmp "https://github.com/alice/repo.git")
                    (bgit/normalize-push-url tmp "https://github.com/bob/repo.git")))
          (is (= (bgit/normalize-push-url tmp (str bare))
                 (bgit/normalize-push-url tmp (str bare "/"))
                 (bgit/normalize-push-url tmp (str "file://" bare))))))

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

(deftest repo-free-worker-without-git
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          seen (atom nil)]
      (add! root "audit" "--checkout" "none")
      (with-redefs [bgit/git-sh (fn [& _] (is false "Unexpected Git probe"))
                    worker/run (fn [_ prompt] (reset! seen prompt) "READY audited")]
        (let [r (command root "run" "codex" "--items" "T1" "--grant" "none")]
          (is (zero? (:exit r)) r)
          (is (string? @seen))
          (is (not (re-find #"\.git\b|git status|git rev-parse" (str @seen)))))))))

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
                                (bplan/check-item-grants! ws {:id "T1" :mode :shared-branch :grants #{:deploy}} false)))
          (is (thrown-with-msg? Exception #"requires --branch-per-item"
                                (bplan/check-item-grants! ws {:id "T1" :mode :shared-branch :grants #{:commit :push :open-mr}} false)))
          (is (thrown-with-msg? Exception #"requires push"
                                (bplan/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :open-mr}} false)))
          (is (thrown-with-msg? Exception #"cannot combine --no-mr with open-mr"
                                (bplan/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr}} true)))
          (is (nil? (bplan/check-item-grants! ws {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr}} false)))
          (doseq [g [:commit :push :open-mr]]
            (is (thrown-with-msg? Exception #"repo-only gate"
                                  (bplan/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{g}} false)) g))
          (is (nil? (bplan/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{}} false)))
          (is (nil? (bplan/check-item-grants! ws {:id "T1" :mode :no-repo :grants #{:deploy :ticket-note}} false))))

        (testing "worker-grants, class-2 and class-3 classification"
          (is (= #{:commit} (policy/worker-grants #{:commit :push :open-mr})))
          (is (= #{} (policy/audited-worker-grants #{:commit :push :deploy})))
          (is (= #{:ticket-create :mr-comment}
                 (policy/audited-worker-grants #{:commit :push :ticket-create :mr-comment :deploy})))
          (is (= #{:deploy :custom-sync}
                 (policy/external-worker-grants #{:commit :push :open-mr :ticket-note :deploy :custom-sync}))))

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
            path (str (fs/path (tu/temp-dir) "checks.md"))
            ws (config/load-workspace root {} nil)
            seen (atom {})]
        (testing "writes/item-grants returns empty set for Granted: none (...)"
          (let [doc (-> (item/parse "### T1 - x\n- **Granted:** none (2026-12-30: agent run --grant none)\n"))]
            (is (= #{} (writes/item-grants {:doc doc})))))

        (testing "push never appears in Granted: on disk, and per-item worker grants are isolated and reflected in prompts"
          (spit path "Check the public diff.")
          (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                     (let [it (files/get-item! ws item)
                                           raw-granted (item/field (:doc it) "Granted")]
                                       (swap! seen assoc item {:granted raw-granted
                                                               :parsed (writes/item-grants it)
                                                               :prompt prompt}))
                                     (git "commit" "--allow-empty" "-qm" item)
                                     (ready))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2"
                             "--instructions-file" path
                             "--grant" "T1=commit,push" "--grant" "T2=commit,push,deploy,ticket-create")]
              (is (zero? (:exit r)) r)))
          (is (= #{:commit} (get-in @seen ["T1" :parsed])))
          (is (not (str/includes? (get-in @seen ["T1" :granted]) "push")))
          (is (= #{:commit :deploy :ticket-create} (get-in @seen ["T2" :parsed])))
          (is (not (str/includes? (get-in @seen ["T2" :granted]) "push")))
          ;; Prompts reflect only each item's own worker-authorized gates and runner boundaries.
          (let [p1 (get-in @seen ["T1" :prompt])
                p2 (get-in @seen ["T2" :prompt])]
            (doseq [prompt [p1 p2]]
              (is (= 1 (count (re-seq #"Check the public diff\." prompt))))
              (is (str/includes? prompt "READY <full HEAD SHA>")))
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

(deftest resume-agent-history
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])]
        (with-redefs [worker/run (fn [{:keys [agent reasoning on-session]} _]
                                   (swap! calls conj [agent reasoning])
                                   (on-session (str "cli-" (count @calls)))
                                   (if (< (count @calls) 3) "BLOCKED tests failed" (ready)))]
          (is (= 1 (:exit (start root "antigravity" "--grant" "commit" "--reasoning" "max"))))
          (let [id (:id (latest root))
                path (str (fs/path (config/state-dir) "runs" (str id ".edn")))
                legacy (update-in (config/read-edn-file path) [:items "T1" :history 0] dissoc :agent :reasoning)
                resume #(apply command root "resume" id "--agent" "codex" %&)]
            (spit path (pr-str legacy))
            (with-redefs [fs/which (constantly nil)]
              (is (str/includes? (:err (resume)) "codex not found")))
            (is (str/includes? (:err (resume "--reasoning" "max")) "bad --reasoning"))
            (is (= legacy (config/read-edn-file path)))
            (with-redefs [worker/check-available! (constantly true)]
              (is (= 1 (:exit (resume "--reasoning" "high")))))
            (is (zero? (:exit (command root "resume" id))))
            (let [{:keys [agent attempts]} (report root id)]
              (is (= "antigravity" agent))
              (is (= [["antigravity" "max"] ["codex" "high"] ["antigravity" "max"] ["antigravity" "max"]] @calls))
              (is (= @calls (mapv (juxt :agent :reasoning) attempts)))
              (is (= ["cli-1" "cli-2" "cli-3" "cli-4"] (mapv :session attempts)))
              (is (= (get-in legacy [:items "T1" :history 0])
                     (get-in (config/read-edn-file path) [:items "T1" :history 0]))))))))))
