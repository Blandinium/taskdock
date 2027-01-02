(ns taskdock.phase2-test
  "start, phases, grants, notify, sessions, several workspaces, move, agent docs: in-process."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.config :as config]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.repos :as repos]
            [taskdock.session :as session]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]))

(defn- locks [root] (lock/lock-names (fs/path root "locks")))
(defn- item-text [root id] (slurp (:out (run-cli "path" "--root" root id))))
(defn- phase [root id] (get (json/parse-string (:out (run-cli "show" "--root" root id "--json")) true) :phase))

(deftest start-locks-and-phases
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          a (add! root "a" "--resources" "staging-1,staging-2")
          b (add! root "b")
          s1 ["--by" "s-1"]]
      (run-cli "claim" "--root" root a "--by" "s-1")
      (is (nil? (phase root a)) "claim sets no phase")
      (is (= 3 (:exit (run-cli "start" "--root" root a "--by" "s-2"))) "another session's claim")
      (is (= 3 (:exit (run-cli "start" "--root" root b "--by" "s-1"))) "not in progress")
      (run-cli "lock" "take" "staging-2" "--root" root "--by" "other-1")
      (let [r (apply run-cli "start" "--root" root a s1)]
        (is (= 2 (:exit r)))
        (is (str/includes? (:err r) "held: staging-2, held by other-1"))
        (is (= ["staging-2"] (locks root)) "all or nothing"))
      (run-cli "lock" "release" "staging-2" "--root" root "--by" "other-1")
      (let [r (apply run-cli "start" "--root" root a s1)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (:out r) "locked: staging-1, staging-2"))
        (is (= "working" (phase root a))))
      (testing "await-approval keeps the locks; start is back to work"
        (is (zero? (:exit (apply run-cli "await-approval" "--root" root a "--note" "commit ready" s1))))
        (is (= "approval" (phase root a)))
        (is (= ["staging-1" "staging-2"] (locks root)))
        (let [r (apply run-cli "start" "--root" root a s1)]
          (is (zero? (:exit r)))
          (is (not (str/includes? (:out r) "locked:")) "nothing new taken")
          (is (= "working" (phase root a)))))
      (testing "holding some but not all: --wait is refused, never a partial hold while waiting"
        (run-cli "lock" "release" "staging-2" "--root" root "--by" "s-1")
        (run-cli "lock" "take" "staging-2" "--root" root "--by" "other-1")
        (is (= 1 (:exit (apply run-cli "start" "--root" root a "--wait" s1)))))
      (testing "no resources: working at once"
        (run-cli "claim" "--root" root b "--by" "s-1")
        (is (zero? (:exit (apply run-cli "start" "--root" root b s1))))
        (is (= "working" (phase root b))))
      (testing "done releases only the item's locks and removes the phase"
        (run-cli "lock" "release" "staging-2" "--root" root "--by" "other-1")
        (let [r (apply run-cli "done" "--root" root a "--result" "ok" s1)]
          (is (str/includes? (:out r) "released: staging-1"))
          (is (empty? (locks root)))
          (is (not (str/includes? (slurp (first (str/split-lines (:out r)))) "Phase:"))))))))

(deftest resource-on-claimed-item
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          id (add! root "a" "--resources" "staging-1,staging-2")
          alice ["--root" root "--by" "alice"]
          change #(apply run-cli "resource" id "--remove" "staging-1" %)
          dir (fs/path root "locks")
          path (:out (apply run-cli "claim" id alice))
          claimed (slurp path)]
      (is (= 3 (:exit (change ["--root" root "--by" "bob"]))))
      (testing "a live wait keeps its queue entry and the exact item"
        (let [entry (queue/enqueue! dir 1 "alice" {:item id :workspace "ws" :resources ["staging-1" "staging-2"]})
              r (change alice)]
          (is (= 3 (:exit r)))
          (is (str/includes? (:err r) "queued"))
          (is (= [entry] (queue/entries dir)))
          (is (= claimed (slurp path)))
          (queue/dequeue! entry)))
      (testing "after a timeout, drop a resource another session holds and start with the rest"
        (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "bob"))))
        (is (= 2 (:exit (apply run-cli "start" id "--wait" "--timeout" "0" alice))))
        (is (= "waiting-locks" (phase root id)))
        (is (seq (:queue (session/read-session "alice"))))
        (is (= path (:out (change alice))))
        (is (empty? (:queue (session/read-session "alice"))))
        (is (= (str/replace claimed "staging-1, staging-2" "staging-2") (slurp path)))
        (is (zero? (:exit (apply run-cli "start" id alice))))
        (is (= ["bob" "alice"] (mapv :holder (lock/list-locks dir)))))
      (testing "neither adding nor removing changes an item with locks"
        (let [started (slurp path)]
          (doseq [[flag name] [["--remove" "staging-2"] ["--add" "staging-1"]]]
            (let [r (apply run-cli "resource" id flag name alice)]
              (is (= 3 (:exit r)))
              (is (str/includes? (:err r) "lock release staging-2"))))
          (is (= started (slurp path)))
          (is (= ["bob" "alice"] (mapv :holder (lock/list-locks dir))))))
      (is (zero? (:exit (apply run-cli "block" id "--reason" "pending" alice))))
      (is (= 3 (:exit (change alice)))))))

(deftest start-rechecks-resources-before-waiting-or-working
  (tu/with-isolated-config
    (doseq [held? [true false]]
      (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
            id (add! root "a" "--resources" "staging-1")
            alice ["--root" root "--by" "alice"]
            take! lock/take!]
        (is (zero? (:exit (apply run-cli "claim" id alice))))
        (when held?
          (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "bob")))))
        ;; Change the set after start read it, just before it queues or takes its first lock.
        (with-redefs [lock/take! (fn [& args]
                                   (is (zero? (:exit (apply run-cli "resource" id "--add" "staging-2" alice))))
                                   (apply take! args))]
          (let [r (apply run-cli "start" id "--wait" "--timeout" "0" alice)]
            (is (= 3 (:exit r)))
            (is (str/includes? (:err r) "resources changed"))))
        (is (nil? (phase root id)))
        (is (empty? (:queue (session/read-session "alice"))))
        (is (empty? (tu/queue-files (fs/path root "locks"))))
        (is (= (if held? ["staging-1"] []) (locks root)))
        (when-not held?
          (is (zero? (:exit (apply run-cli "start" id alice))))
          (is (= ["staging-1" "staging-2"] (locks root))))))))

(deftest claim-start
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          a (add! root "a" "--resources" "staging-1")
          b (add! root "b" "--resources" "staging-2")]
      (run-cli "lock" "take" "staging-1" "--root" root "--by" "other-1")
      (testing "no ID: an item whose resources are held is given back, the next one is taken"
        (let [r (run-cli "claim" "--start" "--root" root "--by" "s-1")]
          (is (zero? (:exit r)) (:err r))
          (is (str/includes? (:out r) (str b ".md")))
          (is (str/includes? (:err r) (str "skip " a ": staging-1")))
          (is (fs/exists? (fs/path root "open" (str a ".md"))) "given back")
          (is (not (str/includes? (item-text root a) "Claimed:")))
          (is (= "working" (phase root b)))))
      (testing "ID, held, no --wait: exit 2 and given back"
        (let [r (run-cli "claim" a "--start" "--root" root "--by" "s-2")]
          (is (= 2 (:exit r)))
          (is (fs/exists? (fs/path root "open" (str a ".md"))))))
      (is (= 1 (:exit (run-cli "claim" "--start" "--wait" "--root" root "--by" "s-2"))) "--wait needs an ID")
      (is (= 2 (:exit (run-cli "claim" "--start" "--root" root "--by" "s-2"))) "nothing ready and free"))))

(deftest claim-start-with-items
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          claim #(run-cli "claim" "--start" "--items" % "--root" root "--by" "alice-1")]
      (add! root "outside")
      (add! root "held" "--resources" "staging-1")
      (add! root "free")
      (run-cli "lock" "take" "staging-1" "--root" root "--by" "other-1")
      (let [r (claim "T2")]
        (is (= 2 (:exit r)))
        (is (str/includes? (:err r) "T2: staging-1")))
      (is (str/includes? (:out (claim "T2-T3")) "T3.md"))
      (is (fs/exists? (fs/path root "open" "T2.md"))))))

(deftest stale-claim-start-leaves-new-claim-alone
  (tu/with-isolated-config
    (doseq [resource-stays-held? [true false]]
      (testing (if resource-stays-held? "rollback" "phase write after taking the resource")
        (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              id (add! root "a" "--resources" "staging-1")
              alice ["--root" root "--by" "alice"]
              holder ["--root" root "--by" "other-1"]
              take! lock/take!
              reclaimed (atom nil)]
          (is (zero? (:exit (apply run-cli "lock" "take" "staging-1" holder))))
          (with-redefs [u/stamp-str (constantly "2026-12-11 10:00")
                        lock/take! (fn [& args]
                                     ;; The original claim is on disk, but its resource result
                                     ;; has yet to be determined.
                                     (is (zero? (:exit (apply run-cli "release" id alice))))
                                     (is (zero? (:exit (apply run-cli "claim" id alice))))
                                     (reset! reclaimed (item-text root id))
                                     (when-not resource-stays-held?
                                       (is (zero? (:exit (apply run-cli "lock" "release" "staging-1" holder)))))
                                     (apply take! args))]
            (let [r (apply run-cli "claim" id "--start" alice)]
              (is (= 3 (:exit r)) (:err r))
              (is (str/includes? (:err r) "is no longer held by this claim"))))
          (is (fs/exists? (fs/path root "in-progress" (str id ".md"))))
          (is (= @reclaimed (item-text root id)))
          (is (= (if resource-stays-held? ["staging-1"] []) (locks root))))))))

(deftest stale-claim-start-keeps-replacement-lock
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          id (add! root "a" "--resources" "staging-1")
          alice ["--root" root "--by" "alice"]
          take! lock/take!
          paused? (atom false)
          replacement (atom nil)]
      (with-redefs [u/stamp-str (constantly "2026-12-11 10:00")
                    lock/take! (fn [& args]
                                 (let [r (apply take! args)]
                                   ;; Pause the first attempt once it holds staging-1, before its
                                   ;; working phase: the item is released and started again by
                                   ;; the same session, which takes staging-1 anew.
                                   (when (compare-and-set! paused? false true)
                                     (is (zero? (:exit (apply run-cli "release" id alice))))
                                     (let [r2 (apply run-cli "claim" id "--start" alice)]
                                       (is (zero? (:exit r2)) (:err r2)))
                                     (reset! replacement (slurp (str (fs/path root "locks" "staging-1")))))
                                   r))]
        (let [r (apply run-cli "claim" id "--start" alice)]
          (is (= 3 (:exit r)) (:err r))
          (is (str/includes? (:err r) "is no longer held by this claim"))))
      (is (fs/exists? (fs/path root "in-progress" (str id ".md"))))
      (is (= "working" (phase root id)))
      (is (= ["staging-1"] (locks root)) "the replacement's lock stays")
      (is (= @replacement (slurp (str (fs/path root "locks" "staging-1"))))))))

(deftest claim-start-error-gives-back-item
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          id (add! root "a" "--resources" "staging-1,staging-2")]
      (run-cli "lock" "take" "staging-1" "--root" root "--by" "s-1")
      (let [r (run-cli "claim" id "--start" "--wait" "--root" root "--by" "s-1")]
        (is (= 1 (:exit r)))
        (is (str/includes? (:err r) "you hold staging-1 but not staging-2"))
        (is (fs/exists? (fs/path root "open" (str id ".md"))))
        (is (not (str/includes? (item-text root id) "Claimed:")))
        (is (= ["staging-1"] (locks root)))))))

(deftest ask-notify-grant
  (tu/with-isolated-config
    (let [out (str (fs/path (tu/temp-dir) "notes.txt"))
          ;; A notifier that works on every platform: bb appends its last argument to a file.
          notify ["bb" "-e" (str "(spit " (pr-str out) " (str (last *command-line-args*) \"\\n\") :append true)")]
          root (tu/make-ws {:config {:notify-cmd notify}})
          a (add! root "Fix login")
          s1 ["--by" "s-1"]]
      (run-cli "claim" "--root" root a "--by" "s-1")
      (is (= 1 (:exit (apply run-cli "ask" "--root" root a s1))) "--note is required")
      (is (zero? (:exit (apply run-cli "ask" "--root" root a "--note" "2 questions" s1))))
      (is (= "asking" (phase root a)))
      (is (str/includes? (:out (run-cli "status" "--root" root "--section" "needs-you")) "2 questions"))
      (is (tu/wait-until 10000 #(and (fs/exists? out) (str/includes? (slurp out) "T1 asking: Fix login: 2 questions")))
          "notify-cmd ran with the message as its last argument")
      (testing "a broken notify-cmd is one warning, not a failure"
        (spit (str (fs/path root "config.edn"))
              (str/replace (slurp (str (fs/path root "config.edn"))) #":notify-cmd \[[^\]]*\]" ":notify-cmd [\"no-such-notifier-xyz\"]"))
        (let [r (apply run-cli "await-approval" "--root" root a "--note" "push ready" s1)]
          (is (zero? (:exit r)))
          (is (str/includes? (:err r) "warning: notify-cmd failed"))
          (is (= "approval" (phase root a)))))
      (testing "grant"
        (is (= 1 (:exit (apply run-cli "grant" "--root" root a "merge" s1))) "not grantable")
        (is (= 1 (:exit (apply run-cli "grant" "--root" root a "frobnicate" s1))) "unknown gate")
        (is (= 1 (:exit (apply run-cli "grant" "--root" root a s1))) "no gates")
        (is (= 1 (:exit (apply run-cli "grant" "--root" root a "none,commit" s1))) "none goes alone")
        (is (zero? (:exit (apply run-cli "grant" "--root" root a "none" "--note" "ask me each time" s1))))
        (is (re-find #"Granted:\*\* none \(\d{4}-\d{2}-\d{2}: ask me each time\)" (item-text root a)))
        (is (zero? (:exit (apply run-cli "release" "--root" root a s1))))
        (is (zero? (:exit (apply run-cli "claim" "--root" root a s1))))
        (is (zero? (:exit (apply run-cli "grant" "--root" root a "commit,push" "--note" "alice in chat" s1))))
        (is (zero? (:exit (apply run-cli "grant" "--root" root a "deploy" s1))))
        (is (re-find #"Granted:\*\* commit, push \(\d{4}-\d{2}-\d{2}: alice in chat\); deploy \(\d{4}-\d{2}-\d{2}\)"
                     (item-text root a)))
        (is (zero? (:exit (apply run-cli "release" "--root" root a s1))))
        (is (not (str/includes? (item-text root a) "Granted:")) "a grant ends with the claim")))))

(deftest answer
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          a (add! root "Fix login")
          s1 ["--by" "s-1"]
          f (str (fs/path (tu/temp-dir) "answers.md"))
          stamp #"\*\*Answers:\*\* \(\d{4}-\d{2}-\d{2} \d{2}:\d{2}\)"]
      (run-cli "claim" "--root" root a "--by" "s-1")
      (let [before (item-text root a)]
        (is (= 3 (:exit (run-cli "answer" "--root" root a "--text" "yes" "--by" "s-2"))) "another session")
        (is (= 1 (:exit (apply run-cli "answer" "--root" root a "--text" "  \n" s1))) "empty text")
        (is (= 1 (:exit (apply run-cli "answer" "--root" root a s1))) "no text")
        (is (= 1 (:exit (apply run-cli "answer" "--root" root a "--text" "x" "--text-file" f s1))) "both")
        (is (= before (item-text root a)) "a refused call changes nothing")
        (let [r (apply run-cli "answer" "--root" root a "--text" "Retry 3 times." s1)]
          (is (zero? (:exit r)) (:err r))
          (is (= (:out (run-cli "path" "--root" root a)) (:out r)) "prints the item's path"))
        (let [t (item-text root a)]
          (is (str/starts-with? t before) "the item is kept byte for byte")
          (is (re-find (re-pattern (str stamp "\n\nRetry 3 times\\.\n$")) (subs t (count before))))))
      (testing "a second block from a file, not merged with the first"
        (spit f "Branch: main\n\nServer: staging-1\n")
        (is (zero? (:exit (apply run-cli "answer" "--root" root a "--text-file" f s1))))
        (let [t (item-text root a)]
          (is (= 2 (count (re-seq stamp t))))
          (is (re-find (re-pattern (str "Retry 3 times\\.\n\n" stamp "\n\nBranch: main\n\nServer: staging-1\n$")) t)
              t))))))

(deftest answer-before-claim-and-while-blocked
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          a (add! root "Fix login")
          s1 ["--by" "s-1"]
          s2 ["--by" "s-2"]
          stamp "\\*\\*Answers:\\*\\* \\(\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}\\)"
          open-path (:out (run-cli "path" "--root" root a))
          r (apply run-cli "answer" "--root" root a "--text" "Use the default branch." s1)]
      (is (zero? (:exit r)) (:err r))
      (is (= open-path (:out r)))
      (is (re-find (re-pattern (str stamp "\n\nUse the default branch\\.\n$")) (item-text root a)))
      (is (zero? (:exit (apply run-cli "claim" "--root" root a s1))))
      (is (zero? (:exit (apply run-cli "block" "--root" root a "--reason" "Waiting for a server" s1))))
      (let [blocked-path (:out (run-cli "path" "--root" root a))
            r (apply run-cli "answer" "--root" root a "--text" "Use staging-1." s2)]
        (is (zero? (:exit r)) (:err r))
        (is (= blocked-path (:out r)))
        (is (re-find (re-pattern (str "Use the default branch\\.\n\n" stamp "\n\nUse staging-1\\.\n$"))
                     (item-text root a))))
      (is (zero? (:exit (apply run-cli "drop" "--root" root a "--result" "No longer needed" s1))))
      (let [before (item-text root a)]
        (is (= 3 (:exit (apply run-cli "answer" "--root" root a "--text" "Too late." s1))))
        (is (= before (item-text root a)))))))

(deftest sessions
  (tu/with-isolated-config
    (let [cfg {:resources {:static ["staging-1" "staging-2" "staging-3"]}}
          a (tu/make-ws {:config cfg :name "me"})
          b (tu/make-ws {:prefix "OPS" :config cfg :name "infra"})
          id (:out (run-cli "session" "new" "--agent" "codex" "--root" a))]
      (is (re-matches #"codex-\d{8}-\d{4}-[0-9a-f]{4}" id))
      (is (= :live (:state (session/read-session id))))
      (is (= 1 (:exit (run-cli "session" "new" "--agent" "Bad Agent"))))
      (when-not (u/windows?)
        (testing "a read-only state folder (a sandbox) is named in plain words"
          (let [d (session/sessions-dir)]
            (fs/set-posix-file-permissions d "r-xr-xr-x")
            (try
              (let [r (run-cli "session" "new" "--agent" "codex" "--root" a)]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) (str "taskdock keeps its sessions in " (config/state-dir))))
                (is (str/includes? (:err r) "TASKDOCK_STATE_DIR"))
                (is (not (str/includes? (:err r) "Exception"))))
              (finally (fs/set-posix-file-permissions d "rwxr-xr-x"))))))
      (let [t1 (add! a "a") o1 (add! b "b")]
        (run-cli "claim" "--root" a t1 "--by" id)
        (run-cli "lock" "take" "staging-1" "--root" a "--by" id)
        (run-cli "lock" "take" "staging-2" "--root" b "--by" id)
        (run-cli "lock" "take" "staging-3" "--root" b "--by" "other-1")
        (testing "an unknown --by is recorded with agent other"
          (is (= "other" (:agent (session/read-session "other-1")))))
        (testing "an unknown --by that starts with a known agent name is recorded with that agent"
          (doseq [[by agent] [["claude-0b9d2f4e-1111-4222-8333-444455556666" "claude"]
                              ["codex-1" "codex"]
                              ["claude" "other"]
                              ["claudette-1" "other"]
                              ["-claude-1" "other"]]]
            (session/touch! by nil)
            (is (= agent (:agent (session/read-session by))) by)))
        (testing "session end without a session file is not an error"
          (let [r (run-cli "session" "end" "--by=claude-unseen" "--root" a)]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:out r) "session claude-unseen was not recorded; nothing to end"))
            (is (nil? (session/read-session "claude-unseen")))))
        (is (= #{"me" "infra"} (set (map :name (:workspaces (session/read-session id))))))
        (let [l (json/parse-string (:out (run-cli "session" "list" "--root" a "--json")) true)]
          (is (some #(= id (:id %)) l))
          (is (= [(str t1 " -")] (:items (first (filter #(= id (:id %)) l))))))
        ;; A queue entry of this session, as a background waiter would leave it.
        (fs/create-dirs (fs/path a "locks" ".queue"))
        (spit (str (fs/path a "locks" ".queue" (str "1-" id ".edn"))) (pr-str {:resources ["staging-3"] :by id}))
        (let [r (run-cli "session" "end" "--by" id "--root" a)]
          (is (zero? (:exit r)) (:err r))
          (is (str/includes? (:out r) "released: staging-1, staging-2"))
          (is (str/includes? (:out r) (str "still in progress: " t1 " (me)")))
          (is (str/includes? (:out r) "left the queue: 1")))
        (is (empty? (locks a)) "its locks in every workspace")
        (is (= ["staging-3"] (locks b)) "only its own locks")
        (is (empty? (tu/queue-files (fs/path a "locks"))))
        (is (= :ended (:state (session/read-session id))))
        (is (fs/exists? (fs/path a "in-progress" (str t1 ".md"))) "items stay where they are")
        (is (str/includes? (:out (run-cli "doctor" "--root" a)) (str "session " id " has ended but still claims " t1)))
        (is (fs/exists? (fs/path b "open" (str o1 ".md"))))
        (testing "more work under the ended id reopens the session, so its locks do not look stale"
          (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--item" t1 "--root" a "--by" id))))
          (is (= :live (:state (session/read-session id))))
          (is (not (str/includes? (:out (run-cli "lock" "list" "--root" a)) "STALE?"))))))))

(defn- git-repo!
  "A git checkout named n in dir, or nil when git is not installed."
  [dir n]
  (let [d (str (fs/path dir n))]
    (fs/create-dirs d)
    (try (when (zero? (:exit (p/shell {:out :string :err :string :continue true} "git" "init" "-q" d)))
           d)
         (catch Exception _ nil))))

(deftest repo-status-in-git
  (let [d (tu/temp-dir)
        lib (git-repo! d "lib")
        app (git-repo! d "app")
        git! (fn [dir & args]
               (apply p/shell {:out :string :err :string} "git" "-C" dir "-c" "user.name=alice"
                      "-c" "user.email=alice@example.com" "-c" "commit.gpgsign=false"
                      "-c" "protocol.file.allow=always" args))
        file! (fn [dir n text] (spit (str (fs/path dir n)) text))]
    (if-not app
      (println "skipping repo-status-in-git: git not found")
      (do
        (file! lib "a.txt" "a")
        (git! lib "add" ".")
        (git! lib "commit" "-q" "-m" "lib")
        (file! app "old name" "some text")
        (git! app "add" ".")
        (git! app "submodule" "add" "-q" lib "vendor lib")
        (git! app "commit" "-q" "-m" "app")
        (let [sub (str (fs/path app "vendor lib"))]
          (is (= {:tracked? false :untracked #{}} (repos/status app)))
          (testing "untracked files in a submodule are untracked files, not a tracked change"
            (file! sub "b.txt" "b")
            (file! app "c d.txt" "c")
            (is (= {:tracked? false :untracked #{"vendor lib/b.txt" "c d.txt"}} (repos/status app))))
          (testing "a changed tracked file in a submodule is a tracked change"
            (file! sub "a.txt" "changed")
            (is (= {:tracked? true :untracked #{"vendor lib/b.txt" "c d.txt"}} (repos/status app)))
            (git! sub "checkout" "-q" "a.txt"))
          (testing "a rename: its old path is not an entry"
            (git! app "mv" "old name" "new name")
            (is (= {:tracked? true :untracked #{"vendor lib/b.txt" "c d.txt"}} (repos/status app))))))))
  (testing "a rename from a name of only spaces does not hide the next entry"
    (is (= {:tracked? true :untracked #{"new.txt"} :submodules #{}}
           (repos/parse-status "2 R. N... 100644 100644 100644 1 1 R100 b\u0000 \u0000? new.txt\u0000"))))
  (is (= {:tracked? false :untracked #{} :submodules #{}} (repos/parse-status "")))
  (is (str/includes? (repos/new-files-reminder "app" ["d" "c" "b" "a"]) "4 new untracked files (a, b, c and 1 more)")))

(deftest release-keeps-a-lock-taken-meanwhile
  ;; While the repos are checked, the lock is broken and another session takes it. Each release
  ;; path must leave that new lock alone.
  ;; A repo lock, since only those are still held during the check. No real checkout is needed.
  (tu/with-isolated-config
    (let [repos (tu/temp-dir)
          _ (fs/create-dirs (fs/path repos "app" ".git"))
          root (tu/make-ws {:config {:resources {:git-repos-under [repos]}}})
          t1 (add! root "job" "--resources" "app")
          a (:out (run-cli "session" "new" "--agent" "codex" "--root" root))
          b (:out (run-cli "session" "new" "--agent" "codex" "--root" root))
          check repos/check
          holder #(:holder (lock/read-lock (fs/path root "locks") "app"))
          racing (fn [steal & args]
                   (let [raced? (atom false)]
                     (with-redefs [repos/check (fn [& xs]
                                                 ;; steal runs commands too: race only once.
                                                 (when (compare-and-set! raced? false true) (steal))
                                                 (apply check xs))]
                       (let [r (apply run-cli args)]
                         (is (zero? (:exit r)) (:err r))
                         (is @raced?)
                         r))))
          take-b (fn []
                   (run-cli "lock" "release" "app" "--force" "--root" root "--by" b)
                   (is (zero? (:exit (run-cli "lock" "take" "app" "--root" root "--by" b)))))]
      (testing "release of an item that another session starts meanwhile"
        (run-cli "claim" "--root" root t1 "--by" a)
        (is (zero? (:exit (run-cli "start" "--root" root t1 "--by" a))))
        (racing (fn []
                  (run-cli "session" "end" "--root" root "--by" a)
                  (run-cli "claim" "--root" root t1 "--by" b)
                  (is (zero? (:exit (run-cli "start" "--root" root t1 "--by" b)))))
                "release" "--root" root t1 "--by" a)
        (is (= b (holder)))
        (run-cli "release" "--root" root t1 "--by" b)
        (is (nil? (holder))))
      (testing "lock release"
        (run-cli "lock" "take" "app" "--root" root "--by" a)
        (is (str/includes? (:out (racing take-b "lock" "release" "app" "--root" root "--by" a))
                           "not held: app"))
        (is (= b (holder)))
        (run-cli "lock" "release" "app" "--root" root "--by" b))
      (testing "session end"
        (run-cli "lock" "take" "app" "--root" root "--by" a)
        (racing take-b "session" "end" "--root" root "--by" a)
        (is (= b (holder)))))))

(deftest a-failing-repo-check-leaves-no-locks
  (tu/with-isolated-config
    (let [repos (tu/temp-dir)
          _ (fs/create-dirs (fs/path repos "app" ".git"))
          root (tu/make-ws {:config {:resources {:static ["staging-1"] :git-repos-under [repos]}}})
          shared (str (fs/path root "locks" "resources.edn"))
          by ["--root" root "--by" "s-1"]
          run (fn [& args] (apply run-cli (concat args by)))
          started! (fn []
                     (let [id (add! root "job" "--resources" "app,staging-1")]
                       (is (zero? (:exit (run "claim" id "--start"))))
                       (is (= ["app" "staging-1"] (locks root)))
                       id))]
      (testing "a resources.edn that breaks while start waits: it still starts, and done frees all"
        (let [id (add! root "job" "--resources" "app,staging-1")
              take! lock/take!
              r (with-redefs [lock/take! (fn [& args]
                                           (let [r (apply take! args)]
                                             (spit shared "{:static [")
                                             r))]
                  (run "claim" id "--start" "--wait"))]
          (is (zero? (:exit r)) (:err r))
          (is (str/includes? (:out r) "locked: app, staging-1"))
          (is (= "working" (phase root id)))
          (let [r (run "done" id "--result" "ok")]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:out r) "released: app, staging-1")))
          (is (empty? (locks root)))
          (fs/delete shared)))
      (testing "lock release with a broken resources.edn"
        (run "lock" "take" "app,staging-1")
        (spit shared "{:static [")
        (is (zero? (:exit (run "lock" "release" "--all"))))
        (is (empty? (locks root)))
        (fs/delete shared))
      (testing "other locks are freed before the check, repo locks also when it throws"
        (doseq [end [#(run "done" % "--result" "ok")
                     (fn [_] (run "lock" "release" "--all"))
                     (fn [id] (run "done" id "--result" "ok")
                       (run "lock" "take" "app,staging-1")
                       (run "session" "end"))]]
          (let [id (started!)
                during (atom nil)]
            (with-redefs [repos/check (fn [& _]
                                        (reset! during (locks root))
                                        (throw (ex-info "broken" {})))]
              (let [r (end id)]
                (is (zero? (:exit r)) (:err r))
                (is (str/includes? (:out r) "released: app, staging-1"))))
            (is (= ["app"] @during))
            (is (empty? (locks root)))))))))

(deftest a-hanging-git-is-killed
  (if (fs/windows?)
    (println "skipping a-hanging-git-is-killed: needs a shell script")
    (tu/with-isolated-config
      (let [repos (tu/temp-dir)
            _ (doseq [n ["app" "lib"]] (fs/create-dirs (fs/path repos n ".git")))
            root (tu/make-ws {:config {:resources {:static ["staging-1"] :git-repos-under [repos]}}})
            pids (fs/path (tu/temp-dir) "pids")
            git (fs/path (tu/temp-dir) "git")
            id (add! root "job" "--resources" "app,lib,staging-1")
            t0 (System/nanoTime)]
        (spit (str git) (str "#!/bin/sh\necho $$ >> '" pids "'\nexec sleep 60\n"))
        (fs/set-posix-file-permissions git "rwx------")
        (binding [repos/*git* (str git)
                  repos/*git-timeout-ms* 500]
          (let [r (run-cli "claim" id "--start" "--root" root "--by" "s-1")]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:out r) "locked: app, lib, staging-1")))
          (let [r (run-cli "done" id "--result" "ok" "--root" root "--by" "s-1")]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:out r) "released: app, lib, staging-1"))
            (is (= "" (:err r)))))
        (is (< (/ (- (System/nanoTime) t0) 1e9) 30))
        (is (empty? (locks root)))
        (let [started (str/split-lines (slurp (str pids)))]
          (is (= 2 (count started)) "the repos of one command share the time limit")
          (doseq [pid started
                  :let [h (.orElse (java.lang.ProcessHandle/of (parse-long pid)) nil)]
                  :when h]
            (is (try (.get (.onExit h) 10 java.util.concurrent.TimeUnit/SECONDS) true
                     (catch java.util.concurrent.TimeoutException _ false))
                "git is killed")))))))

(deftest repo-locks-at-session-end
  (tu/with-isolated-config
    (let [repos (tu/temp-dir)
          app (git-repo! repos "App")]
      (if-not app
        (println "skipping repo-locks-at-session-end: git not found")
        (let [root (tu/make-ws {:config {:resources {:static ["staging-1"] :git-repos-under [repos]}}})
              id (:out (run-cli "session" "new" "--agent" "codex" "--root" root))
              t1 (add! root "edit app" "--resources" "app,staging-1")
              dirty! #(spit (str (fs/path app "new.txt")) "x")
              clean! #(fs/delete-if-exists (fs/path app "new.txt"))]
          (run-cli "claim" "--root" root t1 "--by" id)
          (is (zero? (:exit (run-cli "start" "--root" root t1 "--by" id))))
          (run-cli "await-approval" "--root" root t1 "--note" "commit?" "--by" id)
          (testing "session end keeps the repo lock of an in-progress item, frees the rest"
            (let [r (run-cli "session" "end" "--by" id "--root" root)]
              (is (zero? (:exit r)) (:err r))
              (is (str/includes? (:out r) "released: staging-1"))
              (is (str/includes? (:out r) (str "kept: app (" t1 ", approval)")))
              (is (= "" (:err r)) "a clean repo gives no reminder"))
            (is (= ["app"] (locks root)))
            (is (= [{:name "app" :item t1 :workspace (:name (config/load-workspace root)) :phase "approval"}]
                   (:kept (json/parse-string (:out (run-cli "session" "end" "--by" id "--root" root "--json")) true)))
                "a second end keeps it too, and says so in --json"))
          (testing "views: the ended session still shows; its kept lock is not stale"
            (is (not (str/includes? (:out (run-cli "lock" "list" "--root" root)) "STALE?")))
            (is (not (str/includes? (:out (run-cli "doctor" "--root" root)) "lock app is held by")))
            (let [line (first (filter #(str/starts-with? % id)
                                      (str/split-lines (:out (run-cli "session" "list" "--root" root)))))]
              (is (and line (str/includes? line "locks: app") (str/includes? line "ended")) line)))
          (testing "a later start by the same session finds the lock already held"
            (let [r (run-cli "start" "--root" root t1 "--by" id)]
              (is (zero? (:exit r)) (:err r))
              (is (str/includes? (:out r) "locked: staging-1"))
              (is (not (str/includes? (:out r) "app")))))
          (testing "done frees the kept lock, with a reminder for a dirty repo"
            (dirty!)
            (let [r (run-cli "done" "--root" root t1 "--result" "ok" "--by" id)]
              (is (zero? (:exit r)) (:err r))
              (is (str/includes? (:out r) "released: app, staging-1"))
              (is (= (repos/new-files-reminder "app" ["new.txt"]) (:err r))))
            (is (empty? (locks root))))
          (testing "untracked files from before the take give no reminder"
            (run-cli "lock" "take" "app" "--root" root "--by" id)
            (is (= "" (:err (run-cli "lock" "release" "app" "--root" root "--by" id))))
            (run-cli "lock" "take" "app" "--root" root "--by" id)
            (is (= "" (:err (run-cli "session" "end" "--by" id "--root" root)))))
          (testing "a new file in an old untracked folder does"
            (fs/create-dirs (fs/path app "tmp"))
            (spit (str (fs/path app "tmp" "old.txt")) "x")
            (run-cli "lock" "take" "app" "--root" root "--by" id)
            (spit (str (fs/path app "tmp" "my file.txt")) "x")
            (let [r (run-cli "session" "end" "--by" id "--root" root)]
              (is (str/includes? (:out r) "released: app") "a lock taken without an item is not kept")
              (is (= (repos/new-files-reminder "app" ["tmp/my file.txt"]) (:err r)))))
          (testing "without a snapshot of this take, only a count"
            (run-cli "lock" "take" "app" "--root" root "--by" id)
            (let [snap (repos/snapshot-path (fs/path root "locks") "app")]
              (spit (str snap) (pr-str {:take "another" :untracked []})))
            (is (= "app: 3 untracked files; not known if new since the lock was taken"
                   (:err (run-cli "lock" "release" "app" "--root" root "--by" id)))))
          (testing "changed tracked files always do, also when changed before the take"
            (p/shell {:out :string :err :string} "git" "-C" app "add" "new.txt")
            (run-cli "lock" "take" "app" "--root" root "--by" id)
            (is (= (repos/reminder "app") (:err (run-cli "lock" "release" "app" "--root" root "--by" id))))
            (p/shell {:out :string :err :string} "git" "-C" app "rm" "-q" "--cached" "new.txt"))
          (clean!)
          (testing "no reminder and no error when git is not found"
            (dirty!)
            (let [t2 (add! root "again" "--resources" "app")]
              (run-cli "claim" "--root" root t2 "--by" id)
              (run-cli "start" "--root" root t2 "--by" id)
              (binding [repos/*git* "taskdock-test-no-such-git"]
                (let [r (run-cli "done" "--root" root t2 "--result" "ok" "--by" id)]
                  (is (zero? (:exit r)))
                  (is (str/includes? (:out r) "released: app"))
                  (is (= "" (:err r))))))))))))

(deftest several-workspaces
  (tu/with-isolated-config
    (let [me (tu/make-ws {:name "me"})
          infra (tu/make-ws {:prefix "OPS" :name "infra"})
          o1 (add! infra "infra job")
          t1 (add! me "waits on infra" "--waits-on" o1)
          _ (add! me "free")]
      (testing "--workspace and ids that pick their workspace"
        (is (= "OPS1" (first (str/split (:out (run-cli "list" "--workspace" "infra")) #"\s+"))))
        (is (str/includes? (:out (run-cli "show" "OPS1" "--root" me)) "### OPS1 - infra job"))
        (is (str/includes? (:out (run-cli "path" "ops1")) (str (fs/path "open" "OPS1.md"))))
        (is (= 1 (:exit (run-cli "show" "XYZ1" "--root" me))) "an unknown prefix stays here: no such item"))
      (testing "a cross-workspace wait holds the item back until the other item is done"
        (is (str/includes? (:out (run-cli "list" "--root" me)) "[waits on OPS1]"))
        (is (zero? (:exit (run-cli "claim" t1 "--root" me "--by" "s-1"))))
        (is (= 2 (:exit (run-cli "start" t1 "--root" me "--by" "s-1"))))
        (run-cli "done" o1 "--result" "ok" "--root" me "--by" "s-1")
        (is (zero? (:exit (run-cli "start" t1 "--root" me "--by" "s-1")))))
      (testing "--all-workspaces"
        (let [l (json/parse-string (:out (run-cli "list" "--all-workspaces" "--root" me "--all" "--json")) true)]
          (is (= #{"me" "infra"} (set (map :workspace l)))))
        (is (re-find #"(?m)^infra\s+OPS1\s+done" (:out (run-cli "list" "--all-workspaces" "--all"))))
        (let [st (:out (run-cli "status" "--all-workspaces"))]
          (is (str/includes? st "== me"))
          (is (str/includes? st "== infra")))
        (add! infra "second")
        (is (= ["T2" "OPS2"] (map #(second (str/split % #"\s+")) (str/split-lines (:out (run-cli "next" "-n" "5" "--all-workspaces"))))))
        (is (zero? (:exit (run-cli "doctor" "--all-workspaces"))) (:out (run-cli "doctor" "--all-workspaces"))))
      (testing "doctor: a wait on an unknown workspace"
        (let [f (str (fs/path me "open" (str (add! me "bad wait" "--waits-on" "T2") ".md")))]
          (spit f (str/replace (slurp f) "Waits on:** T2" "Waits on:** ZZ9")))
        (is (str/includes? (:out (run-cli "doctor" "--root" me)) "waits on ZZ9, in an unknown workspace"))))))

(deftest lock-views-over-workspaces
  (tu/with-isolated-config
    (let [shared (str (fs/path (tu/temp-dir) "locks"))
          me (tu/make-ws {:name "me" :config {:locks-dir shared :resources {:static ["staging-1"]}}})
          _infra (tu/make-ws {:prefix "OPS" :name "infra" :config {:locks-dir shared :resources {:static ["vpn"]}}})
          solo (tu/make-ws {:prefix "S" :name "solo" :config {:resources {:static ["printer"]}}})]
      (run-cli "lock" "take" "staging-1" "--root" me "--by" "s-1" "--why" "deploy")
      (run-cli "lock" "take" "printer" "--root" solo "--by" "s-2")
      (testing "without the flag: this workspace's folder only"
        (is (not (str/includes? (:out (run-cli "lock" "list" "--root" solo)) "staging-1")))
        (is (not (str/includes? (:out (run-cli "resources" "--root" me)) "printer"))))
      (testing "lock list: one block per locks folder, a shared lock once"
        (let [out (:out (run-cli "lock" "list" "--all-workspaces" "--root" me))]
          (is (str/includes? out (str "== me, infra (" shared ")")) out)
          (is (str/includes? out "== solo (") out)
          (is (= 1 (count (re-seq #"(?m)^staging-1\s" out))) out)
          (is (re-find #"(?m)^printer\s" out) out))
        (let [d (json/parse-string (:out (run-cli "lock" "list" "--all-workspaces" "--root" me "--json")) true)]
          (is (= ["staging-1" "printer"] (map :name d)))
          (is (= shared (:locks-dir (first d))))))
      (testing "resources: the resources of every workspace that shares the folder"
        (let [out (:out (run-cli "resources" "--all-workspaces" "--root" me))]
          (is (= 1 (count (re-seq #"(?m)^staging-1\s+held" out))) out)
          (is (re-find #"(?m)^vpn\s+free" out) out)
          (is (re-find #"(?m)^printer\s+held" out) out)
          (is (< (str/index-of out "vpn") (str/index-of out "== solo")) out))))))

(deftest move-between-workspaces
  (tu/with-isolated-config
    (let [me (tu/make-ws {:name "me" :config {:resources {:static ["staging-1"]}}})
          infra (tu/make-ws {:prefix "OPS" :name "infra"})
          a (add! me "movable" "--needs" "nothing")
          b (add! me "waits on movable" "--waits-on" a)
          c (add! me "needs a resource" "--resources" "staging-1")]
      (let [r (run-cli "move" "draft" a "--to" "infra" "--root" me)
            j (run-cli "move" "draft" a "--to" "infra" "--root" me "--json")]
        (is (zero? (:exit r)))
        (is (str/includes? (:out r) "draft only"))
        (is (str/includes? (:out r) (str "taskdock move " a " --to infra")))
        (is (zero? (:exit j)))
        (is (str/includes? (:out j) "\"draft\":true"))
        (is (fs/exists? (fs/path me "open" "T1.md")) "a draft writes nothing")
        (is (empty? (fs/list-dir (fs/path infra "open"))) "a draft writes nothing in the target"))
      (is (= 1 (:exit (run-cli "move" "draft" c "--to" "infra" "--root" me))) "the draft checks resources too")
      (is (= 1 (:exit (run-cli "move" c "--to" "infra" "--root" me))) "unknown resource in the target")
      (is (= 1 (:exit (run-cli "move" a "--to" "nowhere" "--root" me))))
      (let [r (run-cli "move" a "--to" "infra" "--apply" "--root" me)]
        (is (= 1 (:exit r)) "--apply is gone")
        (is (str/includes? (:err r) "unknown flag: --apply"))
        (is (fs/exists? (fs/path me "open" "T1.md")) "a refused move writes nothing"))
      (let [r (run-cli "move" a "--to" "infra" "--root" me)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (:out r) "T1 -> OPS1 (infra)")))
      (let [new (slurp (str (fs/path infra "open" "OPS1.md")))
            old-path (:out (run-cli "path" "T1" "--root" me))]
        (is (str/starts-with? new "### OPS1 - movable"))
        (is (not (re-find #"(?m)^State:" new)))
        (is (not (re-find #"(?m)^State:" (slurp old-path))))
        (is (str/includes? new "Moved from:** T1"))
        (is (str/includes? new "Needs from the user:** nothing"))
        (is (str/includes? old-path "dropped"))
        (is (str/includes? (slurp old-path) "Moved to:** OPS1"))
        (is (str/includes? (slurp old-path) "moved to OPS1")))
      (testing "waits follow the move"
        (is (str/includes? (:out (run-cli "list" "--root" me)) "[waits on OPS1]"))
        (run-cli "done" "OPS1" "--result" "ok" "--root" me)
        (is (not (str/includes? (:out (run-cli "list" "--root" me)) "[waits on")))
        (is (zero? (:exit (run-cli "claim" b "--root" me "--by" "s-1")))))
      (testing "an in-progress item does not move"
        (is (= 3 (:exit (run-cli "move" b "--to" "infra" "--root" me))))))))

(deftest agent-docs-and-agents-md
  (tu/with-isolated-config
    (let [root (tu/make-ws {:name "me"})
          md (slurp (str (fs/path root "AGENTS.md")))]
      (doseq [a ["Claude Code" "Codex CLI" "GitHub Copilot CLI" "opencode" "Antigravity CLI"]]
        (is (str/includes? md (str "| " a " |")) a))
      (is (str/includes? md "CLAUDE_CODE_SESSION_ID"))
      (is (str/includes? md "Unattended workers"))
      (is (str/includes? md "`READY` or `BLOCKED`"))
      (is (str/includes? md "--timeout 4m"))
      (is (= "@AGENTS.md" (str/trim (slurp (str (fs/path root "CLAUDE.md"))))))
      (is (fs/exists? (fs/path root ".github" "copilot-instructions.md")))
      (doseq [g ["commit" "push" "open-mr" "merge" "move-item" "approve-mr" "force-push" "secrets"]]
        (is (str/includes? md (str "`" g "`")) g))
      (let [r (run-cli "agent" "docs" "codex")]
        (is (zero? (:exit r)))
        (is (str/includes? (:out r) "~/.codex/AGENTS.md"))
        (is (str/includes? (:out r) "use the assigned identity"))
        (is (str/includes? (:out r) (str "- me: " root)))
        (is (str/includes? (:out r) "Also read RULES.md in that workspace if it exists."))
        (is (str/includes? (:out r) "--timeout 4m"))
        (is (str/includes? (:out r) "writable_roots = [\"~/.local/state/taskdock\"]")))
      (is (str/includes? md "stop and tell the user. Never work around it."))
      (let [guide (:out (run-cli "guide" "agents" "--root" root))]
        (is (str/includes? guide "Codex CLI: In the workspace-write sandbox"))
        (is (str/includes? guide "Antigravity CLI: In the terminal sandbox"))
        (is (str/includes? guide "run_in_background"))
        (is (str/includes? guide "background: true")))
      (let [r (run-cli "agent" "docs" "antigravity")]
        (is (zero? (:exit r)))
        (is (str/includes? (:out r) "~/.gemini/AGENTS.md"))
        (is (str/includes? (:out r) "~/.gemini/antigravity-cli/settings.json"))
        (is (str/includes? (:out r) "--timeout 4m")))
      (is (re-matches #"antigravity-\d{8}-\d{4}-[0-9a-f]{4}"
                      (str/trim (:out (run-cli "session" "new" "--agent" "antigravity")))))
      (is (str/includes? (:out (run-cli "agent" "docs" "claude")) "run_in_background")))))

(deftest resources-count-waiters
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          q (fs/path root "locks" ".queue")]
      (run-cli "lock" "take" "staging-1" "--root" root "--by" "h-1")
      (fs/create-dirs q)
      ;; A live waiter (this process) and a stale one (a pid that is not running).
      (spit (str (fs/path q "1-w-1.edn")) (pr-str {:resources ["staging-1"] :by "w-1" :host (u/hostname) :pid (u/pid)
                                                   :pid-ns (u/pid-namespace)}))
      (spit (str (fs/path q "2-w-2.edn")) (pr-str {:resources ["staging-1"] :by "w-2" :host (u/hostname) :pid 999999999
                                                   :pid-ns (u/pid-namespace)}))
      (is (str/includes? (:out (run-cli "doctor" "--root" root)) "stale queue entry"))
      (is (re-find #"staging-1\s+held.*1 waiting" (:out (run-cli "resources" "--root" root))))
      (is (= ["1-w-1.edn"] (tu/queue-files (fs/path root "locks"))) "the stale entry is gone")
      (testing "a taker without --wait yields to an older waiter too"
        (run-cli "lock" "release" "staging-1" "--root" root "--by" "h-1")
        (let [r (run-cli "lock" "take" "staging-1" "--root" root "--by" "h-2")]
          (is (= 2 (:exit r)))
          (is (str/includes? (:err r) "queued behind w-1")))))))

(deftest lock-waiters-shown
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})]
      (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "alice-1" "--why" "deploy"))))
      ;; A queue entry as a waiting `start T5 --wait` leaves it (no pid: never judged stale).
      (fs/create-dirs (fs/path root "locks" ".queue"))
      (spit (str (fs/path root "locks" ".queue" (str (System/currentTimeMillis) "-bob-1.edn")))
            (pr-str {:resources ["staging-1"] :by "bob-1" :item "T5"}))
      (doseq [args [["lock" "list"] ["status" "--section" "locks"]]]
        (let [out (:out (apply run-cli (concat args ["--root" root])))
              lines (str/split-lines out)
              i (first (keep-indexed #(when (str/includes? %2 "staging-1") %1) lines))]
          (is (re-find #"^\s+waiting: T5 bob-1 \(since \d\d:\d\d\)$" (nth lines (inc i) "")) out)))
      (is (= ["waiting: T5 bob-1"]
             (map #(str/replace % #" \(since.*" "")
                  (:waiters (first (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))))))))

(defn- write-entry!
  "A queue entry for staging-1 by w-<n> on this host with a pid that is not running here."
  [q n body]
  (spit (str (fs/path q (str n "-w-" n ".edn")))
        (pr-str (merge {:resources ["staging-1"] :by (str "w-" n) :host (u/hostname) :pid 999999999} body))))

(deftest queue-pids-judged-only-in-own-namespace
  ;; TD54: two sandboxes on one host share a hostname but not their pids. A scan from one must
  ;; not delete a live waiter of the other because its pid means nothing here.
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          ld (fs/path root "locks")
          q (fs/path ld ".queue")]
      (fs/create-dirs q)
      (testing "Linux: another namespace and old entries without one are kept; ours are judged"
        (with-redefs [u/linux? (constantly true)
                      u/pid-namespace (constantly "pid:[4026531836]")]
          (write-entry! q 1 {:pid-ns "pid:[4026532999]"})
          (write-entry! q 2 {})
          (write-entry! q 3 {:pid-ns "pid:[4026531836]"})
          (is (= ["w-1" "w-2"] (mapv :by (queue/live-entries! ld))))
          (is (= ["1-w-1.edn" "2-w-2.edn"] (tu/queue-files ld)) "only the dead entry of our namespace is gone")
          (let [out (:out (run-cli "doctor" "--fix" "--root" root))]
            (is (not (str/includes? out "stale queue entry")) out)
            (is (= 2 (count (re-seq #"queue entry from another PID namespace" out))) out))
          (is (= ["1-w-1.edn" "2-w-2.edn"] (tu/queue-files ld)) "doctor --fix keeps them too")))
      (testing "Linux without a readable namespace: no pid is judged"
        (with-redefs [u/linux? (constantly true) u/pid-namespace (constantly nil)]
          (is (= ["w-1" "w-2"] (mapv :by (queue/live-entries! ld))))))
      (testing "macOS and Windows: no namespaces, the host is enough"
        (with-redefs [u/linux? (constantly false) u/pid-namespace (constantly nil)]
          (is (empty? (queue/live-entries! ld)))
          (is (empty? (tu/queue-files ld)))))
      (testing "a live entry of another namespace is not replaced by enqueue!"
        (with-redefs [u/linux? (constantly true) u/pid-namespace (constantly "pid:[4026531836]")]
          (spit (str (fs/path q "4-w-9.edn"))
                (pr-str {:resources ["staging-1"] :by "w-9" :host (u/hostname) :pid 999999999
                         :pid-ns "pid:[4026532999]"}))
          (let [r (try (queue/enqueue! ld 4 "w-9" {:resources ["staging-1"]}) (catch Exception ex ex))]
            (is (instance? Exception r))
            (is (str/includes? (ex-message r) "already waits"))))))))
