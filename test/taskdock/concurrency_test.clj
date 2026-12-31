(ns taskdock.concurrency-test
  "Races between real bb processes, not threads."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.fsx :as fsx]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]))

(defn- env [] {"TASKDOCK_CONFIG_DIR" (tu/temp-dir) "TASKDOCK_STATE_DIR" (tu/temp-dir)})

(deftest twenty-claimers-five-items
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          _ (dotimes [i 5] (add! root (str "item " i)))
          e (env)
          procs (mapv #(tu/spawn e "claim" "--root" root "--by" (str "agent-" %)) (range 20))
          rs (mapv tu/result procs)
          wins (filter #(zero? (:exit %)) rs)]
      (is (= 5 (count wins)))
      (is (= 5 (count (distinct (map :out wins)))) "each item claimed exactly once")
      (is (every? #(= 2 (:exit %)) (remove #(zero? (:exit %)) rs)) "losers: nothing ready")
      (is (= 5 (count (fs/list-dir (fs/path root "in-progress")))))
      (is (empty? (fs/list-dir (fs/path root "open"))))
      (doseq [f (fs/list-dir (fs/path root "in-progress"))]
        (is (= 1 (count (re-seq #"\*\*Claimed:\*\*" (slurp (str f))))))))))

(deftest claim-cannot-move-an-item-during-edit
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "Before")
          claim ["claim" "--root" root id "--by" "alice"]
          write! fsx/atomic-write!]
      ;; Try the claim at the last possible moment before the edit replaces the file.
      (with-redefs [fsx/atomic-write!
                    (fn [path text]
                      (let [r (tu/result (apply tu/spawn (env) claim))]
                        (is (= 3 (:exit r)) (pr-str r))
                        (is (str/includes? (:err r) "is being changed")))
                      (write! path text))]
        (let [r (with-in-str "Updated prompt" (run-cli "edit" "--root" root id "--title" "After" "--prompt-file" "-"))]
          (is (zero? (:exit r)) (:err r))))
      (is (zero? (:exit (apply run-cli claim))) "retry after the edit can claim the item")
      (is (empty? (fs/list-dir (fs/path root "open"))))
      (let [text (str/trimr (slurp (:out (run-cli "path" "--root" root id))))]
        (is (str/starts-with? text (str "### " id " - After")))
        (is (str/ends-with? text "> Updated prompt"))))))

(deftest ten-lockers-one-name
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          e (env)
          rs (mapv tu/result (mapv #(tu/spawn e "lock" "take" "staging-1" "--root" root "--by" (str "agent-" %)) (range 10)))]
      (is (= 1 (count (filter #(zero? (:exit %)) rs))))
      (is (= 9 (count (filter #(= 2 (:exit %)) rs))))
      (is (= ["staging-1"] (lock/lock-names (fs/path root "locks")))))))

(deftest waiter-wakes-and-holds
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          e (env)]
      (is (zero? (:exit (run-cli "lock" "take" "staging-2" "--root" root "--by" "holder-1"))))
      (let [p (tu/spawn e "lock" "take" "staging-1" "staging-2" "--root" root "--by" "waiter-1" "--wait")]
        ;; Wait until the waiter says it waits, then release.
        (loop [i 0] (when (and (< i 100) (not (str/includes? (slurp (str (fs/path root "locks" "staging-2"))) "holder-1")))
                      (Thread/sleep 50) (recur (inc i))))
        ;; Give the waiter time to arm its watch, so the release below tests the event path.
        ;; A release before that is caught by the recheck instead, and then the time measured
        ;; is the watcher's startup: PowerShell alone takes 3-5 s to start on Windows.
        (Thread/sleep (if (str/starts-with? (str/lower-case (System/getProperty "os.name")) "windows")
                        7000 1500))
        (is (not (fs/exists? (fs/path root "locks" "staging-1"))) "no partial hold while waiting")
        (let [t0 (System/currentTimeMillis)]
          (run-cli "lock" "release" "staging-2" "--root" root "--by" "holder-1")
          (let [r (deref p 10000 nil)
                ms (- (System/currentTimeMillis) t0)
                limit (if (str/includes? (str/lower-case (System/getProperty "os.name")) "mac") 5000 2000)]
            (is (some? r))
            (is (zero? (:exit r)) (:err r))
            (is (< ms limit) (str "woke after " ms " ms"))
            (is (str/includes? (:err r) "waiting for staging-2:"))
            (is (re-find #"(?m)^waited \d+s for staging-1, staging-2$" (:err r)) "how long it took")
            (is (= ["staging-1" "staging-2"] (lock/lock-names (fs/path root "locks"))))
            (is (= "waiter-1" (:holder (lock/read-lock (fs/path root "locks") "staging-2"))))))))))

(deftest timeout-exits-2
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})]
      (run-cli "lock" "take" "staging-1" "--root" root "--by" "holder-1")
      (let [t0 (System/currentTimeMillis)
            r (tu/result (tu/spawn (env) "lock" "take" "staging-1" "--root" root "--by" "w-1" "--wait" "--timeout" "2s"))]
        (is (= 2 (:exit r)))
        (is (< (- (System/currentTimeMillis) t0) 8000))
        (is (= "holder-1" (:holder (lock/read-lock (fs/path root "locks") "staging-1"))))
        (is (empty? (tu/queue-files (fs/path root "locks"))) "no queue entry left behind")))))

(deftest shared-locks-folder
  (tu/with-isolated-config
    (let [shared (str (fs/path (tu/temp-dir) "locks"))
          cfg {:locks-dir shared :resources {:static ["staging-1"]}}
          a (tu/make-ws {:config cfg})
          b (tu/make-ws {:prefix "OPS" :config cfg})]
      (is (zero? (:exit (run-cli "lock" "take" "Staging-1" "--root" a "--by" "s-1"))))
      (is (= 2 (:exit (run-cli "lock" "take" "staging-1" "--root" b "--by" "s-2"))) "one resource for both")
      (is (= "staging-1" (first (str/split (:out (run-cli "lock" "list" "--root" b)) #"\s+")))))))

;; ------------------------------------------------------------- phase 2: start and the fair queue

(defn- holder [root n] (:holder (lock/read-lock (fs/path root "locks") n)))

(defn- queued!
  "Wait until by has a queue entry in root's locks folder, then give its watcher time to arm."
  [root by]
  (is (tu/wait-until 20000 #(some (fn [f] (str/includes? f (str "-" by ".edn"))) (tu/queue-files (fs/path root "locks"))))
      (str by " queued"))
  (Thread/sleep (tu/arm-ms)))

(defn- release! [root n by] (run-cli "lock" "release" n "--root" root "--by" by))

(deftest twenty-claim-start-five-items
  (tu/with-isolated-config
    (let [names (mapv #(str "res-" %) (range 5))
          root (tu/make-ws {:config {:resources {:static names}}})
          _ (doseq [n names] (add! root (str "item " n) "--resources" n))
          rs (mapv tu/result (mapv #(tu/spawn (env) "claim" "--start" "--root" root "--by" (str "agent-" %)) (range 20)))
          wins (filter #(zero? (:exit %)) rs)]
      (is (= 5 (count wins)) (pr-str (remove #(#{0 2} (:exit %)) rs)))
      (is (every? #(= 2 (:exit %)) (remove #(zero? (:exit %)) rs)))
      (is (= 5 (count (fs/list-dir (fs/path root "in-progress")))))
      (is (= names (lock/lock-names (fs/path root "locks"))) "each item's lock, none from the losers")
      ;; Every lock is held by the session that claimed its item.
      (doseq [f (fs/list-dir (fs/path root "in-progress"))]
        (let [t (slurp (str f))
              by (second (re-find #"Claimed:\*\* ([^,]+)," t))
              res (second (re-find #"Resources:\*\* (\S+)" t))]
          (is (= by (holder root res)))
          (is (str/includes? t "Phase:** working")))))))

(deftest fair-queue-two-before-one
  ;; A waits for {x, y}, then B for {x}. x is released first: B must not take it, because A,
  ;; older and overlapping, is ahead. Then y: A gets both.
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x" "y"]}}})
          e (env)]
      (run-cli "lock" "take" "x" "y" "--root" root "--by" "h-1")
      (let [a (tu/spawn e "lock" "take" "x" "y" "--wait" "--root" root "--by" "a-1")
            _ (queued! root "a-1")
            b (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "b-1")]
        (queued! root "b-1")
        (release! root "x" "h-1")
        (Thread/sleep 1500)
        (is (nil? (holder root "x")) "B yields to A, A still needs y")
        (release! root "y" "h-1")
        (let [ra (deref a 20000 nil)]
          (is (zero? (:exit ra)) (:err ra))
          (is (= "a-1" (holder root "x")))
          (is (= "a-1" (holder root "y"))))
        (release! root "x" "a-1")
        (let [rb (deref b 20000 nil)]
          (is (zero? (:exit rb)) (:err rb))
          (is (str/includes? (:err rb) "queued behind a-1"))
          (is (= "b-1" (holder root "x"))))
        (is (empty? (tu/queue-files (fs/path root "locks"))))))))

(deftest disjoint-waiters-do-not-block
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x" "y"]}}})
          e (env)]
      (run-cli "lock" "take" "x" "--root" root "--by" "h-1")
      (let [a (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "a-1")]
        (queued! root "a-1")
        (let [rb (tu/result (tu/spawn e "lock" "take" "y" "--wait" "--timeout" "20s" "--root" root "--by" "b-1"))]
          (is (zero? (:exit rb)) (:err rb)))
        (release! root "x" "h-1")
        (is (zero? (:exit (deref a 20000 nil))))))))

(deftest killed-waiter-is-skipped
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x"]}}})
          e (env)]
      (run-cli "lock" "take" "x" "--root" root "--by" "h-1")
      (let [a (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "a-1")]
        (queued! root "a-1")
        (let [b (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "b-1")]
          (queued! root "b-1")
          ;; kill -9: no shutdown hook runs, so A's entry stays behind.
          (.destroyForcibly ^Process (:proc a))
          (.waitFor ^Process (:proc a))
          (is (some #(str/includes? % "a-1") (tu/queue-files (fs/path root "locks"))))
          (testing "a waiter queued behind it wakes on the next release and skips it"
            (release! root "x" "h-1")
            (let [rb (deref b 20000 nil)]
              (is (some? rb) "B woke on the release and skipped the dead waiter")
              (is (zero? (:exit rb)) (:err rb))
              (is (= "b-1" (holder root "x")))))
          (is (empty? (tu/queue-files (fs/path root "locks"))) "the stale entry was deleted"))))))

(deftest killed-waiter-newcomer
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x"]}}})]
      (run-cli "lock" "take" "x" "--root" root "--by" "h-1")
      (let [a (tu/spawn (env) "lock" "take" "x" "--wait" "--root" root "--by" "a-1")]
        (queued! root "a-1")
        (.destroyForcibly ^Process (:proc a))
        (.waitFor ^Process (:proc a))
        (release! root "x" "h-1")
        (let [r (run-cli "lock" "take" "x" "--root" root "--by" "c-1")]
          (is (zero? (:exit r)) (str "a newcomer is not blocked by a dead waiter: " (:err r))))
        (is (empty? (tu/queue-files (fs/path root "locks"))))))))

(deftest timeout-waiter-keeps-its-place
  ;; A times out, B queues, A runs again: A is still ahead of B.
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x"]}}})
          e (env)]
      (run-cli "lock" "take" "x" "--root" root "--by" "h-1")
      (let [r1 (tu/result (tu/spawn e "lock" "take" "x" "--wait" "--timeout" "2s" "--root" root "--by" "a-1"))]
        (is (= 2 (:exit r1)))
        (is (str/includes? (:err r1) "still waiting for x, held by h-1"))
        (is (empty? (tu/queue-files (fs/path root "locks")))))
      (let [b (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "b-1")
            _ (queued! root "b-1")
            a (tu/spawn e "lock" "take" "x" "--wait" "--root" root "--by" "a-1")]
        (queued! root "a-1")
        (let [[fa fb] (tu/queue-files (fs/path root "locks"))]
          (is (str/includes? fa "a-1") "A's entry has its first time, older than B's")
          (is (str/includes? (str fb) "b-1")))
        (release! root "x" "h-1")
        (is (zero? (:exit (deref a 20000 nil))))
        (is (= "a-1" (holder root "x")))
        (release! root "x" "a-1")
        (is (zero? (:exit (deref b 20000 nil))))))))

(deftest start-wait-phases-and-cross-workspace
  ;; Two workspaces share one locks folder. An item in one waits for a lock held for an item of
  ;; the other; its phase says so; the release in the other workspace wakes it.
  (tu/with-isolated-config
    (let [shared (str (fs/path (tu/temp-dir) "locks"))
          cfg {:locks-dir shared :resources {:static ["staging-1"]}}
          a (tu/make-ws {:config cfg :name "me"})
          b (tu/make-ws {:prefix "OPS" :config cfg :name "infra"})
          ta (add! a "uses staging" "--resources" "staging-1")
          ob (add! b "also uses staging" "--resources" "staging-1")
          e (env)]
      (run-cli "claim" ob "--start" "--root" b "--by" "s-b")
      (is (= "s-b" (:holder (lock/read-lock shared "staging-1"))))
      (run-cli "claim" ta "--root" a "--by" "s-a")
      (let [p (tu/spawn e "start" ta "--wait" "--root" a "--by" "s-a")]
        (is (tu/wait-until 20000 #(str/includes? (slurp (str (fs/path a "in-progress" (str ta ".md")))) "Phase:** waiting-locks")))
        (is (str/includes? (slurp (str (fs/path a "in-progress" (str ta ".md"))))
                           "waits for staging-1, held by s-b for OPS1"))
        (Thread/sleep (tu/arm-ms))
        (is (str/includes? (:out (run-cli "status" "--root" a)) "waits for staging-1"))
        (run-cli "done" ob "--result" "ok" "--root" b "--by" "s-b")
        (let [r (deref p 20000 nil)]
          (is (zero? (:exit r)) (:err r))
          (is (= "s-a" (:holder (lock/read-lock shared "staging-1"))))
          (is (str/includes? (slurp (str (fs/path a "in-progress" (str ta ".md")))) "Phase:** working")))))))

(deftest start-waits-for-cross-workspace-dependencies
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          ops (tu/make-ws {:prefix "OPS" :name "ops"})
          done-id (add! ops "finish elsewhere")
          drop-id (add! ops "drop elsewhere")
          item (add! root "wait for both" "--waits-on" (str done-id "," drop-id)
                     "--resources" "staging-1")
          start (fn [& args]
                  (apply tu/spawn (tu/env) "start" item "--root" root "--by" "waiter-1" args))
          path (fs/path root "in-progress" (str item ".md"))]
      (is (= 2 (:exit (run-cli "claim" "--root" root "--by" "other-1"))))
      (is (= 2 (:exit (run-cli "claim" "--root" root "--by" "other-1" "--start" item))))
      (let [r (tu/result (tu/spawn (tu/env) "claim" item "--root" root "--by" "waiter-1"))]
        (is (zero? (:exit r)) (:err r))
        (is (= (str path) (:out r)))
        (is (str/includes? (:err r) "waits on OPS1 (open), OPS2 (open)")))
      (is (str/includes? (:out (run-cli "status" "--root" root "-q"))
                         "waits on OPS1 (open), OPS2 (open)"))
      (is (zero? (:exit (run-cli "claim" done-id "--root" ops "--by" "worker-1"))))
      (is (zero? (:exit (run-cli "await-approval" done-id "--root" ops "--by" "worker-1"
                                 "--note" "review"))))
      (is (zero? (:exit (run-cli "block" drop-id "--root" ops "--by" "worker-1"
                                 "--reason" "review"))))
      (let [r (tu/result (start))]
        (is (= 2 (:exit r)))
        (is (str/includes? (:err r) "waits on OPS1 (in-progress), OPS2 (blocked)")))
      (let [r (tu/result (start "--wait" "--timeout" "2s"))]
        (is (= 2 (:exit r)))
        (is (str/includes? (:err r) "still waiting on OPS1 (in-progress), OPS2 (blocked)"))
        (is (nil? (holder root "staging-1"))))
      (let [p (start "--wait" "--timeout" "30s")]
        (Thread/sleep (tu/arm-ms))
        (is (nil? (holder root "staging-1")))
        (is (empty? (tu/queue-files (fs/path root "locks"))))
        (is (zero? (:exit (run-cli "done" done-id "--root" ops "--by" "worker-1" "--result" "finished"))))
        (is (tu/wait-until 10000 #(str/includes? (slurp (str path)) "waits on OPS2 (blocked)")))
        (is (nil? (holder root "staging-1")) "one unmet dependency still prevents taking locks")
        (Thread/sleep (tu/arm-ms))
        (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "holder-1"))))
        (is (zero? (:exit (run-cli "drop" drop-id "--root" ops "--by" "worker-1" "--result" "dropped"))))
        (queued! root "waiter-1")
        (is (= "holder-1" (holder root "staging-1")))
        (let [t0 (System/currentTimeMillis)
              limit (if (str/includes? (str/lower-case (System/getProperty "os.name")) "mac") 5000 2000)]
          (release! root "staging-1" "holder-1")
          (let [r (deref p limit nil)]
            (is (= 0 (:exit r)) (:err r))
            (is (< (- (System/currentTimeMillis) t0) limit))
            (is (= "waiter-1" (holder root "staging-1")))))))))

(deftest queue-scan-from-another-pid-namespace-keeps-a-live-waiter
  ;; TD54: a scan from another sandbox on this host sees the waiter's host but not its process
  ;; (process-alive? false: that pid is not running there, or is another process). It must
  ;; leave the entry alone, and the waiter must still get the lock on release.
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["x"]}}})
          ld (fs/path root "locks")]
      (run-cli "lock" "take" "x" "--root" root "--by" "h-1")
      (let [a (tu/spawn (env) "lock" "take" "x" "--wait" "--root" root "--by" "a-1")]
        (queued! root "a-1")
        (let [[e] (queue/entries ld)]
          ;; PID namespaces exist only on Linux; elsewhere the waiter records none.
          (when (u/linux?)
            (is (= (u/pid-namespace) (:pid-ns e)) "the waiter records its namespace"))
          (with-redefs [u/linux? (constantly true)
                        u/process-alive? (constantly false)
                        u/pid-namespace (constantly "pid:[1]")]
            ;; Guard against a vacuous test: from the waiter's own namespace it would be stale.
            (is (queue/stale? (assoc e :pid-ns "pid:[1]")))
            (with-redefs [u/pid-namespace (constantly "pid:[2]")]
              (is (= ["a-1"] (mapv :by (queue/live-entries! ld))))
              (is (empty? (queue/remove-stale! ld))))))
        (is (= 1 (count (tu/queue-files ld))) "the entry is still there")
        (release! root "x" "h-1")
        (let [ra (deref a 20000 nil)]
          (is (zero? (:exit ra)) (:err ra))
          (is (= "a-1" (holder root "x"))))))))
