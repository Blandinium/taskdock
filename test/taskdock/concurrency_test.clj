(ns taskdock.concurrency-test
  "Races between real bb processes, not threads."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.lock :as lock]
            [taskdock.test-util :as tu :refer [run-cli add!]]))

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
        (is (= "holder-1" (:holder (lock/read-lock (fs/path root "locks") "staging-1"))))))))

(deftest shared-locks-folder
  (tu/with-isolated-config
    (let [shared (str (fs/path (tu/temp-dir) "locks"))
          cfg {:locks-dir shared :resources {:static ["staging-1"]}}
          a (tu/make-ws {:config cfg})
          b (tu/make-ws {:prefix "OPS" :config cfg})]
      (is (zero? (:exit (run-cli "lock" "take" "Staging-1" "--root" a "--by" "s-1"))))
      (is (= 2 (:exit (run-cli "lock" "take" "staging-1" "--root" b "--by" "s-2"))) "one resource for both")
      (is (= "staging-1" (first (str/split (:out (run-cli "lock" "list" "--root" b)) #"\s+")))))))
