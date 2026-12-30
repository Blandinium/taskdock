(ns taskdock.lock-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is testing]]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.test-util :as tu]))

(deftest body-round-trip
  (let [m {:holder "alice-1" :item "T5" :workspace "me" :since "2026-12-07 10:00" :why "test\nrun" :host "box"}
        b (lock/render-body m)]
    (is (= (assoc m :why "test run") (lock/parse-body b)))
    (is (nil? (:item (lock/parse-body (lock/render-body (dissoc m :item))))))))

(deftest all-or-nothing
  (let [d (tu/temp-dir)
        body (lock/render-body {:holder "a-1"})]
    (is (:ok (lock/try-take! d ["b"] (lock/render-body {:holder "other"}))))
    (let [r (lock/try-take! d ["c" "a" "b"] body)]
      (is (not (:ok r)))
      (is (= "b" (:held r)))
      (is (= "other" (get-in r [:lock :holder])))
      (is (not (fs/exists? (fs/path d "a"))) "what this call took is released"))
    (is (= ["a" "c"] (:taken (lock/try-take! d ["c" "a"] body))) "sorted order")))

(deftest release-rules
  (let [d (tu/temp-dir)]
    (lock/try-take! d ["x"] (lock/render-body {:holder "a-1" :item "T1" :workspace "w"}))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"held by a-1" (lock/releasable! d ["x"] "b-1" false)))
    (is (= ["x"] (lock/release-locks! d (lock/releasable! d ["x"] "b-1" true))) "--force breaks it")
    (lock/try-take! d ["x" "y"] (lock/render-body {:holder "a-1" :item "T1" :workspace "w"}))
    (lock/try-take! d ["z"] (lock/render-body {:holder "a-1" :item "T1" :workspace "other"}))
    (is (= ["x" "y"] (lock/release-locks! d (lock/item-locks d "w" "T1"))) "only this workspace's item locks")
    (is (fs/exists? (fs/path d "z")))))

(deftest release-taken-only-deletes-its-own-take
  (let [d (tu/temp-dir)
        m {:holder "a-1" :item "T1" :workspace "w"}]
    (lock/try-take! d ["x" "y"] (lock/render-body (assoc m :take "t-1")))
    (is (= "t-1" (:take (lock/read-lock d "x"))))
    ;; y is released and taken again by the same holder for the same item.
    (lock/release-locks! d (lock/releasable! d ["y"] "a-1" false))
    (lock/try-take! d ["y"] (lock/render-body (assoc m :take "t-2")))
    (is (= ["x"] (lock/release-taken! d ["x" "y" "z"] "t-1")))
    (is (= ["y"] (lock/lock-names d)))))

(deftest since-is-the-take-time
  ;; A waiter starts at 10:00 and gets the lock at 10:05: its lock file must say 10:05.
  ;; The clock is the root value of u/*now*, so the waiter's thread sees it change.
  (let [d (tu/temp-dir)
        start (java.time.LocalDateTime/of 2026 12 10 10 0)
        taken (.plusMinutes start 5)
        waiting (promise)]
    (lock/try-take! d ["x"] (lock/render-body {:holder "other"}))
    (alter-var-root #'u/*now* (constantly start))
    (try
      (let [w (future (lock/take! d ["x"] {:holder "a-1"}
                                  {:wait true :timeout-ms 20000 :on-wait (fn [_] (deliver waiting true))}))]
        (is (deref waiting 10000 false) "the waiter waits")
        (alter-var-root #'u/*now* (constantly taken))
        (lock/release-locks! d (lock/releasable! d ["x"] "other" false))
        (is (:ok (deref w 20000 nil)))
        (let [l (lock/read-lock d "x")]
          (is (= "a-1" (:holder l)))
          (is (not (.isBefore (u/parse-stamp (:since l)) taken))
              (str "since " (:since l) " is before the take at " (u/stamp-str taken)))))
      (finally (alter-var-root #'u/*now* (constantly nil))))))

(deftest non-blocking-fair-queue-entry
  (testing "head of queue succeeds and dequeues its own entry automatically"
    (let [d (tu/temp-dir)
          me (queue/enqueue! d 1000 "runner-1" {:resources ["a" "b"] :workspace "w" :item "T1"})]
      (is (fs/exists? (:path me)))
      (let [r (lock/take! d ["b" "a"] {:holder "runner-1" :item "T1" :workspace "w"}
                          {:wait false :fair true :queue-entry me})]
        (is (:ok r))
        (is (= ["a" "b"] (:taken r)))
        (is (not (fs/exists? (:path me))) "queue entry dequeued on success")
        (is (= "runner-1" (:holder (lock/read-lock d "a"))))
        (is (= "runner-1" (:holder (lock/read-lock d "b")))))))

  (testing "yields to an older overlapping waiter without dequeuing its own entry"
    (let [d (tu/temp-dir)
          older (queue/enqueue! d 1000 "ext-1" {:resources ["a"] :workspace "w" :item "T0"})
          me (queue/enqueue! d 2000 "runner-1" {:resources ["a" "b"] :workspace "w" :item "T1"})]
      (try
        (let [r (lock/take! d ["a" "b"] {:holder "runner-1" :item "T1" :workspace "w"}
                            {:wait false :fair true :queue-entry me})]
          (is (not (:ok r)))
          (is (= "a" (:held r)))
          (is (= (:path older) (get-in r [:queued :path])))
          (is (fs/exists? (:path me)) "queue entry stays when blocked")
          (is (empty? (lock/lock-names d)) "no partial locks taken"))
        (finally
          (queue/dequeue! older)
          (queue/dequeue! me)))))

  (testing "succeeds and dequeues when an older waiter has disjoint resources"
    (let [d (tu/temp-dir)
          older (queue/enqueue! d 1000 "ext-1" {:resources ["x"] :workspace "w" :item "T0"})
          me (queue/enqueue! d 2000 "runner-1" {:resources ["a"] :workspace "w" :item "T1"})]
      (try
        (let [r (lock/take! d ["a"] {:holder "runner-1" :item "T1" :workspace "w"}
                            {:wait false :fair true :queue-entry me})]
          (is (:ok r))
          (is (= ["a"] (:taken r)))
          (is (not (fs/exists? (:path me))) "own entry dequeued on success")
          (is (fs/exists? (:path older)) "older disjoint entry untouched"))
        (finally
          (queue/dequeue! older)
          (queue/dequeue! me)))))

  (testing "existing non-blocking caller without :queue-entry still yields to any overlapping waiter"
    (let [d (tu/temp-dir)
          me (queue/enqueue! d 1000 "runner-1" {:resources ["a"] :workspace "w" :item "T1"})]
      (try
        (let [r (lock/take! d ["a"] {:holder "other-1"} {:wait false :fair true})]
          (is (not (:ok r)))
          (is (= (:path me) (get-in r [:queued :path]))))
        (finally
          (queue/dequeue! me))))))

(deftest watch-cancel-handle
  (testing "pre-cancelled handle returns :cancelled immediately without spawning a watcher"
    (let [d (tu/temp-dir)
          h (watch/cancel-handle)]
      (watch/cancel! h)
      (with-redefs [watch/waiter (fn [& _] (is false "must not invoke waiter when pre-cancelled"))]
        (is (= :cancelled (watch/wait-for-change! [d] watch/safety-wake-ms (constantly false) h))))))

  (testing "cancelling while waiting wakes cleanly well below safety-wake-ms"
    (let [d (tu/temp-dir)
          h (watch/cancel-handle)
          armed (promise)
          t0 (System/currentTimeMillis)
          w (future (watch/wait-for-change! [d] watch/safety-wake-ms
                                            (fn [] (deliver armed true) false)
                                            h))]
      (is (deref armed 10000 false) "watcher armed and reached recheck")
      (Thread/sleep 100)
      (watch/cancel! h)
      (let [res (deref w 10000 :hung)
            elapsed (- (System/currentTimeMillis) t0)]
        (is (= :cancelled res))
        (is (< elapsed 10000) (str "woke after " elapsed " ms")))))

  (testing "cancelling before armed-line arrives returns :cancelled instead of throwing"
    (let [d (tu/temp-dir)
          h (watch/cancel-handle)]
      (with-redefs [watch/waiter (fn [_ _ _]
                                   {:cmd ["bb" "--config" (if (u/windows?) "NUL" "/dev/null")
                                          "-e" "(Thread/sleep 30000)"]
                                    :armed-line #"Watches established"})]
        (let [t0 (System/currentTimeMillis)
              w (future (watch/wait-for-change! [d] watch/safety-wake-ms (constantly false) h))]
          (is (tu/wait-until 5000 #(some? (:proc @h))) "process spawned and registered")
          (watch/cancel! h)
          (let [res (deref w 10000 :hung)
                elapsed (- (System/currentTimeMillis) t0)]
            (is (= :cancelled res))
            (is (< elapsed 5000) (str "woke after " elapsed " ms"))))))))
