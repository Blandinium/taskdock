(ns taskdock.lock-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is testing]]
            [taskdock.lock :as lock]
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
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"held by a-1" (lock/release! d ["x"] "b-1" false)))
    (is (= ["x"] (:released (lock/release! d ["x"] "b-1" true))) "--force breaks it")
    (lock/try-take! d ["x" "y"] (lock/render-body {:holder "a-1" :item "T1" :workspace "w"}))
    (lock/try-take! d ["z"] (lock/render-body {:holder "a-1" :item "T1" :workspace "other"}))
    (is (= ["x" "y"] (lock/release-item-locks! d "w" "T1")) "only this workspace's item locks")
    (is (fs/exists? (fs/path d "z")))))
