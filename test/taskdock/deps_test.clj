(ns taskdock.deps-test
  (:require [clojure.test :refer [deftest is]]
            [taskdock.deps :as deps]))

(defn- lookup [items] (let [m (into {} (map (juxt :id identity) items))] #(get m %)))

(def ^:private now (java.time.LocalDateTime/of 2030 1 7 9 30))

(deftest readiness
  (let [items [{:id "T1" :state :done}
               {:id "T2" :state :dropped}
               {:id "T3" :state :open :waits ["T1" "T2"]}
               {:id "T4" :state :open :waits ["T3"]}
               {:id "T5" :state :open :waits ["T99"]}
               {:id "T6" :state :open :waits ["T6"]}
               {:id "T7" :state :in-progress}]
        l (lookup items)]
    (is (deps/ready? (l "T3") l now) "done and dropped both count as finished")
    (is (not (deps/ready? (l "T4") l now)))
    (is (= [{:id "T3" :state :open}] (deps/unmet-waits (l "T4") l)))
    (is (deps/ready? (l "T5") l now) "a missing id holds nothing back")
    (is (deps/ready? (l "T6") l now) "an item never waits on itself")
    (is (not (deps/ready? (l "T7") l now)) "only open items are ready")))

(deftest start-time-and-dependencies
  (let [it {:id "T1" :state :open :not-before "2030-01-07T09:30:00" :waits ["T2"]}
        done {"T2" {:state :done}}]
    (is (not (deps/ready? it done (.minusSeconds now 1))))
    (is (deps/ready? it done now))
    (is (deps/ready? it done (.plusSeconds now 1)))
    (is (not (deps/ready? it {"T2" {:state :open}} now)))
    (is (not (deps/ready? (assoc it :not-before "2030-01-07 25:00") done now))
        "a bad time entered by hand must not turn into midnight")))

(deftest priority-and-numeric-id-order
  (let [items [{:id "T10" :state :open :extra [["priority" "high"]]}
               {:id "T2" :state :open :extra [["Priority" "custom"]]}
               {:id "T9" :state :open :extra [["Priority" "HIGH"]]}
               {:id "T1" :state :open :extra [["priority" "low"]]}
               {:id "T3" :state :open}]]
    (is (= ["T9" "T10" "T2" "T3" "T1"]
           (mapv :id (deps/ready-items items (lookup items) now))))))

(deftest waits-follow-moves
  (let [items [{:id "T1" :state :dropped :moved-to "OPS4"}
               {:id "OPS4" :state :open}
               {:id "T2" :state :open :waits ["T1"]}]
        l (lookup items)]
    (is (= [{:id "OPS4" :state :open}] (deps/unmet-waits (l "T2") l)))))

(deftest cycles-once-rotated
  (let [items [{:id "T82" :state :open :waits ["T73"]}
               {:id "T73" :state :open :waits ["T82"]}
               {:id "T5" :state :open :waits ["T6"]}
               {:id "T6" :state :blocked :waits ["T7"]}
               {:id "T7" :state :in-progress :waits ["T5" "T6"]}
               {:id "T9" :state :done :waits ["T10"]}
               {:id "T10" :state :open :waits ["T9"]}]
        cs (deps/cycles items (lookup items))]
    (is (= #{["T73" "T82"] ["T5" "T6" "T7"] ["T6" "T7"]} (set cs)))
    (is (= (count cs) (count (set cs))) "each cycle once")
    (is (re-find #"T73 -> T82 -> T73" (deps/cycle-warning ["T73" "T82"])))))

(deftest filters
  (let [vcfg {:token-regex "\\b\\d+\\.\\d+\\b" :from-resource [["^stage(\\d)(\\d)$" "$1.$2"]]}
        a {:id "T1" :title "A (9.0, 9.1)"}
        b {:id "T2" :title "B (9.1)"}
        c {:id "T3" :title "C"}
        d {:id "T4" :title "D" :resources ["stage91"]}
        e {:id "T5" :title "E" :extra [["Product" "Web"]]}]
    (is (= ["9.0" "9.1"] (deps/release-lines a vcfg)))
    (is (= ["9.1"] (deps/release-lines d vcfg)) "release lines from resource names")
    (is (nil? (deps/skip-reason a {:skip-versions #{"9.1"}} vcfg)) "kept unless every line is skipped")
    (is (deps/skip-reason b {:skip-versions #{"9.1"}} vcfg))
    (is (nil? (deps/skip-reason c {:skip-versions #{"9.1"}} vcfg)) "untagged items stay")
    (is (deps/skip-reason d {:skip-versions #{"9.1"}} vcfg))
    (is (deps/skip-reason a {:skip #{"T1"}} vcfg))
    (is (nil? (deps/skip-reason e {:where [["product" "web"]]} vcfg)) "where is case-insensitive")
    (is (deps/skip-reason e {:where [["Product" "mobile"]]} vcfg))
    (is (deps/skip-reason c {:where [["Product" "web"]]} vcfg))))
