(ns taskdock.ids-test
  (:require [clojure.test :refer [deftest is testing]]
            [taskdock.ids :as ids]))

(deftest canonical-forms
  (doseq [p ["T" "OPS" "TASK"]]
    (is (= (str p 26) (ids/canonical p "26")))
    (is (= (str p 26) (ids/canonical p (str (.toLowerCase p) "26"))))
    (is (= (str p 26) (ids/canonical p (str p "26")))))
  (is (= "T26" (ids/canonical "T" "t026")))
  (testing "ticket keys are not ids"
    (is (nil? (ids/canonical "T" "proj-123")))
    (is (nil? (ids/canonical "T" "#12")))
    (is (nil? (ids/canonical "T" "owner/repo#5"))))
  (is (nil? (ids/canonical "T" "not an id"))))

(deftest keys-and-order
  (is (= {:prefix "OPS" :num 7 :id "OPS7"} (ids/parse-key "ops007")))
  (is (= "OPS" (ids/id-prefix "OPS7")))
  (is (nil? (ids/parse-key "PROJ-9")))
  (is (= ["T9" "T10" "T100"] (ids/sort-ids ["T100" "T10" "T9"])))
  (is (= ["OPS2" "T1" "T10"] (ids/sort-ids ["T10" "T1" "OPS2"]))))

(deftest lists-and-ranges
  (let [ctx {:prefix "T"}
        ids #(:ids (ids/parse-list ctx %))]
    (is (= ["T52" "T53"] (ids "T52, T53")))
    (is (= ["T52" "T53"] (ids "T52 T53")))
    (is (= (mapv #(str "T" %) (range 73 81)) (ids "T73-T80")))
    (is (= (mapv #(str "T" %) (range 73 81)) (ids "T73 - T80")))
    (is (= (mapv #(str "T" %) (range 73 81)) (ids "T73-80")))
    (is (= ["T1" "T5" "T6" "T7" "OPS12"] (ids "T1, 5-7 OPS12")))
    (is (= [] (ids "-")))
    (is (= [] (ids "None known")))
    (is (= ["T80-T73"] (:bad (ids/parse-list ctx "T80-T73"))) "a backwards range is bad")
    (is (= ["T1-OPS5"] (:bad (ids/parse-list ctx "T1-OPS5"))) "a range stays in one prefix")
    (is (= ["AB2" "AB3" "AB4" "AB5"] (ids "AB2-5")) "a range in another prefix")
    (is (= ["PROJ-12" "#3"] (:bad (ids/parse-list ctx "T1, PROJ-12, #3"))) "ticket keys are not ids")))

(deftest render
  (is (= "-" (ids/render-list [])))
  (is (= "T1, T2" (ids/render-list ["T2" "T1"])))
  (is (= "T1, T73-T80" (ids/render-list (cons "T1" (map #(str "T" %) (range 73 81))))))
  (is (= "OPS1, T5" (ids/render-list ["T5" "OPS1"]))))
