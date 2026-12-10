(ns taskdock.store.files-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]))

(deftest ids-never-reused
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (is (= ["T1" "T2" "T3"] [(add! root "a") (add! root "b") (add! root "c")]))
      (is (zero? (:exit (run-cli "drop" "--root" root "T3" "--result" "no"))))
      (is (= "T4" (add! root "d")) "not reused after drop")
      (fs/delete (fs/path root "open" "T4.md"))
      (is (= "T5" (add! root "e")) "not reused after the file is deleted")
      (fs/delete (fs/path root "ids" "T5"))
      (is (= "T6" (add! root "f")) "the item file still counts"))))

(deftest month-folders
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")]
      (binding [u/*now* (java.time.LocalDateTime/of 2026 3 4 10 0)]
        (let [r (run-cli "done" "--root" root id "--result" "ok")]
          (is (zero? (:exit r)))
          (is (str/ends-with? (:out r) (str (fs/path "done" "2026-03" "T1.md"))))
          (is (re-find #"Result:\*\* 2026-03-04: ok" (slurp (:out r)))))))))

(deftest source-states
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")
          by ["--by" "alice-1"]]
      (is (= 3 (:exit (apply run-cli "release" "--root" root id by))) "release needs in-progress")
      (is (= 3 (:exit (apply run-cli "unblock" "--root" root id by))) "unblock needs blocked")
      (is (zero? (:exit (apply run-cli "block" "--root" root id "--reason" "r" by))))
      (is (= 3 (:exit (apply run-cli "block" "--root" root id "--reason" "r" by))) "block not from blocked")
      (is (= 3 (:exit (apply run-cli "claim" "--root" root id by))) "claim needs open")
      (is (zero? (:exit (apply run-cli "unblock" "--root" root id by))))
      (is (re-find #"Blocked by:\*\* \d{4}-\d\d-\d\d: r \(unblocked \d{4}-\d\d-\d\d\)\n"
                   (slurp (str (fs/path root "open" (str id ".md")))))
          "unblock marks Blocked by as history")
      (is (zero? (:exit (apply run-cli "claim" "--root" root id by))))
      (is (= 3 (:exit (run-cli "done" "--root" root id "--result" "x" "--by" "bob-1"))) "claimed by another --by")
      (is (zero? (:exit (apply run-cli "release" "--root" root id by))))
      (let [t (slurp (str (fs/path root "open" (str id ".md"))))]
        (is (not (re-find #"Claimed|Phase" t)) "release removes Claimed and Phase"))
      (is (zero? (:exit (apply run-cli "done" "--root" root id "--result" "x" by))))
      (is (= 3 (:exit (apply run-cli "drop" "--root" root id "--result" "x" by))) "drop not from done"))))

(deftest lost-race-exits-3
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")
          ws (config/load-workspace root)
          it (files/get-item! ws id)]
      ;; Another session moves the file between our read and our rename.
      (fs/move (:path it) (fs/path root "blocked" (str id ".md")))
      (is (= :gone (fsx/move! (:path it) (fs/path root "in-progress" (str id ".md"))))))))

(deftest lost-race-to-same-target-exits-3
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")
          ws (config/load-workspace root)
          dst (fs/path root "in-progress" (str id ".md"))
          it (files/get-item! ws id)]
      ;; Another claimer renames the file to the very target we are about to use: our move sees
      ;; dst there and src gone. That is a lost race (seen on macOS), not two copies.
      (fs/move (:path it) dst)
      (is (= :gone (fsx/move! (:path it) dst))))))

(deftest target-exists-exits-4
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")]
      (spit (str (fs/path root "in-progress" (str id ".md"))) "junk")
      (let [r (run-cli "claim" "--root" root id "--by" "alice-1")]
        (is (= 4 (:exit r)))
        (is (fs/exists? (fs/path root "open" (str id ".md"))) "touch nothing")))))
