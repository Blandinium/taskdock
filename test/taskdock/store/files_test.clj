(ns taskdock.store.files-test
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.commands :as commands]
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

;; ------------------------------------------------------------- the item write lock

(defn- hold-write-lock
  "Start a bb process that holds id's write lock until it is destroyed. Returns once it holds it."
  [root id]
  (let [path (str (fs/path root "ids" (str "." id ".write-lock")))
        script (str "(def f (java.io.RandomAccessFile. " (pr-str path) " \"rw\"))"
                    "(def l (.lock (.getChannel f)))"
                    "(println \"locked\") (flush) (Thread/sleep 600000)")
        proc (p/process ["bb" "-e" script] {:err :inherit})]
    ;; The first line of output says the OS lock is taken.
    (.readLine (java.io.BufferedReader. (io/reader (:out proc))))
    proc))

(defn- thrown [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(deftest write-lock-wait-is-bounded
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")
          _ (is (zero? (:exit (run-cli "claim" "--root" root id "--by" "alice-1"))))
          ws (config/load-workspace root)
          holder (hold-write-lock root id)]
      (try
        (let [t0 (u/epoch-ms)
              e (thrown #(files/rewrite! ws id {:write-wait-ms 300 :update identity}))]
          (is (= 3 (u/exit-code e)))
          (is (= :busy (:write-lock (ex-data e))))
          (is (< (- (u/epoch-ms) t0) 5000) "the wait ends at its limit"))
        (testing "claim --start's give-back gives up and says the item stays claimed"
          (with-redefs [commands/give-back-wait-ms 300]
            (let [it (files/get-item! ws id)
                  e (thrown #(#'commands/give-back! ws it))]
              (is (= 3 (u/exit-code e)))
              (is (:kept-claim (ex-data e)))
              (is (str/includes? (ex-message e) (str "it stays claimed by you: taskdock release " id))
                  (ex-message e))
              (is (= :in-progress (:state (files/get-item! ws id)))))))
        (finally (p/destroy-tree holder)))
      (testing "once the holder is gone, give-back works"
        (is (= :open (:state (#'commands/give-back! ws (files/get-item! ws id)))))))))

(deftest write-lock-errors-exit-3
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")]
      (testing "an exception from the waiting thread, as the future wraps it"
        (with-redefs [files/acquire-write-lock
                      (fn [_ _] (throw (java.util.concurrent.ExecutionException.
                                        (java.io.IOException. "Resource deadlock avoided"))))]
          (let [r (run-cli "set" "--root" root id "Owner" "alice")]
            (is (= 3 (:exit r)))
            (is (= (str "taskdock: " id ": cannot take its write lock: Resource deadlock avoided")
                   (:err r))))))
      (testing "an exception from the first try: this process already holds the lock"
        (let [path (str (fs/path root "ids" (str "." id ".write-lock")))]
          (with-open [f (java.io.RandomAccessFile. path "rw")]
            (let [_lock (.lock (.getChannel f))
                  r (run-cli "set" "--root" root id "Owner" "alice")]
              (is (= 3 (:exit r)))
              (is (str/starts-with? (:err r) (str "taskdock: " id ": cannot take its write lock: ")) (:err r))
              (is (= 1 (count (str/split-lines (:err r)))) "one line, no stack trace"))))
        (is (zero? (:exit (run-cli "set" "--root" root id "Owner" "alice"))) "free again")))))
