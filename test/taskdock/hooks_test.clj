(ns taskdock.hooks-test
  "Local script delivery and recovery checks for unattended decision blockers."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch-test-util :refer [command git-init! latest report resume-draft write!]]
            [taskdock.config :as config]
            [taskdock.test-util :as tu]
            [taskdock.worker :as worker]))

(defn- configure! [cmd]
  (spit (str (config/user-config-path))
        (pr-str (assoc (config/user-config) :attention-cmd cmd))))

(def ^:private decision "BLOCKED needs a decision. private explanation")

(deftest decision-events
  (tu/with-isolated-config
    (let [root (tu/make-ws {:name "demo"})
          args ["codex" "--no-repo" "--items" "T1-T3" "--grant" "none" "--parallel" "2"]
          log (str (fs/path (config/user-config-dir) "events"))
          events #(when (fs/exists? log)
                    (mapv (fn [s] (json/parse-string s true)) (str/split-lines (slurp log))))
          calls (atom [])]
      (dotimes [_ 3] (tu/add! root "private prompt"))
      ;; The script reads the on-disk checkpoint at delivery, before the
      ;; runner returns. Both parallel failures must already be recorded.
      (configure! ["bb" "-e"
                   "(require '[cheshire.core :as json] '[babashka.fs :as fs])
                    (let [s (slurp *in*)
                          {:keys [run item]} (json/parse-string s true)
                          file (fs/path (first *command-line-args*) (str run \".edn\"))
                          saved (read-string (slurp (str file)))]
                      (assert (= :failed (:status saved)))
                      (assert (nil? (:pid saved)))
                      (assert (= :failed (:outcome (peek (get-in saved [:items item :history])))))
                      (spit \"events\" s :append true))"
                   (str (fs/path (config/state-dir) "runs"))])
      (is (zero? (:exit (apply command root "run" "draft" args))))
      (is (nil? (events)))
      (with-redefs [worker/run (fn [{:keys [item]} _]
                                 (swap! calls conj item)
                                 (if (= "T1" item) "READY finished" decision))]
        (is (= 1 (:exit (apply command root "run" args)))))
      (let [id (:id (latest root))
            event (fn [item] {:event "attention" :workspace "demo" :run id :item item
                              :reason "needs a decision" :inspect (str "taskdock agent report " id)})
            initial [(event "T2") (event "T3")]]
        (is (= initial (events)))
        (report root id)
        (resume-draft root id "-q")
        (is (= initial (events)))
        (testing "a fresh decision on resume counts once, completed work stays completed"
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (swap! calls conj item)
                                     (if (= "T2" item) decision "READY finished"))]
            (is (= 1 (:exit (command root "resume" id)))))
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (swap! calls conj item)
                                     "READY finished")]
            (is (zero? (:exit (command root "resume" id)))))
          (is (= {"T1" 1 "T2" 3 "T3" 2} (frequencies @calls)))
          (is (= "done" (:status (latest root))))
          (is (= (conj initial (event "T2")) (events))))))))

(deftest refused-resume-does-not-repeat-a-decision
  (when (fs/which "git")
    (tu/with-isolated-config
      (git-init!)
      (let [root (tu/make-ws {:name "demo"})]
        (tu/add! root "change")
        (configure! ["missing-private-hook"])
        (with-redefs [worker/run (fn [& _] (write! "partial.txt" "work") decision)]
          (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "attention-cmd failed"))))
        (with-redefs [worker/run (fn [& _] (is false "dirty work requires consent"))]
          (let [r (command root "resume" (:id (latest root)))]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "--recover-worktree T1"))
            (is (not (str/includes? (:err r) "attention-cmd")))))))))

(deftest hook-failures-preserve-recovery
  (tu/with-isolated-config
    (let [root (tu/make-ws {:name "demo"})
          run #(command root "run" "codex" "--no-repo" "--items" "T1" "--grant" "none")]
      (tu/add! root "private prompt")
      (with-redefs [worker/run (constantly decision)]
        (let [r (run)]
          (is (= 1 (:exit r)))
          (is (not (str/includes? (:err r) "attention-cmd")))))
      (let [id (:id (latest root))
            resume #(command root "resume" id)]
        (doseq [[cmd warning] [[["missing-private-hook"] "failed"]
                               [["bb" "-e" "(println \"private\") (binding [*out* *err*] (println \"private\")) (System/exit 7)"]
                                "exited with status 7"]
                               [["bb" "-e" "(Thread/sleep 30000)"] "timed out"]]]
          (configure! cmd)
          (with-redefs [worker/run (constantly decision)]
            (let [r (resume)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) (str "warning: attention-cmd " warning)) r)
              (is (str/includes? (:err r) "BLOCKED: needs a decision"))
              (is (not (str/includes? (pr-str r) "private")))
              (is (= "failed" (:status (latest root)))))))
        (testing "other blockers and successful recovery stay silent"
          (configure! ["missing-private-hook"])
          (doseq [[reply exit] [["BLOCKED cannot verify. needs a decision" 1] ["READY finished" 0]]]
            (with-redefs [worker/run (constantly reply)]
              (let [r (resume)]
                (is (= exit (:exit r)))
                (is (not (str/includes? (:err r) "attention-cmd")))))))))))
