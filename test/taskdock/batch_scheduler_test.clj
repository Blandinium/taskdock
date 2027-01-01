(ns taskdock.batch-scheduler-test
  "Tests for the lock-decoupled --parallel N DAG scheduler, external lock contention, FIFO fairness, stop handling, and error draining."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.plan :as plan]
            [taskdock.batch.quota :as bquota]
            [taskdock.batch.scheduler :as scheduler]
            [taskdock.batch.store :as bstore]
            [taskdock.batch-test-util :refer [setup! command latest newest report finished-count item-by init-git-repo! git-in ready-in]]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.lock :as lock]
            [taskdock.quota :as quota]
            [taskdock.quota.probe :as probe]
            [taskdock.queue :as queue]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.worker :as worker]
            [taskdock.worker.failure :as failure]))

(defn- provider-failure! [event]
  (u/fail! 1 "private diagnostic" {::worker/failure "worker exited"
                                   ::worker/provider-error (failure/facts event)}))

(deftest agent-pool-validation
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          checked (atom [])]
      (add! root "audit" "--checkout" "none")
      (with-redefs [worker/check-available! #(swap! checked conj %)]
        (doseq [[pool & args] [["codex,codex"] ["codex,"] ["codex,,claude"] ["codex,unknown"]
                               ["codex,claude" "--agent-strategy" "random"]
                               ["codex" "--agent-limit" "claude=1"]
                               ["codex" "--agent-limit" "unknown=2"]
                               ["codex" "--agent-limit" "codex=1" "--agent-limit" "codex=2"]
                               ["codex" "--agent-limit" "codex=0"]
                               ["codex" "--agent-limit" "codex=-1"]
                               ["codex" "--agent-limit" "codex=1.5"]
                               ["codex" "--agent-limit" "codex"]
                               ["codex" "--quota-reserve" "-1"]
                               ["codex" "--quota-reserve" "101"]
                               ["codex" "--quota-reserve" "5.5"]
                               ["claude,codex" "--reasoning" "max"]
                               ["codex,copilot" "--reasoning" "high"]]]
          (let [r (apply command root "run" pool "--items" "T1" "--grant" "none" args)]
            (is (= 1 (:exit r)) r)))
        (is (empty? @checked))
        (let [r (command root "run" "draft" "codex,claude,antigravity" "--items" "T1"
                         "--grant" "none" "--agent-strategy" "ordered" "--reasoning" "high")]
          (is (zero? (:exit r)) r)
          (is (str/includes? (:out r) "codex,claude,antigravity  ordered"))
          (is (= ["codex" "claude" "antigravity"] @checked))))
      (with-redefs [fs/which #(when-not (= "agy" %) "available")]
        (let [r (command root "run" "codex,antigravity" "--items" "T1" "--grant" "none")]
          (is (str/includes? (:err r) "agy not found on PATH") r)))
      (is (nil? (latest root)))))
  (let [settings {:pool ["claude" "codex"] :busy {"codex" 1 "claude" 1}}]
    (doseq [strategy ["ordered" "least-busy"]]
      (is (= "claude" (plan/select-agent (assoc settings :agent-strategy strategy)))))))

(defn- balance [pool pct]
  {:provider "example" :pool pool :status "fresh" :remaining-percent pct})

(deftest read-only-scheduling-draft
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          check-cli worker/check-available!
          draft #(apply command root "run" "draft" %1 "--items" "T1-T3" "--grant" "none"
                        "--parallel" "2" %&)
          data #(-> % :out (json/parse-string true) :scheduling)
          unexpected (fn [& _] (is false "unexpected side effect"))]
      (add! root "first" "--checkout" "none")
      (add! root "second" "--checkout" "none" "--waits-on" "T1")
      (add! root "third" "--checkout" "none")
      (with-redefs [worker/check-available! identity
                    worker/run unexpected lock/take! unexpected bstore/save! unexpected
                    fsx/create-exclusive! unexpected fsx/move! unexpected fsx/atomic-write! unexpected
                    probe/live unexpected]
        (let [r (draft "codex" "--agent-limit" "codex=1" "--json")]
          (is (= [1 2 3] (mapv :wave (:assignments (data r)))))
          (is (str/includes? (:out (draft "codex" "--agent-limit" "codex=1")) "worker-limit=1")))
        (let [r (draft "codex,claude" "-q" "--json")
              s (data r)]
          (is (zero? (:exit r)) r)
          (is (:offline s))
          (is (= ["codex" "claude"] (:pool s)))
          (is (= ["codex" "claude"] (get-in s [:assignments 0 :tied])))
          (is (nil? (get-in s [:assignments 1 :tied])))
          (is (= ["T1" "T3" "T2"] (mapv :item (:assignments s))))
          (is (= [1 1 2] (mapv :wave (:assignments s))))
          (is (= ["codex" "claude" "codex"] (mapv :agent (:assignments s)))))
        (is (= "paused" (:status (data (draft "codex,claude" "-q" "--quota-reserve" "1" "--json")))))
        (doseq [[strategy agents] [["ordered" ["codex" "codex" "codex"]]
                                   ["least-busy" ["codex" "claude" "codex"]]
                                   ["round-robin" ["codex" "claude" "codex"]]]]
          (let [s (data (draft "codex,claude" "--agent-strategy" strategy "--json"))]
            (is (= agents (mapv :agent (:assignments s))))))
        (with-redefs [fs/which (constantly nil)
                      worker/check-available! check-cli]
          (let [r (draft "codex,claude" "-q" "--json")]
            (is (= 1 (:exit r)))
            (is (= "missing-cli" (:status (data r))))
            (is (empty? (:assignments (data r))))
            (is (str/includes? (:err r) "codex not found on PATH")))
          (let [r (draft "codex" "--json")]
            (is (zero? (:exit r)) r)
            (is (nil? (data r)))))
        (with-redefs [quota/report (fn [a _] [(if (= a "codex")
                                                {:status "stale" :reason "old observation"}
                                                (balance "monthly" 40))])]
          (let [r (draft "codex,claude")]
            (doseq [s ["old observation" "40%" "Estimate  T1  claude" "Ties" "rechecks availability"]]
              (is (str/includes? (:out r) s) r)))
          (let [s (data (draft "codex,claude" "--quota-reserve" "40" "--json"))]
            (is (= ["unknown quota with positive reserve" "at or below reserve"]
                   (mapv :exclusion (:agents s))))
            (is (empty? (:assignments s)))))
        (with-redefs [quota/report (fn [_ _] [{:status "exhausted"}])]
          (let [s (data (draft "codex,claude" "--json"))]
            (is (= "paused" (:status s)))
            (is (every? #(= "exhausted" (:exclusion %)) (:agents s)))
            (is (empty? (:assignments s))))))
      (is (nil? (latest root))))))

(deftest quota-preference
  (let [pool ["claude" "codex" "copilot"]
        pick (fn [reports busy]
               (let [eligible (bquota/candidates {:agent-strategy "most-quota" :pool pool :busy busy} reports)]
                 (when (seq (:pool eligible)) (plan/select-agent eligible))))
        reports {"claude" [(balance "shared" 80)]
                 "codex" [(balance "shared" 80)]
                 "copilot" [(balance "other" 60)]}]
    (is (= "claude" (pick reports {})))
    (is (= "copilot" (pick reports {"claude" 1})))
    (is (= "copilot" (pick {"codex" [(balance "a" 90) (balance "b" 10)]
                            "copilot" [(balance "other" 60)]} {})))
    (is (= "codex" (pick {"claude" [{:status "unknown"}] "codex" [(balance "a" 1)]} {})))
    (is (= "codex" (pick {} {"claude" 1})))
    (is (nil? (pick (zipmap pool (repeat [{:status "exhausted"}])) {})))))

(deftest quota-admission-defaults
  (let [reads (atom 0)
        eligible (fn [pool strategy reserve]
                   (:pool (bquota/eligible! (atom nil)
                                            (plan/agent-settings! pool strategy nil reserve))))]
    (with-redefs [quota/report (fn [_ _] (swap! reads inc) [{:status "unknown"}])]
      (is (= ["codex"] (eligible "codex" nil nil)))
      (is (= ["codex" "claude"] (eligible "codex,claude" "ordered" nil)))
      (is (zero? @reads))
      (is (empty? (eligible "codex" nil 1)))
      (is (empty? (eligible "codex,claude" "ordered" 1)))
      (is (= 3 @reads)))
    (with-redefs [quota/report (fn [_ _] [(balance "a" 100)])]
      (is (empty? (eligible "codex" nil 100)))
      (is (= ["codex"] (eligible "codex" nil 99))))))

(deftest quota-refresh
  (let [start (java.time.Instant/parse "2030-01-01T00:00:00Z")
        clock (atom start)
        reads (atom [])
        cache (atom nil)
        settings {:pool ["codex" "antigravity"] :agent-strategy "most-quota" :busy {}}
        pick #(plan/select-agent (bquota/eligible! cache settings))]
    (with-redefs [u/utc-str #(str @clock)
                  probe/live
                  (fn [a]
                    (swap! reads conj a)
                    {:at @clock
                     :value (if (= a "codex")
                              {:ordinaryUsageAllowed true
                               :rateLimits {:primary {:usedPercent 5}
                                            :secondary (if (= start @clock)
                                                         {:usedPercent 91 :resetsAt (str (.plusSeconds start 10))}
                                                         {:usedPercent 20})}}
                              {:command {:data {:groups [{:buckets [{:remaining_fraction 0.6}]}]}}})})]
      (is (= "antigravity" (pick)))
      (reset! clock (.plusSeconds start 9))
      (is (= "antigravity" (pick)))
      (is (= 2 (count @reads)))
      (reset! clock (.plusSeconds start 10))
      (is (= "codex" (pick)))
      (is (= 4 (count @reads)))
      (reset! clock (.plusSeconds start 70))
      (is (= "codex" (pick)))
      (is (= 6 (count @reads))))))

(deftest quota-reserve-pause-and-resume
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          ws (config/load-workspace root {} nil)
          pct (atom 20)
          calls (atom [])]
      (add! root "audit" "--checkout" "none")
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] (if (= a "codex") [(assoc (balance "a" @pct) :diagnostic "private")] [{:status "unknown"}]))
                    worker/run (fn [{:keys [agent]} _] (swap! calls conj agent) "READY done")]
        (let [r (command root "run" "claude,codex" "--items" "T1" "--grant" "none" "--quota-reserve" "20")
              {:keys [id status]} (latest root)]
          (is (= "paused" status) r)
          (is (str/includes? (:out r) "verified quota above 20%"))
          (is (= "most-quota" (:agent-strategy (report root id))))
          (is (= :open (:state (files/get-item! ws "T1"))))
          (reset! pct 19)
          (is (zero? (:exit (command root "resume" id))))
          (is (= "paused" (:status (latest root))))
          (is (empty? @calls))
          (reset! pct 21)
          (is (zero? (:exit (command root "resume" id))))
          (is (= ["codex"] @calls))
          (let [data (with-redefs [quota/report (fn [& _] (throw (Exception. "offline")))] (report root id))]
            (is (= 21 (get-in data [:attempts 0 :quota 0 :remaining-percent])))
            (is (not (str/includes? (pr-str data) "private"))))
          (is (= "done" (:status (latest root)))))))))

(deftest serial-pool-fails-over-at-next-turn
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom [])]
      (dotimes [i 2] (add! root (str "audit " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] [(balance a 80)])
                    worker/run (fn [{:keys [agent item by reasoning]} _]
                                 (swap! calls conj [agent item by reasoning])
                                 (when (= 1 (count @calls))
                                   (provider-failure! {:code "quota_exhausted"}))
                                 "READY done")]
        (let [r (command root "run" "codex,claude,antigravity" "--items" "T1,T2"
                         "--grant" "none" "--reasoning" "high" "--agent-strategy" "round-robin")
              {:keys [id agent agent-strategy]} (latest root)]
          (is (zero? (:exit r)) r)
          (is (= "codex,claude,antigravity" agent))
          (is (= "round-robin" agent-strategy))
          (is (= 3 (count @calls)))
          (let [rows (:attempts (report root id))]
            (is (= ["codex" "claude" "antigravity"] (mapv :agent rows)))
            (is (= @calls (mapv (juxt :agent :item :by :reasoning) rows)))
            (is (= (:by (first rows)) (:by (second rows))))
            (is (every? #(= "high" (:reasoning %)) rows))))))))

(deftest capped-pool-stop-and-resume
  (doseq [strategy ["ordered" "round-robin" "least-busy" "most-quota"]]
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            active (atom {})
            full (promise)]
        (add! root "stop here" "--checkout" "none")
        (dotimes [i 5]
          (add! root (str "work " i) "--checkout" "none" "--waits-on" "T1"))
        (with-redefs [worker/check-available! identity
                      quota/report (fn [a _] [(balance a 80)])
                      worker/run
                      (fn [{:keys [id item agent]} _]
                        (if (= "T1" item)
                          (is (zero? (:exit (command root "stop" id))))
                          (let [running (swap! active assoc item agent)]
                            (try
                              (is (<= (count running) 3))
                              (is (<= (get (frequencies (vals running)) "codex" 0) 1))
                              (when (= 3 (count running)) (deliver full (frequencies (vals running))))
                              (is (= {"codex" 1 "claude" 2} (deref full 5000 nil)))
                              (finally (swap! active dissoc item)))))
                        "READY done")]
          (let [r (command root "run" "codex,claude" "--items" "T1-T6" "--grant" "none"
                           "--parallel" "3" "--agent-limit" "codex=1" "--agent-strategy" strategy)
                run (latest root)]
            (is (zero? (:exit r)) r)
            (is (= "paused" (:status run)))
            (is (= {:codex 1} (:agent-limits run)))
            (is (zero? (:exit (command root "resume" (:id run)))))
            (is (= 6 (finished-count (latest root))))))))))

(deftest parallel-pool-locks-and-grants
  (doseq [strategy ["ordered" "round-robin" "least-busy" "most-quota"]]
    (tu/with-isolated-config
      (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            ws (config/load-workspace root {} nil)
            started (promise)]
        (add! root "waiting" "--checkout" "none" "--resources" "staging-1")
        (add! root "free" "--checkout" "none")
        (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
        (with-redefs [worker/check-available! (constantly true)
                      quota/report (fn [a _] [(balance a (if (= a "codex") 80 60))])
                      worker/run
                      (fn [{:keys [agent item by scratch grants]} prompt]
                        (is (= agent (:agent (session/read-session by))))
                        (is (str/starts-with? by (str agent "-")))
                        (is (str/includes? prompt (str scratch)))
                        (is (= by (:claimed-by (files/get-item! ws item))))
                        (if (= "T2" item)
                          (do
                            (is (= :open (:state (files/get-item! ws "T1"))))
                            (is (= "codex" agent))
                            (is (empty? grants))
                            (is (str/includes? prompt "No write gates"))
                            (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
                            (is (deref started 10000 false)))
                          (do
                            (deliver started true)
                            (is (= "copilot" agent))
                            (is (= #{:deploy} grants))
                            (is (str/includes? prompt "Workspace instructions from"))
                            (is (str/includes? prompt "Authorized external gates: deploy"))
                            (is (= by (:holder (first (lock/list-locks (:locks-dir ws))))))))
                        "READY done")]
          (let [r (command root "run" "codex,copilot" "--items" "T1,T2" "--parallel" "2"
                           "--agent-limit" "codex=1" "--agent-limit" "copilot=1"
                           "--agent-strategy" strategy "--grant" "T1=deploy" "--grant" "T2=none")]
            (is (zero? (:exit r)) r)
            (is (empty? (lock/list-locks (:locks-dir ws))))))))))

(deftest serial-quota-pause-and-agent-override
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          ws (config/load-workspace root {} nil)
          calls (atom [])
          reset-at "2030-01-02T03:04:05Z"]
      (dotimes [i 6] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (case [agent item]
                                   ["codex" "T1"] (provider-failure! {:code "insufficient_quota"})
                                   ["claude" "T2"] (provider-failure! {:status 429 :reason "individual_quota_exhausted"
                                                                       :reset_at reset-at})
                                   "READY done"))]
        (let [r (command root "run" "codex" "--items" "T1-T6" "--grant" "none")
              {:keys [id counts quota-pause]} (latest root)]
          (is (= 1 (:exit r)) r)
          (is (= [["codex" "T1"]] @calls))
          (is (= {:agent "codex" :item "T1"} quota-pause))
          (is (= {:total 6 :finished 0 :active 0 :waiting 5 :failed 1} counts))
          (is (str/includes? (:err r) "--agent"))
          (is (not (str/includes? (:err r) "private diagnostic")))
          (doseq [item ["T2" "T3" "T4" "T5" "T6"]]
            (is (= :open (:state (files/get-item! ws item)))))
          (let [r (command root "resume" id "--agent" "claude")
                run (latest root)]
            (is (= 1 (:exit r)) r)
            (is (= [["codex" "T1"] ["claude" "T1"] ["claude" "T2"]] @calls))
            (is (= {:agent "claude" :item "T2" :reset-at reset-at}
                   (:quota-pause run) (:quota-pause (report root id))))
            (doseq [text [(:err r) (:out (command root "runs")) (:out (command root "report" id))]]
              (is (str/includes? text "Dispatch paused for claude"))
              (is (str/includes? text reset-at))))
          ;; A plain resume returns to the saved agent. Old quota failures in
          ;; either agent's history cannot pause this invocation.
          (is (zero? (:exit (command root "resume" id))))
          (is (= (mapv #(vector "codex" %) ["T2" "T3" "T4" "T5" "T6"]) (drop 3 @calls)))
          (is (= "done" (:status (latest root))))
          (is (nil? (:quota-pause (latest root)))))))))

(deftest ordinary-failures-do-not-stop-dispatch
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (dotimes [i 3] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/run (fn [{:keys [item]} _]
                                 (case item
                                   "T1" (provider-failure! {:status 429 :reset_at "2030-01-02T03:04:05Z"})
                                   "T2" "BLOCKED service unavailable. Quota exhausted."
                                   "T3" "READY done"))]
        (is (= 1 (:exit (command root "run" "codex" "--items" "T1-T3" "--grant" "none"
                                 "--parallel" "3" "--agent-limit" "codex=1"))))
        (let [run (latest root)]
          (is (nil? (:quota-pause run)))
          (is (= "throttled" (get-in run [:items :T1 :provider-error :category])))
          (is (= ["failed" "failed" "done"] (mapv :outcome (:attempts (report root (:id run)))))))))))

(deftest parallel-quota-pause-dequeues-before-draining
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
          ws (config/load-workspace root {} nil)
          locks (:locks-dir ws)
          _ (add! root "waiting" "--checkout" "none" "--resources" "staging-1")
          _ (add! root "exhausted" "--checkout" "none" "--resources" "staging-2")
          _ (add! root "active" "--checkout" "none")
          _ (add! root "dependent" "--checkout" "none" "--waits-on" "T3")
          fail (promise)
          finish (promise)
          started (promise)]
      (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
      (with-redefs [worker/run (fn [{:keys [item]} _]
                                 (case item
                                   "T2" (do (deref fail 15000 nil)
                                            (provider-failure! {:code "quota_exhausted"}))
                                   "T3" (do (deliver started true) (deref finish 20000 nil))
                                   (is false (str "unexpected dispatch " item)))
                                 "READY done")]
        (let [runner (future (command root "run" "codex" "--items" "T1-T4" "--grant" "none" "--parallel" "3"))]
          (try
            (is (deref started 5000 false))
            (is (tu/wait-until 5000 #(some (fn [a] (= "lock-wait" (:phase a))) (:activity (latest root)))))
            (is (= ["T1"] (mapv :item (queue/entries locks))))
            (deliver fail true)
            (is (tu/wait-until 5000 #(empty? (tu/queue-files locks))))
            (is (not (realized? runner)))
            (is (tu/wait-until 5000 #(= ["staging-1"] (mapv :name (lock/list-locks locks)))))
            (finally
              (deliver fail true)
              (deliver finish true)
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))))
          (is (= 1 (:exit (deref runner 15000 nil))))
          (let [run (latest root)
                saved (config/read-edn-file (bstore/path (:id run) ".edn"))]
            (is (= :done (:state (files/get-item! ws "T3"))))
            (is (empty? (:lock-waits saved)))
            (doseq [id ["T1" "T4"]]
              (let [it (get-in saved [:items id])]
                (is (= :open (:state (files/get-item! ws id))))
                (is (= :pending (get-in it [:execution :stage])))
                (is (nil? (get-in it [:execution :by])))
                (is (empty? (:history it)))))))))))

(deftest quota-during-acquisition-releases-new-locks
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          ws (config/load-workspace root {} nil)
          _ (add! root "first" "--checkout" "none")
          _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
          take-locks lock/take!
          taken (promise)]
      (with-redefs [worker/run (fn [{:keys [item]} _]
                                 (is (= "T1" item))
                                 (is (deref taken 5000 false))
                                 (provider-failure! {:code "usage_limit_reached"}))
                    lock/take! (fn [dir names body opts]
                                 (let [res (take-locks dir names body opts)]
                                   ;; Let the first worker fail after T2 takes its lock but before
                                   ;; the scheduler can claim it or move on to another pass.
                                   (when (and (= "T2" (:item body)) (:ok res))
                                     (deliver taken true)
                                     (is (tu/wait-until 5000 #(:quota-pause (latest root)))))
                                   res))]
        (is (= 1 (:exit (command root "run" "codex" "--items" "T1,T2" "--grant" "none" "--parallel" "2"))))
        (is (= :open (:state (files/get-item! ws "T2"))))
        (is (empty? (lock/list-locks (:locks-dir ws))))
        (is (= 1 (count (session/all-sessions))))))))

(deftest quota-during-worker-setup
  (doseq [retry? [false true]]
    (tu/with-isolated-config
      (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            ws (config/load-workspace root {} nil)
            _ (add! root "first" "--checkout" "none")
            _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
            start #(command root "run" "codex" "--items" "T1,T2" "--grant" "none" "--parallel" "2")
            previous (when retry?
                       (with-redefs [worker/run (fn [& _] "BLOCKED cannot verify")]
                         (is (= 1 (:exit (start))))
                         (latest root)))
            reset-scratch bstore/reset-scratch-dir!
            preparing (promise)]
        ;; T2 has its claim and locks, but no worker launch checkpoint yet.
        (with-redefs [plan/assignment (fn [_ _ turn] {:agent "codex" :turn-step (if (zero? turn) 1 2)})
                      bstore/reset-scratch-dir!
                      (fn [id item]
                        (when (= "T2" item)
                          (deliver preparing true)
                          (is (tu/wait-until 5000 #(:quota-pause (latest root)))))
                        (reset-scratch id item))
                      worker/run (fn [{:keys [item]} _]
                                   (is (= "T1" item))
                                   (is (deref preparing 5000 false))
                                   (provider-failure! {:code "quota_exhausted"}))]
          (is (= 1 (:exit (if retry? (command root "resume" (:id previous)) (start))))))
        (let [run (latest root)
              checkpoint (config/read-edn-file (bstore/path (:id run) ".edn"))
              it (get-in checkpoint [:items "T2"])]
          (is (= 1 (:agent-turn checkpoint)))
          (is (empty? (lock/list-locks (:locks-dir ws))))
          (is (= (item-by previous "T2") (item-by run "T2")))
          (is (= (if retry? :in-progress :open) (:state (files/get-item! ws "T2"))))
          (is (= (if retry? :worker-started :pending) (get-in it [:execution :stage])))
          (is (= (if retry? [:failed] []) (mapv :outcome (:history it))))
          (with-redefs [worker/run (fn [& _] "READY done")]
            (is (zero? (:exit (command root "resume" (:id run)))))
            (is (= 2 (finished-count (latest root))))))))))

(deftest resume-live-pending-locks-and-decoupled-acquire
  (when (fs/which "git")
    (testing "live :pending lock re-derivation on resume preserves planned checkout override and updates Resources"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              backend-other (init-git-repo! (fs/path repos-parent "backend-other"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]
                                                     :git-repos-under [repos-parent]}}})
              _ (add! root "first" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "second" "--checkout" "backend" "--resources" "staging-1")
              locks-during-t2 (atom nil)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [id item repo]} _]
                                       (when (= "T1" item)
                                         (is (zero? (:exit (command root "stop" id)))))
                                       (when (= "T2" item)
                                         (is (= backend-other repo))
                                         (reset! locks-during-t2
                                                 (set (map :name (json/parse-string
                                                                  (:out (run-cli "lock" "list" "--root" root "--json"))
                                                                  true)))))
                                       (ready-in repo))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature"
                                         "--items" "T1,T2" "--checkout" "T2=backend-other" "--grant" "commit"))))
              (let [id (:id (latest root))]
                (is (= "paused" (:status (latest root))))
                ;; Edit T2's live Resources while paused!
                (is (zero? (:exit (run-cli "resource" "T2" "--root" root "--add" "staging-2" "--remove" "staging-1"))))
                (let [r (command root "resume" id)
                      ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (= ["staging-2" "backend-other"] (get-in ckpt [:items "T2" :locks])))
                  (is (= #{"staging-2" "backend-other"} @locks-during-t2))
                  (is (some? backend)))))))))

    (testing "already-held lock detection on resume: partial holds refused (exit 1), full or empty holds succeed"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              _ (add! root "first" "--checkout" "backend" "--resources" "staging-1")]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              ;; Release only staging-1 -> by holds backend but not staging-1 -> partial hold refused!
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" by))))
              (with-redefs [worker/run (fn [& _] (is false "must not start worker on partial lock hold"))]
                (let [r (command root "resume" id)]
                  (is (= 1 (:exit r)) r)
                  (is (str/includes? (:err r) "holds backend but not staging-1") r)))
              ;; Release backend too -> by holds 0 locks -> resume takes both all-or-nothing and succeeds!
              (is (zero? (:exit (run-cli "lock" "release" "backend" "--root" root "--by" by))))
              (with-redefs [worker/run (fn [{:keys [repo]} _] (ready-in repo))]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (some? backend)))))))))

    (testing "stop-vs-acquire race releases just-taken locks and pauses without claiming or creating a session"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
              orig-take lock/take!
              ws (config/load-workspace root {} nil)]
          (binding [config/*cwd* outside]
            (with-redefs [lock/take!
                          (fn [locks-dir names body opts]
                            (let [res (orig-take locks-dir names body opts)]
                              ;; Simulate `agent stop` arriving right as locks are acquired.
                              (when-let [run (latest root)]
                                (fsx/create-exclusive! (fs/path (config/state-dir) "runs" (str (:id run) ".stop")) ""))
                              res))
                          worker/run (fn [& _] (is false "must not start worker after stop"))]
              (let [r (command root "run" "codex" "--items" "T1" "--grant" "none")
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "paused" (:status run)))
                (is (= :open (:state (files/get-item! ws "T1"))) "item must not be claimed when stopped")
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                    "locks must be released immediately on stop")
                (is (empty? (session/all-sessions))
                    "no orphan session file may be created when stopped before claim")))))))))

(deftest parallel-flag-validation-and-resume
  (when (fs/which "git")
    (testing "--parallel validates 1..20 in draft and start, rejects 0, negative, >20 and non-integers"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws)
              _ (add! root "one" "--checkout" "none")]
          (binding [config/*cwd* outside]
            (doseq [bad ["0" "-1" "21" "abc" "1.5"]
                    sub [["run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" bad]
                         ["run" "codex" "--items" "T1" "--grant" "none" "--parallel" bad]]]
              (let [r (apply command root sub)]
                (is (= 1 (:exit r)) (pr-str [bad sub r]))))
            (doseq [ok ["1" "2" "20"]]
              (let [r (command root "run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" ok)
                    j (json/parse-string
                       (:out (command root "run" "draft" "codex" "--items" "T1" "--grant" "none" "--parallel" ok "--json"))
                       true)]
                (is (zero? (:exit r)) r)
                (is (str/includes? (:out r) (str "parallel=" ok)))
                (is (= (parse-long ok) (:parallel j)))))))))

    (testing ":parallel is saved in checkpoint and honored on agent resume"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws)
              _ (add! root "first" "--checkout" "none")
              _ (add! root "second" "--checkout" "none" "--waits-on" "T1")
              _ (add! root "third" "--checkout" "none" "--waits-on" "T1")
              t2-started (promise)
              t3-started (promise)]
          (binding [config/*cwd* outside]
            ;; Pause right after T1 completes; T2 and T3 wait on T1 so only T1 runs first.
            (with-redefs [worker/run (fn [{:keys [id item]} _]
                                       (when (= "T1" item)
                                         (is (zero? (:exit (command root "stop" id)))))
                                       "READY done")]
              (let [r (command root "run" "codex" "--items" "T1,T2,T3" "--grant" "none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= "paused" (:status (latest root))))
                (is (= 2 (:parallel (latest root))))))
            ;; On resume, T2 and T3 must run truly concurrently (both reach barrier before either finishes).
            (let [id (:id (latest root))]
              (with-redefs [worker/run (fn [{:keys [item]} _]
                                         (case item
                                           "T2" (do (deliver t2-started true)
                                                    (is (deref t3-started 10000 false) "T3 must run concurrently with T2 on resume"))
                                           "T3" (do (deliver t3-started true)
                                                    (is (deref t2-started 10000 false) "T2 must run concurrently with T3 on resume")))
                                         "READY done")]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (latest root))))
                  (is (= 3 (finished-count (latest root)))))))))))))

(deftest parallel-external-lock-contention
  (testing "--parallel 2: T1/T2 waiting on external staging-1/staging-2 do not block T3/T4, dequeue when full, keep FIFO since-ms, and complete on release"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "needs s2" "--checkout" "none" "--resources" "staging-2")
            _ (add! root "ready 3" "--checkout" "none")
            _ (add! root "ready 4" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-2" "--root" root "--by" "ext-2"))))
            t3-in (promise)
            t4-in (promise)
            release-t34 (promise)
            t1-first-ms (atom nil)
            orig-enqueue queue/enqueue!
            started (atom [])]
        (binding [config/*cwd* outside]
          (with-redefs [queue/enqueue! (fn [ld ms by body]
                                         (when (and (= "T1" (:item body)) (nil? @t1-first-ms))
                                           (reset! t1-first-ms ms))
                                         (orig-enqueue ld ms by body))
                        worker/run (fn [{:keys [item]} _]
                                     (swap! started conj item)
                                     (case item
                                       "T3" (do (deliver t3-in true)
                                                (deref release-t34 15000 nil))
                                       "T4" (do (deliver t4-in true)
                                                (deref release-t34 15000 nil))
                                       nil)
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2,T3,T4"
                                           "--grant" "none" "--parallel" "2"))]
              ;; T3 and T4 must BOTH start concurrently while T1 and T2 hold 0 locks and 0 slots.
              (is (deref t3-in 10000 false) "T3 started immediately despite T1/T2 waiting")
              (is (deref t4-in 10000 false) "T4 started concurrently with T3")
              ;; Because active == 2 == parallel, T1 and T2's queue entries MUST be dequeued!
              (is (tu/wait-until 5000 #(empty? (tu/queue-files locks-dir)))
                  "waiting entries must be dequeued while active == parallel")
              (is (some? @t1-first-ms) "T1 recorded its original since-ms")
              ;; External session takes staging-1 without yielding while runner is full!
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [ext-r (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-free")]
                (is (zero? (:exit ext-r)) (str "external session must not be starved while runner is full: " (:err ext-r))))
              ;; Also enqueue a late external waiter after T1's original timestamp; when T1 re-enqueues
              ;; after T3/T4 finish, T1 must sort AHEAD of ext-late (preserving its original since-ms).
              (let [ext-late (queue/enqueue! locks-dir (+ @t1-first-ms 5000) "ext-late"
                                             {:resources ["staging-1"] :workspace "w" :item "EXT"})]
                (try
                  ;; Release T3 and T4 -> worker completion wakes scheduler immediately and T1/T2 re-enqueue!
                  (deliver release-t34 true)
                  (is (tu/wait-until 10000
                                     #(let [es (queue/entries locks-dir)]
                                        (and (some (fn [e] (= "T1" (:item e))) es)
                                             (some (fn [e] (= "T2" (:item e))) es))))
                      "T1 and T2 re-enqueued after T3/T4 freed slots")
                  (let [t1-entry (first (filter #(= "T1" (:item %)) (queue/entries locks-dir)))]
                    (is (= @t1-first-ms (:ms t1-entry)) "T1 preserved its original FIFO since-ms")
                    (is (< (:ms t1-entry) (:ms ext-late)) "T1 stays ahead of later external waiter"))
                  ;; Release external locks -> T1 and T2 acquire (T1 ahead of ext-late!) and finish!
                  (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-free"))))
                  (is (zero? (:exit (run-cli "lock" "release" "staging-2" "--root" root "--by" "ext-2"))))
                  (let [r (deref run-fut 15000 :hung)]
                    (is (not= :hung r))
                    (is (zero? (:exit r)) r)
                    (is (= "done" (:status (latest root))))
                    (is (= 4 (finished-count (latest root))))
                    (is (= #{"T3" "T4"} (set (take 2 @started))) "T3 and T4 ran first")
                    (is (= #{"T1" "T2"} (set (drop 2 @started))) "T1 and T2 ran after external locks freed"))
                  (finally
                    (queue/dequeue! ext-late))))))))))

  (testing "--parallel 1: T1 waiting on external staging-1 does not block ready T2"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "ready 2" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)
            order (atom [])]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (swap! order conj item)
                                     (when (= "T2" item)
                                       (deliver t2-in true)
                                       (deref release-t2 15000 nil))
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2"
                                           "--grant" "none" "--parallel" "1"))]
              (is (deref t2-in 10000 false) "T2 must run immediately even under --parallel 1")
              (is (tu/wait-until 5000 #(empty? (tu/queue-files locks-dir)))
                  "T1 dequeued while active == 1")
              (deliver release-t2 true)
              ;; Wait until T1 re-enqueues and sleeps on staging-1, then release staging-1.
              (is (tu/wait-until 10000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 re-enqueued after T2 finished")
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [r (deref run-fut 15000 :hung)]
                (is (not= :hung r))
                (is (zero? (:exit r)) r)
                (is (= ["T2" "T1"] @order))
                (is (= "done" (:status (latest root)))))))))))

  (testing "worker completion wakes a sleeping shared watcher immediately (well below safety-wake-ms)"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "runs fast" "--checkout" "none")
            _ (add! root "waits on T2" "--checkout" "none" "--waits-on" "T2")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)
            t3-in (promise)]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (case item
                                       "T2" (do (deliver t2-in true)
                                                (deref release-t2 15000 nil))
                                       "T3" (deliver t3-in true)
                                       nil)
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2,T3"
                                           "--grant" "none" "--parallel" "2"))]
              ;; T1 waits on staging-1 (1 free slot -> watcher is armed!), T2 is active, T3 waits on T2.
              (is (deref t2-in 10000 false))
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir))))
              ;; Let the shared watcher arm, then finish T2 -> T2 cancels the watcher and T3 starts right away!
              (Thread/sleep 300)
              (let [t0 (System/currentTimeMillis)]
                (deliver release-t2 true)
                (is (deref t3-in 10000 false) "T3 must start promptly after T2 finishes")
                (is (< (- (System/currentTimeMillis) t0) 10000) "woke watcher immediately"))
              (is (zero? (:exit (run-cli "lock" "release" "staging-1" "--root" root "--by" "ext-1"))))
              (let [r (deref run-fut 15000 :hung)]
                (is (not= :hung r))
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))))))))

(deftest parallel-serialization-and-concurrency
  (when (fs/which "git")
    (testing "items sharing a resource lock serialize even under --parallel 2"
      (tu/with-isolated-config
        (let [outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
              _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
              _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
              in-flight (atom 0)
              max-in-flight (atom 0)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [_ _]
                                       (let [n (swap! in-flight inc)]
                                         (swap! max-in-flight max n)
                                         (Thread/sleep 150)
                                         (swap! in-flight dec))
                                       "READY done")]
              (let [r (command root "run" "codex" "--items" "T1,T2" "--grant" "none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= 1 @max-in-flight) "overlapping lock items must never run concurrently")))))))

    (testing "items targeting the same checkout serialize even without configured repo locks"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (add! root "third" "--resources" "none")
              _ (add! root "fourth" "--resources" "none")
              in-flight (atom 0)
              max-in-flight (atom 0)]
          (with-redefs [worker/run (fn [{:keys [repo]} _]
                                     (let [n (swap! in-flight inc)]
                                       (swap! max-in-flight max n)
                                       (Thread/sleep 150)
                                       (swap! in-flight dec))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T3,T4"
                             "--grant" "commit" "--parallel" "2")]
              (is (zero? (:exit r)) r)
              (is (= 1 @max-in-flight) "same execution directory must serialize"))))))

    (testing "items targeting different checkouts (and mixed repo + :no-repo) run truly concurrently under --parallel 2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend"))
              frontend (init-git-repo! (fs/path repos-parent "frontend"))
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "backend task" "--checkout" "backend")
              _ (add! root "frontend task" "--checkout" "frontend")
              _ (add! root "no-repo task" "--checkout" "none")
              b-in (promise)
              f-in (promise)]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (case item
                                         "T1" (do (deliver b-in true)
                                                  (is (deref f-in 10000 false) "frontend must overlap with backend"))
                                         "T2" (do (deliver f-in true)
                                                  (is (deref b-in 10000 false) "backend must overlap with frontend"))
                                         nil)
                                       (if no-repo?
                                         "READY done"
                                         (do
                                           (git-in repo "commit" "--allow-empty" "-qm" item)
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2,T3"
                               "--grant" "commit" "--grant" "T3=none" "--parallel" "2")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (= 3 (finished-count (latest root))))
                (is (some? backend))
                (is (some? frontend))))))))))

(deftest parallel-worker-activity
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          _ (add! root "waiting" "--checkout" "none" "--resources" "staging-1")
          _ (add! root "quiet" "--checkout" "none")
          _ (add! root "chatty" "--checkout" "none")
          now (atom (u/epoch-ms))
          started @now
          workers {"T2" (promise) "T3" (promise)}
          release (promise)
          saved (promise)
          save! bstore/save!]
      (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
      (with-redefs [u/epoch-ms #(deref now)
                    worker/run (fn [{:keys [item on-event]} _]
                                 (deliver (workers item) on-event)
                                 (deref release 15000 nil)
                                 "READY done")
                    bstore/save! (fn [run]
                                   (let [result (save! run)]
                                     (when (= :tool (:last-event (peek (get-in result [:items "T3" :history]))))
                                       (deliver saved true))
                                     result))
                    watch/wait-for-change!
                    (fn [& _]
                      ;; Inspect the batch at the point where it would block for a lock change.
                      (try
                        (let [_ (deref (workers "T2") 5000 nil)
                              event! (deref (workers "T3") 5000 nil)
                              {:keys [id counts activity]} (latest root)]
                          (is (= ["lock-wait" "worker" "worker"] (mapv :phase activity)))
                          (is (= [2 1 0] ((juxt :active :waiting :failed) counts)))
                          (swap! now + 599999)
                          (is (false? (get-in (latest root) [:activity 1 :inactive])))
                          (swap! now inc)
                          (is (= [nil true true] (mapv :inactive (:activity (latest root)))))
                          (event! :tool)
                          (is (deref saved 5000 false))
                          (swap! now + 1000)
                          (let [run (latest root)
                                text (:out (command root "runs"))]
                            (is (= "running" (:status run)))
                            (is (= [nil true false] (mapv :inactive (:activity run))))
                            (is (= {:item "T3" :phase "worker" :elapsed-ms 601000 :last-event "tool"
                                    :last-event-ms (+ started 600000) :silent-ms 1000 :inactive false}
                                   (get-in run [:activity 2])))
                            (is (str/includes? text "T1  lock-wait  elapsed=10m01s"))
                            (is (str/includes? text "T2  worker  elapsed=10m01s  last-event=none  silent=10m01s  INACTIVE"))
                            (is (re-find #"T3  worker  elapsed=10m01s  last-event=tool@\S+Z  silent=1s" text))
                            (is (= 1 (count (re-seq #"INACTIVE" text)))))
                          (swap! now + 599000)
                          (is (true? (get-in (latest root) [:activity 2 :inactive]))
                              "silence can recur after a tool event")
                          (is (zero? (:exit (command root "stop" id)))))
                        (finally (deliver release true))))]
        (let [r (command root "run" "codex" "--items" "T1,T2,T3" "--grant" "none" "--parallel" "3")]
          (is (zero? (:exit r)) r)
          (is (= "paused" (:status (latest root))))
          (is (= 2 (finished-count (latest root))))
          (is (empty? (:activity (latest root)))))))))

(deftest agent-stop-while-waiting-on-external-locks
  (testing "agent stop while T1 waits on external lock and T2 is active: dequeues T1, leaves no orphan session, finishes T2, records :paused"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            ws (config/load-workspace root {} nil)
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "active 2" "--checkout" "none")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))
            t2-in (promise)
            release-t2 (promise)]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (when (= "T2" item)
                                       (deliver t2-in true)
                                       (deref release-t2 15000 nil))
                                     "READY done")]
            (let [run-fut (future (command root "run" "codex" "--items" "T1,T2"
                                           "--grant" "none" "--parallel" "2"))]
              (is (deref t2-in 10000 false) "T2 active")
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 queued on staging-1")
              (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
                ;; Request stop: watcher wakes via .stop, T1 dequeues immediately while T2 is still running!
                (is (zero? (:exit (command root "stop" run-id))))
                (is (tu/wait-until 10000 #(empty? (tu/queue-files locks-dir)))
                    "T1 queue entry must be removed immediately on agent stop")
                ;; Now let active T2 finish cleanly.
                (deliver release-t2 true)
                (let [r (deref run-fut 15000 :hung)
                      run (latest root)
                      runner-sessions (remove #(= "ext-1" (:id %)) (session/all-sessions))]
                  (is (not= :hung r))
                  (is (zero? (:exit r)) r)
                  (is (= "paused" (:status run)))
                  (is (= :open (:state (files/get-item! ws "T1"))))
                  (is (= :done (:state (files/get-item! ws "T2"))))
                  (is (empty? (tu/queue-files locks-dir)))
                  ;; Only T2 ever created a runner session file (and it is ended); T1 left zero orphan sessions!
                  (is (= 1 (count runner-sessions)) (pr-str runner-sessions))
                  (is (= :ended (:state (first runner-sessions))))))))))))

  (testing "agent stop while sleeping exclusively on external lock wakes immediately with zero session files"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            ws (config/load-workspace root {} nil)
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))]
        (binding [config/*cwd* outside]
          (with-redefs [worker/run (fn [& _] (is false "worker must not start"))]
            (let [run-fut (future (command root "run" "codex" "--items" "T1"
                                           "--grant" "none" "--parallel" "1"))]
              (is (tu/wait-until 5000 #(some (fn [e] (= "T1" (:item e))) (queue/entries locks-dir)))
                  "T1 queued on staging-1")
              (Thread/sleep 300)
              (let [t0 (System/currentTimeMillis)
                    run-id (:id (latest root))]
                (is (zero? (:exit (command root "stop" run-id))))
                (let [r (deref run-fut 10000 :hung)
                      elapsed (- (System/currentTimeMillis) t0)]
                  (is (not= :hung r))
                  (is (zero? (:exit r)) r)
                  (is (< elapsed 5000) (str "stop woke watcher after " elapsed " ms"))
                  (is (= "paused" (:status (latest root))))
                  (is (= :open (:state (files/get-item! ws "T1"))))
                  (is (empty? (tu/queue-files locks-dir)))
                  (is (empty? (remove #(= "ext-1" (:id %)) (session/all-sessions)))
                      "stopped waiter left zero runner session files"))))))))))

(deftest no-contention-run-does-not-require-file-watcher
  (testing "run with no external lock contention succeeds even when watch/waiter returns nil"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            _ (add! root "first" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "second" "--checkout" "none" "--resources" "staging-1")
            _ (add! root "third" "--checkout" "none" "--waits-on" "T1")]
        (binding [config/*cwd* outside]
          (with-redefs [watch/waiter (constantly nil)
                        worker/run (fn [_ _] "READY done")]
            (let [r (command root "run" "codex" "--items" "T1,T2,T3"
                             "--grant" "none" "--parallel" "2")]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= 3 (finished-count (latest root))))))))))

  (testing "external lock contention fails cleanly with missing-tool-message and cleans up queue entries when watch/waiter returns nil"
    (tu/with-isolated-config
      (let [outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
            locks-dir (fs/path root "locks")
            _ (add! root "needs s1" "--checkout" "none" "--resources" "staging-1")
            _ (is (zero? (:exit (run-cli "lock" "take" "staging-1" "--root" root "--by" "ext-1"))))]
        (binding [config/*cwd* outside]
          (with-redefs [watch/waiter (constantly nil)
                        worker/run (fn [& _] (is false "must not run"))]
            (let [r (command root "run" "codex" "--items" "T1" "--grant" "none" "--parallel" "1")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "cannot wait:") r)
              (is (empty? (tu/queue-files locks-dir)) "queue entry cleaned up in finally"))))))))

(deftest scheduler-exception-drains-active-workers-and-persists-failed-status
  (when (fs/which "git")
    (testing "watch/check-available! failure while T1 is active awaits T1 before releasing run lock and saves :status :failed"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:resources {:static ["r1" "r2"]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "active no-repo item" "--checkout" "none" "--resources" "r1")
              _ (add! root "contended no-repo item" "--checkout" "none" "--resources" "r2")
              ws (config/load-workspace root {} nil)
              _ (is (:ok (lock/try-take! (:locks-dir ws) ["r2"]
                                         (lock/render-body {:holder "ext-1" :item "EXT"}))))
              t1-started (promise)
              t1-release (promise)
              t1-finished (atom false)
              check-hit (promise)]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (when (= "T1" item)
                                       (deliver t1-started true)
                                       @t1-release
                                       (reset! t1-finished true)
                                       "READY [tests=passed] t1 finished cleanly"))
                        watch/check-available! (fn []
                                                 (deliver check-hit true)
                                                 ;; Release T1 slightly after the scheduler throws to prove
                                                 ;; execute! waits for T1 instead of returning early!
                                                 (future
                                                   (Thread/sleep 80)
                                                   (deliver t1-release true))
                                                 (u/fail! u/exit-error "simulated missing watcher"))]
            (let [r (command root "run" "codex" "--no-repo" "--parallel" "2"
                             "--items" "T1,T2" "--grant" "none")
                  run (newest root)
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))]
              (is (true? (deref t1-started 1000 false)))
              (is (true? (deref check-hit 1000 false)))
              (is (= 1 (:exit r)) r)
              (is (true? @t1-finished) "scheduler must drain active worker before returning and releasing .lock")
              (is (= :failed (:status ckpt)) "checkpoint must not remain stuck at :running")
              (is (nil? (:pid ckpt)))
              (is (some? (:failure ckpt)))
              (is (= :done (get-in ckpt [:items "T1" :completion :stage]))))))))))

(deftest intra-run-dependency-gate-and-move-race-protection
  (testing "derive-all treats active, missing-mid-move, and unpublished intra-run waits as unmet"
    (tu/with-isolated-config
      (let [root (tu/make-ws {:config {:gates {:grantable [:commit :push]}}})
            _ (add! root "prereq")
            _ (add! root "dependent" "--waits-on" "T1")
            ws (config/load-workspace root {} nil)
            run {:id "r-dep"
                 :workspace root
                 :order ["T1" "T2"]
                 :items {"T1" {:id "T1" :mode :no-repo :grants #{} :locks []
                               :execution {:stage :verified :by "codex-1"
                                           :ready {:sha nil :summary "ok" :work-digest "d1"}}
                               :publication {:stage :pending}
                               :completion {:stage :pending}}
                         "T2" {:id "T2" :mode :no-repo :grants #{} :locks []
                               :execution {:stage :pending :by nil :ready nil}
                               :publication {:stage :pending}
                               :completion {:stage :pending}}}
                 :shared-branches {}}
            derive-all scheduler/derive-all]
        ;; 1. T1 is live :done on disk, but intra-run :completion :stage is still :pending
        ;;    (e.g. manual closure awaiting :finish-verified-closed) -> T2 must wait!
        (is (zero? (:exit (run-cli "--root" root "--by" "alice" "claim" "T1"))))
        (is (zero? (:exit (run-cli "--root" root "--by" "alice" "done" "T1" "--result" "manual"))))
        (let [d (derive-all {:ws ws} ws run {} #{})]
          (is (= :waiting (get-in d ["T2" :status])))
          (is (= :waiting-on-dep (get-in d ["T2" :reason]))))
        ;; 2. T1 disappears from files/load-all mid-move while active -> T2 must still wait!
        (let [orig-load files/load-all]
          (with-redefs [files/load-all (fn [w] (vec (remove #(= "T1" (:id %)) (orig-load w))))]
            (let [d (derive-all {:ws ws} ws run {} #{"T1"})]
              (is (= :waiting (get-in d ["T2" :status])))
              (is (= :waiting-on-dep (get-in d ["T2" :reason]))))))
        ;; 3. Once T1 is finished in run and not active, T2 becomes runnable!
        (let [run-done (assoc-in run [:items "T1" :completion :stage] :done)
              d (derive-all {:ws ws} ws run-done {} #{})]
          (is (= :runnable (get-in d ["T2" :status]))))))))

(deftest shared-quota-exhaustion-and-restart
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          ws (config/load-workspace root {} nil)
          calls (atom [])
          reset-at "2035-01-01T00:00:00Z"
          exhausted (atom true)]
      (dotimes [i 2] (add! root (str "work " i) "--checkout" "none" "--resources" "staging-1"))
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] [(balance (if (= a "copilot") "other" "shared") 80)])
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (when @exhausted
                                   (provider-failure! {:code "quota_exhausted"
                                                       :reset_at (if (= agent "codex") "2036-01-01T00:00:00Z" reset-at)}))
                                 "READY done")]
        (let [r (command root "run" "codex,claude,copilot" "--items" "T1,T2" "--grant" "none")
              {:keys [id quota-pause]} (latest root)]
          (is (= 1 (:exit r)) r)
          (is (= [["codex" "T1"] ["copilot" "T1"]] @calls))
          (is (= reset-at (:reset-at quota-pause)))
          (is (str/includes? (:err r) reset-at))
          (is (str/includes? (:out (command root "report" id)) "--agent"))
          (is (= :open (:state (files/get-item! ws "T2"))))
          (is (empty? (lock/list-locks (:locks-dir ws))))
          (reset! exhausted false)
          (is (zero? (:exit (command root "resume" id))))
          (is (= [["codex" "T1"] ["codex" "T2"]] (drop 2 @calls)))
          (is (nil? (:quota-pause (latest root)))))))))

(deftest quota-retry-waits-for-capped-agent
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          capacity plan/with-capacity
          started (promise)
          saturated (promise)
          calls (atom [])]
      (dotimes [i 2] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! identity
                    quota/report (fn [a _] [(balance a 80)])
                    plan/with-capacity (fn [admission]
                                         (let [result (capacity admission)]
                                           (when (and (= ["claude"] (:pool admission)) (empty? (:pool result)))
                                             (deliver saturated true))
                                           result))
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (case [agent item]
                                   ["codex" "T1"] (do (is (deref started 5000 false))
                                                      (provider-failure! {:code "quota_exhausted"}))
                                   ["claude" "T2"] (do (deliver started true)
                                                       (is (deref saturated 5000 false)))
                                   nil)
                                 "READY done")]
        (let [r (command root "run" "codex,claude" "--items" "T1-T2" "--grant" "none"
                         "--parallel" "2" "--agent-strategy" "ordered" "--agent-limit" "codex=1,claude=1")]
          (is (zero? (:exit r)) r)
          (is (= [["claude" "T1"] ["claude" "T2"] ["codex" "T1"]] (sort @calls))))))))

(deftest parallel-quota-failover
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom [])
          sibling (promise)
          retry-started (promise)]
      (dotimes [i 3] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] [(balance a 80)])
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (case [agent item]
                                   ["codex" "T1"] (do (is (deref sibling 5000 false))
                                                      (provider-failure! {:code "quota_exhausted"}))
                                   ["codex" "T2"] (do (deliver sibling true)
                                                      (is (deref retry-started 5000 false)))
                                   ["claude" "T1"] (deliver retry-started true)
                                   nil)
                                 "READY done")]
        (let [r (command root "run" "codex,claude" "--items" "T1-T3" "--grant" "none"
                         "--parallel" "2" "--agent-strategy" "ordered")]
          (is (zero? (:exit r)) r)
          (is (= [["claude" "T1"] ["claude" "T3"] ["codex" "T1"] ["codex" "T2"]] (sort @calls)))
          (is (= 3 (finished-count (latest root)))))))))

(deftest quota-failover-requires-safe-reconciliation
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:gates {:grantable [:deploy]}}})
          calls (atom [])]
      (dotimes [i 2] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] [(balance a 80)])
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (when (= "T1" item) (provider-failure! {:code "quota_exhausted"}))
                                 "READY done")]
        (let [r (command root "run" "codex,claude" "--items" "T1,T2" "--grant" "deploy")]
          (is (= 1 (:exit r)) r)
          (is (str/includes? (:err r) "--retry-item T1"))
          (is (= [["codex" "T1"] ["claude" "T2"]] @calls))
          (is (= 4 (:exit (command root "resume" (:id (latest root))))))
          (is (= 2 (count @calls))))))))

(deftest worker-reset-refreshes-observations
  (let [clock (atom "2030-01-01T00:00:00Z")
        cache (atom nil)
        reads (atom 0)
        settings (plan/agent-settings! "codex,claude" "ordered" nil 0)
        admit #(bquota/admission! cache settings [{:agent "codex" :item "T1" :reset-at "2030-01-01T00:00:10Z"}])]
    (with-redefs [u/utc-str #(deref clock)
                  quota/report (fn [a _] (swap! reads inc) [(balance a 80)])]
      (is (= ["claude"] (:pool (admit))))
      (reset! clock "2030-01-01T00:00:10Z")
      (is (= ["codex" "claude"] (:pool (admit))))
      (is (= 4 @reads)))))

(deftest quota-failover-preserves-dirty-checkout
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            path (fs/path config/*cwd* "unfinished.txt")]
        (with-redefs [worker/check-available! (constantly true)
                      quota/report (fn [a _] [(balance a 80)])
                      worker/run (fn [{:keys [agent]} _]
                                   (swap! calls conj agent)
                                   (spit (str path) "unfinished")
                                   (provider-failure! {:code "quota_exhausted"}))]
          (let [r (command root "run" "codex,claude" "--branch" "feature" "--items" "T1" "--grant" "commit")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "--recover-worktree T1"))
            (is (= 1 (:exit (command root "resume" (:id (latest root))))))
            (is (= ["codex"] @calls))
            (is (= "unfinished" (slurp (str path))))))))))

(deftest pool-throttling-does-not-suspend-or-retry
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom [])]
      (dotimes [i 2] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    worker/run (fn [{:keys [agent item]} _]
                                 (swap! calls conj [agent item])
                                 (when (= "T1" item) (provider-failure! {:status 429}))
                                 "READY done")]
        (is (= 1 (:exit (command root "run" "codex,claude" "--items" "T1,T2"
                                 "--agent-strategy" "ordered" "--grant" "none"))))
        (is (= [["codex" "T1"] ["codex" "T2"]] @calls))
        (is (nil? (:quota-pause (latest root))))))))

(deftest exhausted-pool-still-recovers-verified-publication
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom [])
          publish bexec/publish-git!
          publications (atom [])]
      (dotimes [i 2] (add! root (str "work " i) "--checkout" "none"))
      (with-redefs [worker/check-available! (constantly true)
                    quota/report (fn [a _] [(balance a 80)])]
        ;; Leave T1 needing a worker and T2 verified but not yet published.
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (if (= "T1" item) (provider-failure! {:status 429}) "READY done"))
                      bexec/publish-git! (fn [& _] (u/fail! 1 "interrupted publication"))]
          (is (= 1 (:exit (command root "run" "codex,claude" "--items" "T1,T2" "--grant" "none")))))
        (with-redefs [worker/run (fn [{:keys [agent item]} _]
                                   (swap! calls conj [agent item])
                                   (provider-failure! {:code "quota_exhausted"}))
                      bexec/publish-git! (fn [run save-lock id]
                                           (swap! publications conj id)
                                           (publish run save-lock id nil))]
          (let [r (command root "resume" (:id (latest root)))]
            (is (= 1 (:exit r)) r)
            (is (= [["codex" "T1"] ["claude" "T1"]] @calls))
            (is (= ["T2"] @publications))
            (is (= 1 (finished-count (latest root))) r)))))))
