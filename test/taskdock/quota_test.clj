(ns taskdock.quota-test
  "Offline fixtures for quota sources, shared windows, freshness and safe rendering."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.quota.probe :as probe]
            [taskdock.test-util :refer [run-cli]]
            [taskdock.util :as u])
  (:import [java.time Instant]))

(def ^:private now (Instant/parse "2026-03-01T00:00:00Z"))
(def ^:private reset-at (.getEpochSecond (.plusSeconds now 3600)))

(defn- snapshot [file age value]
  (spit (str file) (json/generate-string value))
  (fs/set-last-modified-time file (.minusSeconds now age)))

(defn- read-rows [& args]
  (let [{:keys [exit out err]} (apply run-cli "agent" "quota" "--json" args)]
    (is (zero? exit))
    (is (empty? err))
    (is (not (str/includes? out "private")))
    (json/parse-string out true)))

(defn- live-rows [agent value]
  (with-redefs [u/utc-str (constantly (str now))
                probe/live (constantly {:value value :at now})]
    (read-rows agent)))

(deftest codex-buckets
  (let [limits {:ordinaryUsageAllowed true
                :rateLimits {:primary {:usedPercent 100}}
                :accountId "private"
                :rateLimitsByLimitId
                {:codex {:limitName "private"
                         :primary {:windowDurationMins 300 :usedPercent 0 :resetsAt reset-at}
                         :secondary {:windowDurationMins 10080 :usedPercent 91}
                         :individualLimit {:limit "unlimited" :remainingPercent 100}}
                 :private {:primary {:usedPercent 100}}}}
        [standard extra :as rows] (live-rows "codex" limits)]
    (is (= 2 (count rows)))
    (is (= ["openai" "codex" "fresh" 9 0] ((juxt :provider :pool :status :remaining-percent :age-seconds) standard)))
    (is (= ["5h" "7d"] (mapv :window (:windows standard))))
    (is (= "2026-03-01T01:00:00Z" (get-in standard [:windows 0 :resets-at])))
    (is (= ["exhausted" 0] ((juxt :status :remaining-percent) extra))))
  (testing "a spend cap can be the limiting window"
    (let [r (first (live-rows "codex" {:ordinaryUsageAllowed true
                                       :rateLimits {:primary {:usedPercent 50}
                                                    :individualLimit {:limit "20" :remainingPercent 8}}}))]
      (is (= 8 (:remaining-percent r)))))
  (testing "never infer permission from a positive percentage"
    (let [bucket {:primary {:usedPercent 10 :resetsAt reset-at}}
          [standard other] (live-rows "codex" {:ordinaryUsageAllowed nil
                                               :rateLimitsByLimitId {:codex bucket :codex_other bucket}})
          legacy (first (live-rows "codex" {:rateLimits bucket}))]
      (doseq [r [standard legacy]]
        (is (= ["unknown" nil] ((juxt :status :remaining-percent) r))))
      (is (= ["fresh" 90] ((juxt :status :remaining-percent) other))))
    (let [r (first (live-rows "codex" {:ordinaryUsageAllowed false
                                       :rateLimits {:primary {:usedPercent 10}}}))]
      (is (= "exhausted" (:status r)))
      (is (nil? (:remaining-percent r)))))
  (doseq [bad [nil -1 101 "20"]]
    (let [r (first (live-rows "codex" {:ordinaryUsageAllowed true
                                       :rateLimits {:primary {:usedPercent bad}
                                                    :secondary {:usedPercent 5}}}))]
      (is (= "unknown" (:status r)))
      (is (nil? (:remaining-percent r))))))

(def ^:private agy
  {:response "private"
   :command {:data {:groups [{:name "private"
                              :buckets [{:id "gemini-weekly" :remaining_fraction 0.175
                                         :reset_time "2026-03-01T02:00:00+01:00"}
                                        {:id "gemini-5h" :remaining_fraction 0.9}]}
                             {:buckets [{:id "3p-5h" :remaining_fraction 0}]}]}}})

(deftest separate-model-groups
  (let [[gemini third-party] (live-rows "antigravity" agy)]
    (is (= ["gemini" 17.5] ((juxt :pool :remaining-percent) gemini)))
    (is (= "2026-03-01T01:00:00Z" (get-in gemini [:windows 0 :resets-at])))
    (is (= ["third-party" "exhausted"] ((juxt :pool :status) third-party))))
  (doseq [b [{} {:remaining_fraction 2} {:remaining_fraction "private"}
             {:remaining_fraction 1 :reset_time "1970-01-01T00:00:00Z"}
             {:remaining_fraction 0.2 :reset_time "private"}]]
    (is (nil? (:remaining-percent
               (first (live-rows "antigravity" {:command {:data {:groups [{:buckets [b]}]}}})))))))

(deftest snapshots-and-offline-mode
  (with-redefs [u/utc-str (constantly (str now))
                p/process (fn [& _] (is false "no processes in offline mode"))]
    (let [file (fs/create-temp-file {:prefix "private" :suffix ".json"})
          data {:transcript_path "private" :context_window {:remaining_percentage 100}
                :rate_limits {:five_hour {:used_percentage 88.5 :resets_at reset-at}
                              :seven_day {:used_percentage 52}}}
          claude #(first (read-rows "claude" "-q" "--claude-status" file))]
      (try
        (is (= 2 (:exit (run-cli "agent" "quota" "-q" "--json"))))
        (snapshot file 42 data)
        (let [rows (read-rows "-q" "--claude-status" file)]
          (is (= ["codex" "claude" "antigravity" "copilot" "opencode"] (mapv :agent rows)))
          (is (= ["unavailable" "fresh" "unavailable" "unknown" "unknown"] (mapv :status rows)))
          (is (every? :reason (remove :remaining-percent rows)))
          (is (= [11.5 42 "claude-statusline"] ((juxt :remaining-percent :age-seconds :source) (second rows)))))
        (let [r (run-cli "agent" "quota" "claude" "-q" "--claude-status" file)]
          (is (str/includes? (:out r) "fresh 11.5% source=claude-statusline age=42s 5h=11.5% reset=2026-03-01T01:00:00Z"))
          (is (not (str/includes? (str r) "private"))))
        (doseq [[age value] [[301 data] [5 (assoc-in data [:rate_limits :five_hour :resets_at] (dec (.getEpochSecond now)))]]]
          (snapshot file age value)
          (let [r (claude)]
            (is (= "stale" (:status r)))
            (is (nil? (:remaining-percent r)))))
        (snapshot file -60 data)
        (is (= "unknown" (:status (claude))))
        (snapshot file 1 (dissoc data :rate_limits))
        (is (= "unknown" (:status (claude))))
        (snapshot file 1 {:rate_limits {:spend_limit {:used_percentage 100 :resets_at reset-at}}})
        (is (= ["gateway" "exhausted" 0] ((juxt :pool :status :remaining-percent) (claude))))
        (spit (str file) (str (json/generate-string data) "\n{}"))
        (is (= "unavailable" (:status (first (read-rows "claude" "--claude-status" file)))))
        (snapshot file 1 {:quotaSnapshots {:chat {:remainingPercentage 0}
                                           :premium_interactions {:entitlementRequests 100 :remainingPercentage 7
                                                                  :resetDate "2026-04-01T00:00:00Z"}}})
        (is (= 7 (:remaining-percent (first (read-rows "copilot" "-q" "--copilot-quota" file)))))
        (snapshot file 1 {:quotaSnapshots {:premium_interactions {:entitlementRequests -1 :remainingPercentage 100}}})
        (is (= "unknown" (:status (first (read-rows "copilot" "--copilot-quota" file)))))
        (spit (str file) "private invalid JSON")
        (is (= "unavailable" (:status (first (read-rows "claude" "--claude-status" file)))))
        (is (= "private invalid JSON" (slurp (str file))))
        (finally (fs/delete file))))))

(deftest read-only-cli-exchanges
  ;; Real pipes, synthetic replies. Only the exact read commands below can start a fake CLI.
  (let [process p/process
        calls (atom [])
        start (fn [argv opts]
                (swap! calls conj argv)
                (process ["bb" "-e"
                          (case argv
                            ["agy" "--help"] "(binding [*out* *err*] (println \"  usage  Show account quota usage\"))"
                            ["agy" "usage" "--json"] (str "(println " (pr-str (json/generate-string agy)) ")")
                            ["codex" "app-server"]
                            "(let [request #(cheshire.core/parse-string (read-line) true)
                                   init (request)]
                               (assert (= \"initialize\" (:method init)))
                               (println (cheshire.core/generate-string {:id (:id init) :result {}}))
                               (assert (= \"initialized\" (:method (request))))
                               (let [read (request)]
                                 (assert (= \"account/rateLimits/read\" (:method read)))
                                 (println (cheshire.core/generate-string {:method \"private\"}))
                                 (println (cheshire.core/generate-string {:id (:id read) :result {:ordinaryUsageAllowed true :rateLimits {:primary {:usedPercent 76}}}}))))")]
                         opts))]
    (with-redefs [p/process start u/utc-str (constantly (str now))]
      (is (= 24 (:remaining-percent (first (read-rows "codex")))))
      (is (= 17.5 (:remaining-percent (first (read-rows "antigravity")))))
      (is (= [["codex" "app-server"] ["agy" "--help"] ["agy" "usage" "--json"]] @calls)))
    (reset! calls [])
    (with-redefs [p/process (fn [argv opts]
                              (swap! calls conj argv)
                              (process ["bb" "-e" "(println \"private old CLI\")"] opts))]
      (is (= "unavailable" (:status (first (read-rows "antigravity")))))
      (is (= [["agy" "--help"]] @calls)))))

(deftest failures-do-not-disclose-output
  (let [process p/process]
    (with-redefs [p/process (fn [_ opts]
                              (process ["bb" "-e" "(binding [*out* *err*] (println \"private stderr\"))
                                                   (read-line)
                                                   (println (cheshire.core/generate-string {:id 1 :error {:message \"private\"}}))"]
                                       opts))]
      (is (= "unavailable" (:status (first (read-rows "codex")))))))
  (with-redefs [p/process (fn [& _] (throw (ex-info "private diagnostic" {})))]
    (is (= "unavailable" (:status (first (read-rows "codex")))))
    (is (not (str/includes? (str (run-cli "agent" "quota")) "private")))
    (is (= 1 (:exit (run-cli "agent" "quota" "other"))))))
