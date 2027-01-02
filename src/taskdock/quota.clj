(ns taskdock.quota
  "Account quota adapters and the read-only agent quota report. Each row represents
  one shared allowance. Only normalized fields and local labels reach either renderer."
  (:require [clojure.string :as str]
            [taskdock.quota.probe :as probe]
            [taskdock.util :as u])
  (:import [java.time Instant]))

(def ^:private agents ["codex" "claude" "antigravity" "copilot" "opencode"])

(defn- percent [n]
  (when (and (number? n) (<= 0 n 100)) n))

(defn- unused [used]
  (when-let [n (percent used)] (- 100 (bigdec n))))

(defn- reset-time [t]
  (try
    (cond
      (integer? t) (Instant/ofEpochSecond t)
      (string? t) (Instant/parse t))
    (catch Exception _ nil)))

(defn- window [label remaining reset]
  (let [at (reset-time reset)]
    (when (and (percent remaining) (or (nil? reset) at))
      {:window label :remaining-percent remaining :resets-at (some-> at str)})))

(defn- duration [mins fallback]
  (cond
    (not (pos-int? mins)) fallback
    (zero? (mod mins 1440)) (str (quot mins 1440) "d")
    (zero? (mod mins 60)) (str (quot mins 60) "h")
    :else (str mins "m")))

(defn- codex-pool [pool {:keys [primary secondary individualLimit rateLimitReachedType
                                spendControlReached]}]
  (let [windows (for [[label w] [["primary" primary] ["secondary" secondary]] :when (some? w)]
                  (window (duration (:windowDurationMins w) label)
                          (unused (:usedPercent w)) (:resetsAt w)))]
    {:pool pool
     :reached (or rateLimitReachedType spendControlReached)
     :windows (cond-> (vec windows)
                ;; The server returns a compatibility 100% for unlimited spend.
                (and individualLimit (not= "unlimited" (:limit individualLimit)))
                (conj (window "spend" (:remainingPercent individualLimit) (:resetsAt individualLimit))))}))

(defn- codex [{:keys [rateLimitsByLimitId rateLimits ordinaryUsageAllowed]}]
  ;; The legacy single bucket normally duplicates the default multi-bucket entry.
  (let [limits (if (seq rateLimitsByLimitId) rateLimitsByLimitId
                   (when rateLimits {:codex rateLimits}))]
    (map-indexed
     (fn [i [id limit]]
       (let [pool (case id :codex "codex" :codex_other "codex-other" (str "limit-" (inc i)))]
         (cond-> (codex-pool pool limit)
           (and (= id :codex) (false? ordinaryUsageAllowed)) (assoc :reached true)
           (and (= id :codex) (not (boolean? ordinaryUsageAllowed)))
           (assoc :unknown "ordinary usage permission unavailable"))))
     (sort-by key limits))))

(defn- claude [{:keys [rate_limits]}]
  (when (seq rate_limits)
    [{:pool (if (:spend_limit rate_limits) "gateway" "subscription")
      :windows (for [[k label] [[:five_hour "5h"] [:seven_day "7d"] [:spend_limit "spend"]]
                     :let [w (k rate_limits)] :when (some? w)]
                 (window label (unused (:used_percentage w)) (:resets_at w)))}]))

(defn- agy-window [i {:keys [id remaining_fraction reset_time] period :window}]
  (let [label (case period
                "5h" "5h"
                ("weekly" "7d") "7d"
                (case id
                  ("gemini-5h" "3p-5h") "5h"
                  ("gemini-weekly" "3p-weekly" "gemini-argon-wtu-weekly") "7d"
                  (str "window-" (inc i))))]
    ;; An inactive bucket can carry a nominal 100% and the Unix epoch as its reset.
    (when (and (number? remaining_fraction) (<= 0 remaining_fraction 1)
               (not= "1970-01-01T00:00:00Z" reset_time))
      (window label (* 100 (bigdec remaining_fraction)) reset_time))))

(defn- antigravity [data]
  ;; Group membership comes from agy. Never copy free-form group names or descriptions.
  (map-indexed
   (fn [i {:keys [buckets]}]
     (let [ids (set (map :id buckets))]
       {:pool (cond
                (some ids ["gemini-5h" "gemini-weekly"]) "gemini"
                (some ids ["3p-5h" "3p-weekly"]) "third-party"
                (ids "gemini-argon-wtu-weekly") "argon"
                :else (str "group-" (inc i)))
        :windows (map-indexed agy-window buckets)}))
   (get-in data [:command :data :groups])))

(defn- copilot [{:keys [quotaSnapshots]}]
  ;; Chat and completions have separate entitlements. Neither measures premium requests.
  (when-let [{:keys [entitlementRequests remainingPercentage resetDate]}
             (:premium_interactions quotaSnapshots)]
    (when (pos-int? entitlementRequests)
      [{:pool "premium-interactions"
        :windows [(window "monthly" remainingPercentage resetDate)]}])))

(def ^:private adapters
  {"codex" {:provider "openai" :source "account/rateLimits/read" :parse codex}
   "claude" {:provider "anthropic" :source "claude-statusline" :parse claude
             :file :claude-status}
   "antigravity" {:provider "google" :source "agy-usage" :parse antigravity}
   "copilot" {:provider "github" :source "account.getQuota" :parse copilot
              :file :copilot-quota}
   "opencode" {:provider "unknown" :source "none"
               :reason "provider varies by model and session, no account quota probe"}})

(defn- read-source [agent opts {:keys [file reason]}]
  (cond
    reason {:unknown reason}
    file (if-let [path (file opts)]
           (or (probe/snapshot path) {:reason "snapshot unreadable or invalid"})
           {:unknown (str "no live probe, snapshot only via taskdock agent quota --" (name file) " FILE")})
    (:q opts) {:reason "offline (-q), no local snapshot"}
    :else (probe/live agent)))

(defn- summarize [base now {:keys [pool reached windows unknown]}]
  (let [valid (vec (remove nil? windows))
        row (assoc base :pool pool :windows valid)
        least (when (seq valid) (apply min (map :remaining-percent valid)))]
    (cond
      (neg? (:age-seconds row)) (assoc row :age-seconds nil :reason "observation is in the future")
      (or (> (:age-seconds row) 300)
          (some #(when-let [t (:resets-at %)] (not (.isAfter (Instant/parse t) now))) valid))
      (assoc row :status "stale" :reason "old observation or reset passed")
      unknown (assoc row :reason unknown)
      ;; A known zero is conclusive even if another window could not be read.
      (and least (zero? least)) (assoc row :status "exhausted" :remaining-percent 0)
      reached (assoc row :status "exhausted" :reason "provider reports a limit reached")
      (or (nil? least) (some nil? windows)) (assoc row :reason "missing or invalid quota window")
      :else (assoc row :status "fresh" :remaining-percent least))))

(defn report
  "Return safe quota rows for one agent. Missing, stale or incomplete observations never
  supply a current percentage. Isolate provider failures so other agents still report."
  [agent opts]
  (let [{:keys [source provider parse] :as adapter} (adapters agent)
        base {:agent agent :provider provider :pool nil :source source :status "unknown"
              :remaining-percent nil :windows [] :observed-at nil :age-seconds nil}]
    (try
      (let [{:keys [value at reason unknown]} (read-source agent opts adapter)]
        (cond
          unknown [(assoc base :reason unknown)]
          reason [(assoc base :status "unavailable" :reason reason)]
          :else (let [now (Instant/parse (u/utc-str))
                      base (assoc base :observed-at (str at)
                                  :age-seconds (- (.getEpochSecond now) (.getEpochSecond at)))
                      pools (parse value)]
                  (if (seq pools)
                    (mapv #(summarize base now %) pools)
                    [(assoc base :reason "no applicable quota reported")]))))
      (catch Exception _ [(assoc base :reason "invalid quota data")]))))

(defn- pct [n]
  (if (some? n) (str (.toPlainString (.stripTrailingZeros (bigdec n))) "%") "-"))

(defn line
  "Render a safe quota observation for quota reports and batch drafts."
  [{:keys [agent provider pool status remaining-percent windows source age-seconds reason]}]
  (str agent " " provider " " (or pool "-") " " status " " (pct remaining-percent)
       " source=" source " age=" (if age-seconds (str age-seconds "s") "-")
       (apply str (for [{:keys [window remaining-percent resets-at]} windows]
                    (str " " window "=" (pct remaining-percent) " reset=" (or resets-at "-"))))
       (when reason (str " " reason))))

(defn quota
  "Show all supported agents or one named agent, without a workspace or any state changes."
  [{:keys [args opts]}]
  (let [agent (first args)]
    (when (and agent (not (adapters agent)))
      (u/fail! u/exit-error (str "expected one of " (str/join ", " agents))))
    (let [rows (into [] (mapcat #(report % opts)) (if agent [agent] agents))]
      {:data rows :text (str/join "\n" (map line rows))
       :exit (when (and (:q opts) (not-any? :observed-at rows)) u/exit-unavailable)})))
