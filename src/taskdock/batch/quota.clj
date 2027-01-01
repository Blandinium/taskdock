(ns taskdock.batch.quota
  "Short-lived quota observations and worker admission for one scheduler invocation."
  (:require [taskdock.quota :as quota]
            [taskdock.util :as u])
  (:import [java.time Instant]))

(defn- now [] (Instant/parse (u/utc-str)))

(defn- expires [row]
  ;; The report considers observations older than five minutes stale. A reset
  ;; invalidates the observation even when its percentage was zero.
  (when (#{"fresh" "exhausted"} (:status row))
    (cond-> (mapv #(Instant/parse %) (keep :resets-at (:windows row)))
      (:observed-at row) (conj (.plusSeconds (Instant/parse (:observed-at row)) 301)))))

(defn- observations! [cache pool]
  ;; Only the scheduler reads this cache. Refresh together so shared allowances
  ;; are compared in the same pass, without holding locks during provider I/O.
  (let [{:keys [start until rows]} @cache
        t (now)]
    (if (and start (not (.isBefore t start)) (.isBefore t until))
      rows
      (let [reports (into {} (map (fn [a] [a (quota/report a {})])) pool)
            end (now)
            ;; Another probe may have taken us past the first one's reset.
            rows (update-vals reports
                              #(mapv (fn [r]
                                       (if (some (fn [at] (not (.isAfter at end))) (expires r))
                                         (assoc r :status "stale") r)) %))
            until (reduce (fn [a b] (if (.isBefore a b) a b))
                          (.plusSeconds end 60) (mapcat expires (mapcat val rows)))]
        (reset! cache {:start t :until until :rows rows})
        rows))))

(defn- allowance [agent {:keys [provider pool]}]
  (if (and provider pool) [provider pool] agent))

(defn- remaining [rows]
  (cond
    (some #(= "exhausted" (:status %)) rows) 0
    (and (seq rows) (every? #(= "fresh" (:status %)) rows))
    (apply min (map :remaining-percent rows))))

(defn candidates
  "Filter on the reserve before sharing headroom among active and prospective
  workers. Count each worker once per shared allowance, regardless of window count."
  [{:keys [pool busy quota-reserve] :or {quota-reserve 0} :as settings} reports]
  (let [groups (into {} (for [a pool]
                          [a (set (map #(allowance a %) (reports a)))]))
        limits (group-by (fn [[a row]] (allowance a row))
                         (for [[a rows] reports row rows] [a row]))
        balances (update-vals limits #(remaining (map second %)))
        scores (into {}
                     (for [a pool
                           :let [keys (groups a)
                                 amounts (map balances keys)
                                 known? (and (seq keys) (every? some? amounts))
                                 active (reduce + (for [[other n] busy
                                                        :when (or (= a other) (some keys (groups other)))]
                                                    n))]
                           :when (and (or known? (zero? quota-reserve))
                                      (every? #(> % quota-reserve) (keep identity amounts)))]
                       ;; Unknown allowances sort last, including on an idle agent.
                       [a [(if known? (- (/ (double (- (apply min amounts) quota-reserve))
                                            (inc active))) 0)
                           active]]))]
    (assoc settings :pool (filterv scores pool) :scores scores)))

(defn eligible!
  "Avoid probes for legacy policies and single agents unless a reserve is requested."
  [cache {:keys [agent-strategy pool quota-reserve] :as settings}]
  (if (or (= "most-quota" agent-strategy) (pos? (or quota-reserve 0)))
    (candidates settings (observations! cache pool))
    settings))
