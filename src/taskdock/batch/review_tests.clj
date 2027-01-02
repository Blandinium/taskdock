(ns taskdock.batch.review-tests
  "Private review checks. Workers select scenario IDs. Only the runner can
  contact the operator's isolation broker, which owns the disposable builds."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [taskdock.batch.findings :as findings]
            [taskdock.batch.git :as git]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as store]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u])
  (:import [java.util.concurrent TimeUnit]))

(defn- names? [xs]
  (and (vector? xs) (seq xs) (= xs (vec (distinct xs)))
       (every? #(and (string? %) (not (u/no-value? %))
                     (re-matches #"[a-z0-9][a-z0-9_.-]{0,63}" %)) xs)))

(defn- target? [key]
  (or (string? key)
      (and (vector? key) (= 2 (count key)) (every? string? key))))

(defn settings!
  "Validate operator settings without starting a process or exposing its path."
  [ws]
  (let [{:keys [enabled executor targets checks combined-checks timeout-seconds] :as cfg}
        (get-in ws [:config :git-host :review-tests])]
    (policy/check! (true? enabled) "--live-tests requires :git-host :review-tests :enabled true")
    (policy/check! (and (string? executor) (fs/absolute? executor)
                        (names? checks) (or (nil? combined-checks)
                                            (and (names? combined-checks) (every? (set checks) combined-checks)))
                        (map? targets) (seq targets)
                        (every? target? (keys targets)) (every? names? (vals targets))
                        (integer? timeout-seconds) (<= 1 timeout-seconds 3600))
                   "invalid review-tests executor, checks, targets or timeout-seconds")
    cfg))

(defn resources
  "Map the host's target branch to explicit locks. The first is the server."
  [ws {:keys [repo target]}]
  (when (true? (get-in ws [:config :git-host :review-tests :enabled]))
    (let [targets (:targets (settings! ws))]
      (config/check-resources! ws (or (get targets [repo target]) (get targets target) [])))))

(defn pin-policy
  "Keep explicit locks and bind the review to the operator's current policy."
  [{:keys [existing-mr] :as facts} ws]
  (let [cfg (settings! ws)
        locks (resources ws existing-mr)]
    (-> facts
        (assoc :test-policy (u/text-digest (pr-str cfg)) :test-resources locks :test-checks (:checks cfg))
        (update :locks #(vec (distinct (concat % locks)))))))

(defn check-policy!
  "Changing a command, server or isolation policy requires a new plan."
  [ws facts]
  (policy/check! (= facts (pin-policy facts ws)) "review test policy or locks changed"))

(def ^:private skip-reasons
  ["docs-only" "no-runtime-change" "static-evidence-sufficient" "no-applicable-check" "permission-denied"])

(defn instructions
  "Request a decision on useful checks, then return only trusted, bounded
  evidence to the worker that finishes the same review."
  [scratch {:keys [test-checks test-resources live-tests]}]
  (if live-tests
    (str "Continue this review using the runner's live test records: " (json/generate-string live-tests)
         ". Investigate suspected regressions in the pinned code. Cite the check and result as evidence "
         "where relevant. Explain skipped or unavailable checks in rationale. Do not retry them. "
         "Keep related findings together and separate only independent discoveries. ")
    (str "Plan useful live tests from the change and suspected regressions. Only the runner can build "
         "and run them in disposable isolation. Server: " (or (first test-resources) "unmapped")
         ". Allowed scenarios: " (json/generate-string test-checks)
         ". Follow operator limits. Write the plan only to " (fs/path scratch "test-plan.json")
         " as one JSON object with checks, a list of distinct allowed names. If none are useful, "
         "give an empty array and reason, one of " (json/generate-string skip-reasons)
         ". Select useful checks even if unmapped. No commands, arguments or other fields. "
         "The assessment follows after the runner returns the results. ")))

(defn- read-plan [scratch allowed]
  ;; A malformed or missing plan still permits code review, never a clean verdict.
  (try
    (let [file (fs/path scratch "test-plan.json")
          doc (when (and (fs/directory? scratch {:nofollow-links true})
                         (fs/regular-file? file {:nofollow-links true}) (<= (fs/size file) 8192))
                (findings/parse-object (fsx/read-regular-text-nofollow file 8192)))
          checks (get doc "checks")
          reason (get doc "reason")]
      (cond
        (and (= #{"checks"} (set (keys doc))) (names? checks) (every? (set allowed) checks))
        {:checks checks}
        (and (= #{"checks" "reason"} (set (keys doc))) (= [] checks) (some #{reason} skip-reasons))
        {:checks [] :reason reason}
        :else nil))
    (catch Exception _ nil)))

(defn broker!
  "Send a single bounded request to an operator-installed isolation broker."
  [{:keys [executor timeout-seconds]} request]
  ;; The broker receives no checkout, scratch, user environment or command
  ;; arguments. It resolves the exact source from its own trusted mirror.
  (let [proc (p/process [executor] {:dir (str (fs/parent executor)) :env {}
                                    :in (str (json/generate-string request) "\n")
                                    :err :discard :shutdown p/destroy-tree})
        ^Process child (:proc proc)]
    (try
      (if (.waitFor child timeout-seconds TimeUnit/SECONDS)
        (when (zero? (.exitValue child))
          (with-open [in (.getInputStream child)]
            (let [bytes (.readNBytes in 4097)]
              (when (<= (alength bytes) 4096)
                (when-let [doc (findings/parse-object (String. bytes "UTF-8"))]
                  (let [reply (update-keys (select-keys doc (conj (mapv name (keys request)) "status")) keyword)]
                    (cond-> reply (:revisions reply) (update :revisions (partial mapv #(update-keys % keyword))))))))))
        :timeout)
      (finally
        (when (p/alive? proc)
          (p/destroy-tree proc {:force true})
          (.waitFor child 1 TimeUnit/SECONDS))))))

(defn- call! [cfg request op allowed]
  ;; Never forward output, even to the reviewer. Diagnostics might contain
  ;; private paths, credentials, or instructions printed by the MR itself.
  (try
    (let [reply (broker! cfg (assoc request :op op))]
      (cond
        (= :timeout reply) "timeout"
        (and (= request (select-keys reply (keys request))) (= op (:op reply))
             (allowed (:status reply))) (:status reply)
        :else "unavailable"))
    (catch Exception _ "unavailable")))

(defn- executor [ws run current]
  (let [cfg (settings! ws)
        trees (mapcat #(cons % (:reviews %)) (concat current (vals (:items run))))
        roots (cons (store/folder) (keep identity (mapcat (juxt :repo :worktree) trees)))]
    (try
      (let [path (fs/real-path (:executor cfg))]
        (when (and (fs/regular-file? path) (fs/executable? path)
                   (not-any? #(fs/starts-with? path (git/canonicalize-existing-prefix %))
                             roots))
          (assoc cfg :executor (str path))))
      (catch Exception _ nil))))

(defn- evidence [tests]
  (let [blocked? (or (#{"permission-denied" "invalid-plan"} (:reason tests))
                     (some #(not= ["passed" "clean"] ((juxt :result :remaining) %)) (:checks tests)))]
    (assoc tests :approval-blocked (boolean blocked?))))

(defn- execute! [cfg request verify! intent!]
  ;; Reserve one byte for the trailing newline on the longest echo.
  (let [echo (json/generate-string (assoc request :op "probe" :status "isolated-disposable"))
        probe (cond
                (> (alength (.getBytes echo "UTF-8")) 4095) "reply-too-large"
                cfg (call! cfg request "probe" #{"isolated-disposable" "permission-denied" "unavailable"})
                :else "unavailable")]
    (if (= "isolated-disposable" probe)
      (do
        ;; A slow probe can outlast the grant, lock, claim or either pin.
        (verify!)
        (intent!)
        (let [result (call! cfg request "run" #{"passed" "failed" "build-failed" "permission-denied" "unavailable" "timeout"})
              cleanup (call! cfg request "cleanup" #{"clean" "build-retained" "sandbox-retained"})]
          {:result result :remaining (if (#{"timeout" "unavailable"} cleanup) "unknown" cleanup)}))
      {:result probe :remaining "unchanged"})))

(defn run-checks!
  "Checkpoint the plan before any dispatch and uncertainty before every
  side effect. A resumed review consumes saved evidence without replaying
  even an interrupted build or cleanup."
  [run-atom save-lock {:keys [id existing-mr test-checks test-resources live-tests] :as facts} verify!]
  (or live-tests
      (let [scratch (store/scratch-dir (:id @run-atom) id)
            plan (or (read-plan scratch test-checks) {:checks [] :reason "invalid-plan"})
            server (first test-resources)
            pins (select-keys existing-mr [:repo :sha :target-sha])
            checks (mapv #(assoc pins :server server :check % :build (str (random-uuid))
                                 :result (if server "not-started" "unmapped") :remaining "unchanged")
                         (:checks plan))
            save! (fn [tests]
                    (let [value (evidence tests)]
                      (store/swap-save! run-atom save-lock assoc-in [:items id :live-tests] value)
                      value))
            initial (save! (assoc plan :checks checks))]
        (reduce-kv
         (fn [tests index row]
           (let [cfg (executor (verify!) @run-atom [facts])
                 intent! #(save! (update-in tests [:checks index] assoc :result "uncertain" :remaining "unknown"))
                 outcome (execute! cfg (dissoc row :result :remaining) verify! intent!)
                 saved (save! (update-in tests [:checks index] merge outcome))]
             ;; Do not start another scenario on a possibly contaminated server.
             (if (#{"clean" "unchanged"} (:remaining outcome)) saved (reduced saved))))
         initial (if server checks [])))))

(defn member-dir
  "Each request owns a numeric subdirectory of the group's private scratch."
  [scratch {:keys [index]}]
  (fs/path scratch (str index)))

(defn- scenarios [ws scratch members]
  (let [common (set (:combined-checks (settings! ws)))
        plans (into {} (for [{:keys [index test-checks] :as m} members]
                         [index (or (read-plan (member-dir scratch m) test-checks)
                                    {:checks [] :reason "invalid-plan"})]))
        requests (for [{:keys [index test-resources existing-mr]} members
                       check (:checks (plans index))]
                   {:index index :check check :server (first test-resources)
                    :pins (select-keys existing-mr [:repo :sha :target-sha])})
        key-fn (fn [{:keys [index check server]}]
                 [server check (when-not (and server (common check)) index)])
        groups (group-by key-fn requests)]
    (reduce
     (fn [result k]
       (let [rows (groups k)
             {:keys [check server pins]} (first rows)
             task (merge {:check check :server server :build (str (random-uuid))
                          :result (if server "not-started" "unmapped") :remaining "unchanged"}
                         (if (next rows)
                           {:revisions (mapv :pins rows)}
                           pins))]
         (reduce #(update-in %1 [(:index %2) :checks] conj task) result rows)))
     (update-vals plans #(assoc % :checks [])) (distinct (map key-fn requests)))))

(defn run-group!
  "Run shared scenarios once only with explicit operator authorization.
  Write the same build identity and exact revisions into each participant's
  evidence in one checkpoint, including the intent before contacting a server."
  [ws run-atom save-lock id members verify!]
  (let [scratch (store/scratch-dir (:id @run-atom) id)
        initial (scenarios ws scratch members)
        jobs (group-by :build (mapcat :checks (vals initial)))
        save! (fn [results]
                (store/swap-save! run-atom save-lock
                                  (fn [run]
                                    (reduce-kv #(assoc-in %1 [:items id :reviews %2 :live-tests] (evidence %3))
                                               run results)))
                results)
        update! (fn [results build delta]
                  (save! (update-vals results
                                      #(update % :checks
                                               (partial mapv (fn [c] (if (= build (:build c)) (merge c delta) c)))))))]
    (reduce
     (fn [results [build [job]]]
       (if (or (nil? (:server job))
               (some #(and (= (:server job) (:server %))
                           (not (#{"clean" "unchanged"} (:remaining %))))
                     (mapcat :checks (vals results))))
         results
         (let [participants (filterv (fn [m]
                                       (some #(= build (:build %)) (:checks (initial (:index m)))))
                                     members)
               verify-all! #(mapv verify! participants)
               cfg (try (executor (first (verify-all!)) @run-atom members) (catch Exception _ nil))
               intent! #(update! results build {:result "uncertain" :remaining "unknown"})
               ;; A stale pin invalidates the combined check. Keep reviewing
               ;; the remaining revisions without executing repository code.
               outcome (try (execute! cfg
                                      (dissoc job :result :remaining) verify-all! intent!)
                            (catch Exception _ {:result "unavailable" :remaining "unchanged"}))]
           (update! results build outcome))))
     (save! initial) (sort-by (comp (juxt :server :check) first val) jobs))))
