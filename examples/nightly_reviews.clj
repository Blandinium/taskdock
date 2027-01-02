(ns nightly-reviews
  "One scheduled occurrence, using this checkout's taskdock CLI in process.
  The scheduler supplies the environment and owns the clock. Only the runner
  may stage private drafts. Submission is always manual."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.batch.review-render :as render]
            [taskdock.batch.review-summary :as reviews]
            [taskdock.batch.skills :as skills]
            [taskdock.batch.store :as store]
            [taskdock.cli :as taskdock]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]
            [taskdock.worker :as worker]))

(def ^:private options
  {:workspace {:coerce :string :require true}
   :agent {:coerce :string :default "codex"}
   :parallel {:coerce :long :default 1}
   :live-tests {:coerce :boolean}
   :instructions-file {:coerce :string}
   :skills-dir {:coerce :string
                :collect (fn [prev dir]
                           (when prev (u/fail! 1 "repeated flag: --skills-dir"))
                           dir)}
   :job-id {:coerce :string}})

(defn- command [root args input]
  ;; Capture JSON even on exit 1. Discovery can succeed for some requests
  ;; and the runner can save a useful report after an independent failure.
  ;; Never inherit cron's stdin or echo a malformed response.
  (let [out (java.io.StringWriter.)
        exit (binding [*out* out]
               (with-in-str (if input (json/generate-string input) "")
                 (taskdock/run (concat ["--root" root "--json"] args))))]
    {:exit exit :data (try (json/parse-string (str out) true) (catch Exception _ nil))}))

(defn- check-previous! [root]
  (let [{:keys [exit data]} (command root ["agent" "runs"] nil)]
    (when-not (and (zero? exit) (sequential? data))
      (u/fail! 1 "Cannot check prior runs"))
    ;; A crash releases the job lock even when a worker or a staging
    ;; request may still be in flight. Leave recovery to the saved run.
    (doseq [{:keys [id items status]} data
            :when (and (some :draft-review? (vals items))
                       (not (#{"done" "failed"} status)))]
      (u/fail! 1 (str "Private review run " id " is " status
                      ". Inspect with taskdock agent report " id " before another job.")))))

(defn- batch-args [{:keys [agent parallel instructions-file skills-dir live-tests]} ids]
  (cond-> [agent "--items" (str/join "," ids) "--parallel" (str parallel)
           "--review-only" "--existing-mr" "--draft-review" "--grant" "mr-review-draft"]
    live-tests (into ["--live-tests" "--grant" "review-test"])
    instructions-file (into ["--instructions-file" instructions-file])
    skills-dir (into ["--skills-dir" skills-dir])))

(defn- plan [root opts {:keys [selected-ids] :as imported}]
  ;; Check each candidate separately. A broken checkout must not prevent
  ;; unrelated reviews from running. The runner validates the combined plan
  ;; again against live heads, item identity and workspace gates.
  (let [eligible? (fn [id]
                    (let [args (into ["agent" "run" "draft"] (batch-args opts [id]))
                          {:keys [exit data]} (command root args nil)]
                      (and (zero? exit) (= [id] (:order data))
                           (empty? (:errors data))
                           (true? (get-in data [:items (keyword id) :draft-review?])))))
        ids (filterv eligible? selected-ids)
        excluded (set (remove (set ids) selected-ids))]
    (-> imported
        (assoc :selected-ids ids)
        (update :results
                (fn [rows]
                  (mapv #(if (excluded (:id %))
                           (assoc (dissoc % :id) :action "skip" :reason "plan-error")
                           %) rows))))))

(defn- run-batch [root opts {:keys [selected-ids] :as planned}]
  (let [args (concat ["agent" "run"] (batch-args opts selected-ids) ["--review-import-file" "-"])
        {:keys [exit data]} (command root args planned)
        id (:id data)]
    ;; Never guess from the newest run. A manual batch can start meanwhile.
    (when-not id (u/fail! 1 "Cannot start review batch. Check taskdock agent runs."))
    (let [report-exit (taskdock/run ["--root" root "agent" "report" id "-q"])]
      (if (and (zero? exit) (zero? report-exit) (= "done" (:status data))
               (= "ready" (get-in data [:review-report :state])))
        0 1))))

(defn- night [root {:keys [job-id] :as opts}]
  (check-previous! root)
  (let [job (or job-id (str "night-" (u/date-str)))
        {:keys [exit data]} (command root ["mr" "import-reviews" "--notify-empty" job] nil)
        {:keys [results selected-ids]} data]
    (when-not (and (false? (:draft data)) (vector? selected-ids) (vector? results)
                   (= selected-ids (distinct (map :id (remove #(= "skip" (:action %)) results)))))
      (u/fail! 1 "Review discovery failed"))
    (let [planned (plan root opts data)
          ids (:selected-ids planned)
          failed? (or (not (zero? exit)) (not= selected-ids ids))]
      (println "Discovery" (str "selected=" (count selected-ids)) (str "eligible=" (count ids)))
      (if (seq ids)
        ;; Finish the whole batch and print its dashboard before propagating
        ;; any earlier discovery or planning failure to the scheduler.
        (let [status (run-batch root opts planned)]
          (if failed? 1 status))
        (let [summary (reviews/summary {:import-results (:results planned)} [])]
          (doseq [line (render/text-lines summary nil false)] (println line))
          (if failed? 1 0))))))

(defn run-job
  "Run one night from command-line arguments and return its exit code."
  [args]
  (try
    (let [{:keys [agent parallel] :as opts} (cli/parse-opts args {:spec options :restrict true})
          {:keys [root]} (config/find-workspace opts (config/user-config))
          skills-dir (skills/resolve-dir! (config/load-workspace root) opts [agent])
          ;; One OS lock per workspace, independent of date, agent and job ID.
          ;; Closing it also handles exceptions. Never unlink the lock file.
          key (str "nightly-" (str/replace (u/text-digest (fs/real-path root)) "/" "_"))]
      (worker/validate! {:agent agent})
      (when-not (<= 1 parallel 20) (u/fail! 1 "--parallel must be 1 to 20"))
      (fsx/ensure-dir! (store/folder))
      (with-open [_ (store/acquire-run-lock! key)]
        (night root (assoc opts :skills-dir skills-dir))))
    (catch Exception e
      (u/warn! (if (u/exit-code e) (ex-message e)
                   "Check the workspace, job options and taskdock state directory."))
      1)))

(when (= *file* (System/getProperty "babashka.file"))
  (System/exit (run-job *command-line-args*)))
