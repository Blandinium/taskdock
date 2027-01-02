(ns taskdock.batch.review-report
  "Private, offline MR review reports. The checkpoint owns the history and
  references immutable validated assessments by digest. Never read scratch,
  invoke a worker or ask the host to reconstruct an earlier result."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.review-notify :as notify]
            [taskdock.batch.review-render :as render]
            [taskdock.batch.store :as store]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn- snapshot [{:keys [id started status review-report] :as run}]
  ;; The shared model already contains the redacted, digest-checked attempts.
  ;; Keep instructions, scratch paths and worker summaries out of both files.
  (-> (get-in (store/report-data run) [:summary :reviews])
      (assoc :version 1 :snapshot-id (:snapshot-id review-report)
             :run-id id :started started :status status)
      (update :results #(mapv (fn [row] (dissoc row :path)) %))))

(defn- pending [{:keys [id items import-results] :as run}]
  (if (or (= :existing-mr (:strategy run)) (some :existing-mr (vals items)) (some? import-results))
    (let [dir (fs/absolutize (fs/path (store/folder) id))]
      (assoc run :review-report {:state :pending :snapshot-id (str (random-uuid))
                                 :json (str (fs/path dir "review-report.json"))
                                 :markdown (str (fs/path dir "review-report.md"))}))
    run))

(defn- write-pair! [run]
  (let [{:keys [json markdown]} (:review-report run)
        dir (fs/parent json)
        doc (snapshot run)]
    ;; Work may already have created this directory with the default umask.
    ;; Restrict it before writing even temporary files. Windows inherits ACLs.
    (fs/create-dirs dir)
    (policy/check! (fs/directory? dir {:nofollow-links true}) "invalid review directory")
    (when-not (u/windows?) (fs/set-posix-file-permissions dir "rwx------"))
    (doseq [[path text] [[json (json/generate-string doc {:pretty true})]
                         [markdown (render/markdown doc)]]]
      (fsx/atomic-write! path text {:private? true}))
    doc))

(defn- write-report! [run save-lock]
  (try
    ;; Reuse the exact snapshot for notifications. The OS lock excludes
    ;; concurrent resumes. Hold the checkpoint monitor only for the save.
    (let [doc (write-pair! run)
          saved (locking save-lock
                  (store/checkpoint! (assoc-in run [:review-report :state] :ready)))]
      [saved doc])
    (catch Exception _
      ;; Do not leak private paths or input through exception messages.
      (u/fail! u/exit-error (str "Could not save both review reports. " (store/report-paths run))))))

(defn finalize!
  "Checkpoint terminal facts before writing either report. A crash between
  renames leaves a pending marker. Never mask the original worker failure."
  [ctx run-atom save-lock finish]
  (let [run (store/swap-save! run-atom save-lock (comp pending finish))]
    (if-not (:review-report run)
      run
      (try
        (let [[saved doc] (write-report! run save-lock)]
          (reset! run-atom saved)
          (when (= :failed (:status saved)) (u/warn! (store/report-paths saved)))
          (notify/completed! ctx doc)
          saved)
        (catch Exception e
          (if (= :failed (:status run))
            (do (u/warn! (ex-message e)) run)
            (throw e)))))))

(defn regenerate!
  "Rebuild both formats under the run lock without scheduling any work.
  Preserve the checkpoint time and every publication and completion fact."
  [ctx id]
  (with-open [_ (store/acquire-run-lock! id)]
    (let [run (pending (store/load-run ctx))]
      (policy/check! (:review-report run) "no MR reviews in this run")
      (policy/check! (#{:done :failed :waiting :paused} (:status run)) "resume the unfinished run first")
      (let [[saved] (write-report! (store/checkpoint! run) (Object.))]
        {:text (store/report-paths saved) :data (:review-report saved)}))))
