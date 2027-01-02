(ns taskdock.batch.review-notify
  "Best-effort review completion events shared by the runner and nightly
  discovery. Only the runner can announce results for selected work."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.batch.review-details :as details]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.hooks :as hooks]
            [taskdock.util :as u]))

(defn- safe-id? [s]
  (and (string? s) (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]{0,127}" s)
       (= s (details/redacted s))))

(defn check-job-id!
  "Reject unsafe job identifiers before import can create or refresh items."
  [job]
  (when-not (safe-id? job)
    (u/fail! u/exit-error "--notify-empty needs a safe job ID (1-128 letters, digits, dots, underscores or hyphens, first character alphanumeric)")))

(defn- attempt! [{:keys [user-config ws]} key payload]
  (when (hooks/enabled? user-config :review-completed-cmd)
    (try
      ;; Keep paths and IDs out of filenames. Exclusive creation also covers
      ;; concurrent imports. A crash from here on can lose delivery, never
      ;; replay it. A nil payload reserves the job for the runner alone.
      (let [dir (fsx/ensure-dir! (fs/path (config/state-dir) "review-completed"))
            marker (str/replace (u/text-digest (pr-str key)) "/" "_")]
        (when (and (fsx/create-exclusive! (fs/path dir marker) "") payload)
          (hooks/invoke! user-config :review-completed-cmd
                         (cond-> (assoc payload :event "review-completed")
                           (safe-id? (:name ws)) (assoc :workspace (:name ws))))))
      (catch Exception _
        (u/warn! "warning: review-completed-cmd failed")))))

(defn discovery!
  "Handle a real import after releasing the queue lock. Remember nonempty
  selections too, so rerunning discovery after review cannot announce an
  empty night. A failed search cannot establish that nothing was eligible."
  [ctx job {:keys [exit data]}]
  (when (and job (not (:draft data)) (or (seq (:selected-ids data)) (zero? exit)))
    (attempt! ctx [:job (str (get-in ctx [:ws :root])) job :no-eligible-work]
              (when (empty? (:selected-ids data))
                {:job job :status :no-eligible-work :reviews 0 :no-findings 0
                 :outcome-counts {} :verdict-counts {}
                 :inspect "taskdock mr import-reviews draft --json"}))))

(defn completed!
  "Announce a terminal snapshot only after both reports and their ready
  checkpoint are durable. Never forward rows, free text or arbitrary keys."
  [ctx {:keys [run-id status totals results paths]}]
  (when (and (#{:done :failed} status) (seq results) (safe-id? run-id))
    ;; Snapshot IDs, times and attempt history change even on a failed
    ;; recheck. Per-item results distinguish recovery with identical totals.
    (let [generation (mapv (juxt :item :result :verdict :no-findings) (sort-by :item results))]
      (attempt! ctx [:run run-id status generation]
                {:run run-id :status status :paths (select-keys paths [:markdown :json])
                 :reviews (:reviews totals) :no-findings (:no-findings totals)
                 :outcome-counts (select-keys (:outcome-counts totals)
                                              [:reviewed :failed :incomplete :stale :uncertain :preserved
                                               :skipped :blocked :interrupted :pending :verified :running :unknown])
                 :verdict-counts (select-keys (:verdict-counts totals)
                                              ["APPROVE" "COMMENT" "REQUEST CHANGES" "INCONCLUSIVE"])
                 :inspect (str "taskdock agent report " run-id)}))))
