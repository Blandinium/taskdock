(ns taskdock.batch
  "CLI entrypoints for unattended agent runs (`agent run draft`, `agent run`, `agent runs`,
  `agent report`, `agent reconcile`, `agent stop`, `agent resume draft`, and `agent resume`).

  Implementation is split into focused sub-namespaces:
  - `taskdock.batch.policy`    pure checkpoint schema, completion/gate rules, status derivation
  - `taskdock.batch.git`       Git, checkout, worktree, branch, remote-URL, and probing helpers
  - `taskdock.batch.store`     checkpoint persistence, scratch dirs, history, report/runs/stop
  - `taskdock.batch.plan`      item selection, grants, checkouts, branch/MR planning, draft
  - `taskdock.batch.exec`      worker prompt/launch/verification, Git/MR publication, completion
  - `taskdock.batch.reconcile` resume options, writes.log probing, crash/manual reconciliation
  - `taskdock.batch.preview`   read-only recovery plan and live publication observations
  - `taskdock.batch.scheduler` lock-decoupled `--parallel N` DAG scheduler and runner loop"
  (:require [babashka.fs :as fs]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.preview :as preview]
            [taskdock.batch.reconcile :as recovery]
            [taskdock.batch.review-history :as history]
            [taskdock.batch.review-report :as reports]
            [taskdock.batch.scheduler :as scheduler]
            [taskdock.batch.store :as bstore]
            [taskdock.commands :as cmd]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn draft
  "Validate and display the planned run without claiming, launching or pushing."
  [ctx]
  (bplan/draft ctx))

(defn runs
  "Show local runs, restricted to this workspace."
  [ctx]
  (bstore/runs ctx))

(defn report
  "Combine the checkpoint with local worktree observations and resume checks."
  [ctx]
  (bstore/report ctx #(scheduler/derive-all ctx (:ws ctx) % {})))

(defn reconcile
  "Finalize externally closed items without dispatching any work."
  [ctx]
  (recovery/reconcile! ctx))

(defn stop
  "Request a pause via a separate .stop file so it never races checkpoint writes."
  [ctx]
  (bstore/stop ctx))

(defn start
  "Record a planned run and execute it in the foreground."
  [ctx]
  (policy/check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
  (let [ws (cmd/ws! ctx)
        {:keys [workspace shared-branches] :as planned} (bplan/plan ctx)
        ;; Verify clean working tree and remote consistency on every shared branch before
        ;; creating a checkpoint file.
        checked-branches
        (into {}
              (map (fn [[checkout-id {:keys [repo branch push?] :as cursor}]]
                     (let [target {:repo repo :branch branch :workspace workspace :push? push?}
                           sha (bgit/head target)
                           upstream (bgit/remote target)]
                       (when (seq upstream)
                         (policy/check! (= sha upstream) "local and remote branch heads differ"))
                       [checkout-id (assoc cursor :head sha :initial-head sha :upstream upstream)])))
              shared-branches)
        _ (bplan/warn-done-at-policy! ws planned)
        id (str (random-uuid))
        now (u/epoch-ms)
        items-with-worktrees
        (if (:worktrees planned)
          (into {}
                (map (fn [[item-id it]]
                       [item-id (if (#{:review-only :existing-mr :own-branch} (:mode it))
                                  (let [path (bgit/planned-worktree-path (:worktree-dir planned) id item-id)]
                                    (if (:reviews it)
                                      (update (assoc it :worktree path) :reviews
                                              #(mapv (fn [m] (assoc m :worktree (str (fs/path path (str (:index m)))))) %))
                                      (assoc it :worktree path)))
                                  it)]))
                (:items planned))
          (:items planned))]
    (fsx/ensure-dir! (bstore/folder))
    (bstore/save! (-> planned
                      (dissoc :mr :warnings)
                      (assoc :id id
                             :status :new
                             :started now
                             :updated now
                             :items items-with-worktrees
                             :shared-branches checked-branches)
                      history/with-previous-reviews))
    (try
      (scheduler/execute! ctx id)
      (catch clojure.lang.ExceptionInfo e
        ;; Failed batches normally exit via fail! without stdout. A job
        ;; still needs its exact checkpoint to report independent successes.
        (if (and (:import-results planned) (get-in ctx [:opts :json]) (u/exit-code e))
          (do (u/warn! (str "taskdock: " (ex-message e)))
              {:exit (u/exit-code e) :data {:id id}})
          (throw e))))))

(defn- resume-run [ctx]
  (let [run (bstore/load-run ctx)]
    (when (get-in ctx [:opts :existing-mr])
      (policy/check! (= :existing-mr (:strategy run)) "expected an existing-MR run"))
    run))

(defn resume-draft
  "Preview recovery from current observations without acquiring the run or starting work."
  [ctx]
  (preview/draft ctx (resume-run ctx)))

(defn resume
  "Continue a paused, waiting, failed or interrupted run from its saved checkpoint."
  [ctx]
  (let [id (:id (resume-run ctx))
        opts (:opts ctx)]
    (if (:report-only opts)
      (do
        (policy/check! (not-any? opts [:agent :reasoning :recover-worktree :retry-item :skip-item :accept-commit])
                       "--report-only cannot be combined with worker or recovery options")
        (reports/regenerate! ctx id))
      (scheduler/execute! ctx id))))
