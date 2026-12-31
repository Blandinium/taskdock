(ns taskdock.batch.store
  "Checkpoint persistence, private scratch directories, run history formatting, and offline
  reporting (`agent runs`, `agent report`, `agent stop`).

  Checkpoint files live under <state-dir>/runs/<run-id>.edn and are always updated via atomic
  rename (`fsx/atomic-write!`) under an in-process `save-lock` monitor."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.batch.policy :as policy]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- paths & scratch dirs

(defn folder
  "Directory storing agent-run checkpoints, lock files, stop files, and scratch dirs."
  []
  (fs/path (config/state-dir) "runs"))

(defn path
  "Path to a run's auxiliary file (e.g. \".edn\", \".lock\", \".stop\") inside the runs folder."
  [id suffix]
  (fs/path (folder) (str id suffix)))

(defn scratch-dir
  "Private per-attempt scratch directory for an item."
  [run-id item-id]
  (fs/absolutize (fs/path (folder) run-id "work" item-id)))

(defn ticket-note-draft-path
  "Path to the worker-written post-MR ticket note draft inside the item's private scratch folder."
  [run-id item-id]
  (fs/path (scratch-dir run-id item-id) "ticket-note.md"))

(defn reset-scratch-dir!
  "Clean and recreate an item's private scratch directory fresh before a worker starts."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (when (fs/exists? d {:nofollow-links true})
      (if (fs/sym-link? d)
        (fs/delete-if-exists d)
        (fs/delete-tree d)))
    (fsx/ensure-dir! d)
    (str d)))

(defn cleanup-scratch-dir!
  "Idempotently remove an item's private scratch directory on completion or skip."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (when (fs/exists? d {:nofollow-links true})
      (if (fs/sym-link? d)
        (fs/delete-if-exists d)
        (fs/delete-tree d)))))

(defn cleanup-ticket-note-draft!
  "Idempotently delete the post-MR ticket note draft file and remove the item's scratch folder
  if it is now empty. Never follows a symlinked scratch folder or draft path."
  [run-id item-id]
  (when (and run-id item-id)
    (let [d (scratch-dir run-id item-id)
          f (ticket-note-draft-path run-id item-id)]
      (cond
        (fs/sym-link? d)
        (fs/delete-if-exists d)

        (fs/directory? d {:nofollow-links true})
        (do
          (when (fs/exists? f {:nofollow-links true})
            (if (fs/sym-link? f)
              (fs/delete-if-exists f)
              (fs/delete-tree f)))
          (when (empty? (fs/list-dir d))
            (try (fs/delete-if-exists d) (catch Exception _ nil))))))))

(defn remove-empty-run-scratch-dir!
  "Remove empty <runs>/<run-id>/work and <runs>/<run-id> folders once no workers are active."
  [run-id]
  (when run-id
    (let [run-dir (fs/path (folder) run-id)
          work-dir (fs/path run-dir "work")]
      (when (and (fs/directory? work-dir) (empty? (fs/list-dir work-dir)))
        (try (fs/delete-if-exists work-dir) (catch Exception _ nil)))
      (when (and (fs/directory? run-dir) (empty? (fs/list-dir run-dir)))
        (try (fs/delete-if-exists run-dir) (catch Exception _ nil))))))

;; ------------------------------------------------------------- checkpoint I/O

(defn save!
  "Stamp :updated and atomically write run to <runs>/<id>.edn, returning the written map."
  [run]
  (let [run (assoc run :updated (u/epoch-ms))]
    (fsx/atomic-write! (path (:id run) ".edn") (pr-str run))
    run))

(defn swap-save!
  "Persist the next run state atomically inside save-lock and update run-atom only after
  fsx/atomic-write! succeeds so an I/O error never mutates in-memory state."
  [run-atom save-lock f & args]
  (locking save-lock
    (let [saved (save! (apply f @run-atom args))]
      (reset! run-atom saved)
      saved)))

(defn load-run
  "Load and normalize the run checkpoint named by argument 0, verifying it belongs to this workspace."
  [ctx]
  (let [id (cmd/arg! ctx 0 "RUN")]
    (policy/check! (re-matches #"[a-f0-9-]{36}" id) "invalid run id")
    (let [raw (config/read-edn-file (path id ".edn"))]
      (policy/check! (and (= id (:id raw)) (= (str (:root (cmd/ws! ctx))) (:workspace raw)))
                     (str "unknown run in this workspace: " id))
      (policy/normalize-run raw))))

(defn visible-status
  "Display status for a run checkpoint, treating :running with a dead runner PID as :interrupted."
  [run]
  (if (and (= :running (:status run)) (not (u/pid-alive? (:pid run))))
    :interrupted
    (:status run)))

;; ------------------------------------------------------------- history, reporting & stop

(defn update-item-attempt
  "Merge fields into the latest running attempt in item id's :history."
  [run id fields]
  (let [attempts (get-in run [:items id :history])]
    (if (= :running (:outcome (peek attempts)))
      (assoc-in run [:items id :history] (conj (pop attempts) (merge (peek attempts) fields)))
      run)))

(defn append-item-attempt
  "Append one attempt entry to item id's :history vector."
  [run id entry]
  (update-in run [:items id :history] (fnil conj []) entry))

(defn interrupt-running-attempts
  "Mark any dangling :running attempts in memory as :interrupted."
  [run]
  (reduce (fn [r id] (update-item-attempt r id {:outcome :interrupted}))
          run (:order run)))

(defn- attempt-rows [run item-facts]
  (let [{:keys [id checkout branch worktree publication history]} item-facts
        mr-ref (get-in publication [:mr :ref])
        attempts (seq history)
        known? (:started (first attempts))]
    (map-indexed
     (fn [n {:keys [agent reasoning by session started ended outcome sha verification failure]}]
       {:item id
        :checkout checkout
        :branch branch
        :worktree worktree
        :mr mr-ref
        :retry (when known? n)
        ;; Older rows may represent runner-only recovery. A CLI session proves a launch.
        :agent (or agent (when session (:agent run)))
        :reasoning (if agent reasoning (when session (:reasoning run)))
        :by by
        :session session
        :started started
        :ended ended
        :outcome outcome
        :sha sha
        :verification verification
        :failure failure})
     (or attempts [{:outcome :pending}]))))

(defn- timestamp [ms]
  (when ms (str (java.time.Instant/ofEpochMilli ms))))

(defn sanitize-item-for-report
  "Strip :history (reported separately in :attempts), free-form worker :ready :summary,
  :publication :mr :fields, and internal ticket-note recovery fields so private prose never
  leaks into report or runs JSON."
  [item-facts]
  (cond-> (dissoc item-facts :history)
    (some? (get-in item-facts [:execution :ready]))
    (update-in [:execution :ready] dissoc :summary)

    (some? (get-in item-facts [:publication :mr]))
    (update-in [:publication :mr] dissoc :fields)

    (some? (get-in item-facts [:publication :ticket-note]))
    (update-in [:publication :ticket-note] dissoc :journal-ids :note-digest)))

(defn report
  "Read one workspace checkpoint without consulting Git, items or worker logs."
  [ctx]
  (let [run (load-run ctx)
        status (visible-status run)
        run (if (= :interrupted status) (interrupt-running-attempts run) run)
        scratch (into {} (for [id (:order run)
                               :let [dir (scratch-dir (:id run) id)]
                               :when (fs/directory? dir {:nofollow-links true})]
                           [id (str dir)]))
        has-worktrees? (boolean (some :worktree (vals (:items run))))
        rows (vec (mapcat #(attempt-rows run (get-in run [:items %])) (:order run)))
        header (if has-worktrees?
                 "ITEM  CHECKOUT  BRANCH  WORKTREE  MR  RETRY  OUTCOME  AGENT  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE"
                 "ITEM  CHECKOUT  BRANCH  MR  RETRY  OUTCOME  AGENT  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE")
        lines (for [{:keys [item checkout branch worktree mr retry agent by session started ended outcome sha verification failure]} rows]
                (let [cols (if has-worktrees?
                             [item checkout branch worktree mr retry (name outcome) agent by session
                              (timestamp started) (timestamp ended) sha verification failure]
                             [item checkout branch mr retry (name outcome) agent by session
                              (timestamp started) (timestamp ended) sha verification failure])]
                  (str/join "  " (map #(or % "-") cols))))]
    {:data {:id (:id run)
            :agent (:agent run)
            :strategy (:strategy run)
            :parallel (or (:parallel run) 1)
            :worktrees (boolean (:worktrees run))
            :worktree-dir (:worktree-dir run)
            :status status
            :started (:started run)
            :updated (:updated run)
            :order (:order run)
            :shared-branches (:shared-branches run)
            :items (into {} (map (fn [[id it]] [id (sanitize-item-for-report it)]) (:items run)))
            :attempts rows :scratch scratch}
     :text (str/join "\n" (concat [(str (:id run) "  " (:agent run) "  " (name status))
                                   header]
                                  lines (for [id (:order run) :when (scratch id)]
                                          (str id "  scratch  " (scratch id)))))}))

(defn- target-summary [{:keys [strategy shared-branches items legacy-branch branch-prefix]}]
  (let [modes (set (map :mode (vals items)))
        has-no-repo? (contains? modes :no-repo)
        has-repo? (boolean (some #(not= :no-repo %) modes))]
    (cond
      (and has-no-repo? has-repo?) "mixed"
      (and has-no-repo? (not has-repo?)) "no-repo"
      (= :own-branch strategy) (if (seq branch-prefix) (str branch-prefix "*") "own-branch")
      (= :shared-branch strategy)
      (let [branches (distinct (keep :branch (vals shared-branches)))]
        (or (when (seq branches) (str/join "," branches))
            legacy-branch
            "-"))
      (= :no-repo strategy) "no-repo"
      :else (or legacy-branch "-"))))

(defn item-counts
  "Compute {:finished :total :active :waiting :failed} offline from checkpoint facts."
  [{:keys [order items] :as run}]
  (let [vis (visible-status run)
        total (count order)
        bucket (fn [id]
                 (let [it (get items id)
                       comp-stage (get-in it [:completion :stage])
                       last-outcome (:outcome (peek (:history it)))]
                   (cond
                     (and (= :running vis) (= :running last-outcome)) :active
                     (and (not (#{:waiting :paused} vis))
                          (not (policy/run-finished-stages comp-stage))
                          (or (#{:failed :interrupted} last-outcome)
                              (and (= :interrupted vis) (= :running last-outcome)))) :failed
                     (policy/run-finished-stages comp-stage) :finished
                     :else :waiting)))
        freqs (frequencies (map bucket order))]
    {:finished (get freqs :finished 0)
     :total total
     :active (get freqs :active 0)
     :waiting (get freqs :waiting 0)
     :failed (get freqs :failed 0)}))

(defn describe-run
  "Format a one-line summary of a run for `agent runs` and progress output."
  [run]
  (let [status (visible-status run)
        {:keys [finished total active waiting failed]} (item-counts run)
        target (target-summary run)]
    (str (:id run) "  " (name status) "  " finished "/" total "  " target "  "
         active "/" waiting "/" failed
         (when (:failure run) (str "  " (:failure run))))))

(defn run-summary
  "Build the sanitized JSON data summary for one run."
  [run]
  (let [status (visible-status run)
        counts (item-counts run)]
    (-> (select-keys run [:id :workspace :agent :reasoning :strategy :parallel :worktrees :worktree-dir
                          :order :started :updated :failure :shared-branches])
        (assoc :parallel (or (:parallel run) 1)
               :worktrees (boolean (:worktrees run))
               :status status
               :target (target-summary run)
               :counts counts
               :items (into {} (map (fn [[id it]] [id (sanitize-item-for-report it)]) (:items run)))))))

(defn runs
  "Show local runs, restricted to this workspace."
  [ctx]
  (let [root (str (:root (cmd/ws! ctx)))
        loaded (->> (fsx/list-files (folder) ".edn")
                    (map config/read-edn-file)
                    (filter #(= root (:workspace %)))
                    (map policy/normalize-run)
                    (sort-by #(or (:started %) (:updated %) 0))
                    vec)]
    {:text (str/join "\n" (map describe-run loaded))
     :data (mapv run-summary loaded)}))

(defn stop
  "Request a pause via a separate .stop file so it never races checkpoint writes."
  [ctx]
  (let [run (load-run ctx)
        id (:id run)]
    (policy/check! (= :running (visible-status run)) "run is not active")
    (fsx/create-exclusive! (path id ".stop") "")
    {:text (str id "  pause requested") :data {:id id :stop true}}))
