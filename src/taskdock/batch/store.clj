(ns taskdock.batch.store
  "Checkpoint persistence, private scratch directories, run history formatting, and offline
  reporting (`agent runs`, `agent report`, `agent stop`).

  Checkpoint files live under <state-dir>/runs/<run-id>.edn and are always updated via atomic
  rename (`fsx/atomic-write!`) under an in-process `save-lock` monitor."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.publication :as pubdiag]
            [taskdock.batch.review-render :as render]
            [taskdock.batch.review-summary :as reviews]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.report :as report]
            [taskdock.store.files :as files]
            [taskdock.util :as u])
  (:import [java.nio.channels FileChannel]
           [java.nio.file LinkOption OpenOption StandardOpenOption]))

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

(defn cleanup-scratch-dir!
  "Idempotently remove an item's private scratch directory on completion or skip."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (when (fs/exists? d {:nofollow-links true})
      (if (fs/sym-link? d)
        (fs/delete-if-exists d)
        (fs/delete-tree d)))))

(defn- create-private-dir! [d]
  ;; Logs and drafts may be private even with a permissive umask. Windows
  ;; inherits the state folder's ACL. Never reuse a directory created meanwhile.
  (fs/create-dir d (if (u/windows?) {} {:posix-file-permissions "rwx------"})))

(defn reset-scratch-dir!
  "Give a new worker an empty, private directory, including on retry."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (cleanup-scratch-dir! run-id item-id)
    (fsx/ensure-dir! (fs/parent d))
    (create-private-dir! d)
    (str d)))

(defn save-findings!
  "Keep only the validated JSON after scratch cleanup. Give each attempt its
  own private directory so an interrupted save cannot supply a retry's output."
  [run-id item-id text]
  (let [dir (fs/absolutize (fs/path (folder) run-id (str item-id "-" (random-uuid))))
        path (fs/path dir "findings.json")]
    (create-private-dir! dir)
    (fsx/atomic-write! path text {:private? true})
    (str path)))

(defn cleanup-ticket-note-draft!
  "Remove the verified draft without following links. Leave the scratch folder for
  completion or skip, since the item may still block after publication."
  [run-id item-id]
  (when (and run-id item-id)
    (let [d (scratch-dir run-id item-id)
          f (ticket-note-draft-path run-id item-id)]
      (cond
        (fs/sym-link? d)
        (fs/delete-if-exists d)

        (fs/directory? d {:nofollow-links true})
        (when (fs/exists? f {:nofollow-links true})
          (if (fs/sym-link? f)
            (fs/delete-if-exists f)
            (fs/delete-tree f)))))))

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

(defn checkpoint!
  "Persist a checkpoint without advancing the time of its facts. Report
  recovery only changes the local report marker, even for historical runs."
  [run]
  (fsx/atomic-write! (path (:id run) ".edn") (pr-str run) {:private? true})
  run)

(defn save!
  "Stamp :updated and atomically write run to <runs>/<id>.edn, returning the written map."
  [run]
  (checkpoint! (assoc run :updated (u/epoch-ms))))

(defn swap-save!
  "Persist the next run state atomically inside save-lock and update run-atom only after
  fsx/atomic-write! succeeds so an I/O error never mutates in-memory state."
  [run-atom save-lock f & args]
  (locking save-lock
    (let [saved (save! (apply f @run-atom args))]
      (reset! run-atom saved)
      saved)))

(defn- valid-run-id? [id]
  (and (string? id) (re-matches #"[a-f0-9-]{36}" id)))

(defn load-run
  "Load and normalize the run checkpoint named by argument 0, verifying it belongs to this workspace."
  [ctx]
  (let [id (cmd/arg! ctx 0 "RUN")]
    (policy/check! (valid-run-id? id) "invalid run id")
    (let [raw (config/read-edn-file (path id ".edn"))]
      (policy/check! (and (= id (:id raw)) (= (str (:root (cmd/ws! ctx))) (:workspace raw)))
                     (str "unknown run in this workspace: " id))
      (policy/normalize-run raw))))

;; On POSIX, closing any descriptor for the file can release this process's lock.
;; Serialize opening and closing channels and never open a second one for a local
;; runner, even for progress output or a concurrent in-process resume.
(def ^:private local-runners (atom #{}))

(defn- try-lock [^FileChannel channel shared?]
  (try
    (.tryLock channel 0 Long/MAX_VALUE shared?)
    (catch IllegalStateException e
      ;; Babashka does not expose OverlappingFileLockException by name.
      (if (= "java.nio.channels.OverlappingFileLockException" (.getName (class e)))
        nil
        (throw e)))))

(defn acquire-run-lock!
  "Take the exclusive OS lock for a runner. Keep it open through worker shutdown."
  [id]
  (let [file (path id ".lock")]
    (locking local-runners
      (policy/check! (not (@local-runners file)) "run already active")
      (let [channel (FileChannel/open file (into-array OpenOption [StandardOpenOption/CREATE
                                                                   StandardOpenOption/WRITE]))]
        (try
          (policy/check! (try-lock channel false) "run already active")
          (swap! local-runners conj file)
          (reify java.io.Closeable
            (close [_]
              (locking local-runners
                (swap! local-runners disj file)
                (.close channel))))
          (catch Throwable e
            (.close channel)
            (throw e)))))))

(defn- probe-run-lock [file]
  ;; A shared probe allows simultaneous readers. Never create a missing lock
  ;; file or wait for the runner. Closing the channel frees the probe.
  (try
    (if (fs/regular-file? file {:nofollow-links true})
      (with-open [channel (FileChannel/open file (into-array OpenOption [StandardOpenOption/READ
                                                                         LinkOption/NOFOLLOW_LINKS]))]
        (if (try-lock channel true) :interrupted :running))
      :unknown)
    (catch Exception _ :unknown)))

(defn visible-status
  "Check a running checkpoint against the runner's exclusive lock. A sandbox can
  hide a live PID and an unrelated process can reuse a dead one."
  [{:keys [status id]}]
  (cond
    (not= :running status) status
    (not (valid-run-id? id)) :unknown
    :else
    (let [file (path id ".lock")]
      (locking local-runners
        (if (@local-runners file) :running (probe-run-lock file))))))

;; ------------------------------------------------------------- history, reporting & stop

(defn- update-running [attempts fields]
  (if (= :running (:outcome (peek attempts)))
    (conj (pop attempts) (merge (peek attempts) fields))
    attempts))

(defn update-item-attempt
  "Merge fields into the latest running attempt in item id's :history."
  [run id fields]
  (let [parent (get-in run [:items id])]
    (cond-> run
      (:history parent) (update-in [:items id :history] update-running fields)
      ;; A worker can exit before returning any assessments. Close only
      ;; still-running member attempts and keep completed peers intact.
      (and (:reviews parent) (#{:failed :interrupted} (:outcome fields)))
      (update-in [:items id :reviews]
                 (partial mapv #(update % :history update-running
                                        (select-keys fields [:ended :outcome :failure])))))))

(defn append-item-attempt
  "Append one attempt entry to item id's :history vector."
  [run id entry]
  (update-in run [:items id :history] (fnil conj [])
             (cond-> entry
               (get-in run [:items id :existing-mr])
               (assoc :attempt-id (str (random-uuid))))))

(defn interrupt-running-attempts
  "Mark any dangling :running attempts in memory as :interrupted."
  [run]
  (reduce (fn [r id] (update-item-attempt r id {:outcome :interrupted}))
          run (:order run)))

(defn- attempt-duration-ms
  "Elapsed milliseconds for one closed attempt, or nil when :started or :ended is missing."
  [{:keys [started ended]}]
  (when (and (number? started) (number? ended) (<= started ended))
    (- ended started)))

(defn- merge-intervals-ms
  "Total wall-clock milliseconds covered by the union of [start end] intervals, or nil when empty.
  Merging intervals excludes pause/wait idle gaps without double-counting parallel overlap."
  [intervals]
  (when (seq intervals)
    (let [sorted (sort-by first intervals)
          merged (reduce (fn [acc [s e]]
                           (let [[ps pe] (peek acc)]
                             (if (<= s pe)
                               (conj (pop acc) [ps (max pe e)])
                               (conj acc [s e]))))
                         [(first sorted)]
                         (rest sorted))]
      (reduce (fn [total [s e]] (+ total (- e s))) 0 merged))))

(defn- publication-failure? [{:keys [publication-error failure]}]
  (or publication-error
      (and failure
           (re-find #"(?i)git push failed|MR creation|MR linking|MR verification|MR reconciliation|MR not linked|ticket note"
                    failure))))

(defn- classify-attempt
  "Read the recorded phase, inferring it for older checkpoints. A legacy :reuse
  needs the preceding attempt to tell which step was outstanding."
  [item-facts attempt]
  (let [k (:kind attempt)
        outcome (:outcome attempt)
        ver (:verification attempt)
        fail (:failure attempt)]
    (cond
      (some? k) (if (= :setup k) :check k)
      (= :pending outcome) :pending
      (= :skipped outcome) :skip
      (= :unknown outcome) :unknown
      (= "resumed completion" ver) :completion
      (= "reused verified result" ver) :reuse
      (or (:worker-started attempt) (:worker-ended attempt) (some? (:session attempt))
          (and ver (or (str/starts-with? ver "clean HEAD")
                       (str/starts-with? ver "verified"))))
      :worker
      (and fail (re-find #"^(worker process failed:|BLOCKED:|malformed worker reply|verification failed:)" fail))
      :worker
      (= :interrupted outcome) :unknown
      (publication-failure? attempt) :publication
      (= "completion failed" fail)
      :completion
      (and (#{:done :blocked} outcome) (some? (:started attempt)))
      :worker
      (nil? (:started attempt))
      :unknown
      (= :running outcome)
      (if (= :worker-started (get-in item-facts [:execution :stage]))
        :worker
        :check)
      :else
      :check)))

(defn- reuse-kind [earlier-shared? previous attempt kind]
  (cond
    ;; Staging closes the earlier attempt with :verified. The first local
    ;; link is scheduled even on a flawless run. If it fails, only the
    ;; following attempt recovers that link or the completion step.
    (and earlier-shared? (= :verified (:outcome previous))) :finalization
    (not (#{:failed :interrupted} (:outcome previous))) :unknown
    (not= :reuse kind) kind
    ;; Grants alone cannot say whether publication had already succeeded.
    (= "completion failed" (:failure previous)) :completion
    (or (publication-failure? previous) (publication-failure? attempt)) :publication
    :else :unknown))

(defn- classified-history [run {:keys [id history] :as item-facts}]
  (let [earlier-shared? (and (:shared-mr run) (not= id (last (:order run))))]
    (reduce (fn [rows attempt]
              (let [phase (classify-attempt item-facts attempt)
                    kind (if (#{:publication :completion :reuse} phase)
                           ;; A refused preflight never started the outstanding step.
                           (let [previous (first (drop-while #(= :check (:kind %)) (rseq rows)))]
                             (reuse-kind earlier-shared? previous attempt phase))
                           phase)]
                (conj rows (assoc attempt :kind kind))))
            [] history)))

(defn- worker-attempt-outcome [{:keys [verification outcome publication-error]}]
  ;; A worker attempt stays open through publication and completion. Only
  ;; the runner's verification belongs to that launch, even on a later failure.
  (cond
    (re-find #"^(clean HEAD|verified)(;|$)" (or verification "")) :verified
    publication-error :unknown
    (#{:failed :running :interrupted} outcome) outcome
    :else :unknown))

(defn- attempt-rows [run item-facts]
  (let [{:keys [id checkout branch worktree]} item-facts
        attempts (seq (classified-history run item-facts))
        known? (:started (first attempts))
        missing (if (or (#{:worker-started :verified} (get-in item-facts [:execution :stage]))
                        (#{:done :blocked} (get-in item-facts [:completion :stage])))
                  :unknown :pending)]
    (map-indexed
     (fn [n {:keys [agent reasoning by session started ended outcome sha verification failure] :as attempt}]
       (let [kind (:kind attempt)
             duration (attempt-duration-ms attempt)]
         {:item id
          :checkout checkout
          :branch branch
          :worktree worktree
          :executor (when (= :worker kind) agent)
          :claim-owner by
          :quota (:quota attempt)
          :worker-started (:worker-started attempt)
          :worker-ended (:worker-ended attempt)
          :attempt (when known? n)
          :kind kind
          :worker-outcome (when (= :worker kind) (worker-attempt-outcome attempt))
          :worker-ms (when (= :worker kind)
                       ;; Only legacy attempts without either timestamp use the full duration.
                       (if (or (:worker-started attempt) (:worker-ended attempt))
                         (attempt-duration-ms {:started (:worker-started attempt) :ended (:worker-ended attempt)})
                         duration))
          ;; A session identifies a worker launch in older checkpoints.
          :agent (or agent (when (and session (not (str/includes? (or (:agent run) "") ","))) (:agent run)))
          :reasoning (if agent reasoning (when session (:reasoning run)))
          :by by
          :session session
          :started started
          :ended ended
          :duration-ms duration
          :outcome outcome
          :sha sha
          :verification verification
          :tests (:tests attempt)
          :test-metrics (:test-metrics attempt)
          :failure failure
          :publication-error (:publication-error attempt)
          :provider-error (:provider-error attempt)}))
     (or attempts [{:kind missing :outcome missing}]))))

(defn- timestamp [ms]
  (when ms (str (java.time.Instant/ofEpochMilli ms))))

(defn- fmt-dur [ms]
  (cond (nil? ms) "-" (< 0 ms 1000) (str ms "ms") :else (u/fmt-wait ms)))

(defn- item-outcome
  "Current concise outcome keyword for one item in an offline report."
  [item-facts status]
  (let [comp-stage (get-in item-facts [:completion :stage])
        last-outcome (:outcome (peek (:history item-facts)))]
    (cond
      (#{:done :blocked :skipped} comp-stage) comp-stage
      (and (= :interrupted status) (= :running last-outcome)) :interrupted
      (some? last-outcome) last-outcome
      :else :pending)))

(defn- summarize-timing
  "Elapsed spans gaps. Active counts only closed intervals, merging parallel overlap.
  Worker and recovery totals sum individual durations, including concurrent work."
  [rows start end finished?]
  (let [recorded (remove #(= :pending (:kind %)) rows)
        closed (filter :duration-ms recorded)
        incomplete (- (count recorded) (count closed))
        elapsed (attempt-duration-ms {:started start :ended end})
        total #(when (seq %) (reduce + %))
        complete? (boolean (and finished? elapsed (seq closed) (zero? incomplete)
                                (not-any? #(and (= :worker (:kind %)) (nil? (:worker-ms %))) recorded)))]
    {:elapsed-ms elapsed
     :active-ms (merge-intervals-ms (map (juxt :started :ended) closed))
     :attempt-total-ms (total (map :duration-ms closed))
     :worker-ms (total (keep :worker-ms recorded))
     :recovery-ms (total (keep #(when (#{:publication :completion} (:kind %)) (:duration-ms %)) closed))
     :closed-attempts (count closed)
     :incomplete-attempts incomplete
     :complete? complete?
     :partial? (not complete?)}))

(def ^:private unknown-retries
  {:worker-attempts nil :worker-retries nil :recovery-attempts nil
   :publication-recoveries nil :completion-recoveries nil :preflight-failures nil
   :complete? false})

(defn- summarize-item-retries [rows]
  (let [kinds (frequencies (map :kind rows))
        workers (get kinds :worker 0)
        publication (get kinds :publication 0)
        completion (get kinds :completion 0)]
    (if (:unknown kinds)
      unknown-retries
      {:worker-attempts workers
       :worker-retries (max 0 (dec workers))
       :recovery-attempts (+ publication completion)
       :publication-recoveries publication
       :completion-recoveries completion
       :preflight-failures (count (filter #(and (= :check (:kind %)) (= :failed (:outcome %))) rows))
       :complete? true})))

(defn- verified-item-sha
  "Return the verified Git HEAD SHA for a repository item, or nil when unverified or :no-repo."
  [item-facts rows]
  (when (not= :no-repo (:mode item-facts))
    (let [exec (:execution item-facts)
          comp-stage (get-in item-facts [:completion :stage])
          ready (:ready exec)]
      (cond
        (and (:sha ready)
             (or (= :verified (:stage exec))
                 (#{:done :blocked} comp-stage)))
        (:sha ready)

        (#{:done :blocked} comp-stage)
        (:sha (last (filter #(and (:sha %)
                                  (or (#{:done :blocked} (:outcome %))
                                      (some? (:verification %))))
                            rows)))

        :else nil))))

(defn- summarize-item-commits
  "Use the verified range for the whole item, including commits left by an earlier worker.
  A legacy before-sha only describes the last launch, so it cannot rule out earlier work."
  [{:keys [mode execution] :as it} rows worker-attempts previous]
  (let [sha (verified-item-sha it rows)
        shared? (= :shared-branch mode)
        base (or (:base-sha execution)
                 (when shared? previous)
                 (when (= 1 worker-attempts) (:before-sha execution)))
        recorded (get-in execution [:ready :commit-shas])
        ids (when sha
              (cond
                (or (= sha base) (and shared? (= sha previous))) []
                (and base (= sha (get-in execution [:ready :sha]))
                     (vector? recorded) (every? string? recorded) (some #{sha} recorded))
                (vec (distinct recorded))))
        changed (when sha
                  (cond
                    ids (boolean (seq ids))
                    base (not= sha base)
                    (and (:before-sha execution) (not= sha (:before-sha execution))) true))]
    {:applicable? (not= :no-repo mode)
     :verified? (some? sha)
     :sha sha
     :base-sha base
     :head-changed changed
     :commit-shas ids
     :commit-count (when ids (count ids))
     :exact? (some? ids)}))

(defn- item-tests [it worker]
  ;; Publication and completion may reuse a previous worker's verification. Never
  ;; infer a pass from prose or carry an earlier worker's result across a retry.
  (let [ready (get-in it [:execution :ready])
        verification (or (:verification ready) (:verification worker) "")]
    (cond
      (str/starts-with? (or (:failure worker) "") "BLOCKED: tests failed") :failed
      (:tests worker) (:tests worker)
      (str/ends-with? verification "; worker: tests passed") :passed
      (str/ends-with? verification "; worker: tests not run") :not-run
      (:summary ready) (policy/test-outcome (:summary ready)))))

(defn- current-publication-error [item-facts attempts]
  ;; A failed preflight did not retry the write. Keep its diagnostic visible
  ;; until work resumes, without attributing the old error to the check itself.
  (->> (rseq attempts)
       (drop-while #(and (= :check (classify-attempt item-facts %)) (nil? (:publication-error %))))
       first :publication-error))

(defn- item-worker-outcome [{:keys [execution completion]} worker tests]
  (let [stage (:stage execution)]
    (cond
      (:verify-failed execution) :failed
      (get-in execution [:ready :accepted?]) :failed
      (= :verified stage) (if (#{:failed :malformed} tests) :failed :verified)
      ;; A retry can reset execution while retaining a previous SHA and history.
      (and (#{:pending :acquired} stage) (= :pending (:stage completion))) :pending
      worker (:worker-outcome worker)
      (= :skipped (:stage completion)) :skipped
      :else :unknown)))

(defn- publication-outcomes
  [{:keys [mode grants execution publication completion]} {:keys [operation outcome]} shared-mr?]
  ;; Stage advances only after each preceding step has been verified. A retry
  ;; can retain a pushed SHA or MR ref while resetting the stage to pending.
  (let [stage (:stage publication)
        sha (get-in execution [:ready :sha])
        pushed (:pushed-sha publication)
        planned (fn [requested?]
                  (cond
                    (nil? grants) :unknown
                    (not requested?) :not-applicable
                    (= :skipped (:stage completion)) :skipped
                    ;; Legacy completed items can have synthetic pending stages.
                    (or (nil? stage) (#{:done :blocked} (:stage completion))) :unknown
                    :else :pending))
        error (if (= :unknown outcome) :uncertain :failed)]
    {:push (cond
             (#{:no-repo :review-only} mode) :not-applicable
             (= :existing-mr mode) (cond pushed :verified (:push-intent publication) :uncertain :else :not-applicable)
             (policy/pushed-or-beyond-stages stage)
             (if (and sha pushed (not= sha pushed)) :unknown :verified)
             (#{:check-push :push :verify-push} operation) error
             :else (planned (contains? grants :push)))
     :mr (cond
           (or (#{:no-repo :review-only} mode)
               (and (= :shared-branch mode) (not shared-mr?))) :not-applicable
           (policy/mr-verified-or-beyond-stages stage) :verified
           (#{:opened :linked} stage) stage
           (#{:opening :review-posting :review-staging} stage) :uncertain
           (= :open-failed stage) :failed
           (#{:plan-mr :create-mr :reconcile-mr} operation) error
           :else (planned (contains? grants :open-mr)))
     :ticket-note (cond
                    (#{:no-repo :review-only :shared-branch} mode) :not-applicable
                    (= :note-verified stage) :verified
                    (= :note-posted stage) :posted
                    (= :note-posting stage) :uncertain
                    (#{:note-missing :note-failed} stage) :failed
                    (#{:plan-ticket-note :post-ticket-note :reconcile-ticket-note} operation) error
                    :else (planned (policy/post-mr-ticket-note? grants)))}))

(defn- shared-publication [{:keys [shared-mr items order]}]
  ;; Only the final item publishes the combined HEAD. Earlier items can have
  ;; different worker SHAs and receive copies of the receipt later for linking.
  (when shared-mr
    (let [publisher (items (last order))
          error (current-publication-error publisher (vec (:history publisher)))
          {:keys [push mr]} (publication-outcomes publisher error true)]
      {:push push :mr mr
       :ref (when (#{:opened :linked :verified} mr)
              (get-in publisher [:publication :mr :ref]))})))

(defn- outcome-totals [summaries shared]
  (let [items (map :outcomes summaries)
        publications (if shared [shared] items)
        total (fn [rows step result] (count (filter #(= result (step %)) rows)))]
    {:worker-success (total items :worker :verified)
     :push-verified (total publications :push :verified)
     :mr-verified (total publications :mr :verified)
     :ticket-note-verified (total items :ticket-note :verified)
     :completed (total items :completion :done)}))

(defn- short-failure [failure]
  ;; Put the cause first so a long prefix or transcript hint doesn't crowd it out.
  (when failure
    (-> failure
        (str/replace-first #"^(verification failed|worker process failed): " "")
        (str/split #"\. (?:See the |Check |Inspect )" 2)
        first)))

(def ^:private decision-prefix "BLOCKED: needs a decision")

(defn- build-item-summaries
  "Build per-item summaries and flat attempt rows in run :order, propagating shared-branch
  verified SHAs sequentially per checkout so repeated SHAs are never counted as new commits."
  [run status]
  (let [shared-branches (:shared-branches run)
        shared (shared-publication run)
        shared-outcomes (when shared {:push (:push shared) :mr (:mr shared) :ticket-note :not-applicable})
        {:keys [summaries rows]}
        (reduce (fn [{:keys [summaries rows shared-state]} id]
                  (let [it (get-in run [:items id])
                        item-rows (vec (attempt-rows run it))
                        worker (last (filter #(= :worker (:kind %)) item-rows))
                        tests (item-tests it worker)
                        error (current-publication-error it item-rows)
                        outcome (item-outcome it status)
                        timing (summarize-timing item-rows (:started (first item-rows)) (:ended (peek item-rows))
                                                 (policy/run-finished-stages outcome))
                        retries (summarize-item-retries item-rows)
                        repo (:repo it)
                        shared? (= :shared-branch (:mode it))
                        previous (get shared-state repo (get-in shared-branches [repo :initial-head]))
                        commits (summarize-item-commits it item-rows (:worker-attempts retries)
                                                        previous)
                        next-shared (if shared?
                                      (assoc shared-state repo (:sha commits))
                                      shared-state)
                        summary {:item id
                                 :mode (:mode it)
                                 :checkout (:checkout it)
                                 :branch (:branch it)
                                 :worktree (:worktree it)
                                 :mr (if shared (:ref shared) (or (get-in it [:existing-mr :ref])
                                                                  (get-in it [:publication :mr :ref])))
                                 :outcome outcome
                                 :executor (:executor worker)
                                 :claim-owner (or (:by worker) (get-in it [:execution :by]))
                                 :outcomes (assoc (or shared-outcomes (publication-outcomes it error false))
                                                  :worker (item-worker-outcome it worker tests)
                                                  :completion (or (get-in it [:completion :stage]) :unknown))
                                 :tests tests
                                 :test-metrics (:test-metrics worker)
                                 :baseline-tests (when (= :baseline-failures tests)
                                                   (policy/baseline-tests (get-in it [:execution :ready :summary])))
                                 :failure (:failure (peek item-rows))
                                 :publication-error error
                                 :external-grants (vec (sort (policy/external-worker-grants (:grants it))))
                                 :timing timing
                                 :retries retries
                                 :commits commits}]
                    {:summaries (conj summaries
                                      (cond-> (merge summary (reviews/item-fields it))
                                        ;; A refused resume adds a check, but the worker's
                                        ;; decision still applies until a retry or completion.
                                        (and (= :failed outcome)
                                             (= :worker-started (get-in it [:execution :stage]))
                                             (str/starts-with? (or (:failure worker) "") decision-prefix))
                                        (assoc :decision (short-failure (:failure worker)))
                                        shared (assoc :shared-mr true)))
                     :rows (into rows item-rows)
                     :shared-state next-shared}))
                {:summaries [] :rows [] :shared-state {}}
                (:order run))]
    {:item-summaries summaries :rows rows
     :outcomes (outcome-totals summaries shared)
     :shared-publication shared}))

(def ^:private slowest-worker-limit 5)

(defn- summarize-run-retries
  "Aggregate retry and recovery totals across all items."
  [item-summaries]
  (if (every? #(get-in % [:retries :complete?]) item-summaries)
    (let [sum-k (fn [k] (reduce + 0 (map #(get-in % [:retries k]) item-summaries)))]
      {:worker-attempts (sum-k :worker-attempts)
       :worker-retries (sum-k :worker-retries)
       :recovery-attempts (sum-k :recovery-attempts)
       :publication-recoveries (sum-k :publication-recoveries)
       :completion-recoveries (sum-k :completion-recoveries)
       :preflight-failures (sum-k :preflight-failures)
       :complete? true})
    unknown-retries))

(defn- summarize-run-commits
  "Aggregate verified commit information across all repository items.
  Never counts repeated SHAs as new commits and never claims an exact run total from
  partial runs or incomplete/legacy checkpoints."
  [status item-summaries]
  (let [repo-items (filter #(get-in % [:commits :applicable?]) item-summaries)
        repo-count (count repo-items)
        no-repo-count (- (count item-summaries) repo-count)
        verified (filter #(get-in % [:commits :verified?]) repo-items)
        changed (filter #(true? (get-in % [:commits :head-changed])) verified)
        unchanged (filter #(false? (get-in % [:commits :head-changed])) verified)
        unknown-count (- repo-count (count changed) (count unchanged))
        verified-shas (vec (distinct (keep #(get-in % [:commits :sha]) verified)))
        changed-shas (vec (distinct (keep #(get-in % [:commits :sha]) changed)))
        all-verified-exact? (and (seq verified) (every? #(get-in % [:commits :exact?]) verified))
        verified-commits (when (and (pos? repo-count) all-verified-exact?)
                           (count (distinct (mapcat #(get-in % [:commits :commit-shas]) verified))))
        exact? (boolean (and (pos? repo-count)
                             (= :done status)
                             (= repo-count (count verified))
                             (every? #(= :done (:outcome %)) repo-items)
                             all-verified-exact?))]
    {:applicable? (pos? repo-count)
     :repo-items repo-count
     :no-repo-items no-repo-count
     :verified-items (count verified)
     :changed-items (count changed)
     :unchanged-items (count unchanged)
     :unknown-items unknown-count
     :verified-shas verified-shas
     :changed-shas changed-shas
     :commit-count (when exact? verified-commits)
     :verified-commits verified-commits
     :exact? exact?
     :complete? (or (zero? repo-count) exact?)}))

(defn- slowest-workers
  "Stable sorting preserves run order and attempt order when durations tie."
  [rows]
  (->> rows
       (filter :worker-ms)
       (sort-by :worker-ms >)
       (take slowest-worker-limit)
       (mapv #(assoc (select-keys % [:item :attempt :by :session :checkout :branch :outcome
                                     :agent :executor :worker-outcome])
                     :duration-ms (:worker-ms %)))))

(defn sanitize-item-for-report
  "Strip :history (reported separately in :attempts), free-form worker :ready :summary,
  :publication :mr :fields, and internal ticket-note recovery fields so private prose never
  leaks into report or runs JSON."
  [item-facts]
  (let [publication-error (current-publication-error item-facts (vec (:history item-facts)))
        ;; Match the summary even for a saved review pinned using GitHub's issue syntax.
        pr (when (= :github (get-in item-facts [:existing-mr :host :kind]))
             (:ref (reviews/review-target item-facts)))]
    (cond-> (dissoc item-facts :history :review-url :pending-follow-ups)
      pr (assoc-in [:existing-mr :ref] pr)
      (and pr (= (get-in item-facts [:existing-mr :ref]) (get-in item-facts [:publication :mr :ref])))
      (assoc-in [:publication :mr :ref] pr)
      (:reviews item-facts) (update :reviews #(mapv sanitize-item-for-report %))
    ;; Runs omit the attempt table. Surface only the latest attempt's provider error
    ;; so a successful retry never inherits a previous failure.
      (:provider-error (peek (:history item-facts)))
      (assoc :provider-error (:provider-error (peek (:history item-facts))))

      publication-error (assoc :publication-error publication-error)

      (some? (get-in item-facts [:execution :ready]))
      (update-in [:execution :ready] dissoc :summary :commit-shas)

      (some? (get-in item-facts [:publication :mr]))
      (update-in [:publication :mr] dissoc :fields :people-error)

      (some? (get-in item-facts [:publication :ticket-note]))
      (update-in [:publication :ticket-note] dissoc :journal-ids :note-digest))))

(declare item-counts)

(defn- format-timing-line
  [{:keys [elapsed-ms active-ms worker-ms recovery-ms incomplete-attempts partial?]}]
  (str "Timing: elapsed=" (fmt-dur elapsed-ms)
       "  active=" (fmt-dur active-ms)
       "  worker=" (fmt-dur worker-ms)
       (when (pos? (or recovery-ms 0))
         (str "  recovery=" (fmt-dur recovery-ms)))
       (when partial?
         (str "  (partial"
              (when (pos? incomplete-attempts)
                (str "; " incomplete-attempts " incomplete "
                     (if (= 1 incomplete-attempts) "attempt" "attempts")))
              ")"))))

(defn- format-retries-line
  [{:keys [complete? worker-retries recovery-attempts publication-recoveries
           completion-recoveries preflight-failures]}]
  (if complete?
    (str "Retries: worker=" worker-retries
         "  recovery=" recovery-attempts
         " (publication=" publication-recoveries ", completion=" completion-recoveries ")"
         (when (pos? preflight-failures)
           (str "  preflight-failures=" preflight-failures)))
    "Retries: unknown (incomplete checkpoint)"))

(defn- format-commits-line
  [item-summaries {:keys [applicable? repo-items verified-items changed-items unchanged-items
                          verified-shas changed-shas commit-count verified-commits exact?]}]
  (cond
    (not applicable?)
    "Commits: n/a (no-repo)"

    exact?
    (if (zero? commit-count)
      (str "Commits: 0 verified (" unchanged-items "/" repo-items " unchanged HEAD)")
      (str "Commits: " commit-count " verified (" changed-items "/" repo-items " changed, "
           unchanged-items " unchanged, " (count changed-shas) " distinct "
           (if (= 1 (count changed-shas)) "HEAD" "HEADs") ")"))

    (some? verified-commits)
    (str "Commits: " verified-commits " verified so far (" verified-items "/" repo-items
         " repo items verified, " changed-items " changed, " unchanged-items " unchanged; partial)")

    (and (zero? verified-items)
         (every? #(get-in % [:retries :complete?]) item-summaries)
         (not-any? #(and (get-in % [:commits :applicable?])
                         (#{:done :blocked} (:outcome %)))
                   item-summaries))
    (str "Commits: 0 verified so far (0/" repo-items " repo items verified; partial)")

    :else
    (str "Commits: unknown exact count (" verified-items "/" repo-items " repo items verified"
         (when (pos? changed-items) (str ", " changed-items " changed HEAD"))
         (when (pos? unchanged-items) (str ", " unchanged-items " unchanged HEAD"))
         (when (seq verified-shas)
           (str ", " (count verified-shas) " distinct "
                (if (= 1 (count verified-shas)) "HEAD" "HEADs")))
         "; incomplete checkpoint)")))

(defn- format-slowest-line [workers full?]
  (if (seq workers)
    (str "Slowest workers: "
         (str/join ", "
                   (map (fn [{:keys [item attempt session worker-outcome duration-ms]}]
                          (let [parts (cond-> [(name worker-outcome)]
                                        (and (some? attempt) (pos? attempt)) (conj (str "attempt=" attempt))
                                        (some? session) (conj (str "session=" session)))]
                            (str item " " (fmt-dur duration-ms)
                                 (when full? (str " (" (str/join ", " parts) ")")))))
                        workers)))
    "Slowest workers: -"))

(defn- format-item-commits-col [{:keys [applicable? verified? head-changed commit-count]}]
  (cond
    (not applicable?) "-"
    (not verified?) "-"
    (some? commit-count) (str commit-count)
    (true? head-changed) "1+"
    :else "?"))

(defn describe-quota-pause
  "Explain a quota admission pause or worker exhaustion, including any known reset."
  [id {:keys [agent item reset-at reason]}]
  (str (if reason
         (str "Dispatch paused for " item ": " reason)
         (str "Dispatch paused for " agent " after " item " exhausted quota"))
       (when reset-at (str " (earliest known reset " reset-at ")"))
       ". After review, use taskdock agent resume " id " when quota returns or add --agent AGENT."))

(defn- failure-category [{:keys [worker-outcome failure provider-error]}]
  (when (= :failed worker-outcome)
    (or (:category provider-error)
        (cond
          (str/starts-with? (or failure "") "BLOCKED:") :blocked
          (str/starts-with? (or failure "") "verification failed:") :verification
          (str/starts-with? (or failure "") "malformed worker reply") :malformed
          :else :unknown))))

(defn- quota-summary [workers]
  ;; Compare only like windows within a known reset period. Cached readings
  ;; can appear on many launches and other clients may spend the same balance.
  (let [samples (for [{:keys [provider pool status observed-at windows] :as row} (mapcat :quota workers)
                      :when (#{"fresh" "exhausted"} status)
                      w (or (seq windows) [row])
                      :when (number? (:remaining-percent w))]
                  {:provider provider :pool pool :window (:window w) :resets-at (:resets-at w)
                   :observed-at observed-at :remaining-percent (:remaining-percent w)})]
    (mapv (fn [[key readings]]
            (let [ordered (sort-by :observed-at (distinct readings))
                  start (first ordered)
                  end (last ordered)]
              (assoc key :remaining-percent (:remaining-percent end)
                     :observed-at (:observed-at end)
                     :attributable-usage-pp nil
                     :change-pp (when (and (:resets-at key) (:observed-at start)
                                           (not= (:observed-at start) (:observed-at end)))
                                  (- (:remaining-percent end) (:remaining-percent start))))))
          (sort-by (comp (juxt :provider :pool :window :resets-at) key)
                   (group-by #(select-keys % [:provider :pool :window :resets-at]) samples)))))

(defn- agent-summaries [rows]
  ;; Mark retries before grouping by executor so a switch still counts.
  (let [workers (filter #(= :worker (:kind %)) rows)
        indexed (mapcat (fn [launches]
                          (map-indexed (fn [n row] (assoc row :retry? (pos? n))) launches))
                        (vals (group-by :item workers)))]
    (mapv (fn [[agent launches]]
            (let [timed (filter :worker-ms launches)
                  intervals (for [{:keys [worker-started worker-ended started ended]} timed]
                              [(or worker-started started) (or worker-ended ended)])]
              {:agent agent :items (count (distinct (map :item launches)))
               :attempts (count launches) :retries (count (filter :retry? launches))
               :outcomes (frequencies (map :worker-outcome launches))
               :failures (frequencies (keep failure-category launches))
               :active-ms (merge-intervals-ms intervals)
               :worker-ms (when (seq timed) (reduce + (map :worker-ms timed)))
               :partial? (not= (count timed) (count launches))
               :quota-status (let [statuses (set (map :status (mapcat :quota launches)))]
                               (cond
                                 (empty? statuses) "not-checked"
                                 (= 1 (count statuses)) (first statuses)
                                 :else "mixed"))
               :quota (quota-summary launches)}))
          (sort-by key (group-by #(or (:executor %) "unknown") indexed)))))

(defn- frequencies-text [counts]
  (if (seq counts)
    (str/join "," (for [[k n] (sort-by (comp name key) counts)] (str (name k) "=" n)))
    "-"))

(defn report-paths
  "Show both private paths, including how to recover a torn pair offline."
  [{:keys [id review-report]}]
  (when-let [{:keys [json markdown state snapshot-id]} review-report]
    (str "Review report  " (name state) "  " snapshot-id
         "\nMarkdown  " markdown "\nJSON  " json
         (when (= :pending state) (str "\nRebuild with taskdock agent resume " id " --report-only")))))

(defn- agent-lines [agents]
  (when (seq agents)
    (concat ["" "Workers by executor:"]
            (report/table
             (cons ["EXECUTOR" "ITEMS" "ATTEMPTS" "RETRIES" "ACTIVE" "WORKER" "OUTCOMES" "FAILURES"]
                   (for [{:keys [agent items attempts retries active-ms worker-ms partial? outcomes failures]} agents]
                     [agent items attempts retries (str (fmt-dur active-ms) (when partial? " partial"))
                      (fmt-dur worker-ms) (frequencies-text outcomes) (frequencies-text failures)])) "")
            ["Quota observed at dispatch (shared balances, usage unknown):"]
            (for [{:keys [agent quota quota-status]} agents
                  {:keys [provider pool window resets-at remaining-percent change-pp]} (or (seq quota) [nil])]
              (str agent "  " (if remaining-percent
                                (str (str/join "/" (keep identity [provider pool window]))
                                     "  " remaining-percent "% remaining"
                                     (when change-pp (str "  change=" change-pp "pp"))
                                     (when resets-at (str "  reset=" resets-at)))
                                (if (= quota-status "not-checked") "not checked" (or quota-status "unknown"))))))))

(defn preview-data
  "Build only the checkpoint facts needed by resume draft. Do not load
  private review evidence for an unrelated recovery preview."
  [run]
  (let [status (visible-status run)
        run (if (= :interrupted status) (interrupt-running-attempts run) run)]
    {:id (:id run) :status status
     :item-summaries (:item-summaries (build-item-summaries run status))}))

(defn report-data
  "Build the structured offline report map for a normalized run checkpoint."
  [run]
  (let [status (visible-status run)
        run (if (= :interrupted status) (interrupt-running-attempts run) run)
        counts (item-counts (assoc run :status status))
        {:keys [item-summaries rows outcomes shared-publication]} (build-item-summaries run status)
        timing (summarize-timing rows (:started run) (:updated run)
                                 (and (= :done status) (every? #(get-in % [:timing :complete?]) item-summaries)))
        retries (summarize-run-retries item-summaries)
        commits (summarize-run-commits status item-summaries)
        slowest (slowest-workers rows)
        reviews (reviews/summary run item-summaries)
        targets (group-by :item (:results reviews))]
    (merge (select-keys run [:id :agent :agent-strategy :agent-limits :quota-reserve :strategy :review-report])
           {:parallel (or (:parallel run) 1)
            :worktrees (boolean (:worktrees run))
            :worktree-dir (:worktree-dir run)
            :status status
            :quota-pause (:quota-pause run)
            :started (:started run)
            :updated (:updated run)
            :order (:order run)
            :shared-branches (:shared-branches run)
            :items (into {} (map (fn [[id it]] [id (sanitize-item-for-report it)]) (:items run)))
            :summary (cond-> {:counts counts
                              :agents (agent-summaries rows)
                              :outcomes outcomes
                              :timing timing
                              :retries retries
                              :commits commits
                              :slowest-workers slowest}
                       reviews (assoc :reviews reviews)
                       shared-publication (assoc :shared-publication shared-publication))
            :item-summaries (mapv (fn [{:keys [item] :as s}]
                                    (if-let [row (or (when-let [rows (targets item)]
                                                       (if (next rows)
                                                         {:ref (str/join "," (map :ref rows))}
                                                         (first rows)))
                                                     (when (:existing-mr (get-in run [:items item]))
                                                       (reviews/review-target (get-in run [:items item]))))]
                                      (assoc s :mr (:ref row) :review-label (or (:label row) (:ref row))
                                             :review-url (:url row))
                                      s))
                                  item-summaries)
            :attempts rows})))

(defn- outcome-table [summaries shared?]
  (let [header ["ITEM" "EXECUTOR" "WORKER" (if shared? "SHARED PUSH" "PUSH") (if shared? "SHARED MR" "MR")
                "TICKET-NOTE" "COMPLETION" "CLAIM-OWNER"]
        label #(if (= :not-applicable %) "n/a" (name %))]
    (report/table
     (cons header
           (for [{:keys [item executor outcomes claim-owner]} summaries]
             (conj (into [item (or executor "-")]
                         (map (comp label outcomes) [:worker :push :mr :ticket-note :completion])) (or claim-owner "-"))))
     "")))

(defn- item-ref [{:keys [review-label review-url mr]}]
  (if review-label (render/reference false {:label review-label :url review-url}) (or mr "-")))

(defn- full-tables [{:keys [items item-summaries attempts]}]
  (let [has-worktrees? (boolean (some :worktree (vals items)))
        item-header "ITEM  MODE  OUTCOME  ELAPSED  ACTIVE  WORKER  WORKER-RETRIES  PUB-RECOVERIES  COMP-RECOVERIES  COMMITS  SHA  MR  TIMING"
        item-lines (for [{:keys [item mode outcome timing retries commits] :as row} item-summaries]
                     (str/join "  "
                               [item
                                (if mode (name mode) "-")
                                (some-> outcome name)
                                (fmt-dur (:elapsed-ms timing))
                                (fmt-dur (:active-ms timing))
                                (fmt-dur (:worker-ms timing))
                                (if (:complete? retries) (str (:worker-retries retries)) "-")
                                (if (:complete? retries) (str (:publication-recoveries retries)) "-")
                                (if (:complete? retries) (str (:completion-recoveries retries)) "-")
                                (format-item-commits-col commits)
                                (or (:sha commits) "-")
                                (item-ref row)
                                (if (:partial? timing) "partial" "complete")]))
        attempt-header (str "ITEM  CHECKOUT  BRANCH  " (when has-worktrees? "WORKTREE  ")
                            "ATTEMPT  OUTCOME  EXECUTOR  CLAIM-OWNER  SESSION  START  END  SHA  VERIFICATION  FAILURE  DURATION  KIND  WORKER-OUTCOME")
        attempt-lines (for [{:keys [item checkout branch worktree attempt kind executor by session
                                    started ended duration-ms outcome sha verification failure worker-outcome]} attempts]
                        (let [cols (concat [item checkout branch] (when has-worktrees? [worktree])
                                           [attempt (some-> outcome name) executor by session
                                            (timestamp started) (timestamp ended) sha verification failure
                                            (fmt-dur duration-ms) (name kind) (some-> worker-outcome name)])]
                          (str/join "  " (map #(or % "-") cols))))]
    (concat [item-header] item-lines ["" "Attempts:" attempt-header] attempt-lines)))

(defn- short-table [item-summaries]
  ;; Existing reviews need the complete target even in the compact table.
  ;; Put it last so long links do not pad every other row.
  (let [reviews? (some :review-label item-summaries)
        header (if reviews? ["ITEM" "OUTCOME" "DURATION" "TESTS" "FAILURE" "MR"]
                   ["ITEM" "OUTCOME" "DURATION" "MR" "TESTS" "FAILURE"])
        rows (for [{:keys [item outcome timing mr tests failure] :as row} item-summaries
                   :let [reason (if (str/starts-with? (or failure "") decision-prefix)
                                  decision-prefix (or (short-failure failure) "-"))
                         test-label (if tests (name tests) "-")]]
               (into [item (name outcome) (fmt-dur (:elapsed-ms timing))]
                     (if reviews?
                       [test-label reason (item-ref row)]
                       [(if (> (count mr) 24) (str "…" (subs mr (- (count mr) 23))) (or mr "-"))
                        test-label reason])))
        lines (report/table (cons header rows) "")]
    (if reviews? lines (map #(u/truncate % 80) lines))))

(defn- test-lines [rows]
  (for [{:keys [item attempt tests test-metrics]} rows
        :when test-metrics
        :let [quantity (fn [n unit] (when n (str n " " unit (when (not= n 1) "s"))))
              details [(quantity (:tests test-metrics) "test")
                       (quantity (:assertions test-metrics) "assertion")
                       (case (:rerun test-metrics)
                         :passed "passed on rerun"
                         :failed "failed on rerun"
                         nil)]]]
    (str item (when (some? attempt) (str " attempt=" attempt))
         "  Tests " (name tests) " (" (str/join ", " (remove nil? details)) ")")))

(defn- live-lines [summaries]
  ;; A shared checkout can be dirty for just one worker. Show its state once
  ;; without attributing the edits to every item that uses the same directory.
  (let [tree-for (fn [{:keys [live-worktree]}]
                   ;; A completed batch can have many removed private worktrees.
                   (if (= :missing (:state live-worktree))
                     {:state :missing}
                     live-worktree))
        groups (group-by tree-for summaries)]
    (concat
     (for [{:keys [state path changed-files untracked] :as tree}
           (distinct (keep tree-for summaries))]
       (str (str/join "," (map :item (groups tree))) "  live worktree  " (name state)
            (when changed-files (str "  " changed-files " changed (" untracked " untracked)"))
            (when path (str "  " path))))
     (for [{:keys [item recovery-flags recovery-blocker]} summaries
           :when (or recovery-blocker (seq recovery-flags))]
       (str item "  "
            (cond
              (= :unknown recovery-blocker) "recovery unchecked"
              recovery-blocker (str "resolve before resume  " (name recovery-blocker))
              :else (str "inspect before resume  " (str/join " " (map #(str % " " item) recovery-flags)))))))))

(defn closed-items
  "Index unambiguous archived IDs once per workspace, without parsing item bodies."
  [ws]
  (into {} (keep (fn [[id entries]]
                   (when (and (= 1 (count entries)) (files/archived (:state (first entries))))
                     [id (:state (first entries))])))
        (group-by :file-id (files/item-entries ws))))

(defn partial-shared-closure?
  "Until the verified MR receipt reaches every item, publication needs all staged claims.
  A fully archived selection can still be reconciled without publishing."
  [{:keys [order items]} closed]
  (and (get-in items [(first order) :shared-mr])
       (some #(contains? closed %) order)
       (not-every? #(contains? closed %) order)
       (not-every? #(get-in items [% :publication :mr :ref]) order)))

(defn reconciliation-items
  "External closures in run order. Resume owns interrupted moves to done,
  since the archived file may still need its result and phase rewritten."
  [{:keys [order items]} closed]
  (filterv #(and (contains? closed %)
                 (let [{:keys [stage target-state]} (get-in items [% :completion])]
                   (not (or (policy/run-finished-stages stage)
                            (and (= :completing stage) (not= :blocked target-state)
                                 (= :done (closed %)))))))
           order))

(defn all-finished?
  "Whether every item has a terminal checkpoint stage, even after an interrupted final save."
  [{:keys [order items]}]
  (every? #(policy/run-finished-stages (get-in items [% :completion :stage])) order))

(defn- with-reconciliation [closed {:keys [status] :as data}]
  (if (or (#{:running :unknown :done} status) (partial-shared-closure? data @closed))
    data
    (let [ids (reconciliation-items data @closed)]
      (cond-> data
        (or (seq ids) (all-finished? data))
        (assoc :reconcile-items ids)))))

(defn- reconcile-hint [{:keys [id reconcile-items]}]
  (when reconcile-items
    (str "agent reconcile " id (when (seq reconcile-items) (str "  (" (str/join "," reconcile-items) ")")))))

(defn format-report
  "Render the offline outcomes and item tables, optionally including attempt history."
  ([data] (format-report data false))
  ([{:keys [id agent strategy parallel status summary item-summaries scratch order] :as data} full?]
   (let [{:keys [counts timing retries commits slowest-workers outcomes]} summary
         {:keys [finished total]} counts
         {:keys [worker-success push-verified mr-verified ticket-note-verified completed]} outcomes
         title-line (str id "  saved-agent=" agent (when-let [s (:agent-strategy data)] (str "  " s)) "  " (name status)
                         (when strategy (str "  " (name strategy)))
                         "  parallel=" parallel
                         "  " finished "/" total)]
     (str/join "\n"
               (concat (render/text-lines (:reviews summary) (report-paths data) full?)
                       [title-line]
                       (when-let [hint (reconcile-hint data)] [hint])
                       (when-let [pause (:quota-pause data)] [(describe-quota-pause (:id data) pause)])
                       [(str "Worker success: " worker-success "/" total "  Completed: " completed "/" total)
                        (str "Verified: push=" push-verified "  MR=" mr-verified "  ticket-note=" ticket-note-verified)]
                       (when-let [{:keys [push mr ref]} (:shared-publication summary)]
                         [(str "Shared publication: push=" (name push) "  MR=" (name mr) (when ref (str "  " ref)))])
                       [(format-timing-line timing)
                        (format-retries-line retries)
                        (format-commits-line item-summaries commits)
                        (format-slowest-line slowest-workers full?)]
                       (agent-lines (:agents summary))
                       [""
                        "Outcomes:"]
                       (outcome-table item-summaries (:shared-publication summary))
                       ["" "Items:"]
                       (if full? (full-tables data) (short-table item-summaries))
                       (for [source order
                             {:keys [id title question]} (get-in data [:items source :follow-ups])]
                         (str source "  follow-up  " id "  " title "  " (or question "ready")))
                       (for [source order
                             :let [n (get-in data [:items source :rejected-follow-ups])] :when n]
                         (str source "  rejected follow-ups.json  " n))
                       [""]
                       ;; The 80-column table can cut off the second gate in a choice.
                       (when-not full?
                         (for [{:keys [item decision]} item-summaries :when decision]
                           (str item "  " decision)))
                       (for [{:keys [item attempt publication-error]} (if full? (:attempts data) item-summaries)
                             :when publication-error]
                         (str item (when (some? attempt) (str " attempt=" attempt)) "  "
                              (pubdiag/describe publication-error)))
                       (for [{:keys [item mode reviewed-sha review-status findings]} item-summaries
                             :when (and reviewed-sha (not= :existing-mr mode))]
                         (str item "  reviewed  " reviewed-sha "  " (name review-status)
                              (when-let [verdict (:verdict findings)] (str "  advisory=" verdict))
                              (when (:path findings) (str "  findings=" (:count findings) "  " (:path findings)))))
                       (test-lines (if full? (:attempts data) item-summaries))
                       (for [{:keys [item baseline-tests]} item-summaries :when (seq baseline-tests)]
                         (str item "  baseline-failures  " (str/join ", " baseline-tests)))
                       (for [{:keys [item branch blocked-sha]} item-summaries :when blocked-sha]
                         (str item "  unverified commit  " branch "  " blocked-sha))
                       (for [item order
                             :let [ready (get-in data [:items item :execution :ready])]
                             :when (:accepted? ready)]
                         (str item "  accepted commit  " (:sha ready)))
                       (live-lines item-summaries)
                       (for [{:keys [item outcome]} item-summaries :when (= :done outcome)]
                         (str "Worker reply in Result: taskdock show " item))
                       (for [{:keys [item external-grants]} item-summaries :when (seq external-grants)]
                         (str item "  External gates granted (use unknown): "
                              (str/join ", " (map name external-grants))))
                       (for [item order :when (get scratch item)]
                         (str item "  scratch  " (get scratch item)))
                       (when-not full? ["Use --full for attempt history and complete failure messages."]))))))

(defn- recovery-fields [check? input tree]
  ;; Only return structured decisions. Obligations can contain paths, audit
  ;; details and private error messages. Old checkpoints can lack probe inputs.
  (let [recovery (when (and input (not (#{:unknown :inaccessible} (:state tree))))
                   (try (policy/recovery-requirements input) (catch Exception _ nil)))]
    {:recovery-flags (when recovery (policy/recovery-flags recovery))
     :recovery-blocker (cond
                         (:manual? recovery) (get-in recovery [:obligations 0 :type])
                         (and check? (nil? recovery)) :unknown)}))

(defn- live-summaries [run {:keys [status item-summaries]} derive]
  (bgit/with-local-reads
    (fn []
      (let [observe (memoize (partial bgit/worktree-state (:workspace run)))
            ;; Resume refuses an active or completed run. A missing lock leaves
            ;; activity uncertain. Never offer consent flags in those cases.
            check? (#{:failed :interrupted :paused :waiting} status)
            derived (when check?
                      (try (derive run) (catch Exception _ nil)))]
        (mapv (fn [{:keys [item mode] :as summary}]
                (let [dir (when-not (= :no-repo mode) (bgit/item-work-dir (get-in run [:items item])))
                      tree (if (= :no-repo mode) {:state :no-repo}
                               (bgit/item-tree-state observe (get-in run [:items item])))
                      input (get-in derived [item :input])
                      facts (get-in run [:items item])
                      ;; Read the named branch even if a sibling now owns the checkout.
                      tip (when (policy/blocked-commit? facts)
                            (try (bgit/local-branch-sha (:repo facts) (:branch facts))
                                 (catch Exception _ nil)))]
                  (merge summary (when (and tip (not= tip (get-in facts [:execution :base-sha])))
                                   {:blocked-sha tip})
                         {:live-worktree (assoc tree :path dir)}
                         (recovery-fields check? input tree))))
              item-summaries)))))

(defn report
  "Read the saved checkpoint and add local observations without changing run state."
  [ctx derive]
  (let [run (load-run ctx)
        scratch (into {} (for [id (:order run)
                               :let [dir (scratch-dir (:id run) id)]
                               :when (fs/directory? dir {:nofollow-links true})]
                           [id (str dir)]))
        saved (with-reconciliation (delay (closed-items (:ws ctx))) (report-data run))
        data (assoc saved :scratch scratch :item-summaries (live-summaries run saved derive))]
    {:data data
     :text (format-report data (get-in ctx [:opts :full]))}))

(defn- target-summary [{:keys [strategy shared-branches items legacy-branch branch-prefix]}]
  (let [modes (set (map :mode (vals items)))
        has-no-repo? (contains? modes :no-repo)
        has-repo? (boolean (some #(not= :no-repo %) modes))]
    (cond
      (and has-no-repo? has-repo?) "mixed"
      (and has-no-repo? (not has-repo?)) "no-repo"
      (= :review-only strategy) "review-only"
      (= :existing-mr strategy) "existing-mr"
      (= :own-branch strategy) (if (seq branch-prefix) (str branch-prefix "*") "own-branch")
      (= :shared-branch strategy)
      (let [branches (distinct (keep :branch (vals shared-branches)))]
        (or (when (seq branches) (str/join "," branches))
            legacy-branch
            "-"))
      (= :no-repo strategy) "no-repo"
      :else (or legacy-branch "-"))))

(defn item-counts
  "Count items using the already resolved run status. When the lock cannot be
  checked, preserve the last recorded activity."
  [{:keys [order items status]}]
  (let [total (count order)
        bucket (fn [id]
                 (let [it (get items id)
                       comp-stage (get-in it [:completion :stage])
                       last-outcome (:outcome (peek (:history it)))]
                   (cond
                     (and (#{:running :unknown} status) (= :running last-outcome)) :active
                     (and (not (#{:waiting :paused} status))
                          (not (policy/run-finished-stages comp-stage))
                          (or (#{:failed :interrupted} last-outcome)
                              (and (= :interrupted status) (= :running last-outcome)))) :failed
                     (policy/run-finished-stages comp-stage) :finished
                     :else :waiting)))
        freqs (frequencies (map bucket order))]
    {:finished (get freqs :finished 0)
     :total total
     :active (get freqs :active 0)
     :waiting (get freqs :waiting 0)
     :failed (get freqs :failed 0)}))

(defn- summary-fields [run]
  (let [status (visible-status run)]
    (assoc (select-keys run [:id :failure :quota-pause])
           :status status
           :counts (item-counts (assoc run :status status))
           :target (target-summary run))))

(defn- format-run-summary [{:keys [id status target counts failure quota-pause outcomes publication-phase] :as summary}]
  (let [{:keys [finished total active waiting failed]} counts]
    (str id "  " (name status) "  "
         (if publication-phase
           (str "verified-workers=" (:worker-success outcomes) "/" total
                "  completed=" (:completed outcomes) "/" total
                "  publication=" (name publication-phase))
           (str finished "/" total))
         "  " target "  " active "/" waiting "/" failed
         (when quota-pause (str "  " (describe-quota-pause id quota-pause)))
         (when failure (str "  " failure))
         (when-let [hint (reconcile-hint summary)] (str "  " hint)))))

(defn- shared-publication-phase [{:keys [order items]} status]
  ;; Only the last item publishes. Earlier items can still be linking their
  ;; copies of the receipt after the combined MR has been verified.
  (let [publisher (items (last order))
        stage (get-in publisher [:publication :stage])]
    (case stage
      :pending (if (policy/ready-verified? publisher) :push-pending :pending)
      :opening (if (= :failed status) :open-uncertain :opening)
      (or stage :unknown))))

(defn describe-run
  "Format live and terminal progress. A shared MR defers all closures until publication."
  [run]
  (let [{:keys [id status target counts quota-pause] :as summary} (summary-fields run)]
    (if-not (:shared-mr run)
      (str (format-run-summary summary) (when-let [paths (report-paths run)] (str "\n" paths)))
      ;; Use the report's per-item results and distinct verified commit ranges.
      ;; Worker retries and attempts to finish publication can repeat the same SHA.
      (let [{:keys [item-summaries outcomes shared-publication]} (build-item-summaries run status)
            {:keys [worker-success completed]} outcomes
            {:keys [verified-items verified-commits]} (summarize-run-commits status item-summaries)
            {:keys [total failed]} counts]
        (str id "  " (name status) "  " target
             "  verified-workers=" worker-success "/" total
             "  commits=" (if (zero? verified-items) 0 (or verified-commits "unknown"))
             "  publication=" (name (shared-publication-phase run status))
             "  completed=" completed "/" total "  failed=" failed
             (when-let [mr-ref (:ref shared-publication)]
               (str (if (and (= :running status) (= :verified (:mr shared-publication)))
                      "  finalizing shared MR "
                      "  shared-mr=")
                    mr-ref))
             (when quota-pause (str "  " (describe-quota-pause id quota-pause))))))))

(def ^:private inactivity-ms (* 10 60 1000))

(defn- elapsed [now start]
  (when (integer? start) (max 0 (- now start))))

(defn- attempt-phase [run {:keys [execution completion repo] :as it} {:keys [kind worker-ended]}]
  (cond
    (= :setup kind) :setup
    (= :completing (:stage completion)) :completion
    (= :verified (:stage execution)) (policy/recovery-kind it (get-in run [:shared-branches repo]))
    (or worker-ended (:worker-exited? execution)) :verification
    (or (= :worker kind) (= :worker-started (:stage execution))) :worker
    :else (or kind :unknown)))

(defn- item-activity [run now id]
  (let [it (get-in run [:items id])
        {:keys [outcome started worker-started last-event last-event-ms] :as attempt} (peek (:history it))
        waiting (get-in run [:lock-waits id])]
    (cond
      (= :running outcome)
      (let [phase (attempt-phase run it attempt)
            worker? (= :worker phase)
            tracked? (contains? attempt :last-event-ms)
            silent (when tracked? (elapsed now (or last-event-ms worker-started)))]
        (cond-> {:item id :phase phase :elapsed-ms (elapsed now (if worker? worker-started started))}
          worker? (assoc :last-event last-event :last-event-ms last-event-ms
                         :silent-ms silent :inactive (when silent (>= silent inactivity-ms)))))

      waiting {:item id :phase :lock-wait :elapsed-ms (elapsed now waiting)})))

(defn- format-activity [{:keys [item phase elapsed-ms last-event last-event-ms silent-ms inactive]}]
  (str "  " item "  " (name phase) "  elapsed=" (fmt-dur elapsed-ms)
       (when (= :worker phase)
         (str "  last-event=" (cond
                                last-event-ms (str (name (or last-event :unknown)) "@" (timestamp last-event-ms))
                                silent-ms "none"
                                :else "unknown")
              "  silent=" (fmt-dur silent-ms)
              (when inactive "  INACTIVE")))))

(defn run-summary
  "Build the sanitized JSON data summary for one run."
  [run]
  (let [summary (summary-fields run)]
    (-> (select-keys run [:workspace :agent :agent-strategy :agent-limits :quota-reserve :reasoning :strategy :worktree-dir
                          :order :started :updated :shared-branches :review-report])
        (merge summary)
        (assoc :parallel (or (:parallel run) 1)
               :worktrees (boolean (:worktrees run))
               :activity (if (= :running (:status summary))
                           (into [] (keep (partial item-activity run (u/epoch-ms))) (:order run))
                           [])
               :items (into {} (map (fn [[id it]] [id (sanitize-item-for-report it)]) (:items run)))))))

(defn- listed-publication-phase [run status {:keys [push mr]}]
  ;; A failed push can leave the stage at :pending. Conversely, the publisher
  ;; stays at :verified while earlier claims are linked and closed one by one.
  (cond
    (= :verified mr) (if (all-finished? run) :complete :finalizing)
    (= :uncertain mr) (if (= :running status) :opening :open-uncertain)
    (= :failed mr) :open-failed
    (= :uncertain push) :push-uncertain
    (= :failed push) :push-failed
    :else (let [phase (shared-publication-phase run status)]
            ;; A saved push for a different HEAD does not confirm this one.
            (if (and (= :pushed phase) (not= :verified push)) :unknown phase))))

(defn- run-list-entry [run]
  (let [{:keys [status] :as summary} (run-summary run)]
    (if-not (:shared-mr run)
      summary
      ;; Use the original checkpoint. The sanitized list omits the attempt
      ;; history and worker test markers needed to distinguish retries from reuse.
      (let [run (if (= :interrupted status) (interrupt-running-attempts run) run)
            {:keys [outcomes shared-publication]} (build-item-summaries run status)]
        (assoc summary :outcomes outcomes :shared-publication shared-publication
               :publication-phase (listed-publication-phase run status shared-publication))))))

(defn runs
  "Show local runs, restricted to this workspace."
  [ctx]
  (let [root (str (:root (cmd/ws! ctx)))
        closed (delay (closed-items (:ws ctx)))
        loaded (->> (fsx/list-files (folder) ".edn")
                    (map config/read-edn-file)
                    (filter #(= root (:workspace %)))
                    (map policy/normalize-run)
                    (sort-by #(or (:started %) (:updated %) 0))
                    (mapv (comp (partial with-reconciliation closed) run-list-entry)))]
    {:text (str/join "\n" (mapcat #(cons (format-run-summary %) (map format-activity (:activity %))) loaded))
     :data loaded}))

(defn stop
  "Request a pause via a separate .stop file so it never races checkpoint writes."
  [ctx]
  (let [run (load-run ctx)
        id (:id run)]
    (policy/check! (= :running (visible-status run)) "run is not active")
    (fsx/create-exclusive! (path id ".stop") "")
    {:text (str id "  pause requested") :data {:id id :stop true}}))
