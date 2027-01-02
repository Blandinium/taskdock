(ns taskdock.batch.scheduler
  "Lock-decoupled parallel DAG scheduler (`--parallel N`) for `agent run` and `agent resume`.

  Locking & concurrency invariants:
  1. Single-runner exclusivity: `<runs>/<run-id>.lock` is held via OS FileChannel lock for the
     entire lifetime of `execute!`, and never released while background worker futures are active.
  2. Atomic checkpoint updates: every write to `<runs>/<run-id>.edn` runs inside `save-lock`
     and updates `run-atom` only after `fsx/atomic-write!` succeeds.
  3. Lock ordering: never hold `files/with-item-write` across Git subprocesses, and never hold
     `save-lock` across blocking I/O or lock waits. Shared `.git` metadata mutations serialize
     separately under `bgit/with-git-meta-lock`.
  4. Slot-decoupled lock waiting: an item blocked on external resource locks holds 0 locks and
     0 worker slots; when active workers reach `--parallel N` (or stop is requested), all FIFO
     queue entries are dequeued (preserving `:since-ms`) so external sessions are never stuck
     behind a full runner."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.follow-ups :as follow-ups]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.publication :as pubdiag]
            [taskdock.batch.quota :as bquota]
            [taskdock.batch.reconcile :as reconcile]
            [taskdock.batch.review-report :as reports]
            [taskdock.batch.skills :as skills]
            [taskdock.batch.store :as bstore]
            [taskdock.commands :as cmd]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.hooks :as hooks]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.worker :as worker])
  (:import [java.util.concurrent LinkedBlockingQueue]))

;; ------------------------------------------------------------- lock & FIFO waiter helpers

(defn- item-locks-for
  "Resolved effective locks for item-facts. Re-derives live from (:resources live-item)
  whenever live-item is still live (or for legacy runs with nil :locks) so resources added
  while earlier items run are always locked before claiming."
  [ws run item-facts live-item]
  (let [worktrees? (boolean (:worktrees run))]
    (vec (distinct
          (if (and live-item
                   (or (nil? (:locks item-facts))
                       (not (#{:done :dropped} (:state live-item)))))
            (bplan/derive-effective-locks! ws (assoc item-facts :worktrees? worktrees?) (:resources live-item))
            (:locks item-facts))))))

(defn- item-exec-dir
  "Execution working directory for in-process conflict avoidance: :worktree when set,
  else :repo (nil for :no-repo items, which use private per-attempt scratch dirs)."
  [{:keys [mode worktree repo]}]
  (when (not= :no-repo mode)
    (or worktree repo)))

(defn- next-since-ms!
  "Return a strictly increasing epoch millisecond timestamp so earlier items in :order
  always sort ahead of later items in the FIFO queue."
  [since-counter]
  (swap! since-counter (fn [prev] (max (u/epoch-ms) (inc prev)))))

(defn- dequeue-waiter!
  "Remove item-id's queue entry while preserving its :since-ms and :by in waiters-atom."
  [waiters-atom id]
  (let [prev (first (swap-vals! waiters-atom
                                (fn [m]
                                  (if (contains? m id)
                                    (assoc-in m [id :entry] nil)
                                    m))))]
    (when-let [e (get-in prev [id :entry])]
      (queue/dequeue! e))))

(defn- dequeue-all-waiters!
  "Remove every active queue entry in waiters-atom while preserving each waiter's :since-ms."
  [waiters-atom]
  (let [prev (first (swap-vals! waiters-atom
                                (fn [m]
                                  (into {} (map (fn [[id w]] [id (assoc w :entry nil)])) m))))]
    (doseq [{:keys [entry]} (vals prev) :when entry]
      (queue/dequeue! entry))))

(defn- drop-waiter!
  "Remove item-id completely from waiters-atom and delete its queue entry if present."
  [waiters-atom id]
  (let [prev (first (swap-vals! waiters-atom dissoc id))]
    (when-let [e (get-in prev [id :entry])]
      (queue/dequeue! e))))

;; ------------------------------------------------------------- lock acquisition & item claiming

(defn- try-acquire-locks!
  "Attempt non-blocking, all-or-nothing lock acquisition for item id. Reuses already-held
  locks (refusing partial holds and self-held locks from other items in this run), updates
  waiters-atom on contention, and returns {:ok :taken :take-id :owner :needed :needed-set}."
  [ws run id item-facts it waiters-atom since-counter agent]
  (let [locks-dir (:locks-dir ws)
        existing-owner (get-in item-facts [:execution :by])
        waiter (get @waiters-atom id)
        ;; Keep the FIFO ticket while other dispatches change the next adapter.
        ;; Only a retained claim must keep its original owner across retries.
        owner (or existing-owner (when (= agent (:agent waiter)) (:by waiter)) (str agent "-" (random-uuid)))
        needed (item-locks-for ws run item-facts it)
        all-locks (lock/list-locks locks-dir)
        ;; Never wait on a lock held by another item in this same run.
        other-owners (into #{} (keep (fn [[other-id other-it]]
                                       (when (not= other-id id)
                                         (get-in other-it [:execution :by]))))
                           (:items run))
        needed-set (set needed)
        self-held (some #(when (and (needed-set (:name %)) (other-owners (:holder %))) %) all-locks)
        _ (policy/check! (nil? self-held)
                         (str "resource " (:name self-held) " is held by " (:item self-held) " in this run"))
        held (into #{} (keep #(when (= owner (:holder %)) (:name %))) all-locks)
        missing (vec (sort (distinct (remove held needed))))
        _ (when (and (seq missing) (some held needed))
            (u/fail! u/exit-error
                     (str id ": session " owner " holds "
                          (str/join ", " (filter held needed)) " but not "
                          (str/join ", " missing)
                          ": release them and resume so no session holds partial locks")))
        fair? (= :fifo (get-in ws [:config :fairness]))
        take-id (when (seq missing) (str (random-uuid)))
        acquire-res
        (if (empty? missing)
          (do
            (drop-waiter! waiters-atom id)
            {:ok true :taken []})
          (let [since-ms (or (:since-ms waiter) (next-since-ms! since-counter))
                me (when fair?
                     (let [prev-e (:entry waiter)]
                       (if (and prev-e
                                (fs/exists? (:path prev-e))
                                (= missing (:resources prev-e)))
                         prev-e
                         (do
                           (when prev-e (queue/dequeue! prev-e))
                           (let [e (queue/enqueue! locks-dir since-ms owner
                                                   {:resources missing
                                                    :workspace (:name ws)
                                                    :item id})]
                             ;; Persist in waiters-atom before attempting lock/take! so cleanup
                             ;; hooks always see this entry on interruption or failure.
                             (swap! waiters-atom assoc id
                                    {:by owner :agent agent :since-ms since-ms :entry e :locks missing
                                     :last-res (:last-res waiter) :last-key (:last-key waiter)})
                             e)))))
                r (lock/take! locks-dir missing
                              {:holder owner :item id :workspace (:name ws)
                               :why (:title it) :take take-id}
                              {:wait false :fair fair? :queue-entry me})]
            (if (:ok r)
              (do
                (swap! waiters-atom dissoc id)
                r)
              (let [k (lock/blocked-key r)]
                (when (not= k (:last-key waiter))
                  (u/warn! (str id ": waiting for " (lock/wait-line r))))
                (swap! waiters-atom assoc id
                       {:by owner :agent agent :since-ms since-ms :entry me :locks missing
                        :last-res r :last-key k})
                r))))]
    (assoc acquire-res :take-id take-id :owner owner :needed needed :needed-set needed-set)))

(defn- claim-and-prepare-item!
  "Create/touch session, claim (:open) or verify (:in-progress), handle narrow resource-edit
  races by rolling back cleanly, set Phase: working, write worker-only Granted:, and record
  :execution :stage :acquired."
  [{:keys [ws] :as ctx} run-atom save-lock id run item-facts
   {:keys [taken take-id owner needed needed-set]}]
  (let [locks-dir (:locks-dir ws)
        execution (:execution item-facts)
        existing-owner (:by execution)
        fresh-owner? (nil? existing-owner)
        wgrants (policy/worker-grants (:grants item-facts))
        created-session? (atom false)
        claim-succeeded? (atom (not fresh-owner?))
        ;; Clear legacy bad test markers before reusing a verified result (keep :sha so
        ;; work! still recognizes this run's own push).
        bad-marker? (and (:ready execution)
                         (#{:failed :malformed} (policy/test-outcome (get-in execution [:ready :summary]))))]
    (try
      (let [cur (files/get-item! ws id)
            _ (policy/check-ready! ws cur)
            _ (case (:state cur)
                :open nil
                :in-progress (policy/check! (= existing-owner (:claimed-by cur)) (str id " claimed elsewhere"))
                (u/fail! u/exit-conflict (str id " is " (name (:state cur)))))
            cur-needed (item-locks-for ws run item-facts cur)]
        (if-not (every? needed-set cur-needed)
          ;; A resource was added to this pending item between reading it and taking locks;
          ;; release what we just took without claiming so the scheduler re-acquires the full set.
          (do
            (when (seq taken)
              (lock/release-taken! locks-dir taken take-id))
            {:status :retry-acquire})
          (let [_ (when fresh-owner?
                    (policy/check! (session/create! owner (get-in ctx [:worker-settings :agent]))
                                   (str "session id already exists: " owner))
                    (reset! created-session? true))
                current-run (bstore/swap-save! run-atom save-lock
                                               (fn [r]
                                                 (cond-> (-> r
                                                             (assoc-in [:items id :execution :by] owner)
                                                             (assoc-in [:items id :locks] needed)
                                                             (bstore/append-item-attempt id {:by owner :started (u/epoch-ms) :outcome :running :kind :setup}))
                                                   bad-marker?
                                                   (-> (assoc-in [:items id :execution :stage] :worker-started)
                                                       (update-in [:items id :execution :ready] dissoc :work-digest)))))
                ;; Shared publication and closure reuse verified work under the
                ;; original owner's locks. Only announce actual worker attempts.
                _ (when (or (:worker-dispatch? ctx) (not (:shared-mr run)))
                    (u/warn! (bstore/describe-run current-run) id owner))
                c (assoc ctx :by owner :args [id] :opts {})
                _ (if (= :open (:state cur))
                    ;; Check questions under the same lock as the claim rename.
                    (let [res (files/with-item-write ws id 5000
                                (fn []
                                  (policy/check-ready! ws (files/get-item! ws id))
                                  (cmd/claim c)))]
                      (when (:exit res) (u/fail! (:exit res) (:text res)))
                      (reset! claim-succeeded? true))
                    (session/touch! owner ws))
                post-claim (files/get-item! ws id)
                post-needed (item-locks-for ws run item-facts post-claim)]
            (if-not (every? needed-set post-needed)
              ;; Narrow race: a resource was added right before cmd/claim moved the item.
              ;; Roll back the fresh claim, locks, session, and speculative attempt cleanly.
              (do
                (when (and (= :open (:state cur)) @claim-succeeded?)
                  (cmd/release c))
                (when (seq taken)
                  (lock/release-taken! locks-dir taken take-id))
                (when @created-session?
                  (try (fsx/delete! (session/session-path owner)) (catch Exception _ nil)))
                (bstore/swap-save! run-atom save-lock
                                   (fn [r]
                                     (-> r
                                         (assoc-in [:items id :execution :by] existing-owner)
                                         (update-in [:items id :history]
                                                    #(if (and (seq %) (= :running (:outcome (peek %))))
                                                       (pop %)
                                                       %)))))
                {:status :retry-acquire})
              (do
                (files/rewrite! ws id {:states #{:in-progress} :verb "set phase working"
                                       :write-wait-ms 5000
                                       :check (fn [current]
                                                (policy/check! (= owner (:claimed-by current))
                                                               (str "lost claim on " id)))
                                       :update #(item/set-field % "Phase" (files/phase-value "working" nil)
                                                                {:after "Claimed"})})
                (let [grants-str (if (seq wgrants) (str/join "," (sort (map name wgrants))) "none")]
                  (when (u/no-value? (:granted (files/get-item! ws id)))
                    (cmd/grant (assoc c :args [id grants-str] :opts {:note (str "agent run --grant " grants-str)}))))
                (let [claimed (bexec/check-owner! ws (-> item-facts
                                                         (assoc-in [:execution :by] owner)
                                                         (assoc :locks needed)))]
                  (policy/check-ready! ws claimed)
                  ;; Reserve the turn on the scheduler thread, before concurrent
                  ;; Git setup can reorder launches. Waiting and rollback cost no turn.
                  (let [pending? (= :pending (get-in @run-atom [:items id :execution :stage]))]
                    (when (or pending? (:turn-step ctx))
                      (bstore/swap-save! run-atom save-lock
                                         (fn [r]
                                           (cond-> r
                                             pending? (assoc-in [:items id :execution :stage] :acquired)
                                             (:turn-step ctx) (update :agent-turn (fnil + 0) (:turn-step ctx)))))))
                  {:status :acquired
                   :owner owner
                   :claimed claimed
                   :locks needed-set
                   :exec-dir (item-exec-dir item-facts)}))))))
      (catch Throwable e
        (when (seq taken)
          (lock/release-taken! locks-dir taken take-id))
        (when @created-session?
          (if @claim-succeeded?
            (session/end! owner)
            (try (fsx/delete! (session/session-path owner)) (catch Exception _ nil))))
        (when-not @claim-succeeded?
          (bstore/swap-save! run-atom save-lock assoc-in [:items id :execution :by] existing-owner))
        (throw e)))))

(defn- try-acquire-and-claim!
  "Non-blocking, lock-decoupled acquisition and claim for one :run-item candidate:
  acquires effective locks (or records waiter without holding slots), rechecks dispatch,
  and claims/prepares the item."
  [{:keys [ws] :as ctx} run-atom save-lock id waiters-atom since-counter]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        existing-owner (get-in item-facts [:execution :by])
        stop-file (bstore/path (:id run) ".stop")
        it (files/get-item! ws id)]
    (policy/check-ready! ws it)
    (case (:state it)
      :open nil
      :in-progress (policy/check! (= existing-owner (:claimed-by it)) (str id " claimed elsewhere"))
      (u/fail! u/exit-conflict (str id " is " (name (:state it)))))
    (let [{:keys [ok taken take-id] :as acq} (try-acquire-locks! ws run id item-facts it waiters-atom since-counter
                                                                 (get-in ctx [:worker-settings :agent]))]
      (cond
        (not ok)
        {:status :waiting}

        (or (bquota/stale-selection? ctx @run-atom) (fs/exists? stop-file))
        (do
          (when (seq taken)
            (lock/release-taken! (:locks-dir ws) taken take-id))
          {:status :stopped})

        :else
        (claim-and-prepare-item! ctx run-atom save-lock id run item-facts acq)))))

;; ------------------------------------------------------------- live pass derivation & failure isolation

(defn derive-all
  "Derive scheduling status for every item in the run from live workspace, audit log, and git state."
  ([ctx ws run resume-opts]
   (derive-all ctx ws run resume-opts #{} {}))
  ([ctx ws run resume-opts active-ids]
   (derive-all ctx ws run resume-opts active-ids {}))
  ([ctx ws run resume-opts active-ids failed-in-pass]
   (let [all-live (files/load-all ws)
         lookup (cmd/lookup ctx ws all-live)
         local (cmd/lookup-fn all-live)
         now (u/now)
         ;; Never probe a working tree while an active worker is mutating it, and do not blame a
         ;; fresh in-place :own-branch item for an interrupted or failed item's dirty checkout.
         active-exec-dirs (into #{} (keep #(item-exec-dir (get-in run [:items %]))) active-ids)
         occupied-own-dirs (into #{}
                                 (keep (fn [[oid it]]
                                         (when (and (= :own-branch (:mode it))
                                                    (nil? (:worktree it))
                                                    (or (policy/interrupted? it)
                                                        (contains? failed-in-pass oid)))
                                           (:repo it))))
                                 (:items run))
         ;; Probe each shared-branch checkout at most once per pass, only when its head item
         ;; is live open/in-progress, not currently active, and needs a git check.
         git-cache (atom {})
         git-for (fn [item-facts live-item]
                   (when (and (not (contains? active-ids (:id item-facts)))
                              (#{:open :in-progress} (:state live-item)))
                     (case (:mode item-facts)
                       :shared-branch
                       (let [repo (:repo item-facts)
                             cursor (get-in run [:shared-branches repo])]
                         (when (and cursor (= (:id item-facts) (policy/shared-branch-head-id (:items run) cursor local)))
                           (if (contains? @git-cache repo)
                             (@git-cache repo)
                             (let [st (bgit/probe-git-state run cursor)]
                               (swap! git-cache assoc repo st)
                               st))))

                       (:review-only :existing-mr)
                       (when (and (not (:reviews item-facts)) (fs/exists? (:worktree item-facts)))
                         (bgit/probe-git-state run {:repo (:worktree item-facts) :branch ""
                                                    :head (:base item-facts)}))

                       :own-branch
                       (let [wt (:worktree item-facts)
                             exec-dir (item-exec-dir item-facts)
                             fresh? (nil? (get-in item-facts [:execution :base-sha]))]
                         (cond
                           (and wt fresh?) nil
                           (contains? active-exec-dirs exec-dir) nil
                           (and (nil? wt) fresh? (contains? occupied-own-dirs exec-dir)) nil
                           :else (bgit/probe-own-branch-git-state run item-facts)))

                       nil)))]
     (reduce (fn [acc id]
               (let [active? (contains? active-ids id)
                     item-facts (get-in run [:items id])
                     live-item (local id)
                     base-unmet (when (and (not active?) live-item)
                                  (vec (deps/unmet-waits live-item lookup)))
                     ;; Guard against files/load-all move races and enforce intra-run
                     ;; completion/publication ordering for prerequisites in this run.
                     unmet (when (and (not active?) live-item)
                             (let [seen (into #{} (map :id) base-unmet)
                                   extra (keep (fn [wid]
                                                 (when (and (not (contains? seen wid))
                                                            (contains? (:items run) wid))
                                                   (let [w-facts (get-in run [:items wid])
                                                         w-live (local wid)
                                                         w-stage (get-in w-facts [:completion :stage])
                                                         finished? (and (not (contains? active-ids wid))
                                                                        (some? w-live)
                                                                        (policy/run-finished-stages w-stage)
                                                                        (not (policy/item-drifted? w-facts w-live)))]
                                                     (when-not finished?
                                                       {:id wid
                                                        :state (or (:state w-live) :in-progress)}))))
                                               (:waits live-item))]
                               (cond->> (into base-unmet extra)
                                 (:shared-mr run)
                                 ;; Dependencies within a combined MR wait for verified commits.
                                 (remove #(let [it (get-in run [:items (:id %)])]
                                            (if (= :awaiting-mr (get-in it [:completion :stage]))
                                              (policy/staged-work-valid? it (local (:id %)))
                                              (some? (get-in it [:publication :mr :ref]))))))))
                     clear-base? (and (not active?) (#{:open :in-progress} (:state live-item))
                                      (reconcile/clear-retry-base? item-facts))
                     git-state (when-not active?
                                 (git-for (if clear-base?
                                            (policy/retry-facts item-facts live-item true)
                                            item-facts) live-item))
                     audit-state (when-not active? (reconcile/probe-audit-state ws item-facts))
                     ;; Keep the snapshot for diagnostics even when an execution error
                     ;; overrides the scheduling decision. Never probe Git or the log twice.
                     input {:item-facts item-facts :items (:items run)
                            :follow-up-blocker (when live-item (policy/follow-up-blocker ws live-item))
                            :shared-branches (:shared-branches run)
                            :live-item live-item :live-items local :unmet-waits unmet :now now
                            :clear-base? clear-base? :git-state git-state :audit-state audit-state
                            :resume-opts resume-opts :active? active?}
                     d (policy/derive-item-status input)]
                 (assoc acc id (assoc d :live-item live-item :input input))))
             {} (:order run)))))

(defn- rederive-pending-locks!
  "On resume, re-derive and validate effective :locks from live item :resources for every
  item still in :execution :stage :pending (preserving planned :mode, :checkout and :worktrees)."
  [ws run]
  (let [live-by-id (cmd/lookup-fn (files/load-all ws))
        worktrees? (boolean (:worktrees run))]
    (reduce (fn [r id]
              (let [item-facts (get-in r [:items id])
                    live-it (live-by-id id)]
                (if (and (= :pending (get-in item-facts [:execution :stage]))
                         (not (policy/run-finished-stages (get-in item-facts [:completion :stage])))
                         live-it
                         (not (#{:done :dropped} (:state live-it))))
                  (assoc-in r [:items id :locks]
                            (bplan/derive-effective-locks! ws
                                                           (assoc item-facts :worktrees? worktrees?)
                                                           (:resources live-it)))
                  r)))
            run
            (:order run))))

(defn- failed-retained-locks
  "Locks currently held by items in this run whose derived status is :failed."
  [ws run derived]
  (let [failed-owners (into #{}
                            (keep (fn [[oid d]]
                                    (when (= :failed (:status d))
                                      (get-in run [:items oid :execution :by]))))
                            derived)]
    (if (seq failed-owners)
      (into #{} (keep #(when (failed-owners (:holder %)) (:name %)))
            (lock/list-locks (:locks-dir ws)))
      #{})))

(defn- failed-retained-dirs
  "Execution working directories retained by :failed items in this run:
  - A failed :shared-branch item retains its checkout only when it holds locks or is the
    branch's cursor head (never when a trailing unstarted item failed before its turn).
  - A failed in-place :own-branch item retains its checkout only when it still holds locks
    or its own branch is currently checked out dirty (clean failures release all locks and
    never block another item's --recover-worktree on the same checkout)."
  [ws run derived live-map]
  (let [locks-by-holder (group-by :holder (lock/list-locks (:locks-dir ws)))]
    (into #{}
          (keep (fn [[oid d]]
                  (when (= :failed (:status d))
                    (let [it (get-in run [:items oid])
                          dir (item-exec-dir it)
                          by (get-in it [:execution :by])]
                      (when (and dir
                                 (or (and (= :shared-branch (:mode it))
                                          (or (seq (get locks-by-holder by))
                                              (= oid (policy/shared-branch-head-id
                                                      (:items run)
                                                      (get-in run [:shared-branches (:repo it)])
                                                      live-map))))
                                     (and (= :own-branch (:mode it))
                                          (nil? (:worktree it))
                                          (or (seq (get locks-by-holder by))
                                              (let [cur-branch (try (bgit/git (:repo it) "branch" "--show-current")
                                                                    (catch Exception _ nil))]
                                                (and (= (:branch it) cur-branch)
                                                     (not (bgit/checkout-clean? (:workspace run) (:repo it)))))))))
                        dir)))))
          derived)))

(defn- alternatives [run id admission]
  ;; A reset can make an agent eligible for later work. Never cycle the same
  ;; item back to an agent that already exhausted quota in this invocation.
  (let [tried (into #{} (keep #(when (= id (:item %)) (:agent %))) (:quota-failures run))]
    (filterv (complement tried) (:pool admission))))

(defn- overlay-failed-in-pass
  "Keep execution errors terminal unless ordinary reconciliation allows a
  quota retry without consent and an untried agent is available."
  [run derived failed-in-pass admission]
  (reduce-kv
   (fn [acc id {:keys [exit]}]
     (let [it (get-in run [:items id])
           d (derived id)]
       (if (and (= :quota-exhausted (get-in (peek (:history it)) [:provider-error :category]))
                (policy/interrupted? it)
                (= :runnable (:status d)) (= :run-item (:action d))
                (not (:recover? d)) (not (:side-effect-retry? d))
                (seq (alternatives run id admission)))
         acc
         (update acc id assoc :status :failed :reason :execution-failed :exit exit))))
   derived failed-in-pass))

(defn- apply-failure-isolation!
  "Apply per-mode lock isolation after an item fails:
  - Live reviews release their server even during completion. Other items
    already in :completion :stage :completing keep their locks so resume's
    execute-finish-completing! can finish closing/blocking without losing lock ownership.
  - :no-repo keeps its :in-progress claim and releases ALL locks so independent items continue.
  - :own-branch (in-place) releases ALL locks when its working tree is clean, or retains ALL
    locks when dirty so the checkout is paused without leaving partial locks on resume.
  - :shared-branch keeps claim and ALL locks (pausing that checkout's cursor)."
  [ctx run item-facts]
  (let [mode (:mode item-facts)
        by (get-in item-facts [:execution :by])
        completing? (= :completing (get-in item-facts [:completion :stage]))
        release-all? (and (or (:live-tests? item-facts) (not completing?))
                          (or (#{:no-repo :review-only :existing-mr} mode)
                              (and (= :own-branch mode)
                                   (or (some? (:worktree item-facts))
                                       (bgit/checkout-clean? (:workspace run) (:repo item-facts))))))]
    (when (and release-all? by)
      (try
        (cmd/lock-release (assoc ctx :by by :args [] :opts {:all true}))
        (catch Exception _ nil)))))

(defn- record-item-failure!
  "Apply failure isolation and append/close the failed attempt in checkpoint history.
  Returns the failure record for failed-in-pass."
  ([ctx run-atom save-lock id ^Throwable e]
   (record-item-failure! ctx run-atom save-lock id e :check))
  ([ctx run-atom save-lock id ^Throwable e fallback-kind]
   (let [saved @run-atom
         item-facts (get-in saved [:items id])
         reason (reconcile/safe-failure-reason e item-facts)
         error (::pubdiag/error (ex-data e))
         now (u/epoch-ms)
         fields (cond-> {:outcome :failed :ended now :failure reason}
                  (::policy/inconclusive (ex-data e))
                  (assoc :assessment {:verdict "INCONCLUSIVE" :complete false :certain false})
                  error (assoc :publication-error error))]
     (apply-failure-isolation! ctx saved item-facts)
     (bstore/swap-save! run-atom save-lock
                        (fn [r]
                          (let [attempts (get-in r [:items id :history])]
                            (if (= :running (:outcome (peek attempts)))
                              (bstore/update-item-attempt r id fields)
                              (bstore/append-item-attempt r id
                                                          (assoc fields :by (get-in item-facts [:execution :by])
                                                                 :started now :kind fallback-kind))))))
     {:item-id id
      :exception e
      :reason reason
      :exit (or (u/exit-code e) u/exit-error)})))

(defn- apply-completion
  [[active failed-in-pass] {:keys [item-id err]}]
  [(dissoc active item-id)
   (if err (assoc failed-in-pass item-id err) failed-in-pass)])

(defn- drain-completions!
  "Non-blocking drain of all finished worker outcomes currently in completion-q."
  [^LinkedBlockingQueue completion-q active failed-in-pass]
  (loop [state [active failed-in-pass]]
    (if-let [done (.poll completion-q)]
      (recur (apply-completion state done))
      state)))

(defn- undo-setup!
  "A sibling exhausted quota during setup. Return a fresh claim to the queue,
  retaining any prepared branch facts. A retry keeps its existing claim and
  recovery obligations. Neither case counts as a worker attempt."
  [ctx run-atom save-lock {:keys [id execution]} owner]
  (let [run @run-atom
        fresh? (and (= :pending (:stage execution)) (nil? (:by execution)))]
    (if fresh?
      (do
        (cmd/release (assoc ctx :by owner :args [id] :opts {}))
        (session/end! owner)
        (bstore/cleanup-scratch-dir! (:id run) id))
      (apply-failure-isolation! ctx run (get-in run [:items id])))
    (bstore/swap-save! run-atom save-lock
                       (fn [r]
                         (cond-> (update-in r [:items id :history] pop)
                           ;; Subtract only this reservation. Siblings may have reserved later turns.
                           (:turn-step ctx) (update :agent-turn - (:turn-step ctx))
                           fresh? (update-in [:items id :execution] assoc :stage :pending :by nil))))))

(defn- launch-worker!
  "Launch the worker/verify/publish/complete pipeline for an already-acquired item on a
  background thread. Always pushes its outcome onto completion-q and cancels @current-watch
  in finally so the scheduler wakes immediately without waiting for safety-wake-ms."
  [ctx run-atom save-lock completion-q current-watch {:keys [id] :as it} owner claimed recover? retry-ctx]
  (future
    (let [outcome (atom {:item-id id :err nil})]
      (try
        (try
          (bexec/run-acquired-item! ctx run-atom save-lock id owner claimed recover? retry-ctx)
          (catch clojure.lang.ExceptionInfo e
            (if (::bexec/dispatch-paused (ex-data e))
              (do (undo-setup! ctx run-atom save-lock it owner)
                  ;; A canceled setup never consumed the earlier failure.
                  (swap! outcome assoc :err (:previous-failure ctx)))
              (throw e))))
        (catch Throwable e
          (reset! outcome {:item-id id
                           :err (record-item-failure! ctx run-atom save-lock id e)}))
        (finally
          (.put ^LinkedBlockingQueue completion-q @outcome)
          (watch/cancel! @current-watch))))))

;; ------------------------------------------------------------- terminal run finalization

(defn- warn-preserved-worktree!
  "Remind the user where an item's worktree remains on disk unless msg already mentions it."
  [saved item-id msg]
  (let [wt (get-in saved [:items item-id :worktree])]
    (when (and wt (fs/exists? wt) (not (str/includes? (str msg) wt)))
      (u/warn! (str item-id ": worktree preserved at " wt)))))

(defn- finalize-failed-run!
  "Record failed-run history and checkpoint status, warn about secondary failures and
  preserved worktrees, and fail with the primary error and exit code."
  [ctx run-atom save-lock derived failed-in-pass exit]
  (let [run @run-atom
        failed-ids (vec (filter #(= :failed (:status (get derived %))) (:order run)))
        derived-only-ids (vec (remove #(contains? failed-in-pass %) failed-ids))
        {:keys [requirements instructions command]} (reconcile/recovery-summary ctx run derived failed-in-pass)]
    (when (seq derived-only-ids)
      (let [now (u/epoch-ms)]
        (bstore/swap-save! run-atom save-lock
                           (fn [r]
                             (reduce (fn [acc fid]
                                       (let [ob (first (:obligations (get derived fid)))
                                             by (get-in acc [:items fid :execution :by])]
                                         ;; A blocked resume is a check, never another post.
                                         (bstore/append-item-attempt
                                          acc fid
                                          (cond-> {:by by :started now :ended now :outcome :failed
                                                   :kind :check :failure (reconcile/safe-obligation-reason ob)}
                                            (= :uncertain-ticket-note (:type ob))
                                            (assoc :publication-error (::pubdiag/error (pubdiag/data :unconfirmed-note)))))))
                                     r derived-only-ids)))))
    ;; Keep detailed diagnostics (including audit metadata and file names) on stderr.
    ;; Each attempt keeps safe facts. The run summary names only the primary error.
    (let [first-id (first failed-ids)
          failure-message (fn [fid]
                            (if-let [e (:exception (failed-in-pass fid))]
                              (or (::policy/failure (ex-data e)) (ex-message e))
                              (get-in derived [fid :obligations 0 :message])))
          {:keys [exception reason]} (failed-in-pass first-id)
          worker-reason (::policy/failure (ex-data exception))
          hint (str "After review, run " command)
          safe (str first-id ": " (or reason (reconcile/safe-obligation-reason
                                              (get-in derived [first-id :obligations 0])))
                    (when worker-reason (str ". " hint)))]
      (reports/finalize! ctx run-atom save-lock
                         #(-> % (assoc :status :failed :failure safe) (dissoc :pid)))
      (when (:shared-mr run)
        (u/warn! (bstore/describe-run @run-atom)))
      ;; The failed checkpoint is durable and save-lock is free. Only this
      ;; invocation's worker failures count, including parallel siblings.
      ;; Rechecking a saved blocker on resume must never replay the hook.
      (doseq [fid failed-ids
              :let [blocker (::bexec/blocker (ex-data (get-in failed-in-pass [fid :exception])))]
              :when (= "needs a decision" blocker)]
        (hooks/invoke! (:user-config ctx) :attention-cmd
                       {:event "attention" :workspace (get-in ctx [:ws :name])
                        :run (:id run) :item fid :reason blocker
                        :inspect (str "taskdock agent report " (:id run))}))
      (doseq [fid (:order run)
              :let [r (requirements fid)]
              :when r]
        (let [msg (when (= :failed (:status (derived fid))) (failure-message fid))
              details (distinct (remove #{msg} (map :message (:obligations r))))]
          (when (and msg (not= fid first-id))
            (u/warn! (str fid ": " msg)))
          (doseq [detail details]
            (u/warn! (str fid ": " detail)))
          (when-let [paths (seq (some :dirty-paths (:obligations r)))]
            (bgit/warn-paths! (str fid " uncommitted changes") (map second paths)))
          (warn-preserved-worktree! run fid (str/join " " (cons msg details)))))
      (doseq [line instructions] (u/warn! line))
      (u/fail! exit (if worker-reason
                      safe
                      (str first-id ": " (failure-message first-id) "\n" hint))))))

(defn- finalize-run!
  "Record terminal run status (:done, :paused, :waiting or :failed) once no active workers
  and no runnable items remain."
  [ctx run-atom save-lock id derived failed-in-pass stop-requested?]
  (bgit/remove-empty-run-worktree-dir! (:worktree-dir @run-atom) id)
  (bstore/remove-empty-run-scratch-dir! id)
  (let [run @run-atom
        {:keys [status exit]} (policy/derive-terminal-status (:order run) derived stop-requested?)]
    (case status
      (:done :paused)
      (let [final (reports/finalize! ctx run-atom save-lock
                                     #(-> % (assoc :status status) (dissoc :pid :failure)))]
        {:text (bstore/describe-run final) :data (bstore/run-summary final)})

      :waiting
      (let [final (reports/finalize! ctx run-atom save-lock
                                     #(-> % (assoc :status :waiting) (dissoc :pid :failure)))]
        (doseq [item-id (:order final)
                :let [d (get derived item-id)]
                :when (and (= :waiting (:status d)) (:detail d))]
          (u/warn! (:detail d)))
        {:text (bstore/describe-run final) :data (bstore/run-summary final) :exit exit})

      :failed
      (finalize-failed-run! ctx run-atom save-lock derived failed-in-pass exit))))

(defn- resume-blocked?
  "Check the entire first pass before dispatching workers or applying reconciliation.
  An in-place sibling waiting for the current branch's recovery must not block that recovery."
  [derived]
  (let [recovering (into #{} (keep #(when (:recover? %) (item-exec-dir (get-in % [:input :item-facts]))))
                         (vals derived))]
    (some (fn [{:keys [status reason input]}]
            (when (= :failed status)
              (let [{:keys [items item-facts shared-branches live-items git-state]} input
                    cursor (get shared-branches (:repo item-facts))]
                (cond
                  ;; A trailing item's claim cannot stall a healthy shared branch head.
                  cursor (policy/shared-branch-paused? items cursor derived live-items)
                  (and (= :dirty-worktree reason) (:other-branch-dirty? git-state))
                  (not (contains? recovering (item-exec-dir item-facts)))
                  :else true))))
          (vals derived))))

;; ------------------------------------------------------------- scheduler pass & main loop

(defn check-resume-item!
  "Check saved grants and publication targets against the live workspace before recovery."
  [ws run {:keys [id grants ticket-note-target] :as it}]
  (bplan/check-item-grants! ws it (:no-mr run))
  (when (contains? grants :open-mr)
    (bplan/parse-git-host-config! (get-in ws [:config :git-host])))
  (when (policy/post-mr-ticket-note? grants)
    (let [tcfg (get-in ws [:config :tickets])]
      (bplan/check-ticket-tracker! (:ticket-tracker run) tcfg)
      (bplan/check-planned-ticket-target! tcfg id ticket-note-target))))

(defn- validate-run-for-execute!
  "Validate loaded checkpoint, worker settings, resume flags, live workspace gates,
  :git-host config (when any active item opens an MR), and shared-branch push policies.
  Returns {:parallel n :resume-opts ... :agent-settings ... :refreshed run}."
  [ctx ws loaded]
  (policy/check! (not= :done (:status loaded)) "run already complete")
  (policy/check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
  (let [parallel (or (:parallel loaded) 1)
        _ (policy/check! (and (integer? parallel) (<= 1 parallel 20))
                         "--parallel must be an integer from 1 to 20")
        {:keys [agent reasoning]} (:opts ctx)
        ;; Provider-specific effort levels need not transfer to another CLI.
        effort (or reasoning (when (or (nil? agent) (= agent (:agent loaded)))
                               (:reasoning loaded)))
        _ (when agent (worker/validate! {:agent agent :reasoning effort}))
        limits (bplan/validate-limits! (map str/trim (str/split (:agent loaded) #",")) (:agent-limits loaded {}))
        settings (assoc (bplan/agent-settings! (or agent (:agent loaded)) (:agent-strategy loaded) effort (:quota-reserve loaded))
                        :agent-limits limits)
        _ (when agent (worker/check-available! agent))
        resume-opts (reconcile/parse-resume-opts! ws loaded (:opts ctx))
        _ (when (#{:review-only :existing-mr} (:strategy loaded))
            (policy/check! (empty? (:accept-commit resume-opts)) "cannot accept commits for reviews")
            (doseq [id (:retry-item resume-opts)]
              (policy/check! (not (policy/ready-verified? (get-in loaded [:items id])))
                             "cannot discard a verified review")))
        _ (when (:shared-mr loaded)
            (policy/check! (empty? (:skip-item resume-opts)) "cannot skip items in a shared MR run")
            (doseq [id (:retry-item resume-opts)]
              (policy/check! (= :pending (get-in loaded [:items id :completion :stage]))
                             (str id ": cannot retry completed shared MR work"))))
        live-before (cmd/lookup-fn (files/load-all ws))
        active-for-run? (fn [[item-id it]]
                          (let [finished? (and (policy/run-finished-stages (get-in it [:completion :stage]))
                                               (not (policy/item-drifted? it (live-before item-id))))
                                retrying? (contains? (:retry-item resume-opts) item-id)
                                skipping? (contains? (:skip-item resume-opts) item-id)]
                            (and (not skipping?) (or (not finished?) retrying?))))
        active-items (filter active-for-run? (:items loaded))
        needs-worker? (some (fn [[id it]]
                              (and (not (get-in resume-opts [:accept-commit id]))
                                   (or (contains? (:retry-item resume-opts) id)
                                       (not (policy/ready-verified? it)))))
                            active-items)]
    (when (and needs-worker? (:skills-dir loaded))
      (skills/validate-roots! ws (:pool settings) loaded)
      (skills/check! loaded))
    ;; New pools were checked during planning. A resume that only publishes
    ;; verified work or accepts reviewed commits needs no installed pool.
    (when (and needs-worker? (next (:pool settings)) (not= :new (:status loaded)))
      (doseq [member (:pool settings)] (worker/check-available! member)))
    (doseq [[_ it] active-items]
      (check-resume-item! ws loaded it))
    (bplan/check-shared-branch-push-policy! (:items loaded) (:shared-branches loaded))
    (bgit/check-shared-branch-push-collisions! (:shared-branches loaded))
    {:parallel parallel
     :resume-opts resume-opts
     :agent-settings settings
     :refreshed (rederive-pending-locks! ws loaded)}))

(defn- prune-waiters!
  "Drop waiters that are no longer runnable or paused on a shared branch, and dequeue
  waiters when at worker capacity or conflicting with active/failed items."
  [ws run derived live-map waiters-atom active parallel init-locks init-dirs]
  (doseq [[wid _] @waiters-atom
          :let [d (get derived wid)
                it (get-in run [:items wid])
                cursor (when (= :shared-branch (:mode it))
                         (get-in run [:shared-branches (:repo it)]))]]
    (cond
      (or (not= :runnable (:status d))
          (not= :run-item (:action d))
          (and cursor (policy/shared-branch-paused? (:items run) cursor derived live-map)))
      (drop-waiter! waiters-atom wid)

      (or (>= (count active) parallel)
          (some init-locks (try (item-locks-for ws run it (:live-item d))
                                (catch Exception _ (:locks it))))
          (contains? init-dirs (item-exec-dir it)))
      (dequeue-waiter! waiters-atom wid))))

(defn- run-reconcile-action!
  "Execute one non-:run-item reconciliation action synchronously on the scheduler thread."
  [ctx run-atom save-lock action item-id live-item d]
  (case action
    :skip-item (reconcile/execute-skip-item! ctx run-atom save-lock item-id live-item)
    :reconcile-external-finish (reconcile/execute-reconcile-external! ctx run-atom save-lock item-id live-item)
    :reconcile-blocked-finished (reconcile/execute-reconcile-blocked-finished! ctx run-atom save-lock item-id live-item)
    :reconcile-opening (reconcile/execute-reconcile-opening! ctx run-atom save-lock item-id live-item (:retry? d))
    :reconcile-note-posting (reconcile/execute-reconcile-note-posting! run-atom save-lock item-id live-item)
    :finish-verified-closed (reconcile/execute-finish-verified-closed! ctx run-atom save-lock item-id live-item)
    :finish-completing (reconcile/execute-finish-completing! ctx run-atom save-lock item-id live-item)))

(defn- availability! [ctx run active]
  (bquota/admission! (:quota-cache ctx)
                     (assoc (:agent-settings ctx) :busy (frequencies (keep :agent (vals active))))
                     (:quota-failures run)))

(defn- dispatch-quota [rows]
  ;; Keep only normalized observations from admission. Never persist probe
  ;; diagnostics, account identifiers or the scheduler's live cache.
  (when (seq rows)
    (mapv (fn [row]
            (assoc (select-keys row [:provider :pool :observed-at :status :remaining-percent])
                   :windows (mapv #(select-keys % [:window :remaining-percent :resets-at])
                                  (:windows row))))
          rows)))

(defn- dispatch-context [ctx run it admission turn]
  ;; Publication-only recovery needs neither quota nor worker scratch access.
  (let [{:keys [pool reasoning]} (:agent-settings ctx)
        {:keys [agent turn-step]} (if admission
                                    (bplan/assignment pool admission turn)
                                    {:agent (first pool)})]
    (when admission (bplan/validate-scratch! agent [it]))
    (assoc ctx :worker-settings (cond-> {:agent agent :reasoning reasoning}
                                  admission (assoc :quota (dispatch-quota (get-in @(:quota-cache ctx) [:rows agent]))))
           :worker-dispatch? (some? admission) :quota-failures (:quota-failures run)
           :turn-step turn-step)))

(defn- save-pause! [run-atom save-lock snapshot item-id admission]
  (let [{:keys [quota-failures quota-reserve quota-pause]} snapshot
        pause (when (empty? (:pool admission))
                (cond-> (if (and (seq quota-failures) (:single-agent? admission))
                          (select-keys (peek quota-failures) [:agent :item])
                          {:item item-id
                           :reason (if (pos? (or quota-reserve 0))
                                     (str "no agent with verified quota above " quota-reserve "% reserve")
                                     "all agents exhausted their quota")})
                  (:reset-at admission) (assoc :reset-at (:reset-at admission))))]
    (when (not= pause quota-pause)
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (cond
                             (not= quota-failures (:quota-failures r)) r
                             pause (assoc r :quota-pause pause)
                             :else (dissoc r :quota-pause))))
      (when pause (u/warn! (bstore/describe-quota-pause (:id snapshot) pause))))
    (assoc snapshot :quota-pause pause)))

(defn- scan-and-dispatch-pass!
  "Scan :order to run reconciliation actions and launch up to parallel workers without
  overlapping locks or execution directories."
  [{:keys [ws] :as ctx}
   {:keys [run-atom save-lock completion-q current-watch active-atom waiters-atom since-counter parallel]}
   run derived live-map resume-opts active failed-in-pass init-locks init-dirs]
  (loop [[item-id & more] (:order run)
         ro resume-opts
         act active
         fip failed-in-pass
         al init-locks
         ad init-dirs
         prog? false]
    (reset! active-atom act)
    (if (nil? item-id)
      {:resume-opts ro :active act :failed-in-pass fip
       :active-locks al :active-dirs ad :progressed? prog? :stopped? false}
      (let [d (get derived item-id)
            it (get-in run [:items item-id])
            cursor (when (= :shared-branch (:mode it))
                     (get-in run [:shared-branches (:repo it)]))
            eligible? (and (= :runnable (:status d))
                           (or (nil? cursor)
                               (not (policy/shared-branch-paused? (:items run) cursor derived live-map))))]
        (if-not eligible?
          (recur more ro act fip al ad prog?)
          (let [{:keys [action recover? side-effect-retry? audit-entries live-item]} d
                locks (try (item-locks-for ws run it live-item)
                           (catch Exception _ (:locks it)))
                exec-dir (item-exec-dir it)
                conflicts? (or (boolean (some al locks))
                               (and exec-dir (contains? ad exec-dir)))]
            (cond
              (= :retry-item action)
              (let [ro' (update ro :retry-item disj item-id)
                    err (try
                          (reconcile/apply-retry-reset! run-atom save-lock item-id live-item)
                          nil
                          (catch Throwable e
                            (record-item-failure! ctx run-atom save-lock item-id e)))]
                {:resume-opts ro' :active act
                 :failed-in-pass (if err (assoc fip item-id err) fip)
                 :active-locks al :active-dirs ad :progressed? true :stopped? false})

              (not= :run-item action)
              (if conflicts?
                (recur more ro act fip al ad prog?)
                (let [ro' (case action
                            :skip-item (update ro :skip-item disj item-id)
                            (:reconcile-opening :reconcile-note-posting) (update ro :retry-item disj item-id)
                            ro)
                      err (try
                            (run-reconcile-action! ctx run-atom save-lock action item-id live-item d)
                            nil
                            (catch Throwable e
                              (let [fk (case action
                                         (:reconcile-opening :reconcile-note-posting) :publication
                                         :finish-completing :completion
                                         :finish-verified-closed (let [cursor (when (= :shared-branch (:mode it))
                                                                                (get-in run [:shared-branches (:repo it)]))]
                                                                   (policy/recovery-kind it cursor))
                                         :check)]
                                (record-item-failure! ctx run-atom save-lock item-id e fk))))]
                  {:resume-opts ro' :active act
                   :failed-in-pass (if err (assoc fip item-id err) fip)
                   :active-locks al :active-dirs ad :progressed? true :stopped? false}))

              ;; :run-item: skip if no free worker slot or conflicts with active/failed items.
              (or (>= (count act) parallel) conflicts?
                  (and (:quota-pause run) (not (policy/ready-verified? it))
                       (not (get-in ro [:accept-commit item-id]))))
              (recur more ro act fip al ad prog?)

              :else
              (let [accept-sha (get-in ro [:accept-commit item-id])
                    worker? (not (or accept-sha (policy/ready-verified? it)))
                    res (try
                          (let [admission (when worker? (availability! ctx run act))
                                eligible (when worker? (alternatives run item-id admission))
                                available (when worker? (bplan/with-capacity (assoc admission :pool eligible)))]
                            (cond
                              (and worker? (empty? (:pool admission)))
                              (do (save-pause! run-atom save-lock run item-id admission)
                                  {:status :stopped})

                              ;; A probe may have changed since derivation.
                              (and worker? (empty? eligible))
                              {:status :retry-acquire}

                              ;; Saturation ends on completion. Keep scanning for items
                              ;; with other failover options or publication-only work.
                              (and worker? (empty? (:pool available)))
                              {:status :at-capacity}

                              :else
                              (let [dispatch (dispatch-context ctx run it available (get @run-atom :agent-turn 0))]
                                (assoc (try-acquire-and-claim! dispatch run-atom save-lock item-id waiters-atom since-counter)
                                       :dispatch dispatch))))
                          (catch Throwable e
                            {:status :failed
                             :err (record-item-failure! ctx run-atom save-lock item-id e)}))]
                (case (:status res)
                  :stopped
                  {:resume-opts ro :active act :failed-in-pass fip
                   :active-locks al :active-dirs ad :progressed? true :stopped? true}

                  :retry-acquire
                  ;; Resources changed mid-acquire; loop immediately to re-derive full lock set.
                  {:resume-opts ro :active act :failed-in-pass fip
                   :active-locks al :active-dirs ad :progressed? true :stopped? false}

                  :at-capacity
                  (do
                    (when (contains? @waiters-atom item-id)
                      (dequeue-waiter! waiters-atom item-id)
                      (swap! waiters-atom update item-id dissoc :last-res))
                    (recur more ro act fip al ad prog?))

                  :waiting
                  ;; External lock contention: 0 locks, 0 slots consumed — keep scanning :order!
                  (recur more ro act fip al ad prog?)

                  :failed
                  {:resume-opts ro :active act :failed-in-pass (assoc fip item-id (:err res))
                   :active-locks al :active-dirs ad :progressed? true :stopped? false}

                  :acquired
                  (let [ro' (-> ro
                                (update :recover-worktree disj item-id)
                                (update :retry-item disj item-id))
                        fut (launch-worker! (assoc (:dispatch res) :previous-failure (fip item-id))
                                            run-atom save-lock completion-q current-watch
                                            it (:owner res) (:claimed res) recover?
                                            {:accept-sha accept-sha
                                             :side-effect-retry? side-effect-retry?
                                             :audit-entries audit-entries})
                        act' (assoc act item-id {:future fut
                                                 :agent (when worker?
                                                          (get-in res [:dispatch :worker-settings :agent]))
                                                 :locks (:locks res)
                                                 :exec-dir (:exec-dir res)
                                                 :by (:owner res)})
                        al' (into al (:locks res))
                        ad' (cond-> ad (:exec-dir res) (conj (:exec-dir res)))]
                    (recur more ro' act' (dissoc fip item-id) al' ad' true)))))))))))

(defn- dequeue-conflicting-waiters!
  "Apply slot-aware FIFO dequeuing after a dispatch pass so external sessions are never
  blocked behind a runner at capacity, stopped, or holding conflicting locks/dirs.
  Returns the vector of waiters eligible to sleep on external locks."
  [run waiters-atom active parallel active-locks active-dirs stopped?]
  (cond
    stopped?
    (do (dequeue-all-waiters! waiters-atom)
        (reset! waiters-atom {})
        nil)

    (>= (count active) parallel)
    (do (dequeue-all-waiters! waiters-atom)
        nil)

    :else
    (do
      (doseq [[wid w] @waiters-atom
              :let [it (get-in run [:items wid])]]
        (when (or (some active-locks (:locks w))
                  (contains? active-dirs (item-exec-dir it)))
          (dequeue-waiter! waiters-atom wid)))
      (vec (keep (fn [[wid w]]
                   (let [it (get-in run [:items wid])]
                     (when (and (:last-res w)
                                (not (some active-locks (:locks w)))
                                (not (contains? active-dirs (item-exec-dir it))))
                       (assoc w :item wid))))
                 @waiters-atom)))))

(defn- record-lock-waits! [run-atom save-lock sleeping-waiters]
  ;; FIFO age survives a full worker pool. Only count time actually waiting
  ;; for locks, and never write queue entries or holder details to the run.
  (let [previous (:lock-waits @run-atom)
        now (u/epoch-ms)
        waits (into {} (map (fn [{:keys [item]}] [item (get previous item now)])) sleeping-waiters)]
    (when (not= (or previous {}) waits)
      (bstore/swap-save! run-atom save-lock assoc :lock-waits waits))))

(defn- sleep-for-lock-change!
  "Block on one shared cancellable file watcher until a waited lock clears, a worker finishes,
  or a .stop file arrives. Lazily verifies watcher availability only on real lock contention."
  [locks-dir qdir fair? stop-file ^LinkedBlockingQueue completion-q current-watch sleeping-waiters]
  (watch/check-available!)
  (fsx/ensure-dir! locks-dir)
  (when fair? (fsx/ensure-dir! qdir))
  (let [h (watch/cancel-handle)
        watch-dirs (if fair? [locks-dir qdir (bstore/folder)] [locks-dir (bstore/folder)])]
    (reset! current-watch h)
    (try
      (when (and (.isEmpty completion-q) (not (fs/exists? stop-file)))
        (watch/wait-for-change!
         watch-dirs nil
         (fn []
           (or (fs/exists? stop-file)
               (not (.isEmpty completion-q))
               (some (fn [{:keys [last-res]}]
                       (lock/unblocked? locks-dir last-res))
                     sleeping-waiters)))
         h))
      (finally
        (reset! current-watch nil)))))

(defn- drain-active-on-error!
  "Wait for all background worker futures before releasing <run-id>.lock, clean up empty run
  folders, and ensure a :running checkpoint is marked :failed on unexpected scheduler errors."
  [ctx id run-atom save-lock ^LinkedBlockingQueue completion-q active-atom waiters-atom ^Throwable e]
  (dequeue-all-waiters! waiters-atom)
  (loop []
    (let [[act _] (drain-completions! completion-q @active-atom {})]
      (reset! active-atom act)
      (when (seq act)
        (try
          (let [done (.take completion-q)
                [act' _] (apply-completion [act {}] done)]
            (reset! active-atom act'))
          (catch InterruptedException _
            (doseq [{:keys [future]} (vals act)]
              (try @future (catch Throwable _ nil)))
            (reset! active-atom {})))
        (recur))))
  (bgit/remove-empty-run-worktree-dir! (:worktree-dir @run-atom) id)
  (bstore/remove-empty-run-scratch-dir! id)
  (when (= :running (:status @run-atom))
    (try
      (let [reason (or (::policy/safe-reason (ex-data e))
                       (when (u/exit-code e) (ex-message e))
                       "scheduler error")]
        (reports/finalize! ctx run-atom save-lock
                           #(-> % (assoc :status :failed :failure reason) (dissoc :pid))))
      (catch Throwable _ nil))))

(defn execute!
  "Acquire exclusive run lock for id and drive the DAG scheduler until all items finish,
  pause, wait, or fail."
  [ctx id]
  ;; An OS lock also releases on a crash. Re-read inside it so concurrent resumes
  ;; cannot replay a stale checkpoint with the same claim owner.
  (fsx/ensure-dir! (bstore/folder))
  (with-open [_ (bstore/acquire-run-lock! id)]
    (let [ctx (assoc ctx :args [id])
          ws (:ws ctx)
          loaded (bstore/load-run ctx)
          {:keys [parallel resume-opts refreshed agent-settings]} (validate-run-for-execute! ctx ws loaded)
          ctx (assoc ctx :agent-settings agent-settings :quota-cache (atom nil))
          stop-file (bstore/path id ".stop")
          _ (fsx/delete! stop-file)
          locks-dir (:locks-dir ws)
          qdir (queue/queue-dir locks-dir)
          fair? (= :fifo (get-in ws [:config :fairness]))
          save-lock (Object.)
          run-atom (atom (bstore/save! (-> refreshed
                                           bstore/interrupt-running-attempts
                                           ;; Only a new exhaustion on this invocation stops dispatch.
                                           (dissoc :failure :lock-waits :quota-pause :quota-failures :review-report)
                                           (assoc :status :running :pid (u/pid)))))
          completion-q (LinkedBlockingQueue.)
          active-atom (atom {})
          current-watch (atom nil)
          waiters-atom (atom {})
          since-counter (atom 0)
          rt {:run-atom run-atom :save-lock save-lock :completion-q completion-q
              :current-watch current-watch :active-atom active-atom
              :waiters-atom waiters-atom :since-counter since-counter :parallel parallel}
          ;; Clean up any remaining runner queue entries on Ctrl-C / SIGTERM.
          hook (Thread. ^Runnable (fn [] (dequeue-all-waiters! waiters-atom)))]
      (.addShutdownHook (Runtime/getRuntime) hook)
      (try
        (bgit/warn-resume-targets! refreshed resume-opts)
        (follow-ups/recover! ws run-atom save-lock)
        ;; A resume after verification bypasses publish-shared-mr!, including
        ;; when the first action is recovery of an interrupted item move.
        (when (and (:shared-mr loaded)
                   (= :verified (get-in loaded [:items (last (:order loaded)) :publication :stage])))
          (u/warn! (bstore/describe-run @run-atom)))
        (loop [validate-resume? (not= :new (:status loaded))
               ro resume-opts
               active {}
               failed-in-pass {}
               warned-finished #{}]
          (reset! active-atom active)
          (let [[active failed-in-pass] (drain-completions! completion-q active failed-in-pass)
                _ (reset! active-atom active)
                stop-requested? (fs/exists? stop-file)
                _ (when stop-requested?
                    (dequeue-all-waiters! waiters-atom)
                    (record-lock-waits! run-atom save-lock nil)
                    (reset! waiters-atom {}))
                snapshot @run-atom
                admission (when (and (not stop-requested?) (or (:quota-pause snapshot) (seq (:quota-failures snapshot))))
                            (availability! ctx snapshot active))
                run (if admission
                      (save-pause! run-atom save-lock snapshot (or (get-in snapshot [:quota-pause :item])
                                                                   (:item (peek (:quota-failures snapshot)))) admission)
                      snapshot)
                raw-derived (derive-all ctx ws run ro (set (keys active)) failed-in-pass)
                derived (overlay-failed-in-pass run (if validate-resume?
                                                      (update-vals raw-derived #(policy/recovery-status (:input %) %))
                                                      raw-derived)
                                                failed-in-pass admission)
                live-map (into {} (map (fn [[k v]] [k (:live-item v)])) raw-derived)
                new-warned (reduce (fn [seen item-id]
                                     (if-let [w (and (not (contains? seen item-id))
                                                     (:warning (get derived item-id)))]
                                       (do (u/warn! w) (conj seen item-id))
                                       seen))
                                   warned-finished (:order run))]
            (if (or stop-requested? (and validate-resume? (resume-blocked? derived)))
              (if (seq active)
                (let [first-done (.take completion-q)
                      [active' failed'] (apply-completion [active failed-in-pass] first-done)
                      [active'' failed''] (drain-completions! completion-q active' failed')]
                  (recur false ro active'' failed'' new-warned))
                (finalize-run! ctx run-atom save-lock id derived failed-in-pass stop-requested?))
              (let [init-locks (into (failed-retained-locks ws run derived) (mapcat :locks) (vals active))
                    init-dirs (into (failed-retained-dirs ws run derived live-map) (keep :exec-dir) (vals active))
                    _ (prune-waiters! ws run derived live-map waiters-atom active parallel init-locks init-dirs)
                    {:keys [resume-opts active failed-in-pass active-locks active-dirs progressed? stopped?]}
                    (scan-and-dispatch-pass! ctx rt run derived live-map ro active failed-in-pass init-locks init-dirs)
                    sleeping-waiters (dequeue-conflicting-waiters! run waiters-atom active parallel active-locks active-dirs (or stopped? (:quota-pause run)))]
                (record-lock-waits! run-atom save-lock sleeping-waiters)
                (cond
                  (or stopped? progressed? (not (.isEmpty completion-q)))
                  (recur false resume-opts active failed-in-pass new-warned)

                  (seq sleeping-waiters)
                  (do
                    (sleep-for-lock-change! locks-dir qdir fair? stop-file completion-q current-watch sleeping-waiters)
                    (recur false resume-opts active failed-in-pass new-warned))

                  (seq active)
                  (let [first-done (.take completion-q)
                        [active' failed'] (apply-completion [active failed-in-pass] first-done)
                        [active'' failed''] (drain-completions! completion-q active' failed')]
                    (recur false resume-opts active'' failed'' new-warned))

                  :else
                  (finalize-run! ctx run-atom save-lock id derived failed-in-pass (boolean (:quota-pause run))))))))
        (catch Throwable e
          (drain-active-on-error! ctx id run-atom save-lock completion-q active-atom waiters-atom e)
          (throw e))
        (finally
          (dequeue-all-waiters! waiters-atom)
          (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch Exception _ nil)))))))
