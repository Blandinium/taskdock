(ns taskdock.batch.reconcile
  "Resume option parsing, writes.log audit probing, failure-reason sanitization, and
  crash/manual-state reconciliation actions executed by the scheduler before launching new work."
  (:require [babashka.fs :as fs]
            [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as bstore]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.githost.write :as mr-write]
            [taskdock.store.files :as files]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

;; ------------------------------------------------------------- resume opts, audit & safe failure text

(defn parse-resume-opts!
  "Parse and validate --recover-worktree, --retry-item and --skip-item against the run's :order."
  [ws {:keys [id order]} opts]
  (let [order-set (set order)
        parse (fn [k]
                (let [v (get opts k)]
                  (if (seq v)
                    (set (cmd/id-list ws (u/split-lists v)))
                    #{})))
        recover (parse :recover-worktree)
        retry (parse :retry-item)
        skip (parse :skip-item)
        unknown (sort (set/difference (set/union recover retry skip) order-set))]
    (policy/check! (empty? unknown) (str "not in run " id ": " (str/join ", " unknown)))
    (let [skip-retry (sort (set/intersection skip retry))]
      (policy/check! (empty? skip-retry)
                     (str "cannot combine --skip-item with --retry-item for: " (str/join ", " skip-retry))))
    (let [skip-recover (sort (set/intersection skip recover))]
      (policy/check! (empty? skip-recover)
                     (str "cannot combine --skip-item with --recover-worktree for: " (str/join ", " skip-recover))))
    {:recover-worktree recover :retry-item retry :skip-item skip}))

(defn probe-audit-state
  "Read structured writes.log audit metadata since the item's earliest recorded writes.log
  offset for this attempt chain, for entries matching this item's :by and :id."
  [ws {:keys [id grants execution] :as item-facts}]
  (when (and (policy/interrupted? item-facts)
             (seq (policy/audited-worker-grants grants)))
    (let [offset (or (:first-writes-log-offset execution) (:writes-log-offset execution))
          by (:by execution)]
      (if (nil? offset)
        {:entries []}
        (try
          (let [entries (writes/read-audit-since ws offset)
                matching (filter #(and (= by (:by %)) (= id (:item %))) entries)]
            {:entries (mapv policy/audit-entry-metadata matching)})
          (catch Exception e
            {:error (or (ex-message e) "could not read writes.log")}))))))

(defn- recovery-for
  "Keep explicit skips separate from consent to retry. An MR lookup can also give us
  information that local checkpoint and Git probes alone cannot supply."
  [{:keys [status action input]} {:keys [exception]}]
  (let [facts (:item-facts input)]
    (cond
      (= :skip-item action) (if exception {:manual? true} {:skip? true})
      (::retry-open (ex-data exception)) {:retry? true}
      (::open-conflict (ex-data exception)) {:manual? true}

      ;; A partial resume may already have satisfied some checks. The user needs
      ;; those flags again, since no worker or reconciliation has consumed them.
      (= :failed status) (policy/recovery-requirements input)
      (and (= :runnable status) (#{:retry-item :reconcile-note-posting} action))
      (assoc (policy/recovery-requirements input) :retry? true)

      (and (= :runnable status)
           (or (#{:failed :interrupted} (:outcome (peek (:history facts))))
               (policy/interrupted? facts)))
      (policy/recovery-requirements input))))

(defn recovery-summary
  "Collect the instructions in checkpoint order, including consents already supplied on
  a refused resume. Only use a registry name that resolves to the saved workspace."
  [{:keys [ws user-config]} {:keys [workspace id order]} derived failed-in-pass]
  (let [requirements (into {} (for [item-id order
                                    :let [r (recovery-for (derived item-id) (failed-in-pass item-id))]
                                    :when r]
                                [item-id r]))
        group (fn [pred] (seq (filter #(when-let [r (requirements %)] (pred r)) order)))
        retry (group :retry?)
        recover (group :recover?)
        manual (group :manual?)
        skip (group :skip?)
        plain (group #(not (or (:retry? %) (:recover? %) (:manual? %) (:skip? %))))
        name (:name ws)
        selector (if (= workspace (get (config/registry user-config) name))
                   (str "--workspace " (u/shell-quote name))
                   (str "--root " (u/shell-quote workspace)))]
    {:requirements requirements
     :instructions (remove nil?
                           [(when manual (str "Resolve blockers before resuming " (str/join ", " manual)))
                            (when plain (str "No item flags needed for " (str/join ", " plain)))
                            (when retry (str "Check the reported risks before retrying " (str/join ", " retry)))
                            (when recover (str "Inspect uncommitted changes. Move out what does not belong to "
                                               (str/join ", " recover) " before allowing a replacement worker to finish them."))])
     :command (str "taskdock " selector " agent resume " id
                   (when retry (str " --retry-item " (str/join "," retry)))
                   (when recover (str " --recover-worktree " (str/join "," recover)))
                   (when skip (str " --skip-item " (str/join "," skip))))}))

(defn safe-failure-reason
  "A checkpoint-safe failure reason that never contains file paths or private prose."
  [e item-facts]
  (let [msg (or (ex-message e) "")]
    (or (::policy/failure (ex-data e))
        (::policy/safe-reason (ex-data e))
        (when (str/starts-with? msg "git push failed in ") "git push failed")
        (when (str/starts-with? msg "git fetch failed in ") "git fetch failed")
        (when (str/starts-with? msg "git checkout failed in ") "git checkout failed")
        (when (str/starts-with? msg "git worktree failed in ") "git worktree failed")
        (when (str/starts-with? msg "local branch already exists:") "local branch already exists")
        (when (str/starts-with? msg "remote branch already exists:") "remote branch already exists")
        (when (str/starts-with? msg policy/dirty-worktree-msg) policy/dirty-worktree-msg)
        (if (get-in item-facts [:execution :ready]) "completion failed" "item setup failed"))))

(defn safe-obligation-reason
  "A checkpoint-safe reason for a derived failure obligation."
  [{:keys [type pid message]}]
  (case type
    :live-worker (str "worker process " pid " still running")
    :uncertain-liveness "uncertain worker liveness"
    :uncertain-side-effects "uncertain external side effects"
    :verify-failed "post-worker verification failed"
    :audit-log-error "audit log unreadable"
    :dirty-worktree policy/dirty-worktree-msg
    :state-drift "state drift"
    :stale-ready "item changed since verification"
    :claimed-by-other "claimed elsewhere"
    :needs-from-user "item has open questions"
    :uncertain-ticket-note "ticket note outcome uncertain"
    :manual-reconciliation "manual reconciliation required"
    (or message "item failed")))

;; ------------------------------------------------------------- skip & external finish

(defn- check-closed-shared-branch!
  "Verify HEAD ancestry and remote consistency on a shared branch whose item was closed
  outside this run. Returns [sha remote-sha]."
  [{:keys [repo branch] :as item-facts} workspace cursor id live-item]
  (let [target {:repo repo :branch branch :workspace workspace :push? (:push? cursor)}
        sha (bgit/head target)
        current (bgit/remote target)]
    (policy/check! (bgit/descends? repo (:head cursor) sha) "local HEAD changed since checkpoint")
    (bgit/check-shared-amends! item-facts (:head cursor) sha)
    (when (:push? cursor)
      (policy/check! (or (= sha current) (and (= sha (:head cursor)) (= (:upstream cursor) current)))
                     (str id " is " (name (:state live-item))
                          ", but local and remote branch heads differ. "
                          "Push its commits or remove them before resuming")))
    [sha current]))

(defn- finish-skipped-item!
  "Release locks/session, remove scratch dir and clean worktree, warn on stderr, and record
  a :skipped completion (advancing the shared-branch cursor when new-head is non-nil)."
  [ctx run-atom save-lock id item-facts warning explicit-skip? new-head new-upstream]
  (let [run @run-atom
        {:keys [repo execution]} item-facts]
    (bexec/release-item-session! ctx (:by execution))
    (bstore/cleanup-scratch-dir! (:id run) id)
    (bgit/cleanup-worktree! run item-facts)
    (u/warn! warning)
    (let [now (u/epoch-ms)]
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (cond-> (-> r
                                       (bstore/append-item-attempt id {:by (:by execution) :started now :ended now
                                                                       :outcome :skipped :kind :skip})
                                       (assoc-in [:items id :completion]
                                                 (cond-> {:stage :skipped :target-state nil}
                                                   explicit-skip? (assoc :explicit-skip? true))))
                             (some? new-head)
                             (-> (assoc-in [:shared-branches repo :head] new-head)
                                 (assoc-in [:shared-branches repo :upstream] new-upstream))))))))

(defn execute-skip-item!
  "Drop an item from the run via --skip-item without changing its workspace state.
  Releases locks held by the item's session, removes the scratch dir, and on
  :shared-branch verifies clean tree and cursor HEAD consistency."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo branch execution]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        closed? (#{:done :dropped} (:state live-item))
        live-by-id (cmd/lookup-fn (files/load-all (:ws ctx)))
        need-git-check? (and (= :shared-branch mode)
                             cursor
                             (or (= id (policy/shared-branch-head-id (:items run) cursor live-by-id))
                                 (not= :pending (:stage execution))
                                 closed?))
        [new-head new-upstream]
        (when need-git-check?
          (if closed?
            (check-closed-shared-branch! item-facts (:workspace run) cursor id live-item)
            (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}
                  sha (bgit/head target)
                  current (bgit/remote target)]
              ;; Live item is still open/in-progress/blocked: never leave unverified commits
              ;; ahead of the shared-branch cursor.
              (policy/check! (= sha (:head cursor))
                             (str "cannot skip " id ": local HEAD has unverified commits ahead of checkpoint"))
              (when (:push? cursor)
                (policy/check! (= current (:upstream cursor)) "remote branch changed since checkpoint"))
              [sha current])))]
    (finish-skipped-item! ctx run-atom save-lock id item-facts (str id " skipped") true new-head new-upstream)))

(defn execute-reconcile-external!
  "Move past an unstarted/unverified item that was closed or dropped outside this run.
  Its commits were never verified here, so the runner does not push them."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        [sha current]
        (when (and (= :shared-branch mode) cursor)
          (check-closed-shared-branch! item-facts (:workspace run) cursor id live-item))]
    (finish-skipped-item! ctx run-atom save-lock id item-facts
                          (str id " is already " (name (:state live-item)) ", skipped")
                          false sha current)))

(defn execute-reconcile-blocked-finished!
  "An item previously moved to :blocked by the runner is now live :done or :dropped."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [execution]} item-facts
        by (:by execution)
        stage (if (= :done (:state live-item)) :done :skipped)]
    (bexec/release-item-session! ctx by)
    (bstore/cleanup-scratch-dir! (:id run) id)
    (bgit/cleanup-worktree! run item-facts)
    (bstore/swap-save! run-atom save-lock
                       (fn [r]
                         (assoc-in r [:items id :completion] {:stage stage :target-state (when (= :done stage) :done)})))))

;; ------------------------------------------------------------- MR opening & manual closure recovery

(defn execute-reconcile-opening!
  "Strictly read-only host reconciliation when resuming an item in :publication :stage :opening.
  Never auto-creates an MR:
  - :match adopts :ref/:url, audits via audit-adopted-open! (idempotent), and advances to :opened.
  - :none stops with exit 4 on plain resume, or transitions to :open-failed when --retry-item ID
    was passed (preserving :execution :ready so the worker is NOT re-run).
  - :conflict always stops with exit 4 naming the conflicting MR(s), even with --retry-item."
  [{:keys [ws]} run-atom save-lock id live-item retry?]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [execution publication]} item-facts
        {:keys [by ready]} execution
        mr (:mr publication)
        host (bplan/host-adapter! ws)
        rec (mr-write/reconcile-open! host mr)]
    (case (:status rec)
      :match
      (let [{:keys [ref url]} rec
            check-gates (bexec/runner-mr-check-gates by)
            checks (check-gates ws live-item)
            approved "agent run --grant open-mr"]
        (mr-write/audit-adopted-open! ws by live-item approved checks (assoc mr :op :open) ref)
        (bstore/swap-save! run-atom save-lock
                           (fn [r]
                             (-> r
                                 (assoc-in [:items id :publication :stage] :opened)
                                 (assoc-in [:items id :publication :mr :ref] ref)
                                 (assoc-in [:items id :publication :mr :url] url)))))

      :none
      (if retry?
        (do
          (when (not= (:work-digest ready) (policy/work-digest live-item))
            (u/fail! u/exit-manual
                     (str id " changed since verification. Inspect the item and commits before resuming.")))
          (bstore/swap-save! run-atom save-lock
                             assoc-in [:items id :publication :stage] :open-failed))
        (u/fail! u/exit-manual
                 (str id ": MR creation outcome was uncertain and no matching MR was found for "
                      (:source mr) " -> " (:target mr) " in " (:repo mr)
                      ". Resume without retry if the host is still creating it. Retry only after confirming it was not created.")
                 {::policy/safe-reason "MR reconciliation found no match" ::retry-open true}))

      :conflict
      (u/fail! u/exit-manual
               (str id ": MR reconciliation conflict: " (:details rec)
                    ". Resolve manually before resuming or pass --skip-item " id)
               {::policy/safe-reason "MR reconciliation conflict" ::open-conflict true}))))

(defn execute-reconcile-note-posting!
  "After explicit --retry-item ID on an item stuck in :publication :stage :note-posting,
  verify the live item digest still matches :ready and transition to :note-failed so the
  scheduler retries only the post-MR ticket note without re-running the worker or MR open."
  [run-atom save-lock id live-item]
  (let [ready (get-in @run-atom [:items id :execution :ready])]
    (when (not= (:work-digest ready) (policy/work-digest live-item))
      (u/fail! u/exit-manual
               (str id " changed since verification. Inspect the item and commits before resuming.")))
    (bstore/swap-save! run-atom save-lock
                       assoc-in [:items id :publication :stage] :note-failed)))

(defn- verify-and-finish-closed-mr!
  "Verify an already-opened MR on a manually closed (:done) item and either finish cleanup
  (when the MR is linked in Related: and any required post-MR ticket note is verified) or stop
  with exit 4 instructing the user how to reconcile."
  [{:keys [ws] :as ctx} run-atom save-lock host id live-item by sha stage mr]
  (let [ref (:ref mr)
        url (:url mr)
        item-facts (get-in @run-atom [:items id])
        need-note? (policy/post-mr-ticket-note? (:grants item-facts))]
    (when (#{:opened :linked} stage)
      (try
        (mr-write/verify-mr! host (assoc mr :op :open) {:ref ref :url url})
        (catch Exception e
          (u/fail! u/exit-manual
                   (str id " is done, but verification of " ref " failed: " (ex-message e))
                   {::policy/safe-reason "MR verification failed"}))))
    (when-not (bexec/mr-linked-on-item? host ref url live-item)
      (u/fail! u/exit-manual
               (str id " is done, but MR " ref " is not linked on the item. Run: taskdock link "
                    id " --mr " (u/shell-quote ref) " (then agent resume " (:id @run-atom)
                    "), or pass --skip-item " id)
               {::policy/safe-reason "MR not linked on closed item"}))
    (when (#{:opened :linked} stage)
      (bstore/swap-save! run-atom save-lock assoc-in [:items id :publication :stage] :verified))
    (when need-note?
      (let [cur-facts (get-in @run-atom [:items id])
            cur-stage (get-in cur-facts [:publication :stage])
            ticket-ref (or (get-in cur-facts [:publication :ticket-note :ref])
                           (:ticket-note-target cur-facts))]
        (case cur-stage
          :note-verified nil

          :note-posted
          (let [fresh-ws (config/load-workspace (:root ws) {} nil)
                tcfg (get-in fresh-ws [:config :tickets])]
            (bplan/check-ticket-tracker! (:ticket-tracker @run-atom) tcfg)
            (bplan/check-planned-ticket-target! tcfg id (:ticket-note-target cur-facts))
            (when-let [note-ref (get-in cur-facts [:publication :ticket-note :ref])]
              (bplan/check-planned-ticket-target! tcfg id note-ref))
            (bexec/verify-ticket-note-step! (delay (bplan/ticket-adapter! fresh-ws)) run-atom save-lock id cur-facts))

          :note-posting
          (u/fail! u/exit-manual
                   (str id " is done and ticket note posting to " (or ticket-ref "(unknown)")
                        " had an uncertain outcome (MR " ref " is open). Inspect the tracker or pass --skip-item " id)
                   {::policy/safe-reason "manual closure with uncertain ticket note"})

          (u/fail! u/exit-manual
                   (str id " is done, so the runner cannot post its ticket note to " (or ticket-ref "(unknown)")
                        " (MR " ref " is open). Post the note manually or pass --skip-item " id)
                   {::policy/safe-reason "manual closure before ticket note"}))))
    (bexec/release-item-session! ctx by)
    (bstore/cleanup-scratch-dir! (:id @run-atom) id)
    (bgit/cleanup-worktree! @run-atom (get-in @run-atom [:items id]))
    (bexec/advance-cursor-and-finish! run-atom save-lock id
                                      {:stage :done :sha sha :upstream nil :outcome :done})))

(defn execute-finish-verified-closed!
  "Handle a verified item that was closed (:done) by hand before completion finished, without
  bypassing active-claim checks in writes.clj:
  - Always finishes any pending verified Git push first.
  - When :open-mr is not granted, releases session/cleanup and marks :done.
  - When :open-mr is granted:
      * :pending / :pushed / :open-failed -> cannot open MR on a closed item; stops with exit 4.
      * :opening -> reconciles read-only against host; adopts on :match and verifies/checks link.
      * :opened / :linked / :verified -> verifies on host and requires MR link on the item."
  [{:keys [ws] :as ctx} run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo branch grants execution publication]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        ready (:ready execution)
        sha (:sha ready)
        by (:by execution)
        open-mr? (contains? grants :open-mr)
        push-needed? (and (or (contains? grants :push) (:push? cursor))
                          (not (and (policy/pushed-or-beyond-stages (:stage publication))
                                    (= sha (:pushed-sha publication)))))
        rec-kind (policy/recovery-kind item-facts cursor)]
    (bstore/swap-save! run-atom save-lock
                       (fn [r]
                         (bstore/append-item-attempt r id {:by by :started (u/epoch-ms) :outcome :running
                                                           :kind rec-kind :sha sha
                                                           :verification "reused verified result"})))
    ;; Finish any pending verified Git push first (Git does not need an active Taskdock claim).
    (when (and (= :own-branch mode) (not push-needed?))
      (bgit/check-own-history! item-facts sha))
    (when (or (not open-mr?) push-needed?)
      (bexec/check-result! ready live-item)
      (if push-needed?
        (bexec/publish-git! run-atom save-lock id {:allow-unlocked? true})
        (when (= :shared-branch mode)
          (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
            (policy/check! (= sha (bgit/head target)) "local HEAD changed before completion")
            (bgit/check-shared-amends! item-facts (:head cursor) sha)))))
    (if-not open-mr?
      (do
        (bexec/release-item-session! ctx by)
        (bstore/cleanup-scratch-dir! (:id run) id)
        (bgit/cleanup-worktree! @run-atom (get-in @run-atom [:items id]))
        (bexec/advance-cursor-and-finish! run-atom save-lock id
                                          {:stage :done :sha sha :upstream (when (:push? cursor) sha) :outcome :done}))
      (let [cur-facts (get-in @run-atom [:items id])
            pub (:publication cur-facts)
            stage (:stage pub)]
        (cond
          (#{:pending :pushed :open-failed} stage)
          (u/fail! u/exit-manual
                   (str id " is done, so the runner cannot open its MR. Pushed branch: "
                        branch " (" sha "). Open and link the MR manually, or pass --skip-item " id)
                   {::policy/safe-reason "manual closure before MR open"})

          (= :opening stage)
          (let [host (bplan/host-adapter! ws)
                mr (:mr pub)
                rec (mr-write/reconcile-open! host mr)]
            (case (:status rec)
              :none
              (u/fail! u/exit-manual
                       (str id " is done and MR creation outcome was uncertain; no matching MR found on host for "
                            branch " (" sha "). Open and link the MR manually, or pass --skip-item " id)
                       {::policy/safe-reason "manual closure with uncertain MR open"})

              :conflict
              (u/fail! u/exit-manual
                       (str id " is done and MR reconciliation found a conflict: " (:details rec)
                            ". Resolve manually or pass --skip-item " id)
                       {::policy/safe-reason "manual closure with MR conflict"})

              :match
              (let [{:keys [ref url]} rec
                    adopted-mr (assoc mr :ref ref :url url)
                    audit-checks [{:gate :open-mr :basis :approval :granted true :forbidden false}]]
                (mr-write/audit-adopted-open! ws by live-item "agent run --grant open-mr"
                                              audit-checks (assoc mr :op :open) ref)
                (bstore/swap-save! run-atom save-lock
                                   (fn [r]
                                     (-> r
                                         (assoc-in [:items id :publication :stage] :opened)
                                         (assoc-in [:items id :publication :mr :ref] ref)
                                         (assoc-in [:items id :publication :mr :url] url))))
                (verify-and-finish-closed-mr! ctx run-atom save-lock host id live-item by sha :opened adopted-mr))))

          (policy/mr-opened-or-beyond-stages stage)
          (let [host (bplan/host-adapter! ws)]
            (verify-and-finish-closed-mr! ctx run-atom save-lock host id live-item by sha stage (:mr pub)))

          :else
          (u/fail! u/exit-manual
                   (str id " is done with unexpected publication stage " (name (or stage :unknown)))
                   {::policy/safe-reason "manual closure unexpected publication stage"}))))))

;; ------------------------------------------------------------- 3-state :completing & retry reset

(defn execute-finish-completing!
  "Resume an item whose :completion :stage was :completing when the runner stopped.
  Verifies Git HEAD outside files/with-item-write so write-monitor is never held across git
  subprocesses, then recovers all three files/transition! states under files/with-item-write
  and runs idempotent session cleanup and cursor advancement."
  [{:keys [ws] :as ctx} run-atom save-lock id _live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo worktree branch execution completion]} item-facts
        target-state (or (:target-state completion) :done)
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        {:keys [by ready]} execution
        {:keys [sha]} ready
        pre-live (files/find-item ws id)
        pre-digest (when (:doc pre-live) (policy/work-digest pre-live))]
    ;; Record a recovery attempt so report and runs reflect completion cleanly after an interrupt.
    (when (not= :running (:outcome (peek (:history item-facts))))
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (bstore/append-item-attempt r id {:by by :started (u/epoch-ms) :outcome :running
                                                             :kind :completion :sha sha
                                                             :verification "resumed completion"}))))
    ;; Verify Git state before acquiring files/with-item-write (and without unlocked branch switches).
    (when (and (not= :no-repo mode)
               (= :state-1-ready (policy/classify-completing item-facts pre-live pre-digest)))
      (case mode
        :shared-branch
        (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
          (policy/check! (= sha (bgit/head target)) "local HEAD changed while completing")
          (bgit/check-shared-amends! item-facts (:head cursor) sha))

        :own-branch
        (do
          (bgit/check-own-history! item-facts sha)
          (if (and worktree (fs/exists? worktree))
            (let [wt-target {:repo worktree :branch branch :workspace (:workspace run)}]
              (policy/check! (= sha (bgit/head wt-target)) "local HEAD changed while completing"))
            ;; In-place or deleted worktree: verify refs/heads/<branch> without switching branches.
            (policy/check! (= sha (bgit/local-branch-sha repo branch)) "local HEAD changed while completing")))

        nil))
    (let [final-stage
          (files/with-item-write ws id nil
            (fn []
              (let [live (files/find-item ws id)
                    live-digest (when (:doc live) (policy/work-digest live))]
                (case (policy/classify-completing item-facts live live-digest)
                  :state-1-ready
                  (do
                    (bexec/check-result! ready (bexec/check-owner! ws item-facts))
                    (let [r (if (= :done target-state)
                              (cmd/done (assoc ctx :by by :args [id] :opts {:result (policy/done-result-text item-facts)})
                                        (partial bexec/check-result! ready))
                              (let [reason (or (:reason completion)
                                               (policy/blocked-reason-text (policy/live-done-at ws) item-facts))]
                                (cmd/block (assoc ctx :by by :args [id] :opts {:reason reason})
                                           (partial bexec/check-result! ready))))]
                      (u/warn! (:text r)))
                    target-state)

                  :state-2-rewrite
                  ;; Crash between fsx/move! and rewrite-path!: apply only the metadata rewrite
                  ;; under the held item write lock, verifying work-digest first.
                  (do
                    (if (= :done target-state)
                      (files/rewrite! ws id {:states #{:done}
                                             :verb "close"
                                             :check (partial bexec/check-result! ready)
                                             :update (cmd/done-update (policy/done-result-text item-facts))})
                      (let [reason (or (:reason completion)
                                       (policy/blocked-reason-text (policy/live-done-at ws) item-facts))]
                        (files/rewrite! ws id {:states #{:blocked}
                                               :verb "block"
                                               :check (partial bexec/check-result! ready)
                                               :update (cmd/block-update reason)})))
                    target-state)

                  :state-3-cleanup
                  target-state

                  :external-after-block
                  (if (= :done (:state live)) :done :skipped)

                  :state-1-stale
                  (u/fail! u/exit-manual
                           (str id " changed since verification. Inspect the item and commits before retrying or pass --skip-item " id))

                  :manual-reconciliation
                  (u/fail! u/exit-manual
                           (str id " was completing as " (name target-state)
                                " but is now " (if live (name (:state live)) "missing")
                                " in an unexpected state. Inspect before resuming or pass --skip-item " id))))))]
      (bexec/finish-completion-cleanup! ctx run-atom save-lock id final-stage))))

(defn apply-retry-reset!
  "Clear stale :ready or state-drift obligations on an item when --retry-item ID was given,
  keeping its claim owner if still claimed by it and preserving :pushed-sha so work! can
  recognize this run's own earlier push."
  [run-atom save-lock id live-item]
  (bstore/swap-save! run-atom save-lock
                     (fn [r]
                       (let [item-facts (get-in r [:items id])
                             exec (:execution item-facts)
                             comp-stage (get-in item-facts [:completion :stage])
                             keep-claim? (and (= :in-progress (:state live-item))
                                              (some? (:by exec))
                                              (= (:by exec) (:claimed-by live-item)))
                             drifted? (policy/shared-branch-finished-stages comp-stage)
                             clear-base? (and drifted?
                                              (= :own-branch (:mode item-facts))
                                              (not (bgit/local-branch-exists? (:repo item-facts) (:branch item-facts))))
                             prev-sha (get-in exec [:ready :sha])]
                         (cond-> (-> r
                                     (assoc-in [:items id :completion] {:stage :pending :target-state nil})
                                     (assoc-in [:items id :execution :stage] (if keep-claim? :acquired :pending))
                                     (assoc-in [:items id :execution :by] (when keep-claim? (:by exec)))
                                     (update-in [:items id :execution] dissoc :verify-failed)
                                     (assoc-in [:items id :execution :ready]
                                               (when (and (not drifted?) prev-sha) {:sha prev-sha})))
                           clear-base?
                           (-> (assoc-in [:items id :execution :base-sha] nil)
                               (assoc-in [:items id :execution :before-sha] nil)
                               (assoc-in [:items id :publication] {:stage :pending :pushed-sha nil}))

                           (not clear-base?)
                           (-> (assoc-in [:items id :publication :stage] :pending)
                               (update-in [:items id :publication] dissoc :post-link-digest :ticket-note))

                           drifted?
                           (update-in [:items id :execution] dissoc :first-writes-log-offset))))))
