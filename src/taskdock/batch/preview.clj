(ns taskdock.batch.preview
  "Read-only agent resume draft. Combine scheduler snapshots with live publication
  checks. Nothing here is saved or passed to the runner."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.reconcile :as reconcile]
            [taskdock.batch.review :as review]
            [taskdock.batch.scheduler :as scheduler]
            [taskdock.batch.skills :as skills]
            [taskdock.batch.store :as bstore]
            [taskdock.githost.write :as mr-write]))

;; Never print raw obligations, host responses or exceptions. They can contain
;; private item text, audit details, changed names or MR descriptions.
(def ^:private guidance
  {:live-worker "Wait for the recorded worker to exit."
   :uncertain-liveness "Confirm the previous worker stopped before allowing a replacement."
   :uncertain-side-effects "Inspect writes.log and external services before allowing another worker."
   :verify-failed "Inspect the item and commits before repeating failed verification with a new worker."
   :stale-ready "Review item edits and commits before discarding the verified result and rerunning."
   :state-drift "Check the reopened item before starting it again."
   :dirty-worktree "Inspect uncommitted changes and move unrelated edits out before resuming."
   :recover-worktree "This lets a replacement worker finish the retained edits."
   :uncertain-ticket-note "Inspect the ticket and writes.log. Retry only the note and only if it was never posted."
   :draft-missing "Write a nonblank ticket-note.md in the item's scratch directory before resuming."
   :draft-unreadable "Restore ticket-note.md as a readable regular file in the item's scratch directory."
   :draft-changed "Restore the original ticket-note.md for verification. The note was already posted."
   :private-review "Check the original assessment, private drafts and writes.log before resuming."
   :skills-dir "Check the saved skills directory and its contents before resuming."
   :no-match "Check the host for delayed creation. Retry only the MR open and only if no MR was created."
   :mr-conflict "Resolve conflicting MRs manually before resuming."
   :remote-changed "Check the remote branch against the saved push and local HEAD."
   :unknown-mr "Check the host online before deciding whether to retry."
   :unknown-remote "Check the remote branch online before resuming."
   :manual-reconciliation "Inspect the live item and saved publication state before resuming."
   :closed-item "Resolve missing publication or links manually on the closed item."
   :configuration "Check workspace gates, resources and publication settings."
   :git-state "Inspect checkout, branch and commit history before resuming."
   :audit-log-error "Restore access to writes.log before resuming."})

(defn- remote-state
  "Compare the push destination with the verified result or shared cursor. A
  successful empty ls-remote means absent. A failed read never means absent."
  [offline? {:keys [item-facts shared-branches git-state]}]
  (let [{:keys [repo branch mode grants execution publication]} item-facts
        cursor (get shared-branches repo)
        sha (get-in execution [:ready :sha])
        pushed (:pushed-sha publication)]
    (when (or (:push? cursor) (contains? grants :push)
              (and (= :own-branch mode) (:head git-state) (:base-sha execution)
                   (some #{"origin"} (bgit/with-local-reads #(bgit/git-remotes repo)))))
      (if offline?
        {:status :unknown :reason :offline}
        (try
          (let [tip (bgit/remote {:repo repo :branch branch :push? true})
                absent? (str/blank? tip)
                expected? (cond
                            (and sha (= sha tip)) true
                            (policy/pushed-or-beyond-stages (:stage publication)) false
                            cursor (= (:upstream cursor) tip)
                            absent? true
                            (= pushed tip) true
                            (and (= :own-branch mode) (:head git-state)
                                 (or (not sha) (not (contains? grants :push))))
                            (bgit/with-local-reads #(bgit/descends? repo tip (:head git-state))))]
            {:status (cond absent? :absent (= sha tip) :match expected? :unchanged :else :conflict)
             :sha (not-empty tip) :conflict? (not expected?)})
          (catch Exception _ {:status :unknown :reason :unreachable}))))))

(defn- mr-state [offline? host {:keys [publication]} closed? live]
  (let [{:keys [stage mr]} publication
        verify? (#{:opened :linked} stage)]
    (when (or (= :opening stage) verify? (and closed? (:ref mr)))
      (if (and offline? (or (= :opening stage) verify?))
        {:status :unknown :reason :offline}
        (try
          (let [result (if (= :opening stage)
                         (mr-write/reconcile-open! @host mr)
                         (do (when verify?
                               (mr-write/verify-mr! @host mr (select-keys mr [:ref :url])))
                             {:status :match :ref (:ref mr) :url (:url mr)}))]
            (cond-> (select-keys result [:status :reason :ref])
              (:candidates result) (assoc :refs (mapv :ref (:candidates result)))
              (and closed? (= :match (:status result)))
              (assoc :linked? (bexec/mr-linked-on-item? @host (:ref result) (:url result) live))))
          (catch Exception e
            (if (:writes/mismatch? (ex-data e))
              {:status :conflict :reason :verification}
              {:status :unknown :reason :unreachable})))))))

(defn- local-blocker [ws run {:keys [item-facts live-item git-state clear-base?]}]
  (let [{:keys [mode execution repo branch]} item-facts
        head (:head git-state)]
    (or (try
          (scheduler/check-resume-item! ws run item-facts)
          (when (#{:open :in-progress} (:state live-item))
            (bplan/derive-effective-locks! ws (assoc item-facts :worktrees? (:worktrees run))
                                           (:resources live-item)))
          nil
          (catch Exception _ :configuration))
        (try
          (cond
            (:error git-state) :git-state
            (and head (policy/ready-verified? item-facts) (not (policy/item-drifted? item-facts live-item))
                 ;; Earlier shared commits sit behind the combined MR tip.
                 (not= head (or (when (:shared-mr item-facts) (get-in item-facts [:publication :mr :sha]))
                                (get-in execution [:ready :sha])))) :git-state
            (and (= :own-branch mode) (not clear-base?) (nil? (:base-sha execution))
                 (bgit/local-branch-exists? repo branch)) :git-state
            (and (= :own-branch mode) head (not clear-base?))
            (bgit/check-local-history! item-facts head))
          (catch Exception _ :git-state)))))

(defn- after-reconciliation
  "Opening and note posting take precedence over worktree changes and readiness.
  Check the scheduler's next pass too, without recording an adoption or retry."
  [input action mr]
  (when-let [stage (case action
                     :reconcile-opening (case (:status mr) :match :opened :none :open-failed nil)
                     :reconcile-note-posting :note-failed
                     nil)]
    (let [facts (assoc-in (:item-facts input) [:publication :stage] stage)
          next-pass (policy/recovery-status (-> input
                                                (assoc :item-facts facts)
                                                (assoc-in [:items (:id facts)] facts)))]
      (when (= :failed (:status next-pass))
        (:reason next-pass)))))

(defn- proposal [{:keys [item-facts shared-branches]} {:keys [status action]} mr remote]
  (let [cursor (get shared-branches (:repo item-facts))
        step (policy/publication-step item-facts cursor)]
    (cond
      (= :finished status) [:none :finished]
      (= :waiting status) [:none :wait]
      (#{:reconcile-external-finish :reconcile-blocked-finished :finish-completing} action)
      [:completion action]
      (or (= :retry-item action) (not (policy/ready-verified? item-facts)))
      [:worker (if (policy/has-prior-attempt? item-facts) :rerun-worker :launch-worker)]
      (= :reconcile-mr step)
      [:publication (case (:status mr) :match :adopt-mr :none :retry-mr :reconcile-mr)]
      (and (= :push step) (= :match (:status remote))) [:publication :verify-push]
      step [:publication step]
      :else [:completion (or (when (= :finish-verified-closed action) action) :complete)])))

(defn- proposed-target [ws {:keys [item-facts live-item]} {:keys [action status]}]
  (let [live (:state live-item)
        saved (get-in item-facts [:completion :target-state])]
    (case action
      :reconcile-blocked-finished (policy/archived-stage live)
      :finish-completing (cond
                           (and (#{:review-only :existing-mr} (:mode item-facts))
                                (= :in-progress live))
                           (policy/target-completion-state (policy/live-done-at ws) item-facts)
                           (and (= :blocked saved) (#{:done :dropped} live)) (policy/archived-stage live)
                           :else (or saved :done))
      :reconcile-external-finish :skipped
      :finish-verified-closed :done
      (or (when (not= :retry-item action) saved)
          (when (not= :finished status)
            (policy/target-completion-state (policy/live-done-at ws) item-facts))))))

(defn- note-blocker [run-id {:keys [id publication]} proposed]
  (when (#{:post-ticket-note :retry-ticket-note :verify-ticket-note} proposed)
    (let [posted? (= :verify-ticket-note proposed)
          url (get-in publication [:mr :url])]
      (try
        (let [{:keys [text]} (bexec/read-rendered-ticket-note! run-id id url :draft-unreadable)]
          (cond
            posted? (when-not (bexec/ticket-note-matches? text (get-in publication [:ticket-note :note-digest]))
                      :draft-changed)
            (nil? text) :draft-missing))
        (catch Exception _ :draft-unreadable)))))

(defn- inspect-member [ws live offline? {:keys [existing-mr context review-success publication] :as m}]
  (let [ready? (policy/ready-verified? m)
        status (cond
                 context :context
                 review-success :done
                 (and (:worktree m) (fs/exists? (:worktree m) {:nofollow-links true})
                      (try (review/check-member-tree! ws m) false (catch Exception _ true))) :git-state
                 offline? :unknown
                 :else (try
                         (if (not= existing-mr (bplan/existing-mr! ws m live))
                           :conflict
                           (cond
                             (not ready?) :review
                             (policy/stage-review? m)
                             (do (review/inspect-private! ws m)
                                 (if (:draft-intent publication) :reconcile-review :stage-review))
                             :else :complete))
                         (catch Exception _ :unverified)))]
    (assoc (select-keys existing-mr [:ref :sha :target-sha]) :status status)))

(defn- inspect-item [ws offline? host run-id summary {:keys [input live-item status reason action] :as d}]
  (let [{:keys [item-facts git-state]} input
        {:keys [publication execution grants ticket-note-target]} item-facts
        finished? (= :finished status)
        closed? (= :finish-verified-closed action)
        opening? (= :opening (:stage publication))
        req (when-not finished? (policy/recovery-requirements input))
        risks (mapv :type (:obligations req))
        ;; Only shared branches need a cursor check for externally closed, unverified work.
        check? (and (not finished?) (not= :configuration (:local-blocker d)) (not= :live-worker reason)
                    (not (and (= :reconcile-external-finish action) (= :own-branch (:mode item-facts)))))
        ;; Cleanup after manual completion can outlive the remote branch.
        local-only? (policy/verified-shared-mr? item-facts (get-in input [:shared-branches (:repo item-facts)]))
        existing (:existing-mr item-facts)
        members (when (and check? (:reviews item-facts))
                  (mapv #(inspect-member ws live-item offline? %) (:reviews item-facts)))
        expected (or (:push-intent publication) (:sha existing))
        remote (when (and (not existing) check? (not local-only?) (not= :waiting-branch reason)
                          (not= :reconcile-blocked-finished action))
                 (remote-state offline? input))
        mr (when (and check? (not local-only?) (not members))
             (if existing
               (assoc (if offline?
                        {:status :unknown :reason :offline}
                        (try
                          (let [actual (bplan/existing-mr! ws item-facts live-item)]
                            (if (or (= (assoc existing :sha expected) actual)
                                    (and (not (:pushed-sha publication)) (= existing actual)))
                              {:status :match :sha (:sha actual)}
                              {:status :conflict}))
                          (catch Exception _ {:status :unknown :reason :unreachable})))
                      :ref (:ref existing))
               (mr-state offline? host item-facts closed? live-item)))
        decision (or (:decision req) d)
        [kind proposed] (proposal input decision mr remote)
        draft-error (when check?
                      (if (and (policy/stage-review? item-facts) (policy/ready-verified? item-facts)
                               (= :in-progress (:state live-item)) (= :match (:status mr)))
                        (try (review/inspect-private! ws item-facts)
                             nil
                             (catch Exception _ :private-review))
                        (note-blocker run-id item-facts proposed)))
        later-blocker (after-reconciliation input (:action decision) mr)
        no-match? (and opening? (= :none (:status mr)))
        unknowns (cond-> (filterv #{:uncertain-side-effects :uncertain-liveness} risks)
                   (= :note-posting (:stage publication)) (conj :uncertain-ticket-note)
                   (= :unknown (:status remote)) (conj :unknown-remote)
                   (= :unknown (:status mr)) (conj :unknown-mr)
                   (some #(= :unknown (:status %)) members) (conj :unknown-mr)
                   no-match? (conj :no-match))
        blockers (cond-> (if (:manual? req) risks [])
                   (and (= :worker kind) @(:skills-error d)) (conj :skills-dir)
                   draft-error (conj draft-error)
                   (some #(= :git-state (:status %)) members) (conj :git-state)
                   (some #(#{:unverified :conflict} (:status %)) members) (conj :private-review)
                   (:local-blocker d) (conj (:local-blocker d))
                   (and (not finished?) (= :inaccessible (get-in d [:tree :state]))) (conj :git-state)
                   (:conflict? remote) (conj :remote-changed)
                   (= :conflict (:status mr)) (conj :mr-conflict)
                   later-blocker (conj later-blocker)
                   (and closed? (contains? grants :open-mr)
                        (or no-match? (false? (:linked? mr))
                            (#{:pending :pushed :open-failed} (:stage publication))
                            (and (policy/post-mr-ticket-note? grants)
                                 (not (#{:note-posted :note-verified} (:stage publication))))))
                   (conj :closed-item))
        blockers (vec (distinct blockers))
        blocked? (seq blockers)
        consent (when-not blocked?
                  (cond-> (select-keys req [:retry? :recover?])
                    (and no-match? (= :reconcile-opening action)) (assoc :retry? true)))]
    (merge (select-keys summary [:item :branch :outcomes :tests])
           (when members {:reviews members})
           {:verified-sha (when (policy/ready-verified? item-facts) (get-in execution [:ready :sha]))
            :live-state (:state live-item) :worktree (:tree d) :head (:head git-state)
            :remote remote :mr mr :mr-ref (or (:ref mr) (:mr summary)) :ticket ticket-note-target
            :mr-branches (some-> (or existing (:mr publication)) (select-keys [:repo :source :target]))
            :target-state (proposed-target ws input decision)
            :kind (if blocked? :none kind) :action (if blocked? :blocked proposed)
            :reason reason :blockers blockers :uncertainties unknowns
            :worker-pid (some :pid (:obligations req))
            :consent consent :recovery-flags (policy/recovery-flags consent)
            :guidance (vec (distinct (keep guidance (concat blockers unknowns risks
                                                            (when (:recover? consent) [:recover-worktree])))))})))

(defn- closed-git-state [run facts]
  ;; Manual closure can leave a push pending. Match publication's unlocked
  ;; branch check without switching the user's checkout.
  (let [{:keys [mode repo branch]} facts]
    (cond
      (= :shared-branch mode)
      (bgit/probe-git-state run (get-in run [:shared-branches repo]))

      (and (= :own-branch mode) (= :push (policy/publication-step facts nil)))
      (if-let [sha (bgit/local-branch-sha repo branch)]
        {:head sha}
        {:error :missing-branch}))))

(defn- local-snapshot [ctx run]
  (bgit/with-local-reads
    (fn []
      (let [ws (:ws ctx)
            derived (scheduler/derive-all ctx ws run {})
            tree (memoize (partial bgit/worktree-state (:workspace run)))
            skills-error (delay (try (skills/check! run) (catch Exception _ true)))]
        (update-vals derived
                     (fn [{:keys [input status action] :as d}]
                       (let [facts (:item-facts input)
                             input (if (= :finish-verified-closed action)
                                     (assoc input :git-state (closed-git-state run facts))
                                     input)
                             dir (bgit/item-work-dir facts)]
                         (cond-> (assoc d :input input :skills-error skills-error)
                           dir (assoc :tree (assoc (bgit/item-tree-state tree facts) :path dir))
                           (not= :finished status) (assoc :local-blocker (local-blocker ws run input))))))))))

(defn- item-lines [{:keys [item action kind outcomes reason worktree verified-sha head branch worker-pid reviews
                           remote mr mr-ref mr-branches ticket blockers uncertainties guidance recovery-flags target-state]}]
  (remove nil?
          [(str item "  " (name kind) "  " (name action) (when reason (str "  " (name reason)))
                (when worker-pid (str "  pid=" worker-pid))
                (when target-state (str "  target=" (name target-state)))
                (apply str (for [flag recovery-flags] (str "  " flag " " item))))
           (str "  saved  " (str/join "  " (for [k [:worker :push :mr :ticket-note :completion]]
                                             (str (name k) "=" (name (outcomes k)))))
                (when verified-sha (str "  " verified-sha)))
           (when worktree
             (str "  " branch "  " (name (:state worktree))
                  (when-let [n (:changed-files worktree)] (str "  " n " changed"))
                  "  " (:path worktree)
                  (when head (str "  HEAD=" head))
                  (when remote (str "  remote=" (name (:status remote))
                                    (when-let [sha (:sha remote)] (str " " sha))))))
           (when (or mr mr-ref mr-branches ticket)
             (str "  MR " (some-> mr :status name) " " (or mr-ref (str/join "," (:refs mr)))
                  (when mr-branches (str "  " (:repo mr-branches) "  " (:source mr-branches)
                                         " -> " (:target mr-branches)))
                  (when (:reason mr) (str " " (name (:reason mr))))
                  (when ticket (str "  ticket=" ticket))))
           (when reviews (str/join "\n" (for [{:keys [ref status sha]} reviews]
                                          (str "  MR " ref "  " (name status) "  " sha))))
           (when (seq blockers) (str "  blockers  " (str/join ", " (map name blockers))))
           (when (seq uncertainties) (str "  uncertain  " (str/join ", " (map name uncertainties))))
           (when (seq guidance) (str "  " (str/join " " guidance)))]))

(defn draft
  "Show proposed actions in checkpoint order. Only suggest a resume after its
  required reads succeed. A subsequent resume always starts with its own probes."
  [{:keys [ws opts] :as ctx} run]
  (let [{:keys [id status item-summaries]} (bstore/preview-data run)
        offline? (boolean (:q opts))
        unavailable? (#{:running :unknown :done} status)
        host (delay (bplan/host-adapter! ws))
        snapshot (when-not unavailable? (local-snapshot ctx run))
        items (mapv (fn [summary]
                      (if unavailable?
                        (assoc (select-keys summary [:item :outcomes])
                               :kind :none :action (if (= :done status) :finished :wait) :reason status
                               :blockers [] :uncertainties [] :recovery-flags [])
                        (inspect-item ws offline? host id summary (snapshot (:item summary)))))
                    item-summaries)
        requirements (into {} (map (juxt :item :consent)) items)
        {:keys [command draft-command]} (reconcile/recovery-plan ctx run requirements)
        blocked? (or unavailable? (some #(or (seq (:blockers %))
                                             (some #{:unknown-mr :unknown-remote} (:uncertainties %))) items))
        data (merge (select-keys run [:skills-dir])
                    {:id id :status status :offline offline? :items (mapv #(dissoc % :consent) items)
                     :command (when-not blocked? command) :draft-command draft-command})]
    {:data data
     :text (str/join "\n" (concat [(str "Resume draft " id "  " (name status) (when offline? "  offline")
                                        (when-let [dir (:skills-dir run)] (str "  skills-dir=" dir)))]
                                  (mapcat item-lines items)
                                  [(if blocked? (str "Recheck with " draft-command)
                                       (str "After review, run " command))
                                   "Resume checks live state again."]))}))
