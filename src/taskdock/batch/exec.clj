(ns taskdock.batch.exec
  "Per-item execution pipeline for acquired items: worker prompt assembly, launching and
  verifying the worker across :no-repo / :own-branch / :shared-branch modes, pushing verified
  commits, crash-safe runner-owned MR publication (:opening -> :opened -> :linked -> :verified),
  and completion transitions."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.batch.follow-ups :as follow-ups]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.publication :as pubdiag]
            [taskdock.batch.quota :as bquota]
            [taskdock.batch.store :as bstore]
            [taskdock.batch.review :as review]
            [taskdock.batch.review-history :as history]
            [taskdock.batch.skills :as skills]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.githost.write :as mr-write]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.store.files :as files]
            [taskdock.tickets.write :as ticket-write]
            [taskdock.util :as u]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes])
  (:import [java.util.concurrent LinkedBlockingQueue]))

;; ------------------------------------------------------------- worker prompt & verification

;; A free-form explanation can contain credentials even on a single short line.
(def ^:private blockers
  ["tests failed" "build failed" "service unavailable" "missing dependency"
   "access denied" "needs a decision" "unrelated change" "cannot verify"])

(def ^:private blocker-pattern
  ;; Match only the listed prefix, never the explanation that follows it.
  (re-pattern (str "(?U)^BLOCKED (" (str/join "|" (map #(java.util.regex.Pattern/quote %) blockers))
                   ")(?=$|[\\s\\p{Punct}])")))

(defn- recovery-prompt
  "Tell a replacement worker what was in the checkout before it started."
  [id found]
  (let [limit 200
        more (- (count found) limit)]
    (str "An earlier worker on this item stopped. The checkout has uncommitted changes, listed below. "
         "They may be its unfinished work, but Git cannot show who made them. "
         "Before you edit anything, inspect every change (git status, git diff, git diff --cached and "
         "the untracked files) and check it against " id ". "
         "If any change is unrelated, or you cannot tell, leave all of them as they are, commit nothing "
         "and reply BLOCKED unrelated change. Otherwise continue from them and finish the item. "
         "Never stash, reset, clean or delete them. Stage files by name after you review them, never "
         "with git add -A, git add . or git commit -a. The runner checks that your commits include "
         "every listed path. Do not commit a file just to pass that check: if one does not belong in "
         "a commit, reply BLOCKED unrelated change.\n"
         "Changes (Git status letters, then the path):\n"
         ;; pr-str keeps an odd file name on one line, inside its quotes.
         (str/join (for [[status path] (take limit found)] (str status " " (pr-str path) "\n")))
         (when (pos? more) (str "and " more " more, see git status --untracked-files=all\n")))))

(defn- side-effect-retry-prompt
  "Build the non-sensitive writes.log audit summary and/or external-gate warning for a
  replacement worker started via --retry-item ID."
  [{:keys [grants]} {:keys [side-effect-retry? audit-entries]}]
  (when side-effect-retry?
    (let [audited-g (policy/audited-worker-grants grants)
          ext-g (policy/external-worker-grants grants)
          audited-str (str/join ", " (sort (map name audited-g)))
          ext-str (str/join ", " (sort (map name ext-g)))
          audited-text (when (seq audited-g)
                         (if (seq audit-entries)
                           (str "An earlier worker on this item stopped after running with remote-write grants ("
                                audited-str "). Audited writes recorded in writes.log (metadata only):\n"
                                (str/join "\n" (policy/format-audit-summary-lines audit-entries))
                                "\nReconcile live state on the server before taking any further remote write actions "
                                "so you do not duplicate writes.\n")
                           (str "An earlier worker on this item stopped after running with remote-write grants ("
                                audited-str "). No audit entries were recorded in writes.log, but the worker may have "
                                "crashed before flushing the log. Check live state on the server before repeating "
                                "any remote write actions.\n")))
          ext-text (when (seq ext-g)
                     (str "An earlier worker on this item stopped after starting with external grants ("
                          ext-str "). Verify current external state before repeating any non-idempotent action.\n"))]
      (str audited-text ext-text))))

(defn- worker-grants-prompt
  "Describe only this item's worker-authorized gates and enforce runner-owned boundaries."
  [{:keys [id mode grants]}]
  (let [wgrants (policy/worker-grants grants)
        audited-g (policy/audited-worker-grants grants)
        ext-g (policy/external-worker-grants grants)
        extra (disj wgrants :commit)
        audited-str (str/join ", " (sort (map name audited-g)))
        ext-str (str/join ", " (sort (map name ext-g)))]
    (if (= :no-repo mode)
      (str (if (seq wgrants)
             (str "Authorized worker gates for this item: "
                  (str/join ", " (sort (map name wgrants))) ". ")
             "No write gates are authorized for you on this item. ")
           (when (seq audited-g)
             (str "For Taskdock-mediated writes (" audited-str "), always pass --item " id ". "))
           (when (seq ext-g)
             (str "Authorized external gates: " ext-str ". "))
           "The runner owns Taskdock item lifecycle (claim, grant, done, block, release). "
           "Do not change Taskdock item state. ")
      (let [post-mr-note? (policy/post-mr-ticket-note? grants)]
        (str "The runner owns the claim, locks, grants, push, open-mr"
             (when post-mr-note? ", post-MR ticket-note")
             " and Taskdock item lifecycle (claim, grant, done, block, release). "
             "Do not push, open or edit MRs"
             (when post-mr-note? ", post ticket notes")
             ", or change Taskdock item state. "
             (if (seq extra)
               (str "Authorized worker gates for this item: local commit, "
                    (str/join ", " (sort (map name extra))) ". ")
               "Only local scoped commits are authorized for you. No other remote writes. ")
             (when (seq audited-g)
               (str "For Taskdock-mediated writes (" audited-str "), always pass --item " id ". "))
             (when (seq ext-g)
               (str "Authorized external gates: " ext-str ". ")))))))

(defn- workspace-instructions [workspace agent]
  ;; Copilot's path checks can exclude the workspace even with read tools enabled.
  (if (= agent "copilot")
    (apply str (for [file ["AGENTS.md" "RULES.md"]
                     :let [path (fs/path workspace file)]
                     :when (fs/exists? path)]
                 (str "\nWorkspace instructions from " path ":\n" (slurp (str path)) "\n")))
    (str "Read " (fs/path workspace "AGENTS.md") " and RULES.md if present. ")))

(defn- prompt
  "Build the full prompt sent to the worker CLI on stdin for one item attempt."
  [{run-id :id :keys [workspace instructions]} {:keys [mode branch grants ticket-note-target] :as item-facts} {:keys [by agent scratch]}
   cursor-head it current-head found retry-ctx]
  (let [id (:id it)
        work-dir (bgit/item-work-dir item-facts)]
    (str "Handle only " id " as " by ". " (workspace-instructions workspace agent)
         (when (not= :no-repo mode) "Read the repository instructions.")
         "\n"
         "Use your private scratch directory " scratch
         " for build logs, message drafts and temporary scripts, including test scripts. "
         (when (not= :no-repo mode) "Never put these files in the checkout. ")
         "Keep them out of Git.\n"
         (follow-ups/instructions scratch)
         (if (= :no-repo mode)
           (str "The user chose unattended repo-free execution in an isolated scratch directory (not a Git checkout). No questions. "
                (worker-grants-prompt item-facts)
                "Finish or stop all background work before you reply, and make the READY or BLOCKED line your last message. "
                "On success reply on one line READY [tests=passed] <summary and verification> "
                "(or READY <summary>, or [tests=not-run] if you skipped tests). ")
           (str "The user chose unattended execution on " branch ". No questions, branch changes, PRs or MRs. "
                "Do not read the .git file or directory directly. Use git status for changes and "
                "git rev-parse for repository metadata (e.g. git rev-parse HEAD). "
                (worker-grants-prompt item-facts)
                "Do not include taskdock item IDs in commit messages or MR text. "
                (if (:shared-mr item-facts)
                  "Make a separate commit for this item. Write a public subject suitable for the combined MR summary. "
                  (when (contains? grants :open-mr)
                    "Make one clean commit whose subject and body will be used as the merge request title and description. "))
                (when (policy/post-mr-ticket-note? grants)
                  (let [draft-path (str (bstore/ticket-note-draft-path run-id id))]
                    (str "Write the ticket note draft for " ticket-note-target " to " draft-path
                         " (outside the Git checkout) instead of calling `taskdock ticket note`. "
                         "Use " policy/mr-url-placeholder " where the merge request link should appear "
                         "(if omitted, the runner prepends the MR URL at the top). "
                         "Do not add test results or the commit SHA (the MR already shows them). "
                         "The runner posts this note after verifying the MR; leaving the draft file missing or blank fails the item. ")))
                "Verify existing behavior, implement, test, review the public diff and commit. "
                (if (= :own-branch mode)
                  (str "On this item's branch you may amend only an unpushed commit you made in this attempt. "
                       "Never amend a pushed commit, a commit from before this attempt (including an earlier attempt), "
                       "or another item's commit. No empty commits. ")
                  "No amend or empty commits. ")
                ;; The clean-tree check does not see these files, so a stray `git add -A` would commit and
                ;; push the item's state without any warning.
                "Stage the files you commit by name, never with git add -A, git add . or git commit -a. "
                "Leave Taskdock's own files out of your commits, even if git status lists them: "
                (str/join ", " (map pr-str (bgit/own-paths {:repo work-dir :workspace workspace}))) ". "
                "Finish or stop all background work before you reply, and make the READY or BLOCKED line your last message. "
                "On success reply on one line READY <full HEAD SHA> [tests=passed] <summary and verification>. "
                "Use [tests=not-run] instead if you skipped the tests. "
                "If tests still fail, reply READY <full HEAD SHA> [tests=baseline-failures] <comma-separated test identifiers> "
                "only if you ran the same tests on the unchanged base commit " cursor-head
                " and every failure occurred there in the same way. List all failing tests by name, without spaces or prose. "
                "[tests=passed] is wrong in this case. For any new, different or unconfirmed failure reply BLOCKED tests failed. "))
         (when (= :no-repo mode) "If tests still fail reply BLOCKED tests failed. ")
         policy/test-metrics-prompt
         "If blocked reply BLOCKED <reason>. Put the reason first, before any explanation. "
         "Choose one exact reason from this list (" (str/join ", " blockers) "). "
         policy/decision-prompt "\n"
         (when (and cursor-head (not= cursor-head current-head))
           (str "Review every commit and diff in " cursor-head ".." current-head " against this item. "
                "Reply BLOCKED if any change is unrelated or you cannot verify it. "
                "Complete only missing work. If already complete, test and report READY at the existing HEAD.\n"))
         (side-effect-retry-prompt item-facts retry-ctx)
         (when (seq found) (recovery-prompt id found))
         (when instructions
           (str "\nShared batch instructions (the runner's restrictions, grants and reply format above take precedence):\n"
                instructions "\n\nAssigned item follows.\n"))
         (item/render (:doc it)))))

;; ------------------------------------------------------------- ownership & post-worker checks

(defn check-result!
  "Verify live item `it` still matches the verified work-digest recorded in `ready`."
  [ready it]
  (policy/check! (= (:work-digest ready) (policy/work-digest it))
                 (str (:id it) " changed since verification. Inspect the item and commits before resuming.")))

(defn check-owner!
  "Verify the runner's session still holds the claim, all effective resource locks, and the
  expected worker-only grants on the item. Returns the reloaded live item."
  [ws {:keys [id grants locks execution] :as item-facts}]
  (let [by (:by execution)
        it (files/get-item! ws id)
        held (into #{} (keep #(when (= by (:holder %)) (:name %)))
                   (lock/list-locks (:locks-dir ws)))
        expected-locks (if (some? locks)
                         locks
                         (bplan/derive-effective-locks! ws item-facts (:resources it)))]
    (policy/check! (and (= :in-progress (:state it)) (= by (:claimed-by it))) (str "lost claim on " id))
    (policy/check! (every? held expected-locks) (str "lost resource lock for " id))
    (policy/check! (= (policy/worker-grants grants) (writes/item-grants it)) (str "unexpected grants on " id))
    it))

(defn release-item-session!
  "Release every lock held by `by` (including repo locks when skipping an in-progress item)
  and end the session."
  [ctx by]
  (when by
    (cmd/lock-release (assoc ctx :by by :args [] :opts {:all true}))
    (cmd/session-end (assoc ctx :by by :args [] :opts {}))))

(defn- ticket-create-entry? [by id entry]
  (and (= by (:by entry))
       (= id (:item entry))
       (= "ticket-create" (:gate entry))
       (= "create" (get-in entry [:change :op]))))

(defn verify-post-worker-item!
  "Verify that any change to the item file during worker/run is accounted for exclusively by
  confirmed worker-authorized `ticket create` entries in writes.log since log-offset.
  Returns the accepted work-digest for :execution :ready, or fails with exit 4."
  [ws {:keys [id grants execution]} pre-it log-offset]
  (let [by (:by execution)
        wgrants (policy/worker-grants grants)
        current (files/get-item! ws id)
        pre-digest (policy/work-digest pre-it)
        cur-digest (policy/work-digest current)
        entries (try
                  (writes/read-audit-since ws (or log-offset 0))
                  (catch clojure.lang.ExceptionInfo e
                    (u/fail! u/exit-manual (ex-message e)
                             {::policy/safe-reason "writes.log verification failed"})))
        by-item (filterv #(and (= by (:by %)) (= id (:item %))) entries)
        creates (filterv #(ticket-create-entry? by id %) by-item)
        unconfirmed (filterv #(or (get-in % [:change :unconfirmed])
                                  (seq (get-in % [:change :unconfirmed-links])))
                             by-item)
        confirmed-refs (vec (keep (fn [e]
                                    (let [r (:ref e)]
                                      (when (and (string? r) (not (str/blank? r)))
                                        r)))
                                  creates))]
    (when (seq unconfirmed)
      (let [create-unconfirmed? (some #(ticket-create-entry? by id %) unconfirmed)]
        (u/fail! u/exit-manual
                 (str id ": unconfirmed " (if create-unconfirmed? "ticket create" "remote write")
                      " or link recorded in writes.log; "
                      "inspect the " (if create-unconfirmed? "tracker" "server") " and item before resuming")
                 {::policy/safe-reason (if create-unconfirmed?
                                         "unconfirmed ticket create in writes.log"
                                         "unconfirmed remote write in writes.log")})))
    (if (= cur-digest pre-digest)
      (do
        ;; Confirm zero confirmed ticket-create entries are unexpectedly missing from Related:.
        (when (seq confirmed-refs)
          (let [expected-doc (reduce (fn [doc ref] (:doc (cmd/add-related doc [ref])))
                                     (:doc current) confirmed-refs)]
            (when (not= cur-digest (policy/work-digest {:doc expected-doc}))
              (u/fail! u/exit-manual
                       (str id ": confirmed ticket create in writes.log ("
                            (str/join ", " confirmed-refs)
                            ") is missing from Related:; inspect before resuming")
                       {::policy/safe-reason "ticket create missing from Related:"}))))
        cur-digest)
      (do
        (when-not (contains? wgrants :ticket-create)
          (u/fail! u/exit-manual
                   (str id " changed during worker run without ticket-create grant; "
                        "inspect the item before resuming")
                   {::policy/safe-reason "item changed during worker run"}))
        (when (empty? confirmed-refs)
          (u/fail! u/exit-manual
                   (str id " changed during worker run without a confirmed ticket-create entry in writes.log; "
                        "inspect the item before resuming")
                   {::policy/safe-reason "item changed without confirmed ticket-create"}))
        (let [expected-doc (reduce (fn [doc ref] (:doc (cmd/add-related doc [ref])))
                                   (:doc pre-it) confirmed-refs)]
          (if (= (policy/work-digest {:doc expected-doc}) cur-digest)
            cur-digest
            (u/fail! u/exit-manual
                     (str id " changed during worker run beyond confirmed ticket-create links ("
                          (str/join ", " confirmed-refs)
                          "); inspect the item before resuming")
                     {::policy/safe-reason "item changed beyond ticket-create links"})))))))

(defn- verify-item-and-record!
  "Run verify-post-worker-item!, persisting :execution :verify-failed on exit-4 failures so
  plain agent resume never silently auto-retries past an unauthorized edit or corrupt log."
  [ws run-atom save-lock id item-facts pre-it log-offset]
  (try
    (verify-post-worker-item! ws item-facts pre-it log-offset)
    (catch clojure.lang.ExceptionInfo e
      (when (= u/exit-manual (u/exit-code e))
        (bstore/swap-save! run-atom save-lock
                           assoc-in [:items id :execution :verify-failed]
                           (or (::policy/safe-reason (ex-data e)) (ex-message e))))
      (throw e))))

(defn- registered-workspace-name
  "Return the registered workspace name if ws's canonical root is in user-config's registry,
  else nil."
  [ctx ws]
  (let [root (bgit/canonicalize-existing-prefix (:root ws))]
    (some (fn [[n p]]
            (when (= root (bgit/canonicalize-existing-prefix p)) n))
          (config/registry (:user-config ctx)))))

(defn- stop-worker! [reason recovery & [blocker]]
  ;; Keep the parsed category separate from the transcript hint. Only a
  ;; fresh worker reply can raise an attention event, never saved prose.
  (u/fail! u/exit-error reason (cond-> {::policy/failure (str reason ". " recovery)}
                                 blocker (assoc ::blocker blocker))))

(defn- transcript-hint [{:keys [agent session by]}]
  (if session
    (str "See the transcript of worker session " session
         (when-let [command (worker/resume-command agent session)]
           (str " (" command ")")))
    (str "See the worker transcript (taskdock session " by ")")))

(defn- run-observed! [run-atom save-lock {:keys [item] :as worker-ctx} prompt]
  ;; Never block the event reader on disk: the next event can revoke permission.
  ;; Coalesce bursts into one save per second. A quiet worker leaves the writer
  ;; blocked on take, and the final signal flushes the last event before exit.
  (let [latest (atom nil)
        changed (LinkedBlockingQueue. 1)
        finished (promise)
        observe! (fn [kind]
                   (reset! latest {:last-event kind :last-event-ms (u/epoch-ms)})
                   (.offer changed true))
        writer (future
                 (loop [saved nil]
                   (.take changed)
                   (let [done? (realized? finished)
                         event @latest]
                     (when (not= saved event)
                       ;; Activity is advisory. A missed update must not stop the CLI.
                       (try (bstore/swap-save! run-atom save-lock bstore/update-item-attempt item event)
                            (catch Exception _ nil)))
                     (when-not done?
                       (deref finished 1000 nil)
                       (recur event)))))]
    (try
      ;; Verify even a failed attempt before accepting an answer or retrying
      ;; on another provider. Never roll back edits in the operator's folder.
      (skills/check! @run-atom)
      (try
        (worker/run (assoc worker-ctx :on-event observe!) prompt)
        (finally (skills/check! @run-atom)))
      (finally
        (deliver finished true)
        (.offer changed true)
        @writer))))

(defn- parse-worker-reply [answer no-repo?]
  (let [[_ sha summary] (if no-repo?
                          (when-let [[_ s] (re-matches #"READY (.+)" (or answer ""))]
                            [answer nil (str/trim s)])
                          (re-matches #"READY ([a-f0-9]{40}|[a-f0-9]{64}) (.+)" (or answer "")))
        blocker (when (re-find #"^BLOCKED ." (or answer ""))
                  (or (second (re-find blocker-pattern answer)) "other blocker"))
        ;; Strip the optional block before validating the summary (including
        ;; baseline names). Never swallow a second, conflicting status marker.
        [_ marker raw tail] (re-matches #"(\[tests=[a-z-]+\]|BLOCKED tests failed) +\[metrics(?: ([^\[\]\r\n]*))?\]( .*)?"
                                        (or summary answer ""))
        summary (if (and summary marker) (str marker tail) summary)
        tests (if (= blocker "tests failed") :failed (policy/test-outcome summary))]
    {:sha sha :summary summary :tests tests
     :test-metrics (policy/test-metrics tests raw)
     :blocker (if (= :failed tests) "tests failed" blocker)}))

(defn- record-worker-exit [run id agent provider-error pool {:keys [tests test-metrics]}]
  ;; Publish exhaustion with the exit facts, before failure cleanup can free a
  ;; lock for the scheduler.
  (let [fields (cond-> {:worker-ended (u/epoch-ms)}
                 (#{:passed :not-run :failed :baseline-failures} tests) (assoc :tests tests)
                 test-metrics (assoc :test-metrics test-metrics)
                 provider-error (assoc :provider-error provider-error))
        exhausted? (= :quota-exhausted (:category provider-error))]
    (-> run
        (assoc-in [:items id :execution :worker-proc] nil)
        (bstore/update-item-attempt id fields)
        (assoc-in [:items id :execution :worker-exited?] true)
        (cond-> exhausted? (bquota/record-exhaustion pool agent id provider-error)))))

(defn- invoke-worker! [ws run-atom save-lock {:keys [item by] :as worker-ctx} prompt pool]
  ;; Only the adapter's allowlisted facts and runner-generated failure may reach history.
  ;; Process exceptions themselves can contain the prompt or other private data.
  (let [{:keys [answer failure provider-error]}
        (try
          {:answer (run-observed! run-atom save-lock worker-ctx prompt)}
          (catch Exception e
            {:failure (or (::worker/failure (ex-data e)) "worker crashed or could not start")
             :provider-error (or (::worker/provider-error (ex-data e)) {:category :unknown})}))
        reply (parse-worker-reply answer (:no-repo? worker-ctx))
        saved (bstore/swap-save! run-atom save-lock record-worker-exit item (:agent worker-ctx) provider-error pool reply)
        attempt (peek (get-in saved [:items item :history]))]
    (follow-ups/collect! ws run-atom save-lock item)
    (when failure
      (when (= item (get-in saved [:quota-pause :item]))
        (u/warn! (bstore/describe-quota-pause (:id saved) (:quota-pause saved))))
      (let [{:keys [category http-status reset-at]} provider-error
            session (:session attempt)]
        (stop-worker! (str "worker process failed: " failure " (" (name category)
                           (when http-status (str ", HTTP " http-status))
                           (when reset-at (str ", reset " reset-at)) ")")
                      (if (= "antigravity" (:agent attempt))
                        (transcript-hint attempt)
                        (str "Check " (if session "worker" "taskdock") " session " (or session by)
                             " and CLI access")))))
    (assoc reply :answer answer :attempt attempt)))

(defn- check-recovered!
  "Every path that was dirty before the worker must be in its commits. A clean tree alone could
  also mean that the worker threw a change away."
  [repo before sha found]
  (when (seq found)
    (let [committed (set (bgit/nul-split (bgit/run-git repo nil nil "diff" "--name-only" "-z" "--no-renames"
                                                       "--ignore-submodules=none" before sha)))
          missing (remove committed (map second found))]
      (when (seq missing)
        (bgit/warn-paths! "not in the worker's commits" missing)
        (u/fail! u/exit-error "the commits leave out changes that were in the checkout")))))

(defn- verify-commits! [target base-sha before sha found]
  (let [own-branch? (= :own-branch (:mode target))]
    (try
      (policy/check! (= sha (bgit/head target)) "reported SHA differs from HEAD")
      (when own-branch?
        (policy/check! (bgit/descends? (:repo target) base-sha sha) "HEAD does not descend from base"))
      (policy/check! (bgit/descends? (:repo target) before sha) "worker rewrote earlier commits")
      (when own-branch?
        (policy/check! (not= sha base-sha) "no new commits over base")
        (when (not= before base-sha)
          (bgit/check-no-own-paths-committed! target base-sha sha)))
      (bgit/check-no-own-paths-committed! target before sha)
      (check-recovered! (:repo target) before sha found)
      ;; Preserve identities so a report can deduplicate overlapping branches offline.
      ;; A missing statistic must never cause a verified worker to be rerun.
      (when base-sha
        (if (= base-sha sha)
          []
          (try
            (str/split-lines (bgit/git (:repo target) "rev-list" (str base-sha ".." sha)))
            (catch Exception _ nil))))
      (catch Exception e
        (stop-worker! (str "verification failed: " (if (u/exit-code e) (ex-message e) "cannot check HEAD"))
                      "Inspect the branch, commits and working tree")))))

(defn- worker-result
  "Check the parsed worker reply and verify Git state
  (HEAD, ancestry, own-paths, and recovered paths) for repository items."
  [{:keys [answer attempt sha summary tests blocker]} target base-sha before found]
  (let [no-repo? (= :no-repo (:mode target))]
    (when-let [reason blocker]
      (let [decision? (= reason "needs a decision")
            summary (when decision? (policy/decision-summary answer))]
        ;; Keep the category independent of any detail for attention notifications.
        (stop-worker! (str "BLOCKED: " reason (when summary (str " (" summary ")")))
                      (str (when decision? "Resolve the decision outside the batch before resuming. ")
                           (transcript-hint attempt))
                      reason)))
    (when (or (= :malformed tests) (and no-repo? (= :baseline-failures tests)))
      (stop-worker! "malformed worker reply" "Check the READY or BLOCKED reply format"))
    (if no-repo?
      {:sha nil
       :summary summary
       :verification (str "verified"
                          (case tests
                            :passed "; worker: tests passed"
                            :not-run "; worker: tests not run"
                            nil))}
      (let [commit-shas (verify-commits! target base-sha before sha found)]
        ;; Keep free-form prose out of history.
        (cond-> {:sha sha
                 :summary summary
                 :verification (str "clean HEAD"
                                    (case tests
                                      :baseline-failures "; worker: baseline failures"
                                      :passed "; worker: tests passed"
                                      :not-run "; worker: tests not run"
                                      nil))}
          commit-shas (assoc :commit-shas commit-shas))))))

(defn- found-changes!
  "The uncommitted changes to hand to the next worker. Refuse them unless the user asked to
  recover them and a worker was interrupted on this item."
  [item-facts target recover?]
  (let [id (:id item-facts)
        wt-note (when-let [wt (:worktree item-facts)] (str " in worktree " wt))
        found (vec (bgit/changes target))]
    (when (seq found)
      (when-not (and recover? (policy/interrupted? item-facts))
        (bgit/warn-paths! "uncommitted changes" (map second found)))
      (policy/check! (policy/interrupted? item-facts)
                     (str policy/dirty-worktree-msg wt-note
                          (when recover?
                            (str ". No worker was interrupted on " id ", so there is nothing to recover"))))
      (policy/check! recover?
                     (str policy/dirty-worktree-msg wt-note)))
    found))

(defn ensure-existing-worktree!
  "Ensure a previously created :own-branch worktree exists on disk. If its directory was
  removed while its local branch still exists, recreate it cleanly under git-meta-lock and
  persist the canonical path. Returns the canonical worktree path (or nil if not a worktree)."
  [run-atom save-lock id {:keys [repo worktree branch]}]
  (when worktree
    (if (fs/exists? worktree)
      (str (fs/canonicalize worktree))
      (do
        (bgit/with-git-meta-lock repo
          (fn []
            (policy/check! (bgit/local-branch-exists? repo branch)
                           (str "expected local branch " branch " does not exist in " repo))
            (bgit/git repo "worktree" "prune")
            (fsx/ensure-dir! (fs/parent worktree))
            (bgit/git repo "worktree" "add" (str worktree) branch)))
        (let [canon (str (fs/canonicalize worktree))]
          (bstore/swap-save! run-atom save-lock assoc-in [:items id :worktree] canon)
          canon)))))

;; ------------------------------------------------------------- unified worker execution

(defn- launch-and-verify!
  "Launch the worker and verify its reply against the checkout and item."
  [{:keys [ws] :as ctx} run-atom save-lock id it
   {:keys [work-dir branch no-repo? target base-sha before prompt-cursor-head found retry-ctx
           phase review-context members planning? update-before-launch]}]
  ;; A verified result can drift between scheduling and acquisition. Never
  ;; turn a publication-only dispatch into an unadmitted worker launch.
  (policy/check! (:worker-dispatch? ctx) (str id " changed since verification. Review before retrying."))
  (let [settings (:worker-settings ctx)
        scratch (if no-repo? work-dir (bstore/reset-scratch-dir! (:id @run-atom) id))
        ;; Scratch is reset on retry. Never embed host prose in the prompt,
        ;; command line, checkpoint or the worker's environment.
        _ (when review-context
            (fsx/atomic-write! (fs/path scratch "review-context.json") (json/generate-string review-context)))
        log-offset (writes/audit-offset ws)
        updated (bstore/swap-save!
                 run-atom save-lock
                 (fn [r]
                   ;; Git setup can outlast a sibling's quota failure. Serialize
                   ;; admission with record-worker-exit so only workers already
                   ;; marked started can continue after the pause.
                   (when (bquota/stale-selection? ctx r)
                     (throw (ex-info "dispatch paused" {::dispatch-paused true})))
                   (let [prior (peek (get-in r [:items id :history]))
                         ;; Each CLI turn owns its session and timing.
                         r (if (and (= :review phase) (:worker-ended prior))
                             (-> r
                                 (bstore/update-item-attempt id {:ended (:worker-ended prior) :outcome :done})
                                 (bstore/append-item-attempt id (merge (select-keys prior [:by])
                                                                       {:started (u/epoch-ms) :outcome :running})))
                             r)
                         r' (-> r
                                ;; An explicit nil distinguishes a silent worker from a legacy attempt.
                                (bstore/update-item-attempt id (assoc settings :kind :worker
                                                                      :worker-started (u/epoch-ms) :last-event-ms nil))
                                (assoc-in [:items id :execution :stage] :worker-started)
                                (assoc-in [:items id :pending-follow-ups]
                                          (follow-ups/source-mrs ws it (get-in r [:items id])))
                                (assoc-in [:items id :execution :worker-exited?] false)
                                (assoc-in [:items id :execution :worker-proc] nil)
                                (assoc-in [:items id :execution :writes-log-offset] log-offset)
                                (update-in [:items id :execution :first-writes-log-offset]
                                           #(if (some? %) % log-offset))
                                (update-in [:items id :execution] dissoc :verify-failed)
                                (assoc-in [:items id :execution :worker-digest] (policy/work-digest it))
                                (assoc-in [:items id :execution :before-sha] before)
                                (assoc-in [:items id :execution :ready] nil))]
                     (if update-before-launch (update-before-launch r') r'))))
        updated-item (get-in updated [:items id])
        record-session! #(bstore/swap-save! run-atom save-lock bstore/update-item-attempt id {:session %})
        record-start! #(bstore/swap-save! run-atom save-lock
                                          assoc-in [:items id :execution :worker-proc] %)
        worker-ctx (cond-> {:id (:id updated)
                            :scratch scratch
                            :agent (:agent settings)
                            :reasoning (:reasoning settings)
                            :workspace (:workspace updated)
                            :workspace-name (registered-workspace-name ctx ws)
                            :grants (case phase :review #{} :resolve #{:commit} (:grants updated-item))
                            :repo work-dir
                            :branch branch
                            :by (get-in updated-item [:execution :by])
                            :item id
                            :on-start record-start!
                            :on-session record-session!}
                     members (assoc :review-group? true)
                     no-repo? (assoc :no-repo? true)
                     (:skills-dir updated) (assoc :skills-dir (:skills-dir updated)))
        p (cond
            members (str (review/group-prompt updated updated-item worker-ctx members planning?
                                              (workspace-instructions (:workspace updated) (:agent worker-ctx)))
                         (item/render (:doc it)))
            phase
            (str (review/prompt updated updated-item (assoc worker-ctx :review-context review-context) phase before
                                (workspace-instructions (:workspace updated) (:agent worker-ctx)))
                 (item/render (:doc it)))
            :else (prompt updated updated-item worker-ctx prompt-cursor-head it before found retry-ctx))
        p (if-let [dir (:skills-dir updated)]
            (str "Use applicable skills from " (pr-str dir) ". Leave that folder unchanged. "
                 (if no-repo?
                   (str "Work only in " (pr-str scratch) ". ")
                   (str "The assigned checkout is " (pr-str work-dir) ". "
                        "Use it for all repository reads, Git commands and any permitted builds or tests. "))
                 "These instructions do not grant any additional permissions.\n" p)
            p)
        reply (invoke-worker! ws run-atom save-lock worker-ctx p (get-in ctx [:agent-settings :pool]))
        result (worker-result reply target base-sha before found)
        _ (when members (policy/check! (= before (:sha reply)) "wrong review group reply"))
        verified-digest (verify-item-and-record! ws run-atom save-lock id updated-item it log-offset)]
    (assoc result :work-digest verified-digest)))

(defn- accept-commit!
  "Recheck the reviewed commit under the item's locks. Preserve the worker's test outcome."
  [facts it {:keys [target base-sha before retry-ctx]}]
  (let [sha (:accept-sha retry-ctx)
        digest (policy/work-digest it)
        execution (:execution facts)]
    (policy/check! (= sha before) "reviewed SHA differs from branch tip")
    (policy/check! (not= sha base-sha) "no new commits over base")
    ;; Older checkpoints predate the worker snapshot. Acceptance there covers
    ;; the current item and the exact commit the user supplied.
    (when-let [original (:worker-digest execution)]
      (policy/check! (= original digest) "item changed since worker launch"))
    {:sha sha :work-digest digest :accepted? true
     :commit-shas (verify-commits! target base-sha (or (:before-sha execution) base-sha) sha [])
     :summary "Accepted existing commit after worker blocker"
     :verification "accepted existing commit"}))

(defn- run-worker-attempt!
  "Checkpoint verified work from a new worker or an explicitly accepted branch tip."
  [{:keys [ws] :as ctx} run-atom save-lock id it {:keys [retry-ctx prompt-cursor-head] :as setup}]
  (let [accept? (:accept-sha retry-ctx)
        result (if accept?
                 (accept-commit! (get-in @run-atom [:items id]) it setup)
                 (launch-and-verify! ctx run-atom save-lock id it setup))
        updated-item (get-in @run-atom [:items id])]
    (when (= :shared-branch (:mode updated-item))
      (when (:shared-mr updated-item)
        (policy/check! (not= prompt-cursor-head (:sha result)) "no new commits for shared MR item"))
      (bgit/check-shared-amends! updated-item prompt-cursor-head (:sha result)))
    (check-owner! ws updated-item)
    (bstore/swap-save! run-atom save-lock
                       (fn [r]
                         (-> r
                             (bstore/update-item-attempt id (cond-> (select-keys result [:sha :verification])
                                                              accept? (assoc :kind :accept)))
                             (assoc-in [:items id :execution :stage] :verified)
                             (update-in [:items id :execution] dissoc :verify-failed :first-writes-log-offset)
                             (assoc-in [:items id :execution :ready] result))))))

(defn- work-no-repo!
  "Prepare a clean scratch directory and run a :no-repo worker attempt."
  [ctx run-atom save-lock id it retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        _ (when (policy/interrupted? item-facts)
            (u/warn! (str id ": retrying no-repo item in a fresh scratch directory")))
        scratch (bstore/reset-scratch-dir! (:id run) id)]
    (run-worker-attempt!
     ctx run-atom save-lock id it
     {:work-dir scratch
      :branch nil
      :no-repo? true
      :target {:mode :no-repo :repo scratch :workspace (:workspace run)}
      :retry-ctx retry-ctx
      :update-before-launch #(assoc-in % [:items id :publication] {:stage :pending :pushed-sha nil})})))

(defn- prepare-own-branch-fresh!
  "Fetch/resolve base SHA, verify local and remote branch names are unused, and create the
  new branch (in a private worktree when wt-path is non-nil, else in-place)."
  [run-atom save-lock id run {:keys [repo branch base]} wt-path push?]
  (let [check-and-resolve!
        (fn []
          (let [bsha (bgit/resolve-and-fetch-base-sha! repo base)]
            (policy/check! (not (bgit/local-branch-exists? repo branch))
                           (str "local branch already exists: " branch))
            (when push?
              (policy/check! (str/blank? (bgit/remote {:repo repo :branch branch :push? true}))
                             (str "remote branch already exists: " branch)))
            bsha))]
    (if wt-path
      ;; Private worktree mode: never touches or checks cleanliness of main checkout :repo.
      (let [resolved-base-sha
            (bgit/with-git-meta-lock repo
              (fn []
                (let [bsha (check-and-resolve!)]
                  (fsx/ensure-dir! (fs/parent wt-path))
                  (bgit/git repo "worktree" "add" "-b" branch (str wt-path) bsha)
                  bsha)))
            canon-wt (str (fs/canonicalize wt-path))]
        (bstore/swap-save! run-atom save-lock
                           (fn [r]
                             (-> r
                                 (assoc-in [:items id :worktree] canon-wt)
                                 (assoc-in [:items id :execution :base-sha] resolved-base-sha)
                                 (assoc-in [:items id :execution :before-sha] resolved-base-sha))))
        [canon-wt resolved-base-sha resolved-base-sha []])
      ;; In-place mode: require clean working tree before creating and switching to the branch.
      (let [target {:mode :own-branch :repo repo :branch branch :workspace (:workspace run) :push? push?}
            dirty-found (vec (bgit/changes target))]
        (when (seq dirty-found)
          (bgit/warn-paths! "uncommitted changes" (map second dirty-found))
          (u/fail! u/exit-error policy/dirty-worktree-msg))
        (let [resolved-base-sha (check-and-resolve!)]
          (bgit/git repo "checkout" "-b" branch resolved-base-sha)
          (bstore/swap-save! run-atom save-lock
                             (fn [r]
                               (-> r
                                   (assoc-in [:items id :execution :base-sha] resolved-base-sha)
                                   (assoc-in [:items id :execution :before-sha] resolved-base-sha))))
          [repo resolved-base-sha resolved-base-sha []])))))

(defn- prepare-own-branch-retry!
  "Reuse (or recreate if deleted) an existing :own-branch worktree/checkout, verify branch
  ancestry from base-sha, and collect any authorized uncommitted changes."
  [run-atom save-lock id run {:keys [repo branch execution] :as item-facts} wt-path push? recover?]
  (let [existing-base-sha (:base-sha execution)
        work-dir (if wt-path
                   (ensure-existing-worktree! run-atom save-lock id (assoc item-facts :worktree wt-path))
                   repo)
        facts-for-changes (if wt-path (assoc item-facts :worktree work-dir) item-facts)
        target {:mode :own-branch :repo work-dir :branch branch :workspace (:workspace run) :push? push?}]
    (bgit/ensure-own-branch-checked-out! target)
    (let [cur-head (bgit/branch-head target)
          found (found-changes! facts-for-changes target recover?)]
      ;; Check the interrupted attempt before the next launch replaces :before-sha.
      (bgit/check-own-history! item-facts cur-head)
      [work-dir existing-base-sha cur-head found])))

(defn- work-own-branch!
  "Prepare or resume an :own-branch branch (in-place or in an isolated Git worktree), launch
  the worker, verify Git conditions plus taskdock own-paths and item-digest integrity, and
  checkpoint :verified."
  [ctx run-atom save-lock id it recover? retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [worktree branch grants execution]} item-facts
        wt-path (or worktree
                    (when (:worktrees run)
                      (bgit/planned-worktree-path (:worktree-dir run) (:id run) id)))
        push? (contains? grants :push)
        [work-dir base-sha before found]
        (if (nil? (:base-sha execution))
          (prepare-own-branch-fresh! run-atom save-lock id run item-facts wt-path push?)
          (prepare-own-branch-retry! run-atom save-lock id run item-facts wt-path push? recover?))]
    (run-worker-attempt!
     ctx run-atom save-lock id it
     {:work-dir work-dir
      :branch branch
      :target {:mode :own-branch :repo work-dir :branch branch :workspace (:workspace run) :push? push?}
      :base-sha base-sha
      :before before
      :prompt-cursor-head base-sha
      :found found
      :retry-ctx retry-ctx
      :update-before-launch
      (fn [r]
        (-> r
            (assoc-in [:items id :execution :base-sha] base-sha)
            ;; Preserve any prior :pushed-sha and :mr so publish! accepts pushes
            ;; on top of this run's own earlier push and reuses any existing MR.
            (assoc-in [:items id :publication :stage] :pending)
            (update-in [:items id :publication] dissoc :post-link-digest :ticket-note)))})))

(defn- work-shared-branch!
  "Verify shared-branch cursor HEAD and remote consistency, then run a worker attempt."
  [ctx run-atom save-lock id it recover? retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [repo branch]} item-facts
        cursor (get-in run [:shared-branches repo])
        target {:mode :shared-branch :repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}
        before (bgit/branch-head target)
        found (found-changes! item-facts target recover?)]
    ;; A worker can commit and then fail, be interrupted or report a blocker. Its retry
    ;; continues from those commits. Before the first attempt nobody may have added any.
    (policy/check! (or (= before (:head cursor))
                       (and (policy/has-prior-attempt? item-facts) (bgit/descends? repo (:head cursor) before)))
                   "local HEAD changed since checkpoint")
    ;; An edit can invalidate a result after the push but before closing the item.
    ;; In that case the verified commit is the starting point for the new work.
    (let [saved (get-in item-facts [:execution :reflog-boundary])
          ;; Reopening a completed item starts a new interval at the advanced cursor.
          boundary (cond
                     (= (:head saved) (:head cursor)) saved
                     (or saved (not (policy/has-prior-attempt? item-facts)))
                     (bgit/shared-log-boundary repo branch (:head cursor)))
          current (bgit/remote target)
          prior-pushed (or (get-in item-facts [:publication :pushed-sha])
                           (get-in item-facts [:execution :ready :sha]))]
      (policy/check! (or (= (:upstream cursor) current) (= current before prior-pushed))
                     "remote branch changed since checkpoint")
      (run-worker-attempt!
       ctx run-atom save-lock id it
       {:work-dir repo
        :branch branch
        :target target
        :base-sha (:head cursor)
        :before before
        :prompt-cursor-head (:head cursor)
        :found found
        :retry-ctx retry-ctx
        :update-before-launch
        (fn [r]
          (-> r
              (assoc-in [:items id :execution :base-sha] (:head cursor))
              (assoc-in [:items id :publication] {:stage :pending :pushed-sha nil})
              (assoc-in [:items id :execution :reflog-boundary] boundary)
              (assoc-in [:shared-branches repo :upstream] current)))}))))

(defn- review-owner [it]
  (fn [ws facts]
    (let [live (check-owner! ws facts)]
      (policy/check! (= (policy/work-digest it) (policy/work-digest live)) "item changed during review")
      live)))

(defn- work!
  "Dispatch worker execution according to the item's repository or review mode."
  [ctx run-atom save-lock id it recover? retry-ctx]
  (case (get-in @run-atom [:items id :mode])
    :no-repo (work-no-repo! ctx run-atom save-lock id it retry-ctx)
    (:review-only :existing-mr)
    (let [{:keys [worktree base mode reviews]} (get-in @run-atom [:items id])
          target {:repo worktree :branch "" :mode mode :workspace (:workspace @run-atom)}
          launch! (fn [phase head review-context]
                    (launch-and-verify! ctx run-atom save-lock id it
                                        {:phase phase :review-context review-context :work-dir worktree :target target
                                         :base-sha base :before head
                                         :found (found-changes! (get-in @run-atom [:items id]) target recover?)}))]
      (if reviews
        ;; The common directory isn't a Git checkout. Check every detached
        ;; HEAD and worktree individually before trusting its assessment.
        (review/work-group! (:ws ctx) run-atom save-lock id (review-owner it)
                            (fn [members planning?]
                              (launch-and-verify! ctx run-atom save-lock id it
                                                  {:phase :review :members members :planning? planning?
                                                   :work-dir worktree :target {:mode :no-repo}
                                                   :before (:base (first (remove :context members)))}))
                            (policy/work-digest it))
        (review/work! (:ws ctx) run-atom save-lock id (review-owner it) launch! recover?)))
    :own-branch (work-own-branch! ctx run-atom save-lock id it recover? retry-ctx)
    :shared-branch (work-shared-branch! ctx run-atom save-lock id it recover? retry-ctx)))

;; ------------------------------------------------------------- Git & MR publication

(defn extract-mr-text
  "Extract MR {:title :text} from commits in base-sha..sha in chronological order.
  - 1 commit: title is commit subject (falling back to stripped item title if blank);
    text is commit body (nil if blank).
  - Multiple commits: title is first commit subject (falling back to stripped item title if
    blank); text formats commit subjects and bodies in chronological order."
  [repo base-sha sha item-title]
  (let [raw (bgit/run-git repo nil nil "log" "--reverse" "-z" "--format=%s%n%b"
                          (str base-sha ".." sha))
        records (bgit/nul-split raw)
        commits (mapv (fn [rec]
                        (let [[subj body] (str/split rec #"\r?\n" 2)]
                          {:subject (str/trim (or subj ""))
                           :body (str/trim (or body ""))}))
                      records)
        stripped (str/trim (policy/strip-title-tags (or item-title "")))
        fallback (if (seq stripped) stripped (str/trim (or item-title "")))]
    (policy/check! (seq commits) "no commits found between base and HEAD for MR content")
    (if (= 1 (count commits))
      (let [{:keys [subject body]} (first commits)]
        {:title (if (seq subject) subject fallback)
         :text (when (seq body) body)})
      (let [first-subj (:subject (first commits))
            body-text (str/join "\n\n"
                                (for [{:keys [subject body]} commits]
                                  (if (seq body)
                                    (str "- " subject "\n\n" body)
                                    (str "- " subject))))]
        {:title (if (seq first-subj) first-subj fallback)
         :text (when (seq body-text) body-text)}))))

(defn- shared-subject [id-pattern record]
  (let [[sha subject] (str/split record #" " 2)
        clean (-> (or subject "") (str/replace id-pattern "") (str/replace #"\s+" " ") str/trim)]
    ;; Never fall back to private item titles. Use a public revision when
    ;; the subject is empty or looks like a path, URL or credential.
    (if (or (str/blank? clean)
            (re-find #"(?i)://|(?:^|\s)(?:~?/|[a-z]:\\)|\S@\S" clean)
            (re-find #"(?i)(?:token|secret|password|api[-_]?key)\s*[:=]|bearer\s+" clean))
      (str "Commit " (subs sha 0 12))
      clean)))

(defn- shared-title [subjects]
  (let [n (count subjects)]
    (if (= n 1)
      (u/truncate (first subjects) 100)
      ;; Sample across the range even when the first subject is very long.
      (let [sample (if (<= n 3) subjects [(first subjects) (subjects (quot n 2)) (last subjects)])]
        (str n " changes — " (str/join " · " (map #(u/truncate % (quot 78 (count sample))) sample)))))))

(defn- shared-mr-text [repo base-sha sha {:keys [order mr-options]}]
  ;; Only read public commit subjects from this run's pinned range. Include
  ;; the hash so even an empty subject has a record and a safe fallback.
  (let [raw (bgit/run-git repo nil nil "log" "--reverse" "-z" "--format=%H %s" (str base-sha ".." sha))
        id (str "\\b" (ids/id-prefix (first order)) "\\d+\\b")
        id-pattern (re-pattern (str "(?i)(?:\\[" id "\\]|\\(" id "\\)|" id ")(?:\\s*[:–—-])?"))
        subjects (mapv #(shared-subject id-pattern %) (bgit/nul-split raw))]
    (policy/check! (seq subjects) "no commits found between base and HEAD for MR content")
    {:title (or (:title mr-options) (shared-title subjects))
     :text (or (:text mr-options) (str/join "\n" (map #(str "- " %) subjects)))}))

(defn runner-mr-check-gates
  "Custom check-gates callback for runner-owned MR creation via :approval basis.
  Rechecks live workspace :gates (:open-mr must be in :grantable and :approval, and not
  in :forbidden) and live item state (:in-progress claimed by `by`). Never relies on
  open-mr appearing in Granted: on the item."
  [by]
  (fn [w current]
    (let [{:keys [approval forbidden grantable]} (policy/effective-gate-sets w)
          forbidden? (contains? forbidden :open-mr)
          ok? (and (not forbidden?)
                   (contains? grantable :open-mr)
                   (contains? approval :open-mr)
                   (some? current)
                   (= :in-progress (:state current))
                   (= by (:claimed-by current)))]
      [{:gate :open-mr
        :basis (when ok? :approval)
        :granted ok?
        :forbidden forbidden?}])))

(defn runner-ticket-note-check-gates
  "Custom check-gates callback for runner-owned post-MR ticket note posting via :approval basis.
  Rechecks live workspace :gates (:ticket-note must be in :grantable and :approval, and not
  in :forbidden) and live item state (:in-progress claimed by `by`). Never relies on
  ticket-note appearing in Granted: on the item."
  [by]
  (fn [w current]
    (let [{:keys [approval forbidden grantable]} (policy/effective-gate-sets w)
          forbidden? (contains? forbidden :ticket-note)
          ok? (and (not forbidden?)
                   (contains? grantable :ticket-note)
                   (contains? approval :ticket-note)
                   (some? current)
                   (= :in-progress (:state current))
                   (= by (:claimed-by current)))]
      [{:gate :ticket-note
        :basis (when ok? :approval)
        :granted ok?
        :forbidden forbidden?}])))

(defn mr-linked-on-item?
  "True when `ref` (or its canonical host key / URL) appears in the item's Related: entries."
  [host ref url live-item]
  (let [entries (item/related-entries (item/field (:doc live-item) "Related"))
        ref-key (or (when-let [rk (:ref-key host)] (rk ref)) ref)]
    (boolean
     (some (fn [entry]
             (or (= entry ref)
                 (and url (= entry url))
                 (when-let [ek (when-let [rk (:ref-key host)] (rk entry))]
                   (= (str/lower-case ek) (str/lower-case ref-key)))))
           entries))))

(defn- verify-push! [target sha]
  (when-not (= sha (pubdiag/attempt! :verify-push #(bgit/remote target)))
    (pubdiag/fail! :push-mismatch nil u/exit-error)))

(defn publish-git!
  "Verify local HEAD and push to origin's push URL if requested and not yet pushed at sha.
  With {:allow-unlocked? true} (manual-closure recovery), verifies refs/heads/<branch>
  directly in :repo without switching branches in a shared checkout."
  ([run-atom save-lock id]
   (publish-git! run-atom save-lock id nil))
  ([run-atom save-lock id {:keys [allow-unlocked?]}]
   (let [run @run-atom
         {:keys [mode repo branch grants execution publication]} (get-in run [:items id])]
     (case mode
       :no-repo nil

       :shared-branch
       (let [cursor (get-in run [:shared-branches repo])
             sha (get-in execution [:ready :sha])
             target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
         (policy/check! (= sha (bgit/head target)) "local HEAD changed before completion")
         (bgit/check-shared-amends! (get-in run [:items id]) (:head cursor) sha)
         (when (and (:push? cursor)
                    (not (and (policy/pushed-or-beyond-stages (:stage publication))
                              (= sha (:pushed-sha publication)))))
           (let [current (pubdiag/attempt! :check-push #(bgit/remote target))]
             (when-not (= sha current)
               (when-not (= current (:upstream cursor))
                 (pubdiag/fail! :remote-changed nil u/exit-error))
               (pubdiag/attempt! :push #(bgit/push-branch! repo sha branch)))
             (verify-push! target sha))
           (bstore/swap-save! run-atom save-lock
                              (fn [r]
                                (-> r
                                    (assoc-in [:items id :publication :stage] :pushed)
                                    (assoc-in [:items id :publication :pushed-sha] sha))))))

       :own-branch
       (let [item-facts (get-in run [:items id])
             push? (contains? grants :push)
             sha (get-in execution [:ready :sha])
             base-sha (:base-sha execution)
             work-dir (if allow-unlocked?
                        repo
                        (or (ensure-existing-worktree! run-atom save-lock id item-facts) repo))
             target {:repo work-dir :branch branch :workspace (:workspace run) :push? push?}]
         (if allow-unlocked?
           (policy/check! (= sha (bgit/local-branch-sha repo branch)) "local HEAD changed before completion")
           (do
             (bgit/ensure-own-branch-checked-out! target)
             (policy/check! (= sha (bgit/head target)) "local HEAD changed before completion")))
         (policy/check! (not= sha base-sha) "no new commits over base")
         ;; A confirmed push can still have an MR open pending. Link, verification
         ;; and ticket-note recovery alone do not publish a candidate again.
         (when (or (= :pending (:stage publication))
                   (and (contains? grants :open-mr) (#{:pushed :open-failed} (:stage publication))))
           (bgit/warn-publication-target! item-facts sha))
         (let [current (bgit/check-own-history! item-facts sha)
               prior-pushed (:pushed-sha publication)]
           (when (and push?
                      (not (and (policy/pushed-or-beyond-stages (:stage publication))
                                (= sha prior-pushed))))
             (when-not (= sha current)
               (when-not (or (str/blank? current)
                             (and (some? prior-pushed) (= current prior-pushed)))
                 (pubdiag/fail! :remote-changed nil u/exit-error))
               (pubdiag/attempt! :push #(bgit/push-branch! work-dir sha branch)))
             (verify-push! target sha)
             (bstore/swap-save! run-atom save-lock
                                (fn [r]
                                  (let [has-mr? (some? (get-in r [:items id :publication :mr :ref]))]
                                    (cond-> (-> r
                                                (assoc-in [:items id :publication :pushed-sha] sha)
                                                (assoc-in [:items id :publication :stage]
                                                          (if has-mr? :opened :pushed)))
                                      has-mr?
                                      (assoc-in [:items id :publication :mr :sha] sha))))))))))))

(defn- open-mr-step!
  "Step 1 of runner-owned MR publication: :pushed | :open-failed -> :opening -> :opened
  (or :open-failed on confirmed rejection, leaving :opening on uncertain network outcomes)."
  [ws hcfg host-delay run-atom save-lock id item-facts]
  (let [{:keys [branch mr-config execution]} item-facts
        work-dir (bgit/item-work-dir item-facts)
        {:keys [by base-sha ready]} execution
        sha (:sha ready)
        live-it (check-owner! ws item-facts)
        _ (check-result! ready live-it)
        host (pubdiag/attempt! :plan-mr #(force host-delay))
        {:keys [title text]} (if (:shared-mr item-facts)
                               (let [run @run-atom
                                     initial (get-in run [:shared-branches (:repo item-facts) :initial-head])]
                                 (shared-mr-text work-dir initial sha run))
                               (extract-mr-text work-dir base-sha sha (:title item-facts)))
        request (cond-> {:repo (:repo mr-config)
                         :source branch
                         :target (:target mr-config)
                         :title title
                         :draft (boolean (:draft? mr-config))
                         :sha sha}
                  (some? text) (assoc :text text)
                  (seq (:assignees mr-config)) (assoc :assignees (:assignees mr-config))
                  (seq (:reviewers mr-config)) (assoc :reviewers (:reviewers mr-config)))
        plan (pubdiag/attempt! :plan-mr #(mr-write/plan-open host request))
        mr-record {:repo (:repo plan)
                   :source (:source plan)
                   :target (:target plan)
                   :sha sha
                   :fields (mr-write/checkpoint-fields host (:fields plan))}
        check-gates (runner-mr-check-gates by)
        checks (check-gates ws live-it)
        approved "agent run --grant open-mr"
        env {:ws ws :hcfg hcfg :host host :check-gates check-gates}]
    ;; Checkpoint :opening immediately before sending the HTTP create request so a
    ;; crash or timeout never causes a blind duplicate create on resume.
    (bstore/swap-save! run-atom save-lock
                       (fn [r]
                         (-> r
                             (assoc-in [:items id :publication :stage] :opening)
                             (assoc-in [:items id :publication :pushed-sha] sha)
                             (assoc-in [:items id :publication :mr] mr-record)
                             (update-in [:items id :publication] dissoc :post-link-digest))))
    (let [{:keys [ref url receipt]}
          (try
            (mr-write/create-mr! env by live-it approved checks plan)
            (catch Exception e
              (if (writes/write-refused? e)
                (do
                  (bstore/swap-save! run-atom save-lock
                                     assoc-in [:items id :publication :stage] :open-failed)
                  (pubdiag/fail! :mr-rejected e u/exit-error))
                ;; Keep :opening until a read-only host lookup resolves the write.
                (pubdiag/fail! :create-mr e u/exit-manual))))]
      (when (:people-error receipt)
        (u/warn! (str ref " opened, but setting assignees or reviewers failed")))
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (-> r
                               (assoc-in [:items id :publication :stage] :opened)
                               (assoc-in [:items id :publication :mr :ref] ref)
                               (assoc-in [:items id :publication :mr :url] url)))))))

(defn- link-mr-step!
  "Step 2 of runner-owned MR publication: :opened -> :linked (crash-safe via :post-link-digest)."
  [ws run-atom save-lock id cur-facts]
  (let [pub (:publication cur-facts)
        cur-ready (get-in cur-facts [:execution :ready])
        ready-digest (:work-digest cur-ready)
        ref (get-in pub [:mr :ref])
        saved-post-link (:post-link-digest pub)
        current (check-owner! ws cur-facts)
        cur-digest (policy/work-digest current)]
    (follow-ups/link-mr! ws cur-facts ref)
    (cond
      (and (some? saved-post-link) (= cur-digest saved-post-link))
      ;; Linking already succeeded before a crash; advance ready digest & stage.
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (-> r
                               (assoc-in [:items id :execution :ready :work-digest] saved-post-link)
                               (assoc-in [:items id :publication :stage] :linked)
                               (update-in [:items id :publication] dissoc :post-link-digest))))

      (= cur-digest ready-digest)
      (let [known-issues (mr-write/known-github-issues ws current)
            expected-doc (:doc (cmd/add-related (:doc current) [ref]
                                                {:ws ws :produced [ref]
                                                 :opened? true :known-issues known-issues}))
            post-link-digest (policy/work-digest {:doc expected-doc})]
        ;; Persist :post-link-digest before mutating the item file so a crash after
        ;; link-mr! is unambiguously distinguished from an unrelated concurrent edit.
        (bstore/swap-save! run-atom save-lock
                           assoc-in [:items id :publication :post-link-digest] post-link-digest)
        (let [linked (pubdiag/attempt! :link-mr
                                       #(mr-write/link-mr! ws current ref
                                                           {:known-issues known-issues
                                                            :check (partial check-result! cur-ready)}))]
          (when-let [earlier (:unclassified linked)]
            (u/warn! (str id " already mentions " (str/join ", " earlier) ", so " ref
                          " was added only to Related. Record the MRs this item produced: taskdock link "
                          id " --produced-mr REF,REF")))
          (bstore/swap-save! run-atom save-lock
                             (fn [r]
                               (-> r
                                   (assoc-in [:items id :execution :ready :work-digest] post-link-digest)
                                   (assoc-in [:items id :publication :stage] :linked)
                                   (update-in [:items id :publication] dissoc :post-link-digest))))))

      :else
      (u/fail! u/exit-manual
               (str id " changed unexpectedly while linking MR " ref
                    ". Inspect the item before resuming")
               (pubdiag/data :link-changed)))))

(defn- verify-mr-step!
  "Step 3 of runner-owned MR publication: :linked -> :verified (read-back against host)."
  [host-delay run-atom save-lock id cur-facts]
  (let [mr (get-in cur-facts [:publication :mr])
        ref (:ref mr)
        url (:url mr)
        receipt {:ref ref :url url}]
    (pubdiag/attempt! :verify-mr u/exit-manual
                      #(mr-write/verify-mr! @host-delay (assoc mr :op :open) receipt))
    (bstore/swap-save! run-atom save-lock assoc-in [:items id :publication :stage] :verified)))

(defn- publish-mr!
  "Advance runner-owned MR publication through the linear crash-safe state machine:
  :pushed | :open-failed -> :opening -> (:open-failed | :opened) -> :linked -> :verified."
  [{:keys [ws]} run-atom save-lock id]
  (let [item-facts (get-in @run-atom [:items id])]
    (when (contains? (:grants item-facts) :open-mr)
      (let [hcfg (get-in ws [:config :git-host])
            host-delay (delay (bplan/host-adapter! ws))]
        (when (#{:pushed :open-failed} (get-in item-facts [:publication :stage]))
          (open-mr-step! ws hcfg host-delay run-atom save-lock id item-facts))
        (let [after-open (get-in @run-atom [:items id])]
          (when (= :opened (get-in after-open [:publication :stage]))
            (link-mr-step! ws run-atom save-lock id after-open)))
        (let [after-link (get-in @run-atom [:items id])]
          (when (= :linked (get-in after-link [:publication :stage]))
            (verify-mr-step! host-delay run-atom save-lock id after-link)))))))

(defn read-rendered-ticket-note!
  "Read the worker-written ticket note draft outside the checkout and render it with mr-url.
  Returns {:path string :text rendered-or-nil}. Rejects symbolic links (on either the scratch
  directory or draft file) and non-regular files, opening the draft without following links."
  [run-id id mr-url failure-step]
  (let [scratch (bstore/scratch-dir run-id id)
        draft-path (bstore/ticket-note-draft-path run-id id)
        path-str (str draft-path)]
    (when (and (fs/exists? scratch {:nofollow-links true})
               (not (fs/directory? scratch {:nofollow-links true})))
      (u/fail! u/exit-error
               (str id ": ticket note draft directory must be a regular directory: " scratch)
               (pubdiag/data failure-step)))
    (let [raw (try
                (fsx/read-regular-text-nofollow draft-path)
                (catch clojure.lang.ExceptionInfo e
                  (let [d (ex-data e)]
                    (if (:fsx/not-regular-file d)
                      (u/fail! u/exit-error
                               (str id ": ticket note draft path "
                                    (if (:fsx/symlink? d) "must not be a symbolic link: " "is not a regular file: ")
                                    path-str)
                               (pubdiag/data failure-step))
                      (u/fail! u/exit-error
                               (str id ": could not read ticket note draft at " path-str)
                               (pubdiag/data failure-step)))))
                (catch Exception _
                  (u/fail! u/exit-error
                           (str id ": could not read ticket note draft at " path-str)
                           (pubdiag/data failure-step))))]
      {:path path-str
       :text (policy/render-ticket-note raw mr-url)})))

(defn- post-ticket-note-step!
  "Step 1 of runner-owned post-MR ticket note publication:
  :verified | :note-missing | :note-failed -> :note-posting -> (:note-failed | :note-posted).
  Leaves :note-posting on uncertain network outcomes so resume never double-posts."
  [ws tcfg adapter-delay run-atom save-lock id cur-facts]
  (let [run-id (:id @run-atom)
        {:keys [ticket-note-target execution publication]} cur-facts
        {:keys [by ready]} execution
        mr (:mr publication)
        mr-ref (:ref mr)
        mr-url (:url mr)
        live-it (check-owner! ws cur-facts)
        _ (check-result! ready live-it)
        _ (policy/check! (not (str/blank? ticket-note-target))
                         (str id ": missing post-MR ticket note target"))
        _ (policy/check! (not (str/blank? mr-url))
                         (str id ": verified MR " (or mr-ref "") " has no URL for ticket note"))
        {:keys [path text]} (read-rendered-ticket-note! run-id id mr-url :draft-unreadable)]
    (when (nil? text)
      (bstore/swap-save! run-atom save-lock
                         assoc-in [:items id :publication :stage] :note-missing)
      (u/fail! u/exit-error
               (str id ": missing or blank ticket note draft at " path
                    "; MR " mr-ref " (" mr-url ") was kept and no note was posted to " ticket-note-target
                    ". Write the draft there before resuming, or post manually and pass --skip-item " id)
               (pubdiag/data :draft-missing)))
    (let [note-digest (u/text-digest text)
          adapter (pubdiag/attempt! :plan-ticket-note #(force adapter-delay))
          plan (try
                 (ticket-write/plan-note adapter tcfg ticket-note-target text)
                 (catch Exception e
                   (bstore/swap-save! run-atom save-lock
                                      assoc-in [:items id :publication :stage] :note-failed)
                   (pubdiag/fail! :plan-ticket-note e nil)))
          resolved-ref (or (:ref plan) ticket-note-target)
          fresh-ws (assoc-in ws [:config :gates]
                             (get-in (config/load-workspace (:root ws) {} nil) [:config :gates]))
          check-gates (runner-ticket-note-check-gates by)
          checks (check-gates fresh-ws live-it)
          _ (try
              (writes/require-gates! checks)
              (catch Exception e
                (bstore/swap-save! run-atom save-lock
                                   assoc-in [:items id :publication :stage] :note-failed)
                (u/fail! (or (u/exit-code e) u/exit-error)
                         (str "MR " mr-ref " is open, but posting ticket note to " resolved-ref
                              " was refused: " (ex-message e))
                         (pubdiag/data :note-gate))))
          approved "agent run --grant ticket-note"
          env {:ws ws :adapter adapter :check-gates check-gates}]
      ;; Checkpoint :note-posting immediately before sending the HTTP write so a crash or
      ;; timeout never causes a blind double-post on resume. Never store note prose.
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (-> r
                               (assoc-in [:items id :publication :stage] :note-posting)
                               (assoc-in [:items id :publication :ticket-note]
                                         {:ref resolved-ref :note-digest note-digest}))))
      (let [{:keys [ref receipt]}
            (try
              (ticket-write/post-note! env by live-it approved checks plan)
              (catch Exception e
                (if (writes/write-refused? e)
                  (do
                    (bstore/swap-save! run-atom save-lock
                                       assoc-in [:items id :publication :stage] :note-failed)
                    (pubdiag/fail! :note-rejected e nil))
                  ;; Keep :note-posting. Only explicit reconciliation can authorize a retry.
                  (pubdiag/fail! :post-ticket-note e u/exit-manual))))]
        (bstore/swap-save! run-atom save-lock
                           (fn [r]
                             (-> r
                                 (assoc-in [:items id :publication :stage] :note-posted)
                                 (assoc-in [:items id :publication :ticket-note]
                                           (cond-> {:ref ref :note-digest note-digest}
                                             (some? (:comment-id receipt)) (assoc :comment-id (:comment-id receipt))
                                             (some? (:journal-ids receipt)) (assoc :journal-ids (:journal-ids receipt)))))))))))

(defn ticket-note-matches?
  "Check the rendered note against the posted digest. Older checkpoints may lack a digest."
  [text note-digest]
  (and (some? text) (or (nil? note-digest) (= note-digest (u/text-digest text)))))

(defn verify-ticket-note-step!
  "Step 2 of runner-owned post-MR ticket note publication: :note-posted -> :note-verified
  (read-back against the ticket tracker, followed by draft file cleanup)."
  [adapter-delay run-atom save-lock id cur-facts]
  (let [run-id (:id @run-atom)
        pub (:publication cur-facts)
        mr-url (get-in pub [:mr :url])
        note (:ticket-note pub)
        {:keys [ref comment-id journal-ids note-digest]} note
        {:keys [text]} (read-rendered-ticket-note! run-id id mr-url :verify-draft)]
    (when-not (ticket-note-matches? text note-digest)
      (u/fail! u/exit-manual
               (str id ": ticket note draft changed or vanished before read-back verification for "
                    (or ref "the ticket") ". Inspect the tracker before resuming or pass --skip-item " id)
               (pubdiag/data :draft-changed)))
    (let [plan {:op :note :ref ref :text text}
          receipt (cond-> {:ref ref}
                    (some? comment-id) (assoc :comment-id comment-id)
                    (some? journal-ids) (assoc :journal-ids (set journal-ids)))
          verified (pubdiag/attempt! :verify-ticket-note u/exit-manual
                                     #(ticket-write/verify-note! @adapter-delay plan receipt))]
      (bstore/swap-save! run-atom save-lock
                         (fn [r]
                           (-> r
                               (assoc-in [:items id :publication :stage] :note-verified)
                               (assoc-in [:items id :publication :ticket-note]
                                         (cond-> {:ref ref}
                                           (some? (or (:comment-id verified) comment-id))
                                           (assoc :comment-id (or (:comment-id verified) comment-id))
                                           (some? (:url verified))
                                           (assoc :url (:url verified)))))))
      (bstore/cleanup-ticket-note-draft! run-id id))))

(defn- publish-ticket-note!
  "Advance runner-owned post-MR ticket note publication after MR verification:
  :verified | :note-missing | :note-failed -> :note-posting -> (:note-failed | :note-posted) -> :note-verified."
  [{:keys [ws]} run-atom save-lock id]
  (let [run @run-atom
        item-facts (get-in run [:items id])]
    (when (policy/post-mr-ticket-note? (:grants item-facts))
      (let [fresh-ws (config/load-workspace (:root ws) {} nil)
            tcfg (get-in fresh-ws [:config :tickets])
            _ (bplan/check-ticket-tracker! (:ticket-tracker run) tcfg)
            _ (bplan/check-planned-ticket-target! tcfg id (:ticket-note-target item-facts))
            _ (when-let [note-ref (get-in item-facts [:publication :ticket-note :ref])]
                (bplan/check-planned-ticket-target! tcfg id note-ref))
            adapter-delay (delay (bplan/ticket-adapter! fresh-ws))]
        (when (#{:verified :note-missing :note-failed} (get-in item-facts [:publication :stage]))
          (post-ticket-note-step! fresh-ws tcfg adapter-delay run-atom save-lock id item-facts))
        (let [after-post (get-in @run-atom [:items id])]
          (when (= :note-posted (get-in after-post [:publication :stage]))
            (verify-ticket-note-step! adapter-delay run-atom save-lock id after-post)))))))

(defn- publish!
  "Push verified commits (when requested), run runner-owned MR publication (when granted),
  and post the worker-drafted ticket note after MR verification (when both open-mr and
  ticket-note are granted)."
  [ctx run-atom save-lock id]
  (publish-git! run-atom save-lock id)
  (publish-mr! ctx run-atom save-lock id)
  (publish-ticket-note! ctx run-atom save-lock id))

;; ------------------------------------------------------------- completion & item runner

(defn- share-publication
  "Once the last item finishes, schedule earlier claims for linking under their own locks.
  Copy the verified receipt atomically with completion so no other item can create an MR."
  [run id]
  (let [pub (get-in run [:items id :publication])]
    (if (and (:shared-mr run) (= id (last (:order run))) (= :verified (:stage pub)))
      (reduce (fn [r earlier]
                (-> r
                    (assoc-in [:items earlier :completion :stage] :pending)
                    (assoc-in [:items earlier :publication] (assoc pub :stage :opened))))
              run (butlast (:order run)))
      run)))

(defn advance-cursor-and-finish!
  "Mark item completion stage (:done | :blocked | :skipped), close its running attempt, and
  advance its shared-branch cursor when applicable."
  [run-atom save-lock id {:keys [stage target-state explicit-skip? sha upstream outcome]}]
  (bstore/swap-save! run-atom save-lock
                     (fn [r]
                       (let [{:keys [repo mode] :as facts} (get-in r [:items id])
                             success (when (= stage :done) (history/success facts))]
                         (cond-> (-> r
                                     (share-publication id)
                                     (bstore/update-item-attempt id {:outcome outcome :ended (u/epoch-ms)})
                                     (assoc-in [:items id :completion]
                                               (cond-> {:stage stage
                                                        :target-state (if (some? target-state)
                                                                        target-state
                                                                        (when (#{:done :blocked} stage) stage))}
                                                 explicit-skip? (assoc :explicit-skip? true))))
                           success (assoc-in [:items id :review-success] success)
                           (and (= :done stage) (:existing-mr facts)
                                (policy/ready-verified? facts) (= :verified (get-in facts [:publication :stage])))
                           (assoc-in [:items id :review-pass] (inc (get-in facts [:previous-review :pass] 0)))
                           (and (= :shared-branch mode) (some? sha))
                           (-> (assoc-in [:shared-branches repo :head] sha)
                               (assoc-in [:shared-branches repo :upstream] upstream)))))))

(defn finish-completion-cleanup!
  "Idempotent post-transition cleanup: release remaining locks and end the item's session,
  clean up scratch directories and private worktrees, advance the shared-branch
  cursor (for both :done and :blocked), and record final completion."
  [ctx run-atom save-lock id final-stage]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo execution]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        by (:by execution)
        sha (if (:shared-mr run) (get-in item-facts [:publication :mr :sha]) (get-in execution [:ready :sha]))]
    (release-item-session! ctx by)
    (when (or (= :no-repo mode) (#{:done :skipped} final-stage))
      (bstore/cleanup-scratch-dir! (:id run) id))
    (bgit/cleanup-worktree! run item-facts)
    (advance-cursor-and-finish! run-atom save-lock id
                                {:stage final-stage
                                 :target-state (when (#{:done :blocked} final-stage) final-stage)
                                 :sha sha
                                 :upstream (when (:push? cursor) sha)
                                 :outcome final-stage})))

(defn- stage-shared-item!
  "Keep the claim and result. Release locks first so a crash can only require reacquisition."
  [ctx run-atom save-lock id owner cursor sha]
  (cmd/lock-release (assoc ctx :by owner :args [] :opts {:all true}))
  (advance-cursor-and-finish! run-atom save-lock id
                              {:stage :awaiting-mr :outcome :verified
                               :sha sha :upstream (:upstream cursor)}))

(defn- check-shared-publication!
  "Recheck the whole batch before the last item publishes. Earlier claims have no locks."
  [ws run]
  (doseq [id (:order run)
          :let [it (get-in run [:items id])]]
    (bplan/check-item-grants! ws it (:no-mr run))
    (policy/check! (and (policy/ready-verified? it)
                        (or (= id (last (:order run)))
                            (= :awaiting-mr (get-in it [:completion :stage]))))
                   (str id " has not verified its commits"))
    (when-not (= id (last (:order run)))
      (check-result! (get-in it [:execution :ready]) (check-owner! ws (assoc it :locks []))))))

(defn- publish-shared-mr!
  "Only the final item pushes or creates. Recheck permissions after a slow push."
  [{:keys [ws] :as ctx} run-atom save-lock id target]
  (let [it (get-in @run-atom [:items id])
        stage (get-in it [:publication :stage])
        sha (get-in it [:execution :ready :sha])]
    ;; No new claim announces these transitions. Show the final worker's
    ;; verification before the push and the MR receipt before closing items.
    (u/warn! (bstore/describe-run @run-atom))
    (check-shared-publication! ws @run-atom)
    (when (policy/pushed-or-beyond-stages stage)
      (policy/check! (= sha (bgit/remote target)) "remote HEAD changed after push"))
    (publish-git! run-atom save-lock id)
    (when (= :pending stage)
      (u/warn! (bstore/describe-run @run-atom)))
    (let [live (config/load-workspace (:root ws))]
      (check-shared-publication! live @run-atom)
      (publish-mr! (assoc ctx :ws live) run-atom save-lock id)
      (u/warn! (bstore/describe-run @run-atom)))))

(defn report-completion!
  "Keep each new path during shared MR finalization without repeating routine lock releases."
  [item-facts {:keys [text data]}]
  (u/warn! (if (:shared-mr item-facts) (:path data) text)))

(defn- complete-published-item!
  "Apply the live completion policy after publication and record the transition before moving."
  [{:keys [ws] :as ctx} run-atom save-lock id owner target expected-head]
  ;; Re-read item facts after publication so :work-digest (advanced on MR link) and
  ;; :publication :mr :ref are reflected in completion text and the write-lock digest check.
  (let [published-item (get-in @run-atom [:items id])
        published-ready (get-in published-item [:execution :ready])
        done-at (policy/live-done-at (if (or (:review-only? published-item) (:existing-mr published-item) (:shared-mr published-item)) (config/load-workspace (:root ws)) ws))
        target-state (policy/target-completion-state done-at published-item)
        live (check-owner! ws published-item)
        ;; Only the final rewrite clears historical blocking metadata. Keep the
        ;; original digest for all checks before the rewrite, including retries.
        completion (cond-> {:stage :completing :target-state target-state}
                     (:blocked-by live) (assoc :done-digest (policy/work-digest (update live :doc item/remove-field "Blocked by"))))]
    (policy/check-review-receipt! published-item)
    (when expected-head
      (policy/check! (= expected-head (bgit/head target)) "local HEAD changed while publishing"))
    (check-result! published-ready live)
    ;; Checkpoint :completing before the item transition so any crash before move,
    ;; between move and rewrite, or before lock/session cleanup recovers cleanly.
    (if (= :done target-state)
      (let [result-text (policy/done-result-text published-item)]
        (bstore/swap-save! run-atom save-lock assoc-in [:items id :completion]
                           completion)
        ;; Recheck under the item write lock in case an edit raced the push.
        (let [r (cmd/done (assoc ctx :by owner :args [id] :opts {:result result-text})
                          (partial check-result! published-ready))]
          (report-completion! published-item r)))
      (let [reason-text (policy/blocked-reason-text done-at published-item)]
        (bstore/swap-save! run-atom save-lock assoc-in [:items id :completion]
                           (assoc completion :reason reason-text))
        (let [r (cmd/block (assoc ctx :by owner :args [id] :opts {:reason reason-text})
                           (partial check-result! published-ready))]
          (report-completion! published-item r))))
    (finish-completion-cleanup! ctx run-atom save-lock id target-state)))

(defn run-acquired-item!
  "Execute the worker (or reuse verified result), publish, and complete an item whose locks
  and claim have already been acquired."
  [{:keys [ws] :as ctx} run-atom save-lock id owner claimed recover? retry-ctx]
  (let [run @run-atom
        after-acq (get-in run [:items id])
        {:keys [mode repo branch publication]} after-acq
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        claimed-digest (policy/work-digest claimed)
        _ (when (:reviews after-acq)
            (policy/check! (= (:group-digest after-acq) (u/text-digest (item/field (:doc claimed) "Review members")))
                           "review group changed after planning")
            (doseq [m (:reviews after-acq) :when (policy/ready-verified? m)]
              (check-result! (get-in m [:execution :ready]) claimed)))
        post-link-match? (and (= :opened (:stage publication))
                              (some? (:post-link-digest publication))
                              (= (:post-link-digest publication) claimed-digest))
        reuse? (and (policy/ready-verified? after-acq)
                    (or (= (get-in after-acq [:execution :ready :work-digest]) claimed-digest)
                        post-link-match?))
        _ (when (and (or (:shared-mr run) (#{:review-only :existing-mr} mode)) (policy/ready-verified? after-acq))
            (policy/check! reuse? (str id " changed since verification")))
        _ (if reuse?
            (let [rec-kind (policy/recovery-kind after-acq cursor)]
              (bstore/swap-save! run-atom save-lock bstore/update-item-attempt id
                                 {:kind rec-kind
                                  :sha (get-in after-acq [:execution :ready :sha])
                                  :verification "reused verified result"})
              (when (= :own-branch mode)
                (let [wd (or (ensure-existing-worktree! run-atom save-lock id after-acq) repo)]
                  (bgit/ensure-own-branch-checked-out! {:repo wd :branch branch :workspace (:workspace run)}))))
            (work! ctx run-atom save-lock id claimed recover? retry-ctx))
        verified-item (get-in @run-atom [:items id])
        ready (get-in verified-item [:execution :ready])
        {:keys [sha]} ready
        target {:repo (bgit/item-work-dir verified-item) :branch (if (#{:review-only :existing-mr} mode) "" branch) :workspace (:workspace run) :push? (:push? cursor)}]
    (if post-link-match?
      (check-owner! ws verified-item)
      (check-result! ready (check-owner! ws verified-item)))
    (let [shared? (:shared-mr run)
          earlier? (and shared? (not= id (last (:order run))))
          tip (when shared? (get-in verified-item [:publication :mr :sha]))
          ws (if shared? (config/load-workspace (:root ws)) ws)
          ctx (assoc ctx :ws ws)]
      (if (and earlier? (nil? tip))
        (do
          (policy/check! (= sha (bgit/head target)) "local HEAD changed before staging")
          (stage-shared-item! ctx run-atom save-lock id owner cursor sha))
        (do
          (cond
            ;; The final item already verified this receipt. The MR may have merged
            ;; since then, so only recover the local link, including old :linked checkpoints.
            earlier? (do
                       (when (= :opened (get-in verified-item [:publication :stage]))
                         (link-mr-step! ws run-atom save-lock id verified-item))
                       (when (= :linked (get-in @run-atom [:items id :publication :stage]))
                         (bstore/swap-save! run-atom save-lock assoc-in [:items id :publication :stage] :verified)))
            ;; A verified MR may already be merged with its source branch deleted.
            shared? (when-not (= :verified (get-in verified-item [:publication :stage]))
                      (publish-shared-mr! ctx run-atom save-lock id target))
            (:reviews verified-item) (review/publish-group! ws run-atom save-lock id (review-owner claimed))
            (#{:review-only :existing-mr} mode) (review/publish! ws run-atom save-lock id (review-owner claimed))
            :else (publish! ctx run-atom save-lock id))
          (complete-published-item! ctx run-atom save-lock id owner target (or tip sha)))))))
