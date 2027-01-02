(ns taskdock.batch.policy
  "Pure scheduling, completion, gate-classification, and crash-recovery rules for agent runs.
  Holds zero file-system or subprocess I/O so every policy decision can be read and tested in
  isolation.

  Checkpoint EDN schema (saved in <state-dir>/runs/<run-id>.edn):
    {:id              uuid-string
     :workspace       canonical-workspace-path
     :agent           agent name or comma-separated pool in preference order
     :quota-reserve   optional minimum remaining percentage for worker admission
     :agent-strategy  optional selection policy, independent of Git :strategy
     :agent-turn      round-robin cursor, including skipped agents
     :reasoning       level-or-nil
     :skills-dir      optional canonical external skill root
     :skills-digest   fingerprint of the trusted folder at planning time
     :instructions    shared worker instructions (optional, private to the run)
     :strategy        :shared-branch | :own-branch | :review-only | :existing-mr | :no-repo
     :parallel        1..20
     :agent-limits    optional map of pool member names to positive worker limits
     :worktrees       boolean
     :worktree-dir    canonical-dir-or-nil
     :no-mr           boolean
     :branch-prefix   string-or-nil
     :shared-mr       true for one combined MR (optional)
     :mr-options      {:draft? bool :target str :reviewers [...] :assignees [...]
                       :title str :text str} (optional, title and text are shared MR overrides)
     :ticket-tracker  {:adapter kw :base-url str} (optional)
     :import-results  optional mr import-reviews result rows or {:results [...]}, for reports only
     :review-report   optional {:state :pending | :ready :snapshot-id uuid-string :json path :markdown path}
     :order           [item-id ...]
     :status          :new | :running | :done | :paused | :waiting | :failed
     :pid             runner-pid (only while :running)
     :lock-waits      {item-id wait-start-epoch-ms} (optional, for display only)
     :quota-failures  confirmed agent, item and optional reset per exhaustion (cleared on resume)
     :quota-pause     item and admission reason or exhausted agent and optional reset (cleared on resume)
     :started         epoch-ms
     :updated         epoch-ms
     :failure         checkpoint-safe-string (only when :failed)
     :shared-branches {canonical-repo {:repo path :branch name :push? bool
                                       :order [item-id ...] :head sha :initial-head sha :upstream sha-or-nil}}
     :items           {item-id item-facts}}

  :review-only pins local HEAD in :base. Both local and existing MR reviews record
  :reviewed-sha in :execution :ready separately from any new :commit-shas.
  A private group keeps :reviews in item order. The parent owns dispatch,
  claim, lock union and completion. Each member has independent :execution,
  :history, :publication and :review-success, or :context true for code only.
  Existing MR reviews save :existing-mr {:host :repo :ref :source :sha :target :target-sha}
  with a separate :review-url for display and :publish-review? outside worker grants.
  A local :draft-review? saves {:path :count :digest} in :execution :ready :findings.
  :live-tests? pins :test-policy, :test-checks and :test-resources. The :live-tests
  evidence survives worker retries, including an uncertain result during a dispatch.
  MR attempts have an :attempt-id. A validated :review on the attempt keeps the
  findings reference and revision even across retries. The item freezes its
  :previous-review at run start and records :review-pass on successful completion.
  Private staging also pins :reviewer-id, saves assessment counts, advisory verdict
  and thread decisions without prose, and records :draft-intent
  at :review-staging. :draft-state marks each POST :sending until a refusal
  or a receipt. :partial-receipt and :receipt-history survive reconciliation
  and the final verified :draft-receipt. Conflict resolution saves an
  :execution :merge before :publication :push-intent. Only a verified review becomes
  :ready. Publication then goes from :pending through optional :review-posting to :verified.

  Per-item fact map and state transitions:
    :pending-follow-ups [source-mr-ref ...] from launch until scratch consumption
    :follow-ups [{:id :source :title :ready :question} ...] created by this run
    :rejected-follow-ups count of invalid files
    :execution   {:stage :pending -> :acquired -> :worker-started -> :verified
                  :by session-id :worker-proc {:pid :start :host :pid-ns} :worker-exited? bool
                  :writes-log-offset int :first-writes-log-offset int
                  :reflog-boundary {:head sha :size int :digest b64} (shared branch, first launch)
                  :base-sha sha :before-sha sha :verify-failed safe-string
                  :ready {:sha sha-or-nil :commit-shas [sha ...] :summary text :verification safe-string :work-digest b64}}
    :publication {:stage :pending -> :pushed -> :opening -> (:open-failed | :opened) -> :linked -> :verified
                         [-> (:note-missing | :note-posting) -> (:note-failed | :note-posted) -> :note-verified]
                  :pushed-sha sha :post-link-digest b64
                  :mr {:repo :source :target :sha :fields :ref :url}
                  :ticket-note {:ref :comment-id :url :journal-ids :note-digest}}
    :completion  {:stage :pending -> :completing -> (:done | :blocked | :skipped)
                  :target-state :done | :blocked | nil :reason safe-string :explicit-skip? bool}
    :history     [{:agent :reasoning :by :session :kind :started :ended :worker-started :worker-ended :outcome :sha :verification :failure
                   :tests final worker status, :test-metrics {:tests :assertions :rerun} (optional)
                   :quota normalized admission observations for this worker (optional)
                   :last-event-ms epoch-ms-or-nil (absent before activity tracking)
                   :last-event fixed-keyword (optional)
                   :provider-error {:category :http-status :reset-at} (optional on worker failure)
                   :publication-error {:operation :category :http-status :outcome :next-action} (optional)} ...]

  Gate and side-effect categories for unattended workers:
  - Runner-owned gates (:push, :open-mr, :mr-review-draft, :review-test, plus :ticket-note when combined with :open-mr):
    exercised exclusively by the runner; never written to Granted: on the item.
  - Local-only worker gate (:commit): observable in Git; auto-retriable when working tree is clean.
  - Workers exercise audited remote-write gates (gates/taskdock-write-gates) via Taskdock
    commands that append to writes.log. These include :mr-close, :mr-comment,
    :ticket-create, :ticket-note and :ticket-update. Interrupted attempts require explicit
    --retry-item ID after inspecting writes.log.
  - Unobservable external gates (everything else, including custom workspace gates): interrupted
    attempts require explicit --retry-item ID after verifying external state."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.deps :as deps]
            [taskdock.gates :as gates]
            [taskdock.item :as item]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- shared helpers & constants

(def dirty-worktree-msg
  "Standard checkpoint-safe error message for uncommitted changes in a checkout or worktree."
  "working tree has changes, inspect before continuing")

(defn check!
  "Fail with exit 1 and message unless ok is truthy."
  [ok message]
  (when-not ok (u/fail! u/exit-error message)))

(def shared-branch-finished-stages
  "Completion stages after which a shared-branch cursor advances to the next item."
  #{:done :blocked :skipped})

(def run-finished-stages
  "Completion stages that count as finished for the run as a whole."
  #{:done :skipped})

(def mr-verified-or-beyond-stages
  "Publication stages after successful MR read-back, including ticket note work."
  #{:verified :note-missing :note-posting :note-failed :note-posted :note-verified})

(def mr-opened-or-beyond-stages
  "Publication stages at or beyond MR creation."
  (into #{:opened :linked} mr-verified-or-beyond-stages))

(def pushed-or-beyond-stages
  "Publication stages at which :pushed-sha has already been pushed and verified on origin."
  (into #{:pushed :opening :open-failed} mr-opened-or-beyond-stages))

;; ------------------------------------------------------------- digest, text & readiness

(defn work-digest
  "Hash the rendered item bytes with Phase and Result removed so work, claim or grant changes
  are detected without treating retries or manual closures as work changes."
  [{:keys [doc]}]
  ;; Hash exactly the worker's snapshot, including the claim UUID and grants.
  ;; A retry refreshes Phase and a manual close adds Result. Neither changes the work.
  (let [text (-> doc (item/remove-field "Phase") (item/remove-field "Result") item/render)]
    (u/text-digest text)))

(def mr-url-placeholder
  "Placeholder replaced with the verified MR URL in a worker-drafted post-MR ticket note."
  "{{MR_URL}}")

(defn render-ticket-note
  "Render a worker-drafted post-MR ticket note with the verified MR URL.
  Returns nil when draft-text is nil or blank. Replaces {{MR_URL}} literally when present,
  otherwise prepends mr-url at the top of the note."
  [draft-text mr-url]
  (when-not (str/blank? draft-text)
    (let [trimmed (str/trim draft-text)]
      (if (str/includes? trimmed mr-url-placeholder)
        (str/replace trimmed mr-url-placeholder mr-url)
        (str mr-url "\n\n" trimmed)))))

(defn baseline-tests
  "Return the comma-separated test identifiers from a baseline failure marker."
  [summary]
  (when-let [[_ names] (re-matches #"\[tests=baseline-failures\] +(.+)" (or summary ""))]
    (let [tests (str/split names #", *" -1)]
      (when (every? #(re-matches #"(?U)(?=.*\w)[\w./:$#?!<>=+\[\]()-]+" %) tests)
        tests))))

(defn blocked-commit?
  "Whether the last worker reported a blocker and left repository work pending review."
  [{:keys [execution completion history mode]}]
  (and (#{:own-branch :shared-branch} mode)
       (= :pending (:stage completion))
       (= :worker-started (:stage execution))
       (:base-sha execution)
       (str/starts-with? (or (:failure (last (filter #(= :worker (:kind %)) history))) "") "BLOCKED:")))

(def ^:private decision-choices
  ["choose the approval gate" "clarify the scope" "choose the target branch"
   "clarify acceptance criteria" "resolve conflicting instructions"])

(def decision-prompt
  "Shared reply format for decisions in ordinary and review workers."
  (str "If a decision is needed, stop without asking or waiting. Reply on one line "
       "BLOCKED needs a decision: <summary>. Use exactly one summary: "
       (str/join ", " decision-choices) ", confirm the GATE gate, or choose between GATE and GATE. "
       "Use only built-in approval gate names, e.g. BLOCKED needs a decision: choose between ticket-note and ticket-update\n"
       "If none fits or details are sensitive, reply only BLOCKED needs a decision. "
       "Never include private details, credentials or transcript text. "))

(def ^:private approval-gates (set (map (comp name :id) gates/approval)))

(defn decision-summary
  "Accept only complete, bounded replies from the prompt vocabulary. A partial
  match or an arbitrary workspace gate name could expose private text."
  [answer]
  (when-let [[_ summary] (re-matches #"BLOCKED needs a decision: (.{1,80})" answer)]
    (or (some #(when (= summary %) %) decision-choices)
        (when-let [[_ gate] (re-matches #"confirm the ([a-z-]+) gate" summary)]
          (when (approval-gates gate) summary))
        (when-let [[_ a b] (re-matches #"choose between ([a-z-]+) and ([a-z-]+)" summary)]
          (when (and (not= a b) (approval-gates a) (approval-gates b)) summary)))))

(def test-metrics-prompt
  "Optional test detail shared by repository, repo-free and review workers."
  (str "After the test marker or BLOCKED tests failed, include known final counts like "
       "[metrics tests=629 assertions=1842 rerun=passed]. Omit unknown fields and logs. "
       "Include rerun only for checks that failed earlier in this attempt: "
       "rerun=passed only if you reran all affected checks successfully and tests passed, "
       "or rerun=failed if the rerun still failed. "))

(defn test-metrics
  "Keep only unique, valid fields consistent with the final test status."
  [status raw]
  (when (and raw (#{:passed :failed :baseline-failures} status))
    (let [fields (group-by first (map #(str/split % #"=" 2) (str/split raw #" +")))
          value (fn [k] (let [entries (fields k)]
                          (when (= 1 (count entries)) (second (first entries)))))
          number (fn [k] (some->> (value k) (re-matches #"[0-9]+") parse-long))
          tests (number "tests")
          assertions (number "assertions")
          rerun (if (= status :passed) :passed :failed)
          metrics (cond-> {}
                    tests (assoc :tests tests)
                    assertions (assoc :assertions assertions)
                    (= (name rerun) (value "rerun")) (assoc :rerun rerun))]
      (when (seq metrics) metrics))))

(defn test-outcome
  "Parse the optional [tests=passed|failed|not-run|baseline-failures] marker from a worker's READY summary.
  Returns :baseline-failures, :passed, :not-run, :failed, :malformed, or nil for a legacy summary with no marker."
  [summary]
  ;; Legacy replies without a marker confirm HEAD only. Never infer a pass
  ;; from prose, or treat a failed or malformed marker as a legacy reply.
  ;; Recognize whitespace mistakes before checking the exact spelling. A [tests]
  ;; heading in the prose after a marker is still ordinary text.
  (let [markers (re-seq #"(?iU)^\s*(?:\[\s*tests\b|tests\s*=)|\[\s*tests\s*(?:[=:]|(?:passed|failed|not-run|baseline-failures)\b)"
                        (or summary ""))]
    (cond
      (str/blank? summary) :malformed
      (empty? markers) nil
      (re-find #"(?iU)\[\s*tests\s*=\s*failed\s*\]" summary) :failed
      (next markers) :malformed
      (baseline-tests summary) :baseline-failures
      :else (if-let [[_ outcome] (re-matches #"\[tests=(passed|not-run)\] +\S.*" summary)]
              (keyword outcome)
              :malformed))))

(defn slugify
  "Convert text to a lowercase ASCII slug: non-ASCII-alphanumeric runs become a single '-',
  trimmed at both ends. Returns empty string when no ASCII alphanumerics remain."
  [s]
  (-> (str s)
      (str/replace #"[^A-Za-z0-9]+" "-")
      (.toLowerCase java.util.Locale/ROOT)
      (str/replace #"^-+|-+$" "")))

(defn strip-title-tags
  "Remove trailing (...) version tags from an item title (matching item/title-tags)."
  [title]
  (str/replace (str title) #"\s*\([^()]*\)\s*$" ""))

(defn needs-message
  "Instruction to clear Needs from the user, matching the item's current state."
  [{:keys [id state path]}]
  (str id " has questions under \"Needs from the user\". Answer them (taskdock answer " id
       " --text \"...\"), then "
       ;; `edit` only takes open items.
       (if (= :open state)
         (str "clear the field: taskdock edit " id " --needs \"None known\"")
         (str "set the field to \"None known\" in " path))))

(defn check-questions!
  "Report all unanswered questions in selection order before starting the batch."
  [items]
  (when-let [blocked (seq (filter :needs items))]
    ;; The item reader joins bullet values with newlines. Keep question text out
    ;; of the messages saved for live readiness failures during a run.
    (u/fail! u/exit-error
             (str/join "\n" (for [it blocked]
                              (str (needs-message it) "\n  - "
                                   (str/replace (:needs it) "\n" "\n  - ")))))))

(defn follow-up-blocker
  "Apply live opt-in to queue proposals, including explicit IDs and resumed runs.
  Decision items also require an answer even if someone just cleared Needs."
  [ws {:keys [id doc needs] :as it}]
  (when-let [kind (item/field doc "Taskdock follow-up")]
    (cond
      needs (needs-message it)
      (not (true? (get-in ws [:config :agent :follow-ups :allow-unattended])))
      (str id " requires :agent :follow-ups :allow-unattended true")
      (and (not= "ready" kind)
           (not-any? #(not (str/blank? (:text %))) (:answers (item/content doc))))
      (str id " requires an answer (taskdock answer " id " --text \"...\")"))))

(defn check-ready!
  "Refuse deferred items and open questions. An answer can be older than the question,
  so only the user can clear it."
  [ws {:keys [id needs not-before] :as it}]
  (check! (not (deps/deferred? it (u/now))) (str id " is not ready: not before " not-before))
  (check! (not needs) (needs-message it))
  (when-let [reason (follow-up-blocker ws it)] (check! false reason)))

;; ------------------------------------------------------------- shared-branch & execution predicates

(defn item-drifted?
  "True when an item whose :completion :stage was :done, :blocked or (non-explicit) :skipped
  was reopened to :open or :in-progress in live state."
  [item-facts live-item]
  (let [comp (:completion item-facts)
        stage (:stage comp)]
    (boolean (and live-item
                  (shared-branch-finished-stages stage)
                  (not (and (= :skipped stage) (:explicit-skip? comp)))
                  (#{:open :in-progress} (:state live-item))))))

(defn ready-verified?
  "Whether :execution :ready carries a valid verified work-digest (rejecting legacy
  checkpoints that saved a failed or malformed test marker)."
  [{:keys [execution]}]
  (let [{:keys [stage ready]} execution]
    (and (= :verified stage)
         (some? (:work-digest ready))
         (not (#{:failed :malformed} (test-outcome (:summary ready)))))))

(defn staged-work-valid?
  "An unlocked staged item can satisfy dependencies only while its verified claim is intact."
  [it live]
  (and (= :awaiting-mr (get-in it [:completion :stage]))
       (ready-verified? it)
       (= :in-progress (:state live))
       (= (get-in it [:execution :by]) (:claimed-by live))
       (:doc live)
       (= (get-in it [:execution :ready :work-digest]) (work-digest live))))

(defn shared-branch-head-id
  "First item still needing work, or nil if all have advanced. With live items, stop
  at reopened items and staged claims whose owner or work has changed."
  ([items cursor]
   (shared-branch-head-id items cursor nil))
  ([items cursor live-items]
   (first (remove (fn [id]
                    (let [it (get items id)
                          live (when live-items (live-items id))]
                      (if (= :awaiting-mr (get-in it [:completion :stage]))
                        (or (nil? live-items) (staged-work-valid? it live))
                        (and (shared-branch-finished-stages (get-in it [:completion :stage]))
                             (not (item-drifted? it live))))))
                  (:order cursor)))))

(defn shared-branch-paused?
  "True when a shared branch's first non-finished item in :order (the cursor head, including
  state drift on an earlier item) has derived status :failed. Pause state is derived rather
  than stored as a separate mutable flag."
  ([items cursor derived]
   (shared-branch-paused? items cursor derived nil))
  ([items cursor derived live-items]
   (boolean
    (when-let [head-id (shared-branch-head-id items cursor live-items)]
      (= :failed (:status (get derived head-id)))))))

(defn interrupted?
  "Whether a worker started on this item without leaving a verified result. Only then
  can uncommitted changes be its unfinished work."
  [item-facts]
  (let [{:keys [stage ready]} (:execution item-facts)]
    (and (= :worker-started stage) (nil? ready))))

(defn has-prior-attempt?
  "Whether this item has already started a worker attempt, recorded a ready SHA, or pushed
  commits on this branch."
  [item-facts]
  (let [{:keys [stage before-sha ready]} (:execution item-facts)
        {:keys [pushed-sha]} (:publication item-facts)]
    (boolean (or (#{:worker-started :verified} stage)
                 (some? before-sha)
                 (some? (:sha ready))
                 (some? pushed-sha)))))

;; ------------------------------------------------------------- :done-at policy & 3-state :completing

(def ^:private done-at-rank
  "Completion thresholds for code items in ascending order. :no-repo items complete under
  all code thresholds and block only under :manual."
  {:commit 1 :push 2 :mr-open 3 :mr-merged 4 :manual 5})

(defn live-done-at
  "Read live :done-at from the workspace config (default :commit). Never frozen in checkpoints."
  [ws]
  (or (get-in ws [:config :done-at]) :commit))

(defn- achieved-level
  "The highest code publication level an item's resolved grants reach (:commit, :push or
  :mr-open), or nil for :no-repo items."
  [{:keys [mode grants]}]
  (when (not= :no-repo mode)
    (cond
      (or (= :existing-mr mode) (contains? grants :open-mr)) :mr-open
      (contains? grants :push) :push
      :else :commit)))

(defn target-completion-state
  "Determine whether an item completes as :done or :blocked under the live :done-at policy.
  Requested publish stages always run first; this governs only the final item state."
  [done-at {:keys [mode] :as item-facts}]
  (let [policy (or done-at :commit)]
    (if (= :no-repo mode)
      (if (= :manual policy) :blocked :done)
      (let [achieved (achieved-level item-facts)]
        (if (>= (get done-at-rank achieved 0) (get done-at-rank policy 99))
          :done
          :blocked)))))

(defn stage-review?
  "Whether the runner has permission to stage private inline remarks for this review."
  [{:keys [draft-review? grants]}]
  (and draft-review? (contains? grants :mr-review-draft)))

(defn staging-intent
  "Bind the private write to one account, MR, diff and validated assessment."
  [{:keys [existing-mr execution]}]
  (merge (select-keys existing-mr [:ref :sha :target-sha :reviewer-id])
         (select-keys (:findings (:ready execution)) [:count :digest])))

(defn- staged-review-verified?
  [{:keys [existing-mr execution publication] :as facts}]
  (let [{:keys [sha findings]} (:ready execution)
        {:keys [draft-intent draft-receipt]} publication
        n (:count findings)
        github? (= :github (get-in existing-mr [:host :kind]))
        ids (if github? (:comment-ids draft-receipt) (:draft-ids draft-receipt))
        pins (select-keys existing-mr [:ref :sha :reviewer-id])]
    (and (= :verified (:stage publication))
         (= sha (:sha pins) (get-in publication [:mr :sha]))
         (= (:ref pins) (get-in publication [:mr :ref]))
         (= 2 (:version findings)) (:complete findings) (:certain findings) (:digest findings)
         (if (= 0 n)
           (and (nil? draft-intent) (nil? draft-receipt))
           (and (= pins (select-keys draft-receipt (keys pins)))
                (= draft-intent (staging-intent facts))
                (if github? (pos-int? (:review-id draft-receipt))
                    (= (:target-sha existing-mr) (get-in draft-receipt [:diff-refs :start_sha])))
                (pos-int? n) (= n (count ids) (count (set ids))) (every? pos-int? ids))))))

(defn check-review-receipt!
  "Require verified publication or a complete assessment with zero eligible drafts.
  Run the same checks after an interrupted completion."
  [{:keys [publish-review? publication execution] :as facts}]
  (when-let [members (:reviews facts)]
    (doseq [m members :when (not (:context m))]
      (check! (and (:review-success m) (ready-verified? m)
                   (= :verified (get-in m [:publication :stage]))) "unfinished review group")
      (check-review-receipt! m)))
  (when (and (not (:reviews facts)) (stage-review? facts))
    (check! (staged-review-verified? facts) "private review staging unverified"))
  (when publish-review?
    (check! (and (= :verified (:stage publication)) (:review-id publication)
                 (= (get-in execution [:ready :sha]) (get-in publication [:mr :sha])))
            "review publication unverified")))

(defn- group-result [facts]
  (str "Reviewed privately "
       (str/join ", " (for [{:keys [existing-mr context]} (:reviews facts)
                            :when (not context)]
                        (str (:ref existing-mr) "@" (:sha existing-mr))))))

(defn done-result-text
  "Build the one-line Result text for a verified item closing as :done."
  [item-facts]
  (let [mode (:mode item-facts)
        {:keys [sha summary]} (get-in item-facts [:execution :ready])
        mr-ref (get-in item-facts [:publication :mr :ref])]
    (cond
      (:reviews item-facts) (group-result item-facts)
      (= :no-repo mode) summary
      (#{:review-only :existing-mr} mode) (str "Reviewed " sha (when mr-ref (str " " mr-ref))
                                               (cond (:publish-review? item-facts) " (posted) "
                                                     (get-in item-facts [:publication :draft-receipt]) " (staged privately) "
                                                     :else " (local) ") summary)
      mr-ref (str sha " " mr-ref " " summary)
      :else (str sha " " summary))))

(defn blocked-reason-text
  "Build the standardized, non-sensitive Blocked by reason text for an item that stops below
  the live :done-at threshold."
  [done-at item-facts]
  (let [policy (or done-at :commit)
        mode (:mode item-facts)
        branch (:branch item-facts)
        sha (get-in item-facts [:execution :ready :sha])
        mr-ref (get-in item-facts [:publication :mr :ref])
        achieved (achieved-level item-facts)]
    (cond
      (:reviews item-facts) (str (group-result item-facts) ", "
                                 (if (= policy :mr-merged) "await merge" "confirm Done when and close manually"))
      (= :review-only mode) (str "Reviewed " sha " locally, confirm Done when and close manually")
      (= :no-repo mode) "completed; confirm Done when and close manually"
      :else
      (case policy
        :push
        (str sha " on " branch "; push manually")

        :mr-open
        (case achieved
          :commit (str sha " on " branch "; push and open MR manually")
          (str sha " on " branch "; open MR manually"))

        :mr-merged
        (case achieved
          :commit (str sha " on " branch "; push, open MR and wait for merge")
          :push (str sha " on " branch "; open MR and wait for merge")
          (str "waiting for merge of " mr-ref " (" sha ")"))

        :manual
        (case achieved
          :mr-open (str (if (= mode :existing-mr) "MR reviewed (" "MR opened (") mr-ref ", " sha "); confirm Done when and close manually")
          (str sha " on " branch "; confirm Done when and close manually"))

        (str sha " on " branch "; complete manually")))))

(defn- plural [n word]
  (str n " " word (when (not= 1 n) "s")))

(defn done-at-impact
  "Compute {:predicted-blocked :blocked-now :waiting-deps} for a planned run under done-at.
  :waiting-deps holds items in order that directly or transitively wait on a predicted-blocked
  item; :blocked-now holds predicted-blocked items that will actually execute and block first."
  [done-at order items live-items]
  (let [order-set (set order)
        predicted-blocked (into #{} (filter #(= :blocked (target-completion-state done-at (get items %)))) order)
        ;; order is topologically valid (prerequisites precede dependents), so one forward pass
        ;; finds every direct and transitive dependent of a predicted-blocked item.
        [_ waiting-deps]
        (reduce (fn [[tainted waiting] id]
                  (let [;; Shared MR workers satisfy internal waits before completion policy applies.
                        waits (when-not (:shared-mr (items id))
                                (filter order-set (:waits (live-items id))))
                        waits-on-blocked? (boolean (some tainted waits))
                        self-blocked? (contains? predicted-blocked id)]
                    [(if (or waits-on-blocked? self-blocked?) (conj tainted id) tainted)
                     (if waits-on-blocked? (conj waiting id) waiting)]))
                [#{} #{}]
                order)]
    {:predicted-blocked predicted-blocked
     :waiting-deps waiting-deps
     :blocked-now (set/difference predicted-blocked waiting-deps)}))

(defn done-at-warning
  "Return the stderr mismatch warning when live :done-at conflicts with the planned grants
  or leaves downstream dependents waiting, or nil when no warning is needed."
  [done-at order items live-items]
  (let [policy (or done-at :commit)
        {:keys [blocked-now waiting-deps]} (done-at-impact policy order items live-items)
        n-blocked (count blocked-now)
        n-waiting (count waiting-deps)
        dep-sentence (when (pos? n-waiting)
                       (str " " (plural n-waiting "dependent item")
                            " will wait for manual completion."))
        blocked-items (map items blocked-now)
        any-push? (boolean (some #(contains? (:grants %) :push) (vals items)))
        any-mr? (boolean (some #(contains? (:grants %) :open-mr) (vals items)))
        all-push? (and (seq blocked-items) (every? #(contains? (:grants %) :push) blocked-items))
        none-push? (every? #(not (contains? (:grants %) :push)) blocked-items)
        after-stage (cond
                      all-push? "pushing"
                      none-push? "committing"
                      :else "committing/pushing")]
    (cond
      (zero? n-blocked) nil
      (every? #(= :review-only (:mode %)) blocked-items)
      (str "warning: done-at is " (name policy) ". " (plural n-blocked "item") " will be blocked after local review." dep-sentence)
      :else
      (case policy
        :commit nil

        :push
        (str "warning: done-at is push, but "
             (if any-push? "not every item pushes" "this run does not push") ".\n"
             (plural n-blocked "item") " will be blocked after committing."
             dep-sentence)

        :mr-open
        (str "warning: done-at is mr-open, but "
             (if any-mr? "not every item opens MRs" "this run cannot open MRs") ".\n"
             (plural n-blocked "item") " will be blocked after " after-stage "."
             dep-sentence)

        :mr-merged
        (let [lacks-mr? (some #(and (not= :no-repo (:mode %))
                                    (not (:existing-mr %))
                                    (not (contains? (:grants %) :open-mr)))
                              blocked-items)]
          (cond
            lacks-mr?
            (str "warning: done-at is mr-merged, but "
                 (if any-mr? "not every item opens MRs" "this run cannot open MRs") ".\n"
                 (plural n-blocked "item") " will be blocked after " after-stage "."
                 dep-sentence)

            (pos? n-waiting)
            (str "warning: done-at is mr-merged.\n"
                 (plural n-blocked "item") " will be blocked waiting for merge."
                 dep-sentence)

            :else nil))

        :manual
        (when (pos? n-waiting)
          (str "warning: done-at is manual.\n"
               (plural n-blocked "item") " will be blocked for manual confirmation."
               dep-sentence))

        nil))))

(defn archived-stage
  "Completion stage when a runner-blocked item was closed outside the run."
  [live-state]
  (case live-state :done :done :dropped :skipped))

(defn classify-completing
  "Classify live item state for 3-state crash recovery when :completion :stage is :completing.
  `files/transition!` moves the item file first and rewrites its metadata second, leaving three
  recoverable points around a crash:
  - Before move (still :in-progress): :state-1-ready (digest matches) or :state-1-stale (edited).
  - Moved, not yet rewritten (:state-2-rewrite):
      * For :done: Result is nil, Claimed == by, work-digest matches.
      * For :blocked: Claimed == by and work-digest matches (never checks nil? :blocked-by,
        because a previously unblocked item retains its historical Blocked by line).
  - Moved and rewritten, before lock/session cleanup (:state-3-cleanup):
      * For :done: Result is present, Phase removed, Claimed == by, work-digest matches.
      * For :blocked: Claimed removed.
  - Already moved on to :done or :dropped after a :blocked target (:external-after-block).
  - Anything else returns :manual-reconciliation."
  [item-facts live-item live-digest]
  (let [target-state (or (get-in item-facts [:completion :target-state]) :done)
        by (get-in item-facts [:execution :by])
        ready-digest (get-in item-facts [:execution :ready :work-digest])
        live-state (:state live-item)]
    (cond
      (nil? live-item)
      :manual-reconciliation

      (= :in-progress live-state)
      (cond
        (not= by (:claimed-by live-item)) :manual-reconciliation
        (= ready-digest live-digest) :state-1-ready
        :else :state-1-stale)

      (and (= :done target-state) (= :done live-state))
      (cond
        (and (= by (:claimed-by live-item))
             (= (or (get-in item-facts [:completion :done-digest]) ready-digest) live-digest)
             (some? (:result live-item))
             (nil? (:phase live-item)))
        :state-3-cleanup

        (and (= by (:claimed-by live-item))
             (= ready-digest live-digest)
             (nil? (:result live-item)))
        :state-2-rewrite

        :else
        :manual-reconciliation)

      (and (= :blocked target-state) (= :blocked live-state))
      (cond
        (nil? (:claimed-by live-item))
        :state-3-cleanup

        (and (= by (:claimed-by live-item))
             (= ready-digest live-digest))
        :state-2-rewrite

        :else
        :manual-reconciliation)

      (and (= :blocked target-state) (#{:done :dropped} live-state))
      :external-after-block

      :else
      :manual-reconciliation)))

;; ------------------------------------------------------------- gate classification & audit metadata

(def runner-owned-gates
  "Gates exercised exclusively by the batch runner, never written to Granted: on the item."
  #{:push :open-mr :mr-review-draft :review-test})

(def repo-only-gates
  "Gates that apply only to repository items (:shared-branch or :own-branch) and are refused
  on :no-repo items."
  #{:commit :push :open-mr})

(def audited-write-gates
  "Worker-exercisable Taskdock-mediated remote write gates whose actions are audited in
  writes.log."
  gates/taskdock-write-gates)

(def unconditionally-refused-gates
  "Gates refused unconditionally in agent run regardless of workspace :gates overrides."
  #{:merge :add-item :move-item :approve-mr :force-push :break-lock :bypass-checks :secrets})

(defn effective-gate-sets
  "Unpack workspace :gates config into {:approval #{...} :forbidden #{...} :grantable #{...}}."
  [ws]
  (let [{:keys [approval forbidden grantable]} (gates/effective (get-in ws [:config :gates]))]
    {:approval (set (map :id approval))
     :forbidden (set (map :id forbidden))
     :grantable (set grantable)}))

(defn post-mr-ticket-note?
  "True when an item's resolved grants include both :open-mr and :ticket-note, activating
  runner-owned post-MR ticket note publication."
  [grants]
  (let [g (set grants)]
    (and (contains? g :open-mr)
         (contains? g :ticket-note))))

(defn verified-shared-mr?
  "Earlier items receive the final item's verified MR before their local link is saved."
  [{:keys [id shared-mr publication]} cursor]
  (and shared-mr (get-in publication [:mr :ref])
       (or (= :verified (:stage publication))
           (not= id (last (:order cursor))))))

(defn publication-step
  "First outstanding publication step for a verified result, or nil when ready to complete."
  [item-facts cursor]
  (let [{:keys [mode grants execution publication]} item-facts
        sha (get-in execution [:ready :sha])
        pub-stage (:stage publication)
        push-needed? (and (not= :no-repo mode)
                          (or (contains? grants :push) (:push? cursor))
                          (not (and (pushed-or-beyond-stages pub-stage)
                                    (= sha (:pushed-sha publication)))))
        mr-needed? (and (contains? grants :open-mr)
                        (not (mr-verified-or-beyond-stages pub-stage)))
        note-needed? (and (post-mr-ticket-note? grants)
                          (not= :note-verified pub-stage))]
    (cond
      (= mode :existing-mr)
      (when (not= :verified pub-stage)
        (cond
          (stage-review? item-facts) (if (= :review-staging pub-stage) :reconcile-review :stage-review)
          (:publish-review? item-facts) (if (= :review-posting pub-stage) :verify-review :post-review)))
      (verified-shared-mr? item-facts cursor) (when (= :opened pub-stage) :link-mr)
      push-needed? :push
      mr-needed? (case pub-stage
                   :opening :reconcile-mr
                   :opened :link-mr
                   :linked :verify-mr
                   :open-mr)
      note-needed? (case pub-stage
                     :note-posting :retry-ticket-note
                     :note-posted :verify-ticket-note
                     :post-ticket-note))))

(defn recovery-kind
  "Classify a non-worker resume attempt on an already-verified item."
  [item-facts cursor]
  (if (publication-step item-facts cursor) :publication :completion))

(defn worker-grants
  "The subset of an item's resolved grants that the worker itself may exercise.
  Runner-owned gates (:push, :open-mr, :mr-review-draft, :review-test and :ticket-note when combined with :open-mr)
  are never written to Granted: on the item."
  [grants]
  (let [g (set grants)]
    (set/difference g (if (post-mr-ticket-note? g)
                        (conj runner-owned-gates :ticket-note)
                        runner-owned-gates))))

(defn audited-worker-grants
  "Taskdock-mediated remote write gates exercisable by the worker for this item."
  [grants]
  (set/intersection (worker-grants grants) audited-write-gates))

(defn external-worker-grants
  "Unobservable external worker gates (everything beyond :commit and audited Taskdock write
  gates, including all custom workspace gates)."
  [grants]
  (set/difference (worker-grants grants) (conj audited-write-gates :commit)))

(defn- audit-entry-status
  "Classify one writes.log entry's status from structured flags only."
  [entry]
  (let [ch (:change entry)]
    (cond
      (or (:unconfirmed ch) (seq (:unconfirmed-links ch))) "unconfirmed"
      (:partial ch) "partial"
      :else "confirmed")))

(defn audit-entry-metadata
  "Extract strictly non-sensitive structured metadata from one writes.log entry.
  Never includes free-form text, titles, notes, approvals or credentials."
  [entry]
  {:gate (or (:gate entry) "unknown")
   :op (or (get-in entry [:change :op]) "unknown")
   :ref (let [r (:ref entry)]
          (if (and (string? r) (not (str/blank? r))) r "none"))
   :status (audit-entry-status entry)})

(defn format-audit-summary-lines
  "Format structured writes.log audit metadata entries (raw or already projected) as safe
  one-line summaries."
  [entries]
  (mapv (fn [entry]
          (let [{:keys [gate op ref status]} (if (contains? entry :status)
                                               entry
                                               (audit-entry-metadata entry))]
            (str "- gate=" gate " op=" op " ref=" ref " status=" status)))
        entries))

;; ------------------------------------------------------------- worker liveness & status derivation

(defn classify-worker-liveness
  "Classify worker process liveness when :execution :stage is :worker-started and the
  worker has not recorded a clean exit (either :worker-exited? is false or :worker-proc is
  still present). Accepts optional env {:host :pid-ns :alive-fn} for pure tests.
  Returns nil when the gate does not apply, else {:state :live :pid pid},
  {:state :uncertain :reason string}, or {:state :dead}."
  ([execution] (classify-worker-liveness execution nil))
  ([execution env]
   (when (and (= :worker-started (:stage execution))
              (or (false? (:worker-exited? execution))
                  (some? (:worker-proc execution))))
     (let [proc (:worker-proc execution)
           cur-host (if (contains? env :host) (:host env) (u/hostname))
           cur-pid-ns (if (contains? env :pid-ns) (:pid-ns env) (u/pid-namespace))
           check-alive (or (:alive-fn env)
                           (fn [pid start]
                             (if (some? start)
                               (u/process-alive? pid start)
                               (u/pid-alive? pid))))]
       (cond
         (or (nil? proc) (nil? (:pid proc)))
         {:state :uncertain :reason "worker process identity was not recorded"}

         (not= cur-host (:host proc))
         {:state :uncertain :reason (str "worker ran on another host (" (:host proc) ")")}

         (not= cur-pid-ns (:pid-ns proc))
         {:state :uncertain :reason "worker ran in another PID namespace"}

         (check-alive (:pid proc) (:start proc))
         {:state :live :pid (:pid proc)}

         :else
         {:state :dead})))))

(defn- fail-result
  [reason exit obligation]
  {:status :failed :reason reason :action nil :exit exit :obligations [obligation]})

(defn- side-effect-failure-message
  "Build the stderr/error message when plain resume refuses auto-retry of an interrupted
  item with audited remote-write and/or unobservable external worker grants."
  [audited-grants ext-grants audit-entries]
  (let [audited-str (str/join ", " (sort (map name audited-grants)))
        ext-str (str/join ", " (sort (map name ext-grants)))
        audited-part (when (seq audited-grants)
                       (if (seq audit-entries)
                         (str "previous worker ran with remote-write grants (" audited-str ") and recorded writes in writes.log:\n"
                              (str/join "\n" (format-audit-summary-lines audit-entries))
                              "\nInspect the server before retrying.")
                         (str "no audit entry was recorded in writes.log, but the previous worker ran with remote-write grants ("
                              audited-str ") and may have crashed before flushing writes.log. Check the server before retrying.")))
        ext-part (when (seq ext-grants)
                   (str "previous worker started with unobservable external grants (" ext-str
                        "). Verify external state before retrying."))]
    (str/join "\n" (keep identity [audited-part ext-part]))))

(defn- derive-liveness-failure
  "Check whether a still-running or unverifiable worker process blocks resuming item id."
  [{:keys [id live-state execution liveness-env retry? skip?]}]
  (let [liveness (classify-worker-liveness execution liveness-env)]
    (case (:state liveness)
      :live
      (fail-result :live-worker u/exit-error
                   {:type :live-worker
                    :pid (:pid liveness)
                    :message (str "worker process " (:pid liveness) " for " id
                                  " is still running; wait for it to finish or stop it before resuming")})

      :uncertain
      (when (and (not retry?)
                 (not (and (= :blocked live-state) (not skip?))))
        (fail-result :uncertain-liveness u/exit-manual
                     {:type :uncertain-liveness
                      :message (str "cannot verify whether previous worker for " id
                                    " exited (" (:reason liveness)
                                    "). Confirm it has stopped before retrying.")}))

      nil)))

(defn skip-hint
  "Offer skipping only when the run permits it."
  [{:keys [id shared-mr]}]
  (when-not shared-mr (str " or pass --skip-item " id)))

(defn- derive-completing-status
  "Derive recovery action when :completion :stage is :completing."
  [{:keys [id item-facts live-item live-digest live-state retry? skip?]}]
  (let [target-state (or (get-in item-facts [:completion :target-state]) :done)]
    (if skip?
      {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}
      (case (classify-completing item-facts live-item live-digest)
        ;; Live reviews release their server even on a failed move. Reacquire
        ;; all resources and reuse the verified assessment before retrying it.
        :state-1-ready
        {:status :runnable :reason nil :action (if (:live-tests? item-facts) :run-item :finish-completing)
         :obligations [] :exit nil}

        (:state-2-rewrite :state-3-cleanup :external-after-block)
        {:status :runnable :reason nil :action :finish-completing :obligations [] :exit nil}

        :state-1-stale
        (if retry?
          {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
          (fail-result :stale-ready u/exit-manual
                       {:type :stale-ready
                        :message (str id " changed since verification. Inspect the item and commits before retrying" (skip-hint item-facts))}))

        :manual-reconciliation
        (fail-result :manual-reconciliation u/exit-manual
                     {:type :manual-reconciliation
                      :message (str id " was completing as " (name target-state)
                                    " but is now " (name live-state)
                                    " in an unexpected state. Inspect before resuming" (skip-hint item-facts))})))))

(defn- derive-closed-status
  "Derive reconciliation or finished status when the live item is :done or :dropped."
  [{:keys [id item-facts comp-stage live-state live-digest ready ready-ok? behind-branch? skip?]}]
  (let [grants (:grants item-facts)]
    (cond
      (run-finished-stages comp-stage)
      (cond-> {:status :finished :reason comp-stage :action nil :obligations [] :exit nil}
        (and (= :done comp-stage) (= :dropped live-state))
        (assoc :warning (str id " was done in this run but is now dropped")))

      (= :blocked comp-stage)
      {:status :runnable :reason nil :action :reconcile-blocked-finished :obligations [] :exit nil}

      skip?
      (if behind-branch?
        {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}
        {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil})

      (and ready-ok? (= :done live-state))
      (let [pub-stage (get-in item-facts [:publication :stage])]
        (cond
          behind-branch?
          {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}

          ;; When an MR was attempted or opened but not yet linked into :work-digest,
          ;; allow live-digest to differ (e.g. user ran `taskdock link ID --mr REF`);
          ;; once :linked or :verified, :work-digest already includes the link.
          (and (contains? grants :open-mr)
               (#{:opening :opened} pub-stage))
          {:status :runnable :reason nil :action :finish-verified-closed :obligations [] :exit nil}

          (not= (:work-digest ready) live-digest)
          (fail-result :manual-reconciliation u/exit-manual
                       {:type :manual-reconciliation
                        :message (str id " changed since verification. Inspect the item and commits before resuming" (skip-hint item-facts))})

          :else
          {:status :runnable :reason nil :action :finish-verified-closed :obligations [] :exit nil}))

      :else
      (if behind-branch?
        {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}
        {:status :runnable :reason nil :action :reconcile-external-finish :obligations [] :exit nil}))))

(defn- derive-publication-status
  "Check in-flight MR and post-MR ticket-note publication recovery obligations (:opening,
  :note-posting, :opened with :post-link-digest, or already-opened MR whose claim or item
  digest changed unexpectedly). Returns nil if none apply."
  [{:keys [id item-facts live-state live-digest ready ready-ok? retry?]}]
  (let [publication (:publication item-facts)
        pub-stage (:stage publication)
        post-link-digest (:post-link-digest publication)
        mr-ref (get-in publication [:mr :ref])
        ticket-ref (or (get-in publication [:ticket-note :ref]) (:ticket-note-target item-facts))
        post-link-match? (and (= :opened pub-stage)
                              (some? post-link-digest)
                              (= post-link-digest live-digest))]
    (cond
      ;; Only the original verified assessment may enter private recovery.
      ;; Let normal scheduling reacquire locks before inspecting host drafts.
      (and (or (= :review-staging pub-stage) (:draft-intent publication) (:draft-receipt publication))
           (not (and (stage-review? item-facts) ready-ok? (= :in-progress live-state)
                     (= (:draft-intent publication) (staging-intent item-facts)))))
      (fail-result :manual-reconciliation u/exit-manual
                   {:type :manual-reconciliation
                    :message (str id " has an uncertain private review. Inspect the host and writes.log before skipping.")})

      ;; In-flight MR creation with uncertain outcome: always reconcile read-only first,
      ;; never auto-create or discard :ready.
      (= :opening pub-stage)
      (if (= :in-progress live-state)
        {:status :runnable :reason nil :action :reconcile-opening
         :retry? retry? :obligations [] :exit nil}
        (fail-result :manual-reconciliation u/exit-manual
                     {:type :manual-reconciliation
                      :message (str id " was opening an MR but is now " (name live-state)
                                    ". Inspect the git host before resuming" (skip-hint item-facts))}))

      ;; In-flight post-MR ticket note with uncertain outcome: never blindly double-post.
      (= :note-posting pub-stage)
      (cond
        (not= :in-progress live-state)
        (fail-result :manual-reconciliation u/exit-manual
                     {:type :manual-reconciliation
                      :message (str id " was posting a ticket note to " (or ticket-ref "(unknown)")
                                    " but is now " (name live-state)
                                    ". Inspect the tracker before resuming" (skip-hint item-facts))})

        (and ready-ok? (not= (:work-digest ready) live-digest))
        (fail-result :manual-reconciliation u/exit-manual
                     {:type :manual-reconciliation
                      :message (str id " changed unexpectedly while posting a ticket note to "
                                    (or ticket-ref "(unknown)")
                                    ". Inspect the item and tracker before resuming" (skip-hint item-facts))})

        retry?
        {:status :runnable :reason nil :action :reconcile-note-posting :obligations [] :exit nil}

        :else
        (fail-result :uncertain-ticket-note u/exit-manual
                     {:type :uncertain-ticket-note
                      :message (str id ": ticket note posting to " (or ticket-ref "(unknown)")
                                    " had an uncertain outcome"
                                    (when mr-ref (str " (MR " mr-ref " is open)"))
                                    ". Inspect " (or ticket-ref "the ticket") " and writes.log. "
                                    "Retry only if the note was not posted. Otherwise pass --skip-item " id)}))

      ;; In-flight MR linking recovery: disk must match either pre-link ready digest
      ;; or saved :post-link-digest; any other digest is an unrelated concurrent edit.
      (and (= :opened pub-stage) (some? post-link-digest)
           (or (not= :in-progress live-state)
               (not (or (= (:work-digest ready) live-digest) post-link-match?))))
      (fail-result :manual-reconciliation u/exit-manual
                   {:type :manual-reconciliation
                    :message (str id " changed unexpectedly while linking MR " (or mr-ref "(unknown)")
                                  ". Inspect the item before resuming" (skip-hint item-facts))})

      ;; Already-opened/linked/verified MR (or post-MR ticket-note stage) whose claim was lost
      ;; or item edited concurrently.
      (and (mr-opened-or-beyond-stages pub-stage)
           (or (not= :in-progress live-state)
               (and ready-ok? (not= (:work-digest ready) live-digest) (not post-link-match?))))
      (fail-result :manual-reconciliation u/exit-manual
                   {:type :manual-reconciliation
                    :message (str id " already opened MR " (or mr-ref "(unknown)")
                                  " but changed unexpectedly (" (name live-state)
                                  "). Inspect the item and MR before resuming" (skip-hint item-facts))})

      :else nil)))

(defn- derive-live-item-status
  "Derive scheduling status for an item whose live workspace state is :open or :in-progress."
  [{:keys [id item-facts cursor comp-stage live-item live-state live-digest ready ready-ok?
           behind-branch? unmet-waits now git-state audit-state recover? retry? skip?] :as dctx}]
  (let [grants (:grants item-facts)
        execution (:execution item-facts)
        is-interrupted? (interrupted? item-facts)
        audited-g (audited-worker-grants grants)
        ext-g (external-worker-grants grants)
        has-side-effects? (and is-interrupted? (boolean (or (seq audited-g) (seq ext-g))))
        audit-error (:error audit-state)
        audit-entries (vec (:entries audit-state))
        dirty? (boolean (:dirty? git-state))
        publication (:publication item-facts)
        post-link-match? (and (= :opened (:stage publication))
                              (some? (:post-link-digest publication))
                              (= (:post-link-digest publication) live-digest))]
    (cond
      ;; State drift: previously completed, skipped or runner-blocked item was reopened.
      (shared-branch-finished-stages comp-stage)
      (cond
        skip? {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}
        retry? {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
        :else (fail-result :state-drift u/exit-manual
                           {:type :state-drift
                            :message (str id " was " (name comp-stage) " in this run but is now "
                                          (name live-state) ". Restore its state" (when-not (:shared-mr item-facts) ", retry it") (skip-hint item-facts))}))

      ;; Explicit skip before execution checks (head/clean check runs in execute-skip-item!).
      skip?
      {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}

      ;; Claimed by another session.
      (and (= :in-progress live-state) (not= (:by execution) (:claimed-by live-item)))
      (fail-result :claimed-by-other u/exit-error
                   {:type :claimed-by-other
                    :message (str id " claimed elsewhere")})

      ;; In-flight or previously opened MR recovery takes precedence over stale-ready.
      :else
      (or (derive-publication-status dctx)
          (cond
            ;; Stale :ready digest mismatch: item changed after verification.
            (and ready-ok? (not= (:work-digest ready) live-digest) (not post-link-match?))
            (if retry?
              {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
              (fail-result :stale-ready u/exit-manual
                           {:type :stale-ready
                            :message (str id " changed since verification. Inspect the item and commits before retrying" (skip-hint item-facts))}))

            ;; Shared-branch cursor head gating.
            behind-branch?
            {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}

            ;; Live dependency waits or future Not before.
            (seq unmet-waits)
            {:status :waiting :reason :waiting-on-dep :action nil :obligations [] :exit nil
             :detail (str id " waits on " (str/join ", " (map :id unmet-waits)))}

            (deps/deferred? live-item (or now (u/now)))
            {:status :waiting :reason :waiting-external :action nil :obligations [] :exit nil
             :detail (str id " is not ready: not before " (:not-before live-item))}

            ;; Open questions under Needs from the user.
            (:needs live-item)
            (fail-result :needs-from-user u/exit-error
                         {:type :needs-from-user
                          :message (needs-message live-item)})

            (:follow-up-blocker dctx)
            (fail-result :follow-up-disabled u/exit-error
                         {:type :follow-up-disabled :message (:follow-up-blocker dctx)})

            ;; Git branch error.
            (:error git-state)
            (fail-result :git-state u/exit-error
                         {:type :git-state
                          :message (:error git-state)})

            ;; Unreadable writes.log on an interrupted item with audited remote-write grants.
            (and has-side-effects? audit-error)
            (fail-result :audit-log-error u/exit-manual
                         {:type :audit-log-error
                          :message (str "cannot inspect writes.log for " id ": " audit-error)})

            ;; Side-effect retry gate: requires explicit --retry-item ID (and --recover-worktree ID when dirty).
            (and has-side-effects? (not retry?))
            (fail-result :uncertain-side-effects u/exit-manual
                         (cond-> {:type :uncertain-side-effects
                                  :message (side-effect-failure-message audited-g ext-g audit-entries)}
                           dirty? (assoc :dirty-paths (:dirty-paths git-state))))

            ;; Post-worker verification failure (e.g. unauthorized item edit or corrupted
            ;; writes.log): never silently auto-retry on plain resume; require --retry-item ID.
            (and is-interrupted? (some? (:verify-failed execution)) (not retry?))
            (fail-result :verify-failed u/exit-manual
                         {:type :verify-failed
                          :message (str id ": " (:verify-failed execution)
                                        ". Inspect the item and commits before retrying" (skip-hint item-facts))})

            ;; Dirty working tree check (still required even when --retry-item was passed).
            ;; Never allow --recover-worktree when uncommitted changes sit on a different branch.
            (and dirty? (not (and is-interrupted? recover? (not (:other-branch-dirty? git-state)))))
            (let [wt-note (when-let [wt (:worktree item-facts)] (str " in worktree " wt))]
              (if (and is-interrupted? (not (:other-branch-dirty? git-state)))
                (fail-result :dirty-worktree u/exit-error
                             {:type :dirty-worktree
                              :recoverable? true
                              :dirty-paths (:dirty-paths git-state)
                              :message (str dirty-worktree-msg wt-note)})
                (fail-result :dirty-worktree u/exit-error
                             {:type :dirty-worktree
                              :recoverable? false
                              :dirty-paths (:dirty-paths git-state)
                              :message (str dirty-worktree-msg wt-note
                                            (when (or recover? (:other-branch-dirty? git-state))
                                              (if (:other-branch-dirty? git-state)
                                                (str " on branch " (:branch git-state)
                                                     " (expected " (:branch item-facts) ")")
                                                (str ". No worker was interrupted on " id
                                                     ", so there is nothing to recover"))))})))

            ;; HEAD ancestry / cursor consistency checks.
            (and (some? (:descends-cursor? git-state)) (not (:descends-cursor? git-state)))
            (fail-result :git-state u/exit-error
                         {:type :git-state
                          :message "local HEAD changed since checkpoint"})

            (and (some? (:head git-state)) cursor
                 (not (has-prior-attempt? item-facts))
                 (not= (:head git-state) (:head cursor)))
            (fail-result :git-state u/exit-error
                         {:type :git-state
                          :message "local HEAD changed since checkpoint"})

            :else
            {:status :runnable
             :reason nil
             :action :run-item
             :recover? (boolean (and dirty? is-interrupted? recover?))
             :side-effect-retry? has-side-effects?
             :audit-entries (when has-side-effects? audit-entries)
             :obligations []
             :exit nil})))))

(defn derive-item-status
  "Purely derive one item's scheduling status and recovery obligations from persistent
  checkpoint facts, shared-branch cursors, live item state, live unmet waits, git state,
  audit state, and resume options.

  Precedence order:
  1. Active in-flight worker (:running)
  2. Live or unverifiable previous worker process (:live-worker / :uncertain-liveness)
  3. Missing live item file
  4. In-flight 3-state :completing crash recovery
  5. Explicit --skip-item record
  6. Live :done / :dropped reconciliation
  7. Live :blocked waiting state
  8. Live :open / :in-progress drift, claim, MR publication, readiness, git, audit & dirty gates.

  Returns {:status (:runnable | :running | :waiting | :failed | :finished)
           :reason keyword-or-nil :action keyword-or-nil :obligations [...] :exit int-or-nil
           :detail string-or-nil :warning string-or-nil :recover? bool
           :side-effect-retry? bool :audit-entries [...]}"
  [{:keys [item-facts items shared-branches live-item live-items unmet-waits now
           git-state live-work-digest resume-opts active? liveness-env audit-state follow-up-blocker]}]
  (if active?
    {:status :running :reason nil :action nil :obligations [] :exit nil}
    (let [id (:id item-facts)
          mode (:mode item-facts)
          execution (:execution item-facts)
          completion (:completion item-facts)
          comp-stage (:stage completion)
          exec-stage (:stage execution)
          ready (:ready execution)
          live-state (:state live-item)
          live-digest (or live-work-digest (when (:doc live-item) (work-digest live-item)))
          recover? (contains? (:recover-worktree resume-opts) id)
          retry? (contains? (:retry-item resume-opts) id)
          skip? (contains? (:skip-item resume-opts) id)
          cursor (when (= :shared-branch mode) (get shared-branches (:repo item-facts)))
          cursor-head-id (when cursor (shared-branch-head-id items cursor live-items))
          behind-branch? (and (= :shared-branch mode)
                              (some? cursor)
                              (some? cursor-head-id)
                              (let [idx-id (.indexOf ^java.util.List (:order cursor) id)
                                    idx-head (.indexOf ^java.util.List (:order cursor) cursor-head-id)]
                                (and (not= -1 idx-id) (not= -1 idx-head) (> idx-id idx-head))))
          dctx {:id id :item-facts item-facts :cursor cursor :comp-stage comp-stage
                :execution execution :live-item live-item :live-state live-state :live-digest live-digest
                :ready ready :ready-ok? (ready-verified? item-facts) :behind-branch? behind-branch?
                :unmet-waits unmet-waits :now now :git-state git-state :audit-state audit-state
                :follow-up-blocker follow-up-blocker
                :liveness-env liveness-env :recover? recover? :retry? retry? :skip? skip?}]
      (or (when (and (not (run-finished-stages comp-stage))
                     (not= :completing comp-stage))
            (derive-liveness-failure dctx))
          (cond
            (and (#{:review-only :existing-mr} (:mode item-facts)) (not skip?)
                 (not (or (run-finished-stages comp-stage) (= :completing comp-stage)))
                 (or (#{:done :dropped} live-state)
                     (and (or (:merge execution) (ready-verified? item-facts))
                          (not= live-digest (or (:work-digest ready) (get-in execution [:merge :work-digest]))))))
            (fail-result :manual-reconciliation u/exit-manual
                         {:type :manual-reconciliation :message (str id " changed during review. Inspect before skipping.")})

            (and (:shared-mr item-facts)
                 (not (or (shared-branch-finished-stages comp-stage) (= :completing comp-stage)))
                 (or (nil? live-item) (#{:done :dropped} live-state)
                     (and (ready-verified? item-facts)
                          (or (not= :in-progress live-state)
                              (not= (:by execution) (:claimed-by live-item))
                              (not (and live-digest
                                        (or (= live-digest (:work-digest ready))
                                            (= live-digest (get-in item-facts [:publication :post-link-digest])))))))))
            (fail-result :manual-reconciliation u/exit-manual
                         {:type :manual-reconciliation :message (str id " changed during shared MR run")})

            (= :awaiting-mr comp-stage)
            {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}

            (nil? live-item)
            (cond
              (run-finished-stages comp-stage)
              {:status :finished :reason comp-stage :action nil :obligations [] :exit nil}

              skip?
              {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}

              :else
              (fail-result :manual-reconciliation u/exit-manual
                           {:type :manual-reconciliation
                            :message (str id " not found in workspace")}))

            (= :completing comp-stage)
            (derive-completing-status dctx)

            ;; An item explicitly dropped from this run via --skip-item stays skipped regardless
            ;; of its live workspace state unless the user explicitly asks to --retry-item it.
            (and (= :skipped comp-stage) (:explicit-skip? completion))
            (if retry?
              {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
              {:status :finished :reason :skipped :action nil :obligations [] :exit nil})

            (#{:done :dropped} live-state)
            (derive-closed-status dctx)

            ;; Live item is :blocked: never erase :execution/:publication/:completion facts so
            ;; unblocking it later automatically re-derives the exact same recovery obligations.
            (= :blocked live-state)
            (if skip?
              (if (and behind-branch? (not= :pending exec-stage))
                {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}
                {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil})
              {:status :waiting :reason :blocked :action nil :obligations [] :exit nil
               :detail (str id " is blocked")})

            :else
            (derive-live-item-status dctx))))))

(defn retry-facts
  "Project the checkpoint after retry, keeping an existing claim and any reusable push."
  [{:keys [execution completion] :as facts} live-item clear-base?]
  (let [keep-claim? (and (= :in-progress (:state live-item))
                         (some? (:by execution))
                         (= (:by execution) (:claimed-by live-item)))
        drifted? (shared-branch-finished-stages (:stage completion))
        prev-sha (get-in execution [:ready :sha])]
    (cond-> (-> facts
                (assoc :completion {:stage :pending :target-state nil})
                (update :execution dissoc :verify-failed)
                (assoc-in [:execution :stage] (if keep-claim? :acquired :pending))
                (assoc-in [:execution :by] (when keep-claim? (:by execution)))
                (assoc-in [:execution :ready] (when (and (not drifted?) prev-sha) {:sha prev-sha})))
      clear-base?
      (-> (update :execution assoc :base-sha nil :before-sha nil)
          (assoc :publication {:stage :pending :pushed-sha nil}))
      (not clear-base?)
      (-> (assoc-in [:publication :stage] :pending)
          (update :publication dissoc :post-link-digest :ticket-note))
      drifted? (update :execution dissoc :first-writes-log-offset))))

(defn recovery-status
  "Surface hidden failures without dispatching a waiting item or bypassing the reset.
  A reset consumes retry permission before the next pass."
  ([input] (recovery-status input (derive-item-status input)))
  ([{:keys [item-facts live-item clear-base?] :as input} d]
   (let [id (:id item-facts)
         checked (cond
                   (= :retry-item (:action d))
                   (let [facts (retry-facts item-facts live-item clear-base?)]
                     (derive-item-status (-> input
                                             (assoc :item-facts facts)
                                             (assoc-in [:items id] facts)
                                             (update-in [:resume-opts :retry-item] disj id))))

                   (and (= :waiting-on-dep (:reason d)) (interrupted? item-facts))
                   (derive-item-status (dissoc input :unmet-waits)))]
     (if (= :failed (:status checked)) (merge d checked) d))))

(defn recovery-requirements
  "Describe the next invocation using this pass's probes. Try the consent flags only in
  memory, so a higher-priority check cannot hide another requirement or a hard blocker."
  [{:keys [item-facts audit-state] :as input}]
  (let [{:keys [id grants]} item-facts
        derive #(recovery-status (assoc input :resume-opts %))
        plain (derive {})
        retry? (and (or (not (:shared-mr item-facts)) (= :pending (get-in item-facts [:completion :stage])))
                    (contains? #{:uncertain-liveness :uncertain-side-effects :verify-failed
                                 :stale-ready :state-drift :uncertain-ticket-note} (:reason plain)))
        opts (when retry? {:retry-item #{id}})
        retried (if retry? (derive opts) plain)
        recover? (get-in retried [:obligations 0 :recoverable?])
        result (if recover? (derive (assoc opts :recover-worktree #{id})) retried)]
    (if (= :failed (:status result))
      {:manual? true :obligations (:obligations result)}
      {:decision (select-keys result [:status :action])
       :retry? retry?
       :recover? recover?
       :obligations
       (cond-> (:obligations plain)
         ;; A single retry acknowledges both checks. Explain both before suggesting it.
         (and (= :uncertain-liveness (:reason plain)) (:side-effect-retry? result))
         (conj {:type :uncertain-side-effects
                :message (side-effect-failure-message (audited-worker-grants grants)
                                                      (external-worker-grants grants)
                                                      (:entries audit-state))})
         (and retry? recover?) (into (:obligations retried)))})))

(defn recovery-flags
  "List only consents that the recovery checks found applicable."
  [{:keys [retry? recover?]}]
  (cond-> []
    retry? (conj "--retry-item")
    recover? (conj "--recover-worktree")))

(defn derive-terminal-status
  "Derive the terminal run status and exit code once no active workers and no runnable items
  remain (or stop was requested and active workers finished).
  Returns {:status (:done | :paused | :waiting | :failed) :exit int}."
  [order derived stop-requested?]
  (let [states (map derived order)
        failed (filter #(= :failed (:status %)) states)
        waiting (filter #(= :waiting (:status %)) states)
        unfinished (remove #(= :finished (:status %)) states)]
    (cond
      (seq failed)
      {:status :failed
       :exit (if (some #(= u/exit-manual (:exit %)) failed)
               u/exit-manual
               u/exit-error)}

      (empty? unfinished)
      {:status :done :exit u/exit-ok}

      stop-requested?
      {:status :paused :exit u/exit-ok}

      (seq waiting)
      {:status :waiting :exit u/exit-unavailable}

      :else
      {:status :paused :exit u/exit-ok})))

;; ------------------------------------------------------------- legacy checkpoint normalization

(defn normalize-legacy-run
  "Convert a v1 single-cursor checkpoint (where :items is a vector of IDs) into the v2
  fact-based map in memory, without modifying the file on disk."
  [{:keys [items index status by ready attempted repo branch push head upstream history created] :as batch}]
  (let [order (vec items)
        idx (or index 0)
        grants (if push #{:commit :push} #{:commit})
        ready-v2 (when ready
                   (cond-> (dissoc ready :item-digest)
                     (:item-digest ready) (assoc :work-digest (:item-digest ready))))
        items-map (into {}
                        (map-indexed
                         (fn [i id]
                           (let [current? (= i idx)
                                 done? (< i idx)
                                 attempts (if history
                                            (vec (get history id))
                                            (cond
                                              done? [{:outcome :unknown}]
                                              (and current? by) [{:by by :outcome status :sha (:sha ready)}]
                                              :else []))]
                             [id {:id id
                                  :mode :shared-branch
                                  :checkout nil
                                  :repo repo
                                  :worktree nil
                                  :branch branch
                                  :base nil
                                  :grants grants
                                  :locks nil
                                  :title nil
                                  :execution {:stage (cond
                                                       (and current? ready-v2) :verified
                                                       (and current? attempted) :worker-started
                                                       (and current? by) :acquired
                                                       :else :pending)
                                              :by (when current? by)
                                              :worker-proc nil
                                              :writes-log-offset nil
                                              :base-sha nil
                                              :before-sha nil
                                              :ready (when current? ready-v2)}
                                  :publication {:stage :pending :pushed-sha nil}
                                  :completion {:stage (if done? :done :pending) :target-state (when done? :done)}
                                  :history attempts}]))
                         order))]
    (cond-> {:id (:id batch)
             :workspace (:workspace batch)
             :agent (:agent batch)
             :reasoning (:reasoning batch)
             :strategy :shared-branch
             :parallel 1
             :order order
             :status status
             :pid (:pid batch)
             :started created
             :updated (:updated batch)
             :items items-map
             :shared-branches (if repo
                                {repo {:repo repo :branch branch :push? (boolean push)
                                       :order order :head head :upstream upstream}}
                                {})}
      (:failure batch) (assoc :failure (:failure batch))
      branch (assoc :legacy-branch branch))))

(defn normalize-run
  "Ensure a loaded checkpoint uses the v2 fact-based structure."
  [batch]
  (if (vector? (:items batch))
    (normalize-legacy-run batch)
    ;; Older runners saved provider prose after partial reviewer assignments.
    ;; Never carry it forward when resuming. Verification uses the requested fields.
    (update batch :items update-vals
            (fn [it]
              (if (get-in it [:publication :mr :people-error])
                (update-in it [:publication :mr] dissoc :people-error)
                it)))))
