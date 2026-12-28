(ns taskdock.batch
  "Sequential agent runs. The runner owns claims, grants and pushes. A worker handles
  exactly one item. Local checkpoints let a retry finish a verified push without coding again."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.gates :as gates]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.util :as u]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

(defn- check! [ok message]
  (when-not ok (u/fail! u/exit-error message)))

(defn- run-git [repo env options command & args]
  ;; Never echo remote URLs or Git's authentication errors.
  (let [env (merge {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"} env)
        r (apply p/sh {:dir repo :extra-env env} "git" (concat options [command] args))]
    (check! (zero? (:exit r)) (str "git " command " failed in " repo))
    (:out r)))

(defn- git [repo & args]
  (str/trim (apply run-git repo nil nil args)))

(defn- nul-split
  "The entries of Git's -z output."
  [out]
  (remove str/blank? (str/split out #"\u0000")))

(defn- path-in
  "The path of file relative to dir, with / as Git wants it on every platform: an empty string
  for dir itself, nil for a file outside it."
  [dir file]
  ;; Git resolves symlinks in the checkout path, the workspace path may still have them.
  (let [dir (fs/canonicalize dir)
        file (fs/canonicalize file)]
    (cond
      (= dir file) ""
      (fs/starts-with? file dir) (str/join "/" (fs/components (fs/relativize dir file))))))

(defn- own-paths
  "The paths in the checkout that belong to taskdock, relative to its top. The runner moves items
  and takes locks there itself, so changes to them say nothing about the worker's code."
  [{:keys [repo workspace]}]
  ;; Read the locks folder from the config: saved runs hold only the workspace path.
  (let [{:keys [locks-dir]} (config/load-workspace workspace {} nil)
        root (path-in repo workspace)
        locks (path-in repo locks-dir)
        ;; Usually the locks folder is in the workspace folder, so it is left out with it.
        covered? (and (seq root) (path-in workspace locks-dir))]
    (distinct
     (concat (cond
               (nil? root) nil
               ;; The workspace is the checkout: leaving out all of it would hide the code too.
               (= "" root) (concat (map files/state-names files/states) ["ids" "cache" "writes.log"])
               :else [root])
             (when (and (seq locks) (not covered?)) [locks])
             [".taskdock.edn"]))))

(defn- changes
  "Uncommitted changes as [status path] pairs, with Git's two status letters. A rename is a
  deletion plus an addition, so every path that is touched has its own entry. Leaves out
  taskdock's own files."
  [{:keys [repo] :as batch}]
  (for [entry (nul-split (apply run-git repo nil nil "status" "--porcelain" "-z" "--no-renames"
                                "--untracked-files=all" "--ignore-submodules=none" "--" "."
                                (map #(str ":(top,exclude,literal)" %) (own-paths batch))))]
    ;; An untracked nested repository ends in a slash. Committed, it does not.
    [(subs entry 0 2) (str/replace (subs entry 3) #"/$" "")]))

(defn- descends?
  "Whether sha is ancestor itself or builds on it."
  [repo ancestor sha]
  (zero? (:exit (p/sh {:dir repo} "git" "merge-base" "--is-ancestor" ancestor sha))))

(defn- branch-head
  "HEAD of the expected branch, whatever the state of the working tree."
  [{:keys [repo branch]}]
  (check! (= branch (git repo "branch" "--show-current")) (str "expected checked-out branch " branch))
  (git repo "rev-parse" "HEAD"))

(def ^:private dirty "working tree has changes, inspect before continuing")

(defn- warn-paths!
  "Name at most five paths on stderr. Error messages go into the run history, so they must not
  hold the paths themselves."
  [label paths]
  (let [more (- (count paths) 5)]
    ;; pr-str keeps an odd file name on one line.
    (u/warn! (str label ": " (str/join ", " (map pr-str (take 5 paths)))
                  (when (pos? more) (str " and " more " more"))))))

(defn- head [batch]
  (let [sha (branch-head batch)
        found (changes batch)]
    (when (seq found)
      (warn-paths! "uncommitted changes" (map second found))
      (u/fail! u/exit-error dirty))
    sha))

(defn- interrupted?
  "Whether a worker started on the current item without leaving a verified result. Only then
  can uncommitted changes be its unfinished work."
  [{:keys [attempted ready]}]
  (boolean (and attempted (not ready))))

(defn- remote [{:keys [repo branch push]}]
  (when push
    ;; Git pushes to every push URL, but a checkpoint tracks a single upstream.
    (let [[url & others] (str/split-lines (git repo "remote" "get-url" "--push" "--all" "origin"))
          _ (check! (and (seq url) (empty? others)) "origin must have exactly one push URL")
          ref (str "refs/heads/" branch)
          ;; ls-remote origin reads the fetch URL. When it differs, give Git a
          ;; temporary remote via the environment so credentials stay out of argv.
          rows (if (= url (git repo "remote" "get-url" "origin"))
                 (git repo "ls-remote" "origin" ref)
                 (let [alias (str "taskdock-" (random-uuid))]
                   (run-git repo {"TASKDOCK_PUSH_URL" url}
                            [(str "--config-env=remote." alias ".url=TASKDOCK_PUSH_URL")]
                            "ls-remote" alias ref)))]
      (first (str/split rows #"\s+")))))

(defn- check-ready!
  "Refuse deferred items and open questions. An answer can be older than the question,
  so only the user can clear it."
  [{:keys [id needs state path not-before] :as it}]
  (check! (not (deps/deferred? it (u/now))) (str id " is not ready: not before " not-before))
  (check! (not needs)
          (str id " has questions under \"Needs from the user\". Answer them (taskdock answer " id
               "), then "
               ;; `edit` only takes open items.
               (if (= :open state)
                 (str "clear the field: taskdock edit " id " --needs \"None known\"")
                 (str "set the field to \"None known\" in " path)))))

(defn- select-items [{:keys [ws opts] :as ctx}]
  (check! (not= (boolean (:items opts)) (boolean (:where opts))) "use exactly one of --items or --where")
  (let [all (files/load-all ws)
        lookup (cmd/lookup ctx ws all)
        local (cmd/lookup-fn all)
        fl (cmd/filters ws opts)
        now (u/now)
        selected (if (:items opts)
                   (cmd/id-list ws (u/split-lists (:items opts)))
                   (mapv :id (deps/run-order
                              (filter #(and (= :open (:state %))
                                            (not (deps/deferred? % now))
                                            (not (deps/skip-reason % fl (cmd/versions-cfg ws)))) all)
                              lookup)))]
    (check! (seq selected) "no items selected")
    (reduce (fn [earlier id]
              (let [it (local id)]
                (check! (= :open (:state it)) (str id " is not open in this workspace"))
                (check-ready! it)
                (config/check-resources! ws (:resources it))
                (doseq [wait (deps/unmet-waits it lookup)]
                  (check! (earlier (:id wait)) (str id " needs " (:id wait) " earlier in the batch")))
                (conj earlier id))) #{} selected)
    selected))

(defn- check-gates! [ws push]
  (let [{:keys [approval forbidden grantable]} (gates/effective (get-in ws [:config :gates]))]
    (doseq [g (if push [:commit :push] [:commit])]
      (check! (and ((set grantable) g) (some #(= g (:id %)) approval)
                   (not-any? #(= g (:id %)) forbidden))
              (str "not grantable: " (name g))))))

(defn- plan [{:keys [opts] :as ctx}]
  (let [ws (cmd/ws! ctx)
        agent (cmd/arg! ctx 0 "AGENT")
        grants (set (u/split-lists (:grant opts)))
        effort (:reasoning opts)
        repo (git (str (or config/*cwd* (fs/cwd))) "rev-parse" "--show-toplevel")
        branch (cmd/opt! ctx :branch)
        push (contains? grants "push")]
    (worker/validate! {:agent agent :reasoning effort})
    (check! (or (= grants #{"commit"}) (= grants #{"commit" "push"})) "use --grant commit or --grant commit,push")
    (check-gates! ws push)
    (check! (= branch (git repo "branch" "--show-current")) (str "expected checked-out branch " branch))
    {:workspace (str (:root ws)) :repo repo :branch branch :push push :agent agent
     :reasoning effort :items (select-items ctx) :index 0}))

(defn draft
  "Validate and display the ordered snapshot. No state writes, network or worker."
  [ctx]
  (let [{:keys [agent branch items push reasoning] :as batch} (plan ctx)]
    {:data batch :text (str agent "  " branch "  commit" (when push ",push to origin")
                            "  no MR  " (or reasoning "default") "  " (count items) " items\n"
                            (str/join "\n" (for [id items]
                                             (str id "  " (:title (files/get-item! (:ws ctx) id))))))}))

(defn- folder [] (fs/path (config/state-dir) "runs"))
(defn- path [id suffix] (fs/path (folder) (str id suffix)))

(defn- save! [batch]
  (fsx/atomic-write! (path (:id batch) ".edn") (pr-str batch))
  batch)

(defn- with-history [{:keys [items index status by ready] :as batch}]
  ;; Old checkpoints cannot distinguish skipped items from successful ones.
  ;; Keep these gaps visible even after resuming with this version.
  (if (:history batch)
    batch
    (assoc batch :history
           (cond-> (zipmap (take index items) (repeat [{:outcome :unknown}]))
             (and by (get items index))
             (assoc (items index) [{:by by :outcome status :sha (:sha ready)}])))))

(defn- load-run [ctx]
  (let [id (cmd/arg! ctx 0 "RUN")]
    (check! (re-matches #"[a-f0-9-]{36}" id) "invalid run id")
    (let [batch (config/read-edn-file (path id ".edn"))]
      (check! (and (= id (:id batch)) (= (str (:root (cmd/ws! ctx))) (:workspace batch)))
              (str "unknown run in this workspace: " id))
      (with-history batch))))

(defn- visible-status [batch]
  (if (and (= :running (:status batch)) (not (u/pid-alive? (:pid batch))))
    :interrupted (:status batch)))

(defn- update-attempt [{:keys [items index history] :as batch} fields]
  (let [id (get items index)
        attempts (history id)]
    (if (= :running (:outcome (peek attempts)))
      (assoc-in batch [:history id] (conj (pop attempts) (merge (peek attempts) fields)))
      batch)))

(defn- new-owner! [agent]
  ;; Register the selected agent before claim touches the session. A collision
  ;; must never let this batch take over another session's claims or locks.
  (loop []
    (let [id (str agent "-" (random-uuid))]
      (if (session/create! id agent) id (recur)))))

(defn- begin-attempt! [{:keys [items index by agent] :as batch}]
  (let [owner (or by (new-owner! agent))]
    (-> batch
        (assoc :by owner)
        (update-in [:history (items index)] (fnil conj [])
                   {:by owner :started (u/epoch-ms) :outcome :running}))))

(defn- attempt-rows [id attempts]
  (let [known? (:started (first attempts))]
    (map-indexed
     (fn [n {:keys [by session started ended outcome sha verification failure]}]
       {:item id :retry (when known? n) :by by :session session
        :started started :ended ended :outcome outcome :sha sha
        :verification verification :failure failure})
     (or attempts [{:outcome :pending}]))))

(defn- timestamp [ms]
  (when ms (str (java.time.Instant/ofEpochMilli ms))))

(defn report
  "Read one workspace checkpoint without consulting Git, items or worker logs."
  [ctx]
  (let [run (load-run ctx)
        status (visible-status run)
        batch (if (= :interrupted status) (update-attempt run {:outcome status}) run)
        rows (vec (mapcat #(attempt-rows % (get-in batch [:history %])) (:items batch)))
        lines (for [{:keys [item retry by session started ended outcome sha verification failure]} rows]
                (str/join "  " (map #(or % "-") [item retry (name outcome) by session
                                                 (timestamp started) (timestamp ended) sha verification failure])))]
    {:data (assoc (select-keys batch [:id :agent :branch :created]) :status status :attempts rows)
     :text (str/join "\n" (concat [(str (:id batch) "  " (:agent batch) "  " (name status))
                                   "ITEM  RETRY  OUTCOME  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE"]
                                  lines))}))

(defn- describe-run [{:keys [id status branch index items failure]}]
  (str id "  " (name status) "  " index "/" (count items) "  " branch
       (when-let [current (get items index)] (str "  " current))
       (when failure (str "  " failure))))

(defn runs
  "Show local runs, restricted to this workspace."
  [ctx]
  (let [root (str (:root (cmd/ws! ctx)))
        batches (->> (fsx/list-files (folder) ".edn") (map config/read-edn-file)
                     (filter #(= root (:workspace %))) (sort-by :created)
                     (mapv #(assoc (dissoc % :ready :history) :status (visible-status %))))]
    {:text (str/join "\n" (map describe-run batches)) :data batches}))

(defn stop
  "A separate stop file avoids racing the runner's checkpoint writes."
  [ctx]
  (let [{:keys [id status]} (load-run ctx)]
    (check! (= :running status) "run is not active")
    (fsx/create-exclusive! (path id ".stop") "")
    {:text (str id "  pause requested") :data {:id id :stop true}}))

;; A free-form explanation can contain credentials even on a single short line.
(def ^:private blockers
  ["tests failed" "build failed" "service unavailable" "missing dependency"
   "access denied" "needs a decision" "unrelated change" "cannot verify"])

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

(defn- prompt [{:keys [workspace branch by head] :as batch} it current-head found]
  (str "Handle only " (:id it) " as " by ". Read " (fs/path workspace "AGENTS.md")
       " and RULES.md if present, plus the repository instructions.\n"
       "The user chose unattended execution on " branch ". No questions, branch changes, PRs or MRs. "
       "The runner owns the claim, locks, grants, push and completion. Do not change Taskdock state or push. "
       "Only local scoped commits are authorized for you. No other remote writes. "
       "Verify existing behavior, implement, test, review the public diff and commit. No amend or empty commits. "
       ;; The clean-tree check does not see these files, so a stray `git add -A` would commit and
       ;; push the item's state without any warning.
       "Stage the files you commit by name, never with git add -A, git add . or git commit -a. "
       "Leave Taskdock's own files out of your commits, even if git status lists them: "
       (str/join ", " (map pr-str (own-paths batch))) ". "
       "Finish or stop all background work before you reply, and make the READY or BLOCKED line your last message. "
       "On success reply on one line READY <full HEAD SHA> [tests=passed] <summary and verification>. "
       "Use [tests=not-run] instead if you skipped the tests. If any test failed reply BLOCKED tests failed. "
       "If blocked reply BLOCKED <reason>. Choose one exact reason: "
       (str/join ", " blockers) ". Never include credentials.\n"
       (when (not= head current-head)
         (str "Review every commit and diff in " head ".." current-head " against this item. "
              "Reply BLOCKED if any change is unrelated or you cannot verify it. "
              "Complete only missing work. If already complete, test and report READY at the existing HEAD.\n"))
       (when (seq found) (recovery-prompt (:id it) found))
       (item/render (:doc it))))

(defn- item-digest [{:keys [doc]}]
  ;; Hash exactly the worker's snapshot, including the claim UUID and grants.
  ;; A retry refreshes Phase and a manual close adds Result. Neither changes the work.
  (let [text (-> doc (item/remove-field "Phase") (item/remove-field "Result") item/render)]
    (.encodeToString (java.util.Base64/getEncoder)
                     (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes text "UTF-8")))))

(defn- check-result! [ready it]
  (check! (= (:item-digest ready) (item-digest it))
          (str (:id it) " changed since verification. Inspect the item and commits before resuming.")))

(defn- check-owner! [ws {:keys [by push]} id]
  (let [it (files/get-item! ws id)
        held (into #{} (keep #(when (= by (:holder %)) (:name %)))
                   (lock/item-locks (:locks-dir ws) (:name ws) id))]
    (check! (and (= :in-progress (:state it)) (= by (:claimed-by it))) (str "lost claim on " id))
    (check! (every? held (config/check-resources! ws (:resources it))) (str "lost resource lock for " id))
    (check! (= (if push #{:commit :push} #{:commit}) (writes/item-grants it))
            (str "unexpected grants on " id))
    it))

(defn- acquire! [{:keys [ws] :as ctx} {:keys [by push] :as batch} id]
  (let [it (files/get-item! ws id)
        ;; Check before waiting for locks, including on an already claimed retry.
        _ (check-ready! it)
        c (assoc ctx :by by :args [id] :opts {:start true :wait true})
        result (case (:state it)
                 :open (cmd/claim c)
                 :in-progress (do (check! (= by (:claimed-by it)) (str id " claimed elsewhere"))
                                  (cmd/start c))
                 (u/fail! u/exit-conflict (str id " is " (name (:state it)))))
        grants (if push "commit,push" "commit")]
    (when (:exit result) (u/fail! (:exit result) (:text result)))
    (when (u/no-value? (:granted (files/get-item! ws id)))
      (cmd/grant (assoc c :args [id grants] :opts {:note (str "agent run --grant " grants)})))
    (let [claimed (check-owner! ws batch id)]
      ;; The item may have changed during a long wait.
      (check-ready! claimed)
      claimed)))

(defn- stop-worker! [reason recovery]
  (u/fail! u/exit-error reason {::failure (str reason ". " recovery)}))

(defn- test-outcome [summary]
  ;; Legacy replies without a marker confirm HEAD only. Never infer a pass
  ;; from prose, or treat a failed or malformed marker as a legacy reply.
  ;; Recognize whitespace mistakes before checking the exact spelling. A [tests]
  ;; heading in the prose after a marker is still ordinary text.
  (let [markers (re-seq #"(?iU)^\s*(?:\[\s*tests\b|tests\s*=)|\[\s*tests\s*(?:[=:]|(?:passed|failed|not-run)\b)"
                        (or summary ""))]
    (cond
      (str/blank? summary) :malformed
      (empty? markers) nil
      (re-find #"(?iU)\[\s*tests\s*=\s*failed\s*\]" summary) :failed
      (next markers) :malformed
      :else (if-let [[_ outcome] (re-matches #"\[tests=(passed|not-run)\] +\S.*" summary)]
              (keyword outcome)
              :malformed))))

(defn- check-recovered!
  "Every path that was dirty before the worker must be in its commits. A clean tree alone could
  also mean that the worker threw a change away."
  [repo before sha found]
  (when (seq found)
    (let [committed (set (nul-split (run-git repo nil nil "diff" "--name-only" "-z" "--no-renames"
                                             "--ignore-submodules=none" before sha)))
          missing (remove committed (map second found))]
      (when (seq missing)
        (warn-paths! "not in the worker's commits" missing)
        (u/fail! u/exit-error "the commits leave out changes that were in the checkout")))))

(defn- worker-result [batch prompt before found]
  (let [answer (try (worker/run batch prompt)
                    (catch Exception e
                      (stop-worker! (str "worker process failed: "
                                         (or (::worker/failure (ex-data e)) "worker crashed or could not start"))
                                    "Check the worker CLI and its access")))
        [_ sha summary] (re-matches #"READY ([a-f0-9]{40}|[a-f0-9]{64}) (.+)" (or answer ""))
        tests (test-outcome summary)]
    (when-let [[_ reason] (re-matches #"BLOCKED (.+)" (or answer ""))]
      (stop-worker! (str "BLOCKED: " (or (some #{reason} blockers) "other blocker"))
                    "Review the item and resolve the blocker"))
    (when (= :failed tests)
      (stop-worker! "BLOCKED: tests failed" "Review the item and resolve the blocker"))
    (when (= :malformed tests)
      (stop-worker! "malformed worker reply" "Check the READY or BLOCKED reply format"))
    (try
      (check! (= sha (head batch)) "reported SHA differs from HEAD")
      (check! (descends? (:repo batch) before sha) "worker rewrote earlier commits")
      (check-recovered! (:repo batch) before sha found)
      (catch Exception e
        (stop-worker! (str "verification failed: " (if (u/exit-code e) (ex-message e) "cannot check HEAD"))
                      "Inspect the branch, commits and working tree")))
    ;; Keep free-form prose out of history.
    {:sha sha :summary summary
     :verification (str "clean HEAD"
                        (case tests
                          :passed "; worker: tests passed"
                          :not-run "; worker: tests not run"
                          nil))}))

(defn- found-changes!
  "The uncommitted changes to hand to the next worker. Refuse them unless the user asked to
  recover them and a worker was interrupted on this item."
  [{:keys [id] :as batch} it recover?]
  (let [found (vec (changes batch))]
    (when (seq found)
      (when-not (and recover? (interrupted? batch))
        (warn-paths! "uncommitted changes" (map second found)))
      (check! (interrupted? batch)
              (str dirty (when recover?
                           (str ". No worker was interrupted on " (:id it) ", so there is nothing to recover"))))
      (check! recover?
              (str dirty ". If all of them belong to " (:id it) ", run taskdock agent resume " id
                   " --recover-worktree")))
    found))

(defn- work! [{:keys [repo upstream] :as batch} it recover?]
  (let [before (branch-head batch)
        found (found-changes! batch it recover?)]
    ;; A worker can commit and then fail, be interrupted or report a blocker. Its retry
    ;; continues from those commits. Before the first attempt nobody may have added any.
    (check! (or (= before (:head batch))
                (and (:attempted batch) (descends? repo (:head batch) before)))
            "local HEAD changed since checkpoint")
    ;; An edit can invalidate a result after the push but before closing the item.
    ;; In that case the verified commit is the starting point for the new work.
    (let [current (remote batch)
          _ (check! (or (= upstream current) (= current before (get-in batch [:ready :sha])))
                    "remote branch changed since checkpoint")
          batch (save! (-> batch (dissoc :ready) (assoc :attempted true :upstream current)))
          checkpoint (volatile! batch)
          record! #(vreset! checkpoint (save! (update-attempt batch {:session %})))
          result (worker-result (assoc batch :on-session record!) (prompt batch it before found) before found)]
      ;; On retry we can distinguish an interrupted push from an unfinished worker.
      (save! (-> @checkpoint
                 (update-attempt (select-keys result [:sha :verification]))
                 (assoc :ready (assoc result :item-digest (item-digest it))))))))

(defn- publish! [{:keys [repo branch push upstream ready] :as batch}]
  (let [sha (:sha ready)]
    (check! (= sha (head batch)) "local HEAD changed before completion")
    (when push
      (let [current (remote batch)]
        (when-not (= sha current)
          (check! (= current upstream) "remote branch changed before push")
          (git repo "push" "--no-follow-tags" "origin" (str sha ":refs/heads/" branch)))
        (check! (= sha (remote batch)) "remote HEAD verification failed")))))

(defn- advance!
  "Checkpoint the next item, with the local and remote heads that it starts from."
  [batch sha upstream outcome]
  (save! (-> batch
             (update-attempt {:outcome outcome :ended (u/epoch-ms)})
             (dissoc :ready :by :attempted)
             (assoc :head sha :upstream upstream) (update :index inc))))

(defn- skip!
  "Move past an item that was closed or dropped outside this run. Its commits were never
  verified here, so the runner does not push them: that is up to whoever closed the item."
  [{:keys [repo push upstream] :as batch} {:keys [id state]}]
  (let [sha (head batch)
        current (remote batch)]
    (check! (descends? repo (:head batch) sha) "local HEAD changed since checkpoint")
    (when push
      (check! (or (= sha current) (and (= sha (:head batch)) (= upstream current)))
              (str id " is " (name state) ", but local and remote branch heads differ. "
                   "Push its commits or remove them before resuming")))
    (u/warn! (str id " is already " (name state) ", skipped"))
    (advance! batch sha current :skipped)))

(defn- finish-item! [{:keys [ws opts] :as ctx} {:keys [index items by] :as batch}]
  (let [id (items index)
        c (assoc ctx :by by :args [id])
        it (files/get-item! ws id)
        finished? (and (get-in batch [:ready :item-digest]) (= :done (:state it)))
        claimed (when-not finished? (acquire! ctx batch id))
        ;; A release and reclaim changes the claim UUID even for the same
        ;; session. Re-run the worker for any new claim or changed input.
        verified (if (or finished? (= (get-in batch [:ready :item-digest]) (item-digest claimed)))
                   (save! (update-attempt batch {:sha (get-in batch [:ready :sha])
                                                 :verification "reused verified result"}))
                   (work! batch claimed (:recover-worktree opts)))
        {:keys [sha summary]} (:ready verified)]
    ;; Someone can close the item by hand after a failed push. Its commit still has to
    ;; reach the remote before the checkpoint says that it did.
    (when finished?
      (check-result! (:ready verified) it)
      (when (:push verified) (publish! verified)))
    (when-not finished?
      (check-result! (:ready verified) (check-owner! ws verified id))
      (publish! verified)
      (check! (= sha (head verified)) "local HEAD changed while publishing")
      ;; Recheck under the item write lock in case an edit raced the push.
      (let [r (cmd/done (assoc c :opts {:result (str sha " " summary)})
                        (partial check-result! (:ready verified)))]
        (u/warn! (:text r))))
    (cmd/session-end c)
    (advance! verified sha (when (:push batch) sha) :done)))

(defn- step! [{:keys [ws] :as ctx} {:keys [index items by ready] :as batch}]
  (let [{:keys [state] :as it} (files/get-item! ws (items index))
        ;; Older runners could checkpoint a failed test marker before a
        ;; failed push. Treat that work as unverified on resume: without the digest the
        ;; worker runs again. Keep the SHA, so work! recognises this run's own push.
        unverified? (and ready (#{:failed :malformed} (test-outcome (:summary ready))))
        batch (cond-> batch unverified? (update :ready dissoc :item-digest))]
    ;; A done item with a verified result may still need its push, see finish-item!.
    (if (or (= :dropped state) (and (= :done state) (not (get-in batch [:ready :item-digest]))))
      (let [skipped (skip! batch it)]
        (cmd/session-end (assoc ctx :by by :args []))
        skipped)
      (finish-item! ctx batch))))

(defn- next-step
  "The command that continues a failed run. Plain resume refuses a dirty checkout, so say
  what to do with the changes first."
  [{:keys [id items index] :as batch}]
  (let [resume (str "run taskdock agent resume " id)]
    ;; This runs while another failure is reported, so a Git error must not replace it.
    (if (and (interrupted? batch) (try (seq (changes batch)) (catch Exception _ nil)))
      (str "The checkout has uncommitted changes. Move out what does not belong to " (get items index)
           ", then " resume " --recover-worktree")
      (str "Then " resume))))

(defn- execute! [ctx id]
  ;; An OS lock also releases on a crash. Re-read inside it so concurrent resumes
  ;; cannot replay a stale checkpoint with the same claim owner.
  (with-open [channel (java.nio.channels.FileChannel/open
                       (path id ".lock")
                       (into-array java.nio.file.OpenOption
                                   [java.nio.file.StandardOpenOption/CREATE java.nio.file.StandardOpenOption/WRITE]))]
    (check! (.tryLock channel) "run already active")
    (let [ctx (assoc ctx :args [id])
          batch (load-run ctx)]
      (check! (not= :done (:status batch)) "run already complete")
      (check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
      (worker/validate! batch)
      (check-gates! (:ws ctx) (:push batch))
      (fsx/delete! (path id ".stop"))
      (try
        (loop [ctx ctx
               b (save! (-> batch
                            (update-attempt {:outcome :interrupted})
                            (dissoc :failure)
                            (assoc :status :running :pid (u/pid))))]
          (let [status (cond (= (:index b) (count (:items b))) :done
                             (fs/exists? (path id ".stop")) :paused)]
            (if status
              (let [final (save! (assoc b :status status))]
                {:text (describe-run final) :data (dissoc final :history)})
              (let [current (save! (begin-attempt! b))]
                (u/warn! (describe-run current) (:by current))
                ;; Recovery is for the interrupted item only, never for the ones after it.
                (recur (update ctx :opts dissoc :recover-worktree) (step! ctx current))))))
        (catch Exception e
          (let [saved (load-run ctx)
                reason (or (::failure (ex-data e))
                           (when (str/starts-with? (or (ex-message e) "") "git push failed in ") "git push failed")
                           (if (:ready saved) "completion failed" "item setup failed"))
                failed (-> saved (assoc :status :failed)
                           (update-attempt {:outcome :failed :ended (u/epoch-ms) :failure reason}))]
            (if-let [reason (::failure (ex-data e))]
              (let [failure (str reason ". " (next-step saved))]
                (save! (assoc failed :failure failure))
                (u/fail! u/exit-error (str (get (:items failed) (:index failed)) ": " failure)))
              (do
                (save! failed)
                (u/warn! "Stopped. Inspect before agent resume" id)
                (throw e)))))))))

(defn start
  "Record an ordered batch and execute it in the foreground."
  [ctx]
  (check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
  (let [b (plan ctx)
        sha (head b)
        upstream (remote b)
        id (str (random-uuid))]
    (when (seq upstream)
      (check! (= sha upstream) "local and remote branch heads differ"))
    (fsx/ensure-dir! (folder))
    (save! (assoc b :id id :created (u/epoch-ms) :status :new :head sha :upstream upstream))
    (execute! ctx id)))

(defn resume
  "Restart at the saved item, retaining its claim and any verified result. With
  :recover-worktree, a new worker may start on the uncommitted changes of an interrupted one."
  [ctx]
  (execute! ctx (:id (load-run ctx))))
