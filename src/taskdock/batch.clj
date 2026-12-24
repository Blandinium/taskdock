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
            [taskdock.lock :as lock]
            [taskdock.store.files :as files]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(defn- check! [ok message]
  (when-not ok (u/fail! u/exit-error message)))

(defn- git [repo & args]
  ;; Never echo remote URLs or Git's authentication errors.
  (let [r (apply p/sh {:dir repo :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}} "git" args)]
    (check! (zero? (:exit r)) (str "git " (first args) " failed in " repo))
    (str/trim (:out r))))

(defn- descends?
  "Whether sha is ancestor itself or builds on it."
  [repo ancestor sha]
  (zero? (:exit (p/sh {:dir repo} "git" "merge-base" "--is-ancestor" ancestor sha))))

(defn- head [{:keys [repo branch]}]
  (check! (= branch (git repo "branch" "--show-current")) (str "expected checked-out branch " branch))
  (check! (str/blank? (git repo "status" "--porcelain")) "working tree has changes, inspect before continuing")
  (git repo "rev-parse" "HEAD"))

(defn- remote [{:keys [repo branch push]}]
  (when push
    (first (str/split (git repo "ls-remote" "origin" (str "refs/heads/" branch)) #"\s+"))))

(defn- check-answered!
  "Refuse an item with open questions: its worker is told not to ask any. `answer` leaves the
  field alone, and an answer can be older than the question, so only the user can clear it."
  [{:keys [id needs state path]}]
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
        selected (if (:items opts)
                   (cmd/id-list ws (u/split-lists (:items opts)))
                   (mapv :id (filter #(and (= :open (:state %))
                                           (not (deps/skip-reason % fl (cmd/versions-cfg ws)))) all)))]
    (check! (seq selected) "no items selected")
    (reduce (fn [earlier id]
              (let [it (local id)]
                (check! (= :open (:state it)) (str id " is not open in this workspace"))
                (check-answered! it)
                ;; The claim would refuse it halfway through the batch.
                (check! (not (deps/deferred? it (u/now))) (str id " is not ready: not before " (:not-before it)))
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
    (check! (= "codex" agent) "agent run supports codex")
    (check! (or (nil? effort) (#{"low" "medium" "high" "xhigh"} effort)) "bad --reasoning")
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

(defn- load-run [ctx]
  (let [id (cmd/arg! ctx 0 "RUN")]
    (check! (re-matches #"[a-f0-9-]{36}" id) "invalid run id")
    (let [batch (config/read-edn-file (path id ".edn"))]
      (check! (and (= id (:id batch)) (= (str (:root (cmd/ws! ctx))) (:workspace batch)))
              (str "unknown run in this workspace: " id))
      batch)))

(defn- describe-run [{:keys [id status branch index items]}]
  (str id "  " (name status) "  " index "/" (count items) "  " branch
       (when-let [current (get items index)] (str "  " current))))

(defn runs
  "Show local runs, restricted to this workspace."
  [ctx]
  (let [root (str (:root (cmd/ws! ctx)))
        batches (->> (fsx/list-files (folder) ".edn") (map config/read-edn-file)
                     (filter #(= root (:workspace %))) (sort-by :created)
                     (mapv (fn [b]
                             (cond-> (dissoc b :ready)
                               (and (= :running (:status b)) (not (u/pid-alive? (:pid b))))
                               (assoc :status :interrupted)))))]
    {:text (str/join "\n" (map describe-run batches)) :data batches}))

(defn stop
  "A separate stop file avoids racing the runner's checkpoint writes."
  [ctx]
  (let [{:keys [id status]} (load-run ctx)]
    (check! (= :running status) "run is not active")
    (fsx/create-exclusive! (path id ".stop") "")
    {:text (str id "  pause requested") :data {:id id :stop true}}))

(defn codex
  "Run one noninteractive Codex session. Keep the final message separate from progress."
  [{:keys [repo reasoning]} prompt]
  (let [out (fs/create-temp-file)]
    (try
      (let [args (concat ["codex" "exec" "--approve-for-me"]
                         (when reasoning ["-c" (str "model_reasoning_effort=" (pr-str reasoning))])
                         ["-o" (str out) "-"])
            r @(apply p/process {:dir repo :in prompt :out :string :err :inherit
                                 :shutdown p/destroy-tree} args)]
        (check! (zero? (:exit r)) "codex exec failed")
        (str/trim (fsx/read-text out)))
      (finally (fsx/delete! out)))))

(defn- prompt [{:keys [workspace branch by head]} it current-head]
  (str "Handle only " (:id it) " as " by ". Read " (fs/path workspace "AGENTS.md")
       " and RULES.md if present, plus the repository instructions.\n"
       "The user chose unattended execution on " branch ". No questions, branch changes, PRs or MRs. "
       "The runner owns the claim, locks, grants, push and completion. Do not change Taskdock state or push. "
       "Only local scoped commits are authorized for you. No other remote writes. "
       "Verify existing behavior, implement, test, review the public diff and commit. No amend or empty commits. "
       "On success reply on one line READY <full HEAD SHA> <summary and verification>. "
       "If blocked reply BLOCKED <reason>. Never include credentials.\n"
       (when (not= head current-head)
         (str "An earlier attempt left commits after " head ". Review them and continue from there.\n"))
       (fsx/read-text (:path it))))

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
        ;; The user can add a question while earlier items run. Leave the item unclaimed.
        _ (when (= :open (:state it)) (check-answered! it))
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
    (check-owner! ws batch id)))

(defn- work! [{:keys [repo upstream] :as batch} it]
  ;; Again after the claim: the wait for locks can be long, and a resume skips the first check.
  (check-answered! it)
  (let [before (head batch)]
    ;; A worker can commit and then fail, be interrupted or report a blocker. Its retry
    ;; continues from those commits. Before the first attempt nobody may have added any.
    (check! (or (= before (:head batch))
                (and (:attempted batch) (descends? repo (:head batch) before)))
            "local HEAD changed since checkpoint")
    (check! (= upstream (remote batch)) "remote branch changed since checkpoint")
    (let [batch (save! (assoc batch :attempted true))
          answer (codex batch (prompt batch it before))
          [_ sha summary] (re-matches #"READY ([a-f0-9]{40,64}) (.+)" answer)]
      (check! (and sha (= sha (head batch))) "worker did not confirm a clean, verified HEAD")
      (check! (descends? repo before sha) "worker rewrote earlier commits")
      ;; On retry we can distinguish an interrupted push from an unfinished worker.
      (save! (assoc batch :ready {:sha sha :summary summary})))))

(defn- publish! [{:keys [repo branch push upstream ready] :as batch}]
  (let [sha (:sha ready)]
    (check! (= sha (head batch)) "local HEAD changed before completion")
    (when push
      (let [current (remote batch)]
        (when-not (= sha current)
          (check! (= current upstream) "remote branch changed before push")
          (git repo "push" "--no-follow-tags" "origin" (str sha ":refs/heads/" branch)))
        (check! (= sha (remote batch)) "remote HEAD verification failed")))))

(defn- step! [{:keys [ws] :as ctx} {:keys [index items by] :as batch}]
  (let [id (items index)
        c (assoc ctx :by by :args [id])
        it (files/get-item! ws id)
        finished? (and (:ready batch) (= :done (:state it)))
        verified (if finished? batch
                     (let [claimed (acquire! ctx batch id)]
                       (if (:ready batch) batch (work! batch claimed))))
        {:keys [sha summary]} (:ready verified)]
    ;; Someone can close the item by hand after a failed push. Its commit still has to
    ;; reach the remote before the checkpoint says that it did.
    (when (and finished? (:push verified))
      (publish! verified))
    (when-not finished?
      (check-owner! ws verified id)
      (publish! verified)
      (check! (= sha (head verified)) "local HEAD changed while publishing")
      (let [r (cmd/done (assoc c :opts {:result (str sha " " summary)}))]
        (u/warn! (:text r))))
    (cmd/session-end c)
    (save! (-> verified (dissoc :ready :by :attempted)
               (assoc :head sha :upstream (when (:push batch) sha)) (update :index inc)))))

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
      (check-gates! (:ws ctx) (:push batch))
      (fsx/delete! (path id ".stop"))
      (try
        (loop [b (save! (assoc batch :status :running :pid (u/pid)))]
          (let [status (cond (= (:index b) (count (:items b))) :done
                             (fs/exists? (path id ".stop")) :paused)]
            (if status
              (let [final (save! (assoc b :status status))]
                {:text (describe-run final) :data final})
              (let [current (if (:by b) b (save! (assoc b :by (str "codex-" (random-uuid)))))]
                (u/warn! (describe-run current) (:by current))
                (recur (step! ctx current))))))
        (catch Exception e
          (save! (assoc (load-run ctx) :status :failed))
          (u/warn! "Stopped. Inspect before agent resume" id)
          (throw e))))))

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
  "Restart at the saved item, retaining its claim and any verified result."
  [ctx]
  (execute! ctx (:id (load-run ctx))))
