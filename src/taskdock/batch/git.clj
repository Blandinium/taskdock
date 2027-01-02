(ns taskdock.batch.git
  "Git, checkout, worktree, branch, remote-URL, and state-probing helpers for agent runs.
  All Git subprocesses run with prompts and optional locks disabled and never echo remote URLs
  or authentication errors."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.publication :as pubdiag]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- subprocess & path helpers

(def ^:private git-base-env
  {"GIT_TERMINAL_PROMPT" "0"
   "GIT_OPTIONAL_LOCKS" "0"})

(def ^:dynamic ^:private *local-reads* nil)

(defn- invoke-git [repo env options args]
  (apply p/sh {:dir (str repo) :extra-env (merge git-base-env env)}
         "git" (concat options args)))

(defn- local-read [repo env options args]
  (let [r (invoke-git repo (assoc env "GIT_NO_LAZY_FETCH" "1" "GIT_ALLOW_PROTOCOL" "")
                      (concat ["-c" "core.fsmonitor=false"] options) args)]
    ;; Status can exit successfully after warning that a directory was unreadable.
    (when (= "status" (first args))
      (policy/check! (str/blank? (:err r)) "incomplete Git status"))
    r))

(defn with-local-reads
  "Reuse local Git results across report counts and resume checks. Never fetch
  missing objects in a partial clone or launch a filesystem monitor for a report."
  [f]
  (binding [*local-reads* (memoize local-read)]
    (f)))

(defn git-sh
  "Run git in repo with prompts and optional locks disabled, returning the babashka.process map."
  ([repo args] (git-sh repo nil nil args))
  ([repo env options args]
   ((or *local-reads* invoke-git) repo env options args)))

(defn run-git
  "Run git command in repo, failing with exit 1 on nonzero exit without echoing remote URLs."
  [repo env options command & args]
  ;; Never echo remote URLs or Git's authentication errors.
  (let [r (git-sh repo env options (cons command args))]
    (policy/check! (zero? (:exit r)) (str "git " command " failed in " repo))
    (:out r)))

(defn git
  "Run git command in repo and return trimmed stdout."
  [repo & args]
  (str/trim (apply run-git repo nil nil args)))

(defn nul-split
  "Split Git's NUL-delimited (-z) output into non-blank entries."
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

(defn own-paths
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

(defn warn-paths!
  "Name at most five paths on stderr. Error messages go into the run history, so they must not
  hold the paths themselves."
  [label paths]
  (let [more (- (count paths) 5)]
    ;; pr-str keeps an odd file name on one line.
    (u/warn! (str label ": " (str/join ", " (map pr-str (take 5 paths)))
                  (when (pos? more) (str " and " more " more"))))))

(defn changes
  "Uncommitted changes as [status path] pairs, with Git's two status letters. A rename is a
  deletion plus an addition, so every path that is touched has its own entry. Leaves out
  taskdock's own files."
  [{:keys [repo] :as target}]
  (for [entry (nul-split (apply run-git repo nil nil "status" "--porcelain" "-z" "--no-renames"
                                "--untracked-files=all" "--ignore-submodules=none" "--" "."
                                (map #(str ":(top,exclude,literal)" %) (own-paths target))))]
    ;; An untracked nested repository ends in a slash. Committed, it does not.
    [(subs entry 0 2) (str/replace (subs entry 3) #"/$" "")]))

(defn descends?
  "Whether sha is ancestor itself or builds on it."
  [repo ancestor sha]
  (zero? (:exit (git-sh repo ["merge-base" "--is-ancestor" ancestor sha]))))

(defn covered-stack?
  "Only narrow an upper diff if its inherited changes are covered by the
  lower diff. Require unique merge bases and a continuous ancestry chain."
  [repo lower upper]
  (try
    (let [base (fn [{:keys [sha target-sha]}]
                 (let [s (git repo "--no-replace-objects" "merge-base" "--all" sha target-sha)]
                   (when (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" s) s)))
          a (base lower) b (base upper) tip (:sha lower)]
      (and a b (not= tip (:sha upper))
           (descends? repo tip (:sha upper))
           (descends? repo a b)
           (descends? repo b tip)))
    (catch Exception _ false)))

(defn branch-head
  "HEAD of the expected branch, whatever the state of the working tree."
  [{:keys [repo branch]}]
  (policy/check! (= branch (git repo "branch" "--show-current"))
                 (str "expected checked-out branch " branch))
  (git repo "rev-parse" "HEAD"))

(defn head
  "Verify the expected branch is checked out with a clean working tree and return HEAD SHA."
  [target]
  (let [sha (branch-head target)
        found (changes target)]
    (when (seq found)
      (warn-paths! "uncommitted changes" (map second found))
      (u/fail! u/exit-error policy/dirty-worktree-msg))
    sha))

(defn git-toplevel!
  "Resolve dir to its canonical Git repository top-level path, or fail with exit 1 if dir
  is not a valid Git repository."
  [dir label]
  (let [d (str dir)]
    (policy/check! (fs/directory? d) (str label " is not a directory: " d))
    (let [r (git-sh d ["rev-parse" "--show-toplevel"])]
      (policy/check! (and (zero? (:exit r)) (not (str/blank? (:out r))))
                     (str label " is not a Git repository: " d))
      (str (fs/canonicalize (str/trim (:out r)))))))

;; ------------------------------------------------------------- remote URLs & push

(defn single-push-url!
  "Read origin's single push URL in repo, failing if origin has 0 or 2+ push URLs."
  [repo]
  ;; Git pushes to every push URL, but a checkpoint tracks a single upstream.
  (let [[url & others] (remove str/blank?
                               (str/split-lines (git repo "remote" "get-url" "--push" "--all" "origin")))]
    (policy/check! (and (seq url) (empty? others)) "origin must have exactly one push URL")
    url))

(defn- clean-remote-path
  "Strip leading slashes, trailing slashes, and trailing .git from a remote repository path."
  [raw-path]
  (-> raw-path
      (str/replace #"^/+" "")
      (str/replace #"/+$" "")
      (str/replace #"\.git$" "")
      (str/replace #"/+$" "")))

(defn parse-git-remote-url
  "Parse an HTTP(S), ssh://, git://, or SCP-style (git@host:owner/repo.git) Git remote URL
  into {:scheme :host :port :project}, stripping leading '/', trailing '/', and trailing '.git'.
  Returns nil for local paths or unparseable URLs."
  [raw-url]
  (let [s (str/trim (str raw-url))]
    (when-not (or (str/blank? s) (re-find #"(?i)^file://" s))
      (or (when-let [[_ scheme host port raw-path]
                     (re-matches #"(?i)^(https?|ssh|git)://(?:[^/@]+@)?(\[[^\]]+\]|[^/:]+)(?::(\d+))?(/.*)$" s)]
            (let [scheme-lc (str/lower-case scheme)
                  host-lc (str/lower-case host)
                  default-port (case scheme-lc "http" "80" "https" "443" "ssh" "22" "git" "9418" nil)
                  clean-port (when (and (seq port) (not= port default-port)) port)]
              {:scheme scheme-lc :host host-lc :port clean-port
               :project (clean-remote-path raw-path)}))
          (when-let [[_ host raw-path]
                     (re-matches #"^(?:[^/@]+@)?([^/\\:]{2,}):(.+)$" s)]
            {:scheme "ssh" :host (str/lower-case host) :port nil
             :project (clean-remote-path raw-path)})))))

(defn normalize-push-url
  "Normalize a Git remote push URL or local repository path for publication-identity
  collision checks. Local paths are resolved relative to repo and canonicalized; network
  URLs normalize scheme, userinfo, default port, trailing slash and .git suffix."
  [repo raw-url]
  (let [s (str/trim (str raw-url))
        local-from-file (when (re-find #"(?i)^file://" s)
                          (let [rest-url (str/replace s #"(?i)^file://(localhost)?" "")]
                            ;; On Windows, file:///C:/foo -> C:/foo.
                            (if (re-find #"^/[A-Za-z]:" rest-url)
                              (subs rest-url 1)
                              rest-url)))
        url-match (when-not local-from-file
                    (re-matches #"(?i)^([a-z][a-z0-9+.-]*)://(?:[^/@]+@)?([^/]+?)(/.*)$" s))
        ;; SCP-style: [user@]host:path (host > 1 char so Windows drive C:\ is not matched).
        scp-match (when-not (or local-from-file url-match)
                    (re-matches #"^(?:[^/@]+@)?([^/\\:]{2,}):(.+)$" s))]
    (cond
      url-match
      (let [[_ scheme host-port raw-path] url-match
            scheme-lc (str/lower-case scheme)
            host-lc (str/lower-case host-port)
            host (case scheme-lc
                   "ssh" (str/replace host-lc #":22$" "")
                   "https" (str/replace host-lc #":443$" "")
                   "http" (str/replace host-lc #":80$" "")
                   host-lc)]
        (str "net:" host "/" (str/lower-case (clean-remote-path raw-path))))

      scp-match
      (let [[_ host raw-path] scp-match]
        (str "net:" (str/lower-case host) "/" (str/lower-case (clean-remote-path raw-path))))

      :else
      (let [raw-local (or local-from-file s)
            resolved (fsx/resolve-path repo raw-local)
            canon (cond
                    (fs/exists? resolved) (fs/canonicalize resolved)
                    (fs/exists? (str resolved ".git")) (fs/canonicalize (str resolved ".git"))
                    :else (fs/normalize resolved))
            ;; Non-bare repo pointed at /path/to/repo/.git matches /path/to/repo.
            canon (if (and (= ".git" (str (fs/file-name canon))) (fs/directory? canon))
                    (fs/parent canon)
                    canon)]
        (str "local:" canon)))))

(defn check-shared-branch-push-collisions!
  "Reject a run when two distinct :shared-branch checkouts with :push? true push to the
  same (normalized-push-url, branch) publication identity. Never echoes remote URLs."
  [shared-branches]
  (let [push-cursors (filter (comp :push? val) shared-branches)]
    (when (> (count push-cursors) 1)
      (let [by-pub (group-by (fn [[_ {:keys [repo branch]}]]
                               [(normalize-push-url repo (single-push-url! repo)) branch])
                             push-cursors)]
        (doseq [[[_ branch] entries] by-pub
                :when (> (count entries) 1)]
          (let [repos (sort (map (comp :repo val) entries))]
            (u/fail! u/exit-error
                     (str "multiple checkouts push to the same remote branch " branch
                          ": " (str/join ", " repos)
                          "; use distinct remotes or omit push on one"))))))))

(defn- run-git-push-remote
  "Run a git command against origin's single push URL, replacing :remote in args with either
  \"origin\" or a temporary remote alias passed via TASKDOCK_PUSH_URL so credentials stay out
  of argv and fetch tracking refs stay untouched."
  [repo command & args]
  (let [url (single-push-url! repo)]
    (if (= url (git repo "remote" "get-url" "origin"))
      (apply run-git repo nil nil command (replace {:remote "origin"} args))
      (let [alias (str "taskdock-" (random-uuid))]
        (apply run-git repo {"TASKDOCK_PUSH_URL" url}
               [(str "--config-env=remote." alias ".url=TASKDOCK_PUSH_URL")]
               command (replace {:remote alias} args))))))

(defn remote
  "Read the current remote SHA of refs/heads/<branch> via origin's push URL, or nil when
  :push? is falsy."
  [{:keys [repo branch push?]}]
  (when push?
    (let [rows (str/trim (run-git-push-remote repo "ls-remote" :remote (str "refs/heads/" branch)))]
      (first (str/split rows #"\s+")))))

(defn push-branch!
  "Push a fast-forward via origin's single push URL. For a pinned source, also
  require the remote ref to still point at the reviewed commit."
  ([repo sha branch]
   (str/trim (run-git-push-remote repo "push" "--no-follow-tags" :remote (str sha ":refs/heads/" branch))))
  ([repo sha branch expected]
   ;; An explicit lease protects against deletion and rewind, but by itself
   ;; permits non-fast-forwards. Verify ancestry before using it.
   (policy/check! (descends? repo expected sha) "push does not descend from pinned source")
   (let [ref (str "refs/heads/" branch)]
     (str/trim (run-git-push-remote repo "push" "--no-follow-tags"
                                    (str "--force-with-lease=" ref ":" expected)
                                    :remote (str sha ":" ref))))))

;; ------------------------------------------------------------- shared .git metadata & worktrees

(defn git-common-dir
  "Canonicalized --git-common-dir for repo, identifying the shared .git object/ref store
  across symlinks and linked worktrees."
  [repo]
  (let [raw (git repo "rev-parse" "--git-common-dir")]
    (str (fs/canonicalize (fsx/resolve-path repo raw)))))

(def ^:private git-meta-locks
  "Per-git-common-dir monitors serializing shared .git metadata operations (git fetch,
  git worktree add/remove/prune) in-process."
  (atom {}))

(defn with-git-meta-lock
  "Run f while holding the in-process monitor for repo's --git-common-dir."
  [repo f]
  (let [k (git-common-dir repo)
        monitor (or (get @git-meta-locks k)
                    (get (swap! git-meta-locks #(if (contains? % k) % (assoc % k (Object.)))) k))]
    (locking monitor
      (f))))

(defn item-work-dir
  "Working tree directory for a repo item's Git operations and worker execution:
  its isolated :worktree when set, otherwise its main :repo checkout."
  [{:keys [worktree repo]}]
  (or worktree repo))

(defn worktree-state
  "Summarize a live checkout without returning changed names, Git diagnostics or file data.
  A removed private worktree must never fall back to the main checkout or a parent repo."
  [workspace dir]
  (try
    (cond
      (str/blank? dir) {:state :unknown}
      (java.nio.file.Files/notExists (fs/path dir) (make-array java.nio.file.LinkOption 0))
      {:state :missing}
      (not= (str (fs/canonicalize dir)) (git-toplevel! dir "checkout"))
      {:state :inaccessible}
      :else
      (let [found (changes {:repo dir :workspace workspace})
            ;; A staged deletion and its untracked replacement have separate status records.
            paths (set (map second found))
            untracked (into #{} (keep (fn [[xy path]] (when (= "??" xy) path))) found)]
        {:state (if (seq paths) :dirty :clean)
         :changed-files (count paths)
         :untracked (count untracked)}))
    (catch Exception _ {:state :inaccessible})))

(defn item-tree-state
  "Summarize actual detached trees, never their common parent directory."
  [observe {:keys [reviews] :as it}]
  (if reviews
    (let [states (mapv (comp observe :worktree) reviews)]
      (or (some #(when (= :inaccessible (:state %)) %) states)
          (some #(when (= :dirty (:state %)) %) states)
          (some #(when (= :clean (:state %)) %) states)
          {:state :missing}))
    (observe (item-work-dir it))))

(defn canonicalize-existing-prefix
  "Canonicalize p if it exists, or canonicalize its deepest existing ancestor and re-join
  the remaining relative components so planned paths match fs/canonicalize once created."
  [p]
  (let [p (fs/normalize (fs/absolutize p))]
    (loop [cur p
           tail []]
      (cond
        (fs/exists? cur) (str (apply fs/path (fs/canonicalize cur) (reverse tail)))
        (nil? (fs/parent cur)) (str p)
        :else (recur (fs/parent cur) (conj tail (str (fs/file-name cur))))))))

(defn planned-worktree-path
  "Deterministic per-run, per-item worktree path: <worktree-dir>/<run-id>/<item-id>."
  [worktree-dir run-id item-id]
  (str (fs/path worktree-dir run-id item-id)))

(defn remove-empty-run-worktree-dir!
  "Remove <worktree-dir>/<run-id> if it exists and contains no remaining sibling worktrees.
  Never removes worktree-dir itself."
  [worktree-dir run-id]
  (when (and worktree-dir run-id)
    (let [run-dir (fs/path worktree-dir run-id)]
      (when (and (fs/directory? run-dir) (empty? (fs/list-dir run-dir)))
        (try
          (fs/delete-if-exists run-dir)
          (catch Exception _ nil))))))

(defn cleanup-worktree!
  "Idempotently remove an item's private Git worktree if and only if it is clean.
  Never uses --force: if uncommitted changes remain (or Git status cannot be verified),
  leaves the worktree on disk and warns on stderr with its exact path. Prunes stale Git
  worktree metadata when the directory was already removed on disk. Removing the empty
  <worktree-dir>/<run-id> parent folder is deferred to finalize-run! so concurrent workers
  never race with sibling git worktree add calls."
  [run {:keys [id repo worktree reviews]}]
  (when reviews
    (doseq [member reviews] (cleanup-worktree! run member))
    (when (and (fs/directory? worktree) (empty? (fs/list-dir worktree)))
      (fs/delete-if-exists worktree)))
  (when (and worktree (not reviews))
    (if-not (fs/exists? worktree)
      (with-git-meta-lock repo
        (fn []
          (try (git repo "worktree" "prune") (catch Exception _ nil))))
      (let [found (try
                    (vec (changes {:repo worktree :workspace (:workspace run)}))
                    (catch Exception _ ::error))]
        (cond
          (= ::error found)
          (u/warn! (str id ": could not verify worktree cleanliness; leaving worktree on disk at " worktree))

          (seq found)
          (do
            (warn-paths! "uncommitted changes" (map second found))
            (u/warn! (str id ": worktree has uncommitted changes; leaving worktree on disk at " worktree)))

          :else
          (with-git-meta-lock repo
            (fn []
              (when (fs/exists? worktree)
                (git repo "worktree" "remove" (str worktree))))))))))

;; ------------------------------------------------------------- branches, base refs & probing

(defn valid-branch-name?
  "Check whether branch-name is a valid Git branch name via git check-ref-format --branch."
  [dir branch-name]
  (let [s (str branch-name)]
    (and (not (str/blank? s))
         (not (str/starts-with? s "-"))
         (zero? (:exit (git-sh dir ["check-ref-format" "--branch" s]))))))

(defn check-shared-branch!
  "Require the requested local branch in this checkout. Only suggest a manual switch
  when local Git can establish both the branch state and worktree ownership."
  [repo branch]
  (let [name-arg (u/shell-quote branch)
        checkout (u/shell-quote repo)
        context (str "local branch " name-arg " in " checkout)
        cmd (str "git -C " checkout)
        retry (str "could not verify " context ". Check the branch name and run " cmd " branch -vv")
        probe (fn [& args]
                (let [{:keys [exit out err]} (try (git-sh repo args) (catch Exception _ nil))]
                  ;; Git can skip a broken ref with only a warning. Never infer absence
                  ;; from an incomplete listing or include Git diagnostics in the hint.
                  (policy/check! (and (= 0 exit) (string? out) (str/blank? err))
                                 (str "git " (first args) " " retry))
                  (str/trim-newline out)))]
    ;; An unborn branch has a name but no commit to run on or branch from.
    (probe "rev-parse" "--verify" "HEAD^{commit}")
    (when-not (= branch (probe "branch" "--show-current"))
      ;; --branch can expand previous-checkout shorthand. Require a literal name.
      (policy/check! (= branch (probe "check-ref-format" "--branch" branch))
                     (str "expected a literal " context ". Use a branch name for --branch"))
      (let [ref (str "refs/heads/" branch)
            ;; A positive match can also be a descendant (topic/sub for topic).
            ;; NUL separates the full ref from the unquoted path, including spaces.
            row (probe "for-each-ref" "--count=1" "--format=%(refname)%00%(worktreepath)" ref)
            [found owner] (str/split row #"\u0000" 2)]
        (policy/check! (or (empty? row) (some? owner)) retry)
        (u/fail! u/exit-error
                 (cond
                   (and (empty? row)
                        (some (fn [prefix]
                                (= prefix (first (str/split-lines
                                                  (probe "for-each-ref" "--count=1" "--format=%(refname)" prefix)))))
                              (for [i (range 11 (count ref)) :when (= \/ (nth ref i))] (subs ref 0 i))))
                   (str context " conflicts with an existing parent branch. Choose another branch name")

                   (empty? row)
                   (str context " does not exist. If the current HEAD is the intended base, run "
                        cmd " switch -c " name-arg)

                   (not= found ref)
                   (str context " conflicts with " (u/shell-quote found) ". Choose another branch name")

                   (seq owner)
                   (str context " is checked out in another worktree. Use the checkout at " (u/shell-quote owner))

                   :else
                   (str context " exists but is not checked out. Run " cmd " switch " name-arg)))))))

(defn local-branch-exists?
  "True when refs/heads/<branch> already exists in repo's Git metadata store."
  [repo branch]
  (zero? (:exit (git-sh repo ["show-ref" "--verify" "--quiet" (str "refs/heads/" branch)]))))

(defn local-branch-sha
  "Return the commit SHA of refs/heads/<branch> in repo without touching the working tree,
  or nil if the local branch does not exist."
  [repo branch]
  (let [r (git-sh repo ["rev-parse" "--verify" "--quiet" (str "refs/heads/" branch "^{commit}")])]
    (when (zero? (:exit r))
      (str/trim (:out r)))))

(defn git-commit-exists?
  "True when ref resolves locally to a commit object in repo."
  [repo ref]
  (zero? (:exit (git-sh repo ["rev-parse" "--verify" "--quiet" (str ref "^{commit}")]))))

(defn git-remotes
  "Configured remote names in repo, sorted longest-first for unambiguous prefix matching."
  [repo]
  (let [r (git-sh repo ["remote"])]
    (if (zero? (:exit r))
      (->> (str/split-lines (:out r))
           (remove str/blank?)
           (sort-by (comp - count))
           vec)
      [])))

(defn- branch-log [repo branch]
  (let [log (git repo "reflog" "show" "--format=%H %gs" (str "refs/heads/" branch))]
    (if (str/blank? log) [] (str/split-lines log))))

(defn- log-sha [entry]
  (first (str/split entry #" " 2)))

(defn- log-boundary [entries]
  {:size (count entries) :digest (u/text-digest (str/join "\n" entries))})

(defn shared-log-boundary
  "Pin the pre-worker log without saving commit subjects in the checkpoint."
  [repo branch head]
  (assoc (log-boundary (branch-log repo branch)) :head head))

(defn check-shared-amends!
  "Verify each shared branch update since the first attempt, including interrupted work."
  [{:keys [repo branch execution]} cursor-head sha]
  (let [boundary (:reflog-boundary execution)]
    (when (or (not= cursor-head sha) (pos? (:size boundary 0)))
      (let [entries (branch-log repo branch)
            ;; Old checkpoints lack a saved log. Only a unique cursor is unambiguous.
            offset (if boundary
                     (- (count entries) (:size boundary))
                     (let [matches (keep-indexed #(when (= cursor-head (log-sha %2)) %1) entries)]
                       (when (= 1 (count matches)) (first matches))))
            prior (when (nat-int? offset) (subvec entries offset))]
        (policy/check! (and (seq prior) (= cursor-head (log-sha (first prior)))
                            (= sha (log-sha (first entries)))
                            (or (nil? boundary) (= (dissoc boundary :head) (log-boundary prior))))
                       "cannot verify shared branch changes without a reflog covering the checkpoint")
        ;; Recovery can restore an earlier tip after unrelated work. Keep comparing
        ;; from the last in-scope tip across excursions outside the checkpoint.
        ;; An amend replaces a tip with a sibling even with a custom action label.
        (reduce (fn [older entry]
                  (let [newer (log-sha entry)]
                    (policy/check! (not (re-find #"^[0-9a-f]+ commit \(amend\):" entry))
                                   "worker amended a commit on a shared branch")
                    (cond
                      (descends? repo older newer) newer
                      (not (descends? repo cursor-head newer)) older
                      (descends? repo newer older) newer
                      :else (policy/check! false "worker amended a commit on a shared branch or rewrote its history"))))
                cursor-head (rseq (subvec entries 0 offset)))))))

(defn check-local-history!
  "Require the base, attempt start and previously pushed history to survive in sha."
  [{:keys [repo branch execution publication]} sha]
  (let [{:keys [before-sha base-sha]} execution
        pushed (:pushed-sha publication)]
    (policy/check! (and base-sha (descends? repo base-sha sha))
                   (str "branch " branch " no longer descends from base " base-sha))
    (policy/check! (and before-sha (descends? repo before-sha sha))
                   "worker rewrote earlier commits")
    ;; A deleted remote ref must not erase evidence of an earlier push on retry.
    (when pushed
      (policy/check! (descends? repo pushed sha) "HEAD lost a previously pushed commit"))))

(defn check-own-history!
  "Check local history and return the live tip after checking remote ancestry."
  [{:keys [repo branch execution grants] :as facts} sha]
  (check-local-history! facts sha)
  (when (or (contains? grants :push) (some #{"origin"} (git-remotes repo)))
    (let [read-tip #(remote {:repo repo :branch branch :push? true})
          current (if (and (contains? grants :push) (= :verified (:stage execution)))
                    (pubdiag/attempt! :check-push read-tip)
                    (read-tip))]
      (policy/check! (or (str/blank? current) (descends? repo current sha))
                     "HEAD lost commits on the remote branch")
      current)))

(defn remote-tracking-ref
  "If base names a remote-tracking ref (<remote>/<branch> or refs/remotes/<remote>/<branch>)
  for a configured remote in repo, return {:remote r :branch b :tracking-ref ...}.
  Returns nil for local branches, tags, and commit SHAs."
  [repo base]
  (let [s (str/trim (str base))
        explicit? (str/starts-with? s "refs/remotes/")
        stripped (if explicit? (subs s (count "refs/remotes/")) s)
        remotes (git-remotes repo)]
    (some (fn [r]
            (when (str/starts-with? stripped (str r "/"))
              (let [b (subs stripped (inc (count r)))]
                (when-not (str/blank? b)
                  {:remote r
                   :branch b
                   :tracking-ref (str "refs/remotes/" r "/" b)}))))
          remotes)))

(defn symbolic-ref
  "Read a symbolic ref in repo, returning trimmed stdout or nil when unset."
  [repo ref]
  (let [r (git-sh repo ["symbolic-ref" ref])]
    (when (zero? (:exit r))
      (let [s (str/trim (:out r))]
        (when-not (str/blank? s) s)))))

(defn resolve-default-base!
  "Resolve repo's local refs/remotes/origin/HEAD symbolic ref (stripping refs/remotes/),
  or fail fast telling the user how to configure a base ref."
  [id repo]
  (let [sym (symbolic-ref repo "refs/remotes/origin/HEAD")]
    (policy/check! (some? sym)
                   (str id ": cannot determine base ref (origin/HEAD is not set in " repo
                        "); pass --base REF, set Base: on the item, or run git remote set-head origin -a"))
    (str/replace sym #"^refs/remotes/" "")))

(defn checkout-relative-base?
  "True when base depends on the checkout's current HEAD (e.g. HEAD, HEAD~1, HEAD^,
  HEAD@{u}, @, @~1, @^, @{u}, @{upstream}, @{push}, @{-1}) and would silently shift once
  an earlier in-place --branch-per-item switches branches."
  [base]
  (boolean (re-matches #"^(?:HEAD(?:$|[\^~@].*)|@(?:$|[\^~@{].*))" (str/trim (str base)))))

(defn pin-checkout-relative-base
  "Resolve a checkout-relative base ref (such as HEAD, HEAD~1, @, @{u}) to its concrete commit
  SHA offline before any branch switches happen; leave all other refs unchanged."
  [repo base]
  (if (checkout-relative-base? base)
    (git repo "rev-parse" "--verify" (str (str/trim (str base)) "^{commit}"))
    base))

(defn validate-base-offline!
  "Validate a resolved base ref offline in draft and start (never runs git fetch).
  Remote-tracking refs are valid when their tracking ref resolves locally or names a configured
  remote (except <remote>/HEAD, which git fetch does not create and must already exist);
  local refs must resolve locally to a commit."
  [id repo base]
  (policy/check! (not (str/blank? base)) (str id ": empty base ref"))
  (if-let [{:keys [remote branch tracking-ref]} (remote-tracking-ref repo base)]
    (when (= "HEAD" branch)
      (policy/check! (git-commit-exists? repo tracking-ref)
                     (str id ": " base " is not set in " repo
                          "; pass an explicit branch ref like " remote "/main or run git remote set-head "
                          remote " -a")))
    (policy/check! (git-commit-exists? repo base)
                   (str id ": base ref not found in " repo ": " base))))

(defn resolve-and-fetch-base-sha!
  "Resolve base to a commit SHA before creating a fresh :own-branch branch.
  Fetches from the remote's fetch URL when base is a remote-tracking ref; performs no
  network or remote lookup when base is a local branch, tag or commit SHA."
  [repo base]
  (if-let [{:keys [remote branch tracking-ref]} (remote-tracking-ref repo base)]
    (do
      (with-git-meta-lock repo
        (fn []
          (if (= "HEAD" branch)
            (git repo "fetch" remote)
            (git repo "fetch" remote (str "+refs/heads/" branch ":" tracking-ref)))))
      (git repo "rev-parse" "--verify" (str tracking-ref "^{commit}")))
    (git repo "rev-parse" "--verify" (str base "^{commit}"))))

;; ------------------------------------------------------------- advisory target checks

(defn- target-git
  "Read the MR destination via origin's push URL, or the base via its fetch remote."
  [repo {:keys [remote mr?]} command options ref]
  (let [args (concat options ["--" :remote ref])]
    (if mr?
      (apply run-git-push-remote repo command args)
      (apply git repo command (replace {:remote remote} args)))))

(defn- remote-target [repo base mr-target]
  (if mr-target
    {:remote "origin" :branch mr-target :mr? true}
    (when-let [{:keys [branch tracking-ref] :as tracking} (remote-tracking-ref repo base)]
      (if (= "HEAD" branch)
        (remote-tracking-ref repo (symbolic-ref repo tracking-ref))
        tracking))))

(def ^:private object-id #"[0-9a-f]{40}|[0-9a-f]{64}")

(defn live-target-sha
  "Return the exact remote branch tip, or nil if missing or unreadable."
  [repo {:keys [branch] :as target}]
  ;; ls-remote patterns can also match a suffix. Only accept the exact branch.
  (let [ref (str "refs/heads/" branch)]
    (try
      (some (fn [line]
              (let [[sha found] (str/split line #"\t")]
                (when (and (= ref found) (re-matches object-id sha)) sha)))
            (str/split-lines (target-git repo target "ls-remote" ["--refs"] ref)))
      (catch Exception _ nil))))

(defn- observe-target [repo base mr-target]
  (let [label (if mr-target (str "origin/" mr-target) base)]
    (try
      (if-let [{:keys [remote branch] :as target} (remote-target repo base mr-target)]
        (let [name (str remote "/" branch)
              cached (try (git repo "rev-parse" "--verify" (str "refs/remotes/" name "^{commit}"))
                          (catch Exception _ nil))
              live (live-target-sha repo target)]
          {:label name :target target :sha (or live cached) :live live :cached cached})
        (let [sha (git repo "rev-parse" "--verify" "--end-of-options" (str base "^{commit}"))
              ;; A tracking ref can outlive its remote configuration.
              ref (git repo "rev-parse" "--symbolic-full-name" "--verify" "--end-of-options" base)]
          (cond-> {:label label :sha sha}
            (str/starts-with? ref "refs/remotes/") (assoc :cached sha))))
      (catch Exception _ {:label label}))))

(defn- simulate-merge [repo {:keys [target sha live]} candidate]
  (try
    ;; Fetch only the observed object, never update tracking refs or FETCH_HEAD.
    ;; If the target moves again, don't silently simulate a different revision.
    (when (and live (not (git-commit-exists? repo sha)))
      (with-git-meta-lock repo
        #(target-git repo target "fetch" ["--no-write-fetch-head" "--refmap=" "--no-tags"
                                          "--no-recurse-submodules" "--no-prune" "--no-auto-maintenance"] sha)))
    (let [{:keys [exit out]} (git-sh repo ["merge-tree" "--write-tree" "--name-only"
                                           "--no-messages" "-z" sha candidate])
          ;; The first field is the result tree, followed by the unmerged paths.
          [tree & paths] (str/split out #"\u0000")]
      (when (re-matches object-id tree)
        (case exit
          0 :clean
          1 (vec paths)
          nil)))
    ;; Old Git, missing objects or unrelated histories cannot establish a conflict.
    (catch Exception _ nil)))

(defn- target-description [{:keys [sha live cached]}]
  (cond
    live (str live " (live" (when (and cached (not= cached live))
                              (str ", stale tracking ref " cached)) ")")
    cached (str "unavailable (using possibly stale tracking ref " cached ")")
    sha (str sha " (local)")
    :else "unavailable"))

(defn- warn-target! [{:keys [id repo execution]} {:keys [label sha live cached] :as observation} candidate]
  (let [base (:base-sha execution)
        drift? (and sha (not= base sha))
        stale? (and cached (not live))
        result (when (and sha candidate) (simulate-merge repo observation candidate))]
    (when (or drift? stale? (nil? sha) (and candidate (not= :clean result)))
      (u/warn!
       (str "warning: " id (if candidate " before publication" " on resume")
            " saved base " base (when candidate (str " candidate " candidate))
            " target " label " " (target-description observation)
            (when drift? " differs from saved base")
            (when candidate
              (cond
                (= :clean result) ", clean merge"
                (vector? result) (str ", merge conflicts" (when (seq result)
                                                            (str " in " (str/join ", " (map pr-str result)))))
                :else ", merge simulation unavailable")))))))

(defn warn-resume-targets!
  "Compare saved bases once per resume, even if dirty recovery prevents a worker launch.
  Share observations for siblings but never reuse them for publication."
  [{:keys [items order]} {:keys [skip-item retry-item]}]
  (let [observe (memoize observe-target)]
    (doseq [id order
            :let [{:keys [mode repo base mr-config execution completion] :as item} (items id)]
            :when (and (= :own-branch mode) (:base-sha execution)
                       (not (contains? skip-item id))
                       (or (= :pending (:stage completion)) (contains? retry-item id)))]
      (warn-target! item (observe repo base (:target mr-config)) nil))))

(defn warn-publication-target!
  "Simulate merging the verified commit into a fresh target without changing the checkout."
  [{:keys [repo base mr-config] :as item} candidate]
  (warn-target! item (observe-target repo base (:target mr-config)) candidate))

(defn checkout-clean?
  "True when repo's working tree has no uncommitted changes (ignoring taskdock own-paths).
  Returns false on git errors so callers err on the side of retaining locks."
  [workspace repo]
  (try
    (empty? (changes {:repo repo :workspace workspace}))
    (catch Exception _ false)))

(defn ensure-own-branch-checked-out!
  "If repo is not already on (:branch target), verify the working tree is clean and switch
  to (:branch target)."
  [{:keys [repo branch] :as target}]
  (when (not= branch (git repo "branch" "--show-current"))
    (let [found (vec (changes target))]
      (when (seq found)
        (warn-paths! "uncommitted changes" (map second found))
        (u/fail! u/exit-error policy/dirty-worktree-msg)))
    (git repo "checkout" branch)))

(defn- path-under-own?
  "True if committed path p equals or lies inside any taskdock own-path."
  [own p]
  (let [p (str/replace (str p) #"/$" "")]
    (some (fn [o]
            (let [o (str/replace (str o) #"/$" "")]
              (and (seq o)
                   (or (= p o)
                       (str/starts-with? p (str o "/"))))))
          own)))

(defn check-no-own-paths-committed!
  "Refuse if any commit in ancestor..sha modified any taskdock own-path (checking every
  commit in the range so adding and later deleting a taskdock file still fails)."
  [target ancestor sha]
  (when (and ancestor sha (not= ancestor sha))
    (let [own (own-paths target)
          touched (nul-split (run-git (:repo target) nil nil "log" "--format=" "--name-only" "-z"
                                      "--no-renames" "--ignore-submodules=none" "-m"
                                      (str ancestor ".." sha)))
          bad (vec (distinct (filter #(path-under-own? own %) touched)))]
      (when (seq bad)
        (warn-paths! "taskdock files committed" bad)
        (u/fail! u/exit-error "worker committed taskdock files")))))

(defn probe-own-branch-git-state
  "Inspect local git state for an :own-branch item without failing on expected branch or git errors.
  - Private worktree items (:worktree non-nil) never inspect the main checkout :repo: fresh items
    return clean; attempted items inspect :worktree on disk, or verify local branch ancestry when
    the worktree directory was removed so resume can recreate it cleanly.
  - In-place items (:worktree nil) accept a clean checkout on any branch when fresh, and verify
    that their branch exists, descends from :base-sha, and detect uncommitted changes when attempted."
  [{:keys [workspace]} {:keys [repo worktree branch execution]}]
  (try
    (let [base-sha (:base-sha execution)]
      (cond
        (and worktree (nil? base-sha))
        {:branch nil :dirty? false :dirty-paths []}

        (and worktree (not (fs/exists? worktree)))
        (if-not (local-branch-exists? repo branch)
          {:error (str "expected local branch " branch " does not exist in " repo)}
          (let [branch-sha (git repo "rev-parse" (str "refs/heads/" branch))]
            (if (descends? repo base-sha branch-sha)
              {:branch branch
               :head branch-sha
               :dirty? false
               :dirty-paths []}
              {:error (str "branch " branch " no longer descends from base " base-sha)})))

        :else
        (let [work-dir (or worktree repo)
              current-branch (git work-dir "branch" "--show-current")
              found (vec (changes {:repo work-dir :workspace workspace}))
              dirty? (boolean (seq found))]
          (if (nil? base-sha)
            {:branch current-branch
             :dirty? dirty?
             :dirty-paths found}
            (if (= branch current-branch)
              (let [sha (git work-dir "rev-parse" "HEAD")]
                (if (descends? work-dir base-sha sha)
                  {:branch current-branch
                   :head sha
                   :dirty? dirty?
                   :dirty-paths found}
                  {:error (str "branch " branch " no longer descends from base " base-sha)}))
              (cond
                (not (local-branch-exists? repo branch))
                {:error (str "expected local branch " branch " does not exist in " repo)}

                dirty?
                {:branch current-branch
                 :dirty? true
                 :dirty-paths found
                 :other-branch-dirty? true}

                :else
                (let [branch-sha (git repo "rev-parse" (str "refs/heads/" branch))]
                  (if (descends? repo base-sha branch-sha)
                    {:branch branch
                     :head branch-sha
                     :dirty? false
                     :dirty-paths []}
                    {:error (str "branch " branch " no longer descends from base " base-sha)}))))))))
    (catch Exception e
      {:error (or (ex-message e) (str "git failed in " (or worktree repo)))})))

(defn probe-git-state
  "Inspect local branch, HEAD, ancestry relative to cursor :head, and dirty paths without
  failing on expected branch or git errors."
  [{:keys [workspace]} {:keys [repo branch head]}]
  (try
    (let [current-branch (git repo "branch" "--show-current")]
      (if (not= branch current-branch)
        {:error (str "expected checked-out branch " branch " in " repo)}
        (let [sha (git repo "rev-parse" "HEAD")
              found (vec (changes {:repo repo :workspace workspace}))]
          {:branch current-branch
           :head sha
           :dirty? (boolean (seq found))
           :dirty-paths found
           :descends-cursor? (when head (descends? repo head sha))})))
    (catch Exception e
      {:error (or (ex-message e) (str "git failed in " repo))})))
