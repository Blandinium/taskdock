(ns taskdock.batch
  "Agent runs backed by a fact-based DAG checkpoint (:items + :shared-branches) and a
  lock-decoupled parallel scheduler (--parallel N). The runner owns claims, locks, grants and
  pushes; each worker handles one item at a time. Scheduling status and recovery obligations
  are derived purely from persistent checkpoint facts and live state."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.gates :as gates]
            [taskdock.githost.core :as githost]
            [taskdock.githost.write :as mr-write]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes])
  (:import [java.net URI]
           [java.util.concurrent LinkedBlockingQueue]))

;; ------------------------------------------------------------- git & checkout helpers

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
  [{:keys [repo] :as target}]
  (for [entry (nul-split (apply run-git repo nil nil "status" "--porcelain" "-z" "--no-renames"
                                "--untracked-files=all" "--ignore-submodules=none" "--" "."
                                (map #(str ":(top,exclude,literal)" %) (own-paths target))))]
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

(defn- head [target]
  (let [sha (branch-head target)
        found (changes target)]
    (when (seq found)
      (warn-paths! "uncommitted changes" (map second found))
      (u/fail! u/exit-error dirty))
    sha))

(defn- git-toplevel!
  "Resolve dir to its canonical Git repository top-level path, or fail with exit 1 if dir
  is not a valid Git repository."
  [dir label]
  (let [d (str dir)]
    (check! (fs/directory? d) (str label " is not a directory: " d))
    (let [r (p/sh {:dir d :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                  "git" "rev-parse" "--show-toplevel")]
      (check! (and (zero? (:exit r)) (not (str/blank? (:out r))))
              (str label " is not a Git repository: " d))
      (str (fs/canonicalize (str/trim (:out r)))))))

(defn- single-push-url!
  "Read origin's single push URL in repo, failing if origin has 0 or 2+ push URLs."
  [repo]
  ;; Git pushes to every push URL, but a checkpoint tracks a single upstream.
  (let [[url & others] (remove str/blank?
                               (str/split-lines (git repo "remote" "get-url" "--push" "--all" "origin")))]
    (check! (and (seq url) (empty? others)) "origin must have exactly one push URL")
    url))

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
                   host-lc)
            clean-path (-> raw-path
                           (str/replace #"^/+" "")
                           (str/replace #"/+$" "")
                           (str/replace #"\.git$" "")
                           str/lower-case)]
        (str "net:" host "/" clean-path))

      scp-match
      (let [[_ host raw-path] scp-match
            clean-path (-> raw-path
                           (str/replace #"^/+" "")
                           (str/replace #"/+$" "")
                           (str/replace #"\.git$" "")
                           str/lower-case)]
        (str "net:" (str/lower-case host) "/" clean-path))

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

(defn- remote [{:keys [repo branch push?]}]
  (when push?
    (let [url (single-push-url! repo)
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

(defn- push-branch!
  "Push sha to refs/heads/<branch> via origin's single push URL, using the TASKDOCK_PUSH_URL
  temporary-remote pattern when the push URL differs from origin's fetch URL so credentials
  never appear in argv and fetch tracking refs are untouched."
  [repo sha branch]
  (let [url (single-push-url! repo)
        refspec (str sha ":refs/heads/" branch)]
    (if (= url (git repo "remote" "get-url" "origin"))
      (git repo "push" "--no-follow-tags" "origin" refspec)
      (let [alias (str "taskdock-" (random-uuid))]
        (run-git repo {"TASKDOCK_PUSH_URL" url}
                 [(str "--config-env=remote." alias ".url=TASKDOCK_PUSH_URL")]
                 "push" "--no-follow-tags" alias refspec)))))

(defn- git-common-dir
  "Canonicalized --git-common-dir for repo, identifying the shared .git object/ref store
  across symlinks and linked worktrees."
  [repo]
  (let [raw (git repo "rev-parse" "--git-common-dir")]
    (str (fs/canonicalize (fsx/resolve-path repo raw)))))

(def ^:private git-meta-locks
  "Per-git-common-dir monitors serializing shared .git metadata operations (git fetch,
  git worktree add/remove/prune) in-process."
  (atom {}))

(defn- with-git-meta-lock
  "Run f while holding the in-process monitor for repo's --git-common-dir."
  [repo f]
  (let [k (git-common-dir repo)
        monitor (or (get @git-meta-locks k)
                    (get (swap! git-meta-locks #(if (contains? % k) % (assoc % k (Object.)))) k))]
    (locking monitor
      (f))))

(defn- item-work-dir
  "Working tree directory for a repo item's Git operations and worker execution:
  its isolated :worktree when set, otherwise its main :repo checkout."
  [{:keys [worktree repo]}]
  (or worktree repo))

(defn- canonicalize-existing-prefix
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

(defn- planned-worktree-path
  "Deterministic per-run, per-item worktree path: <worktree-dir>/<run-id>/<item-id>."
  [worktree-dir run-id item-id]
  (str (fs/path worktree-dir run-id item-id)))

(defn- remove-empty-run-worktree-dir!
  "Remove <worktree-dir>/<run-id> if it exists and contains no remaining sibling worktrees.
  Never removes worktree-dir itself."
  [worktree-dir run-id]
  (when (and worktree-dir run-id)
    (let [run-dir (fs/path worktree-dir run-id)]
      (when (and (fs/directory? run-dir) (empty? (fs/list-dir run-dir)))
        (try
          (fs/delete-if-exists run-dir)
          (catch Exception _ nil))))))

(defn- cleanup-worktree!
  "Idempotently remove an item's private Git worktree if and only if it is clean.
  Never uses --force: if uncommitted changes remain (or Git status cannot be verified),
  leaves the worktree on disk and warns on stderr with its exact path. Prunes stale Git
  worktree metadata when the directory was already removed on disk. Removing the empty
  <worktree-dir>/<run-id> parent folder is deferred to finalize-run! so concurrent workers
  never race with sibling git worktree add calls."
  [run {:keys [id repo worktree]}]
  (when worktree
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

(defn- valid-branch-name?
  "Check whether branch-name is a valid Git branch name via git check-ref-format --branch."
  [dir branch-name]
  (let [s (str branch-name)]
    (and (not (str/blank? s))
         (not (str/starts-with? s "-"))
         (zero? (:exit (p/sh {:dir (str dir)
                              :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                             "git" "check-ref-format" "--branch" s))))))

(defn- local-branch-exists?
  "True when refs/heads/<branch> already exists in repo's Git metadata store."
  [repo branch]
  (zero? (:exit (p/sh {:dir repo
                       :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                      "git" "show-ref" "--verify" "--quiet" (str "refs/heads/" branch)))))

(defn- local-branch-sha
  "Return the commit SHA of refs/heads/<branch> in repo without touching the working tree,
  or nil if the local branch does not exist."
  [repo branch]
  (let [r (p/sh {:dir repo
                 :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                "git" "rev-parse" "--verify" "--quiet" (str "refs/heads/" branch "^{commit}"))]
    (when (zero? (:exit r))
      (str/trim (:out r)))))

(defn- git-commit-exists?
  "True when ref resolves locally to a commit object in repo."
  [repo ref]
  (zero? (:exit (p/sh {:dir repo
                       :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                      "git" "rev-parse" "--verify" "--quiet" (str ref "^{commit}")))))

(defn- git-remotes
  "Configured remote names in repo, sorted longest-first for unambiguous prefix matching."
  [repo]
  (let [r (p/sh {:dir repo :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                "git" "remote")]
    (if (zero? (:exit r))
      (->> (str/split-lines (:out r))
           (remove str/blank?)
           (sort-by (comp - count))
           vec)
      [])))

(defn- remote-tracking-ref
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

(defn- resolve-default-base!
  "Resolve repo's local refs/remotes/origin/HEAD symbolic ref (stripping refs/remotes/),
  or fail fast telling the user how to configure a base ref."
  [id repo]
  (let [r (p/sh {:dir repo :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                "git" "symbolic-ref" "refs/remotes/origin/HEAD")
        sym (when (zero? (:exit r)) (str/trim (:out r)))]
    (check! (not (str/blank? sym))
            (str id ": cannot determine base ref (origin/HEAD is not set in " repo
                 "); pass --base REF, set Base: on the item, or run git remote set-head origin -a"))
    (str/replace sym #"^refs/remotes/" "")))

(defn- checkout-relative-base?
  "True when base depends on the checkout's current HEAD (e.g. HEAD, HEAD~1, HEAD^,
  HEAD@{u}, @, @~1, @^, @{u}, @{upstream}, @{push}, @{-1}) and would silently shift once
  an earlier in-place --branch-per-item switches branches."
  [base]
  (boolean (re-matches #"^(?:HEAD(?:$|[\^~@].*)|@(?:$|[\^~@{].*))" (str/trim (str base)))))

(defn- pin-checkout-relative-base
  "Resolve a checkout-relative base ref (such as HEAD, HEAD~1, @, @{u}) to its concrete commit
  SHA offline before any branch switches happen; leave all other refs unchanged."
  [repo base]
  (if (checkout-relative-base? base)
    (git repo "rev-parse" "--verify" (str (str/trim (str base)) "^{commit}"))
    base))

(defn- validate-base-offline!
  "Validate a resolved base ref offline in draft and start (never runs git fetch).
  Remote-tracking refs are valid when their tracking ref resolves locally or names a configured
  remote (except <remote>/HEAD, which git fetch does not create and must already exist);
  local refs must resolve locally to a commit."
  [id repo base]
  (check! (not (str/blank? base)) (str id ": empty base ref"))
  (if-let [{:keys [remote branch tracking-ref]} (remote-tracking-ref repo base)]
    (when (= "HEAD" branch)
      (check! (git-commit-exists? repo tracking-ref)
              (str id ": " base " is not set in " repo
                   "; pass an explicit branch ref like " remote "/main or run git remote set-head "
                   remote " -a")))
    (check! (git-commit-exists? repo base)
            (str id ": base ref not found in " repo ": " base))))

(defn- resolve-and-fetch-base-sha!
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

(defn- checkout-clean?
  "True when repo's working tree has no uncommitted changes (ignoring taskdock own-paths).
  Returns false on git errors so callers err on the side of retaining locks."
  [workspace repo]
  (try
    (empty? (changes {:repo repo :workspace workspace}))
    (catch Exception _ false)))

(defn- ensure-own-branch-checked-out!
  "If repo is not already on (:branch target), verify the working tree is clean and switch
  to (:branch target)."
  [{:keys [repo branch] :as target}]
  (when (not= branch (git repo "branch" "--show-current"))
    (let [found (vec (changes target))]
      (when (seq found)
        (warn-paths! "uncommitted changes" (map second found))
        (u/fail! u/exit-error dirty)))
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

(defn- check-no-own-paths-committed!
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

(defn- probe-own-branch-git-state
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

(defn- probe-git-state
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

;; ------------------------------------------------------------- digest & readiness helpers

(defn work-digest
  "Hash the rendered item bytes with Phase and Result removed so work, claim or grant changes
  are detected without treating retries or manual closures as work changes."
  [{:keys [doc]}]
  ;; Hash exactly the worker's snapshot, including the claim UUID and grants.
  ;; A retry refreshes Phase and a manual close adds Result. Neither changes the work.
  (let [text (-> doc (item/remove-field "Phase") (item/remove-field "Result") item/render)]
    (.encodeToString (java.util.Base64/getEncoder)
                     (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes text "UTF-8")))))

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

(defn- needs-message
  "Instruction to clear Needs from the user, matching the item's current state."
  [{:keys [id state path]}]
  (str id " has questions under \"Needs from the user\". Answer them (taskdock answer " id
       "), then "
       ;; `edit` only takes open items.
       (if (= :open state)
         (str "clear the field: taskdock edit " id " --needs \"None known\"")
         (str "set the field to \"None known\" in " path))))

(defn- check-ready!
  "Refuse deferred items and open questions. An answer can be older than the question,
  so only the user can clear it."
  [{:keys [id needs not-before] :as it}]
  (check! (not (deps/deferred? it (u/now))) (str id " is not ready: not before " not-before))
  (check! (not needs) (needs-message it)))

;; ------------------------------------------------------------- pure scheduling & recovery derivation

(def ^:private shared-branch-finished-stages
  "Completion stages after which a shared-branch cursor advances to the next item."
  #{:done :blocked :skipped})

(def ^:private run-finished-stages
  "Completion stages that count as finished for the run as a whole."
  #{:done :skipped})

(defn- item-drifted?
  "True when an item whose :completion :stage was :done, :blocked or (non-explicit) :skipped
  was reopened to :open or :in-progress in live state."
  [item-facts live-item]
  (let [comp (:completion item-facts)
        stage (:stage comp)]
    (boolean (and live-item
                  (shared-branch-finished-stages stage)
                  (not (and (= :skipped stage) (:explicit-skip? comp)))
                  (#{:open :in-progress} (:state live-item))))))

(defn shared-branch-head-id
  "The first item ID in a shared-branch cursor's :order that has not legitimately advanced
  (either :completion :stage is not in #{:done :blocked :skipped}, or live-items shows state
  drift on that item), or nil when every item on the branch has advanced."
  ([items cursor]
   (shared-branch-head-id items cursor nil))
  ([items cursor live-items]
   (first (remove (fn [id]
                    (let [it (get items id)
                          live (when live-items (live-items id))]
                      (and (contains? shared-branch-finished-stages
                                      (get-in it [:completion :stage]))
                           (not (item-drifted? it live)))))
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

(defn- has-prior-attempt?
  "Whether this item has already started a worker attempt, recorded a ready SHA, or pushed
  commits on this branch."
  [item-facts]
  (let [{:keys [stage before-sha ready]} (:execution item-facts)
        {:keys [pushed-sha]} (:publication item-facts)]
    (boolean (or (#{:worker-started :verified} stage)
                 (some? before-sha)
                 (some? (:sha ready))
                 (some? pushed-sha)))))

(defn- ready-verified?
  "Whether :execution :ready carries a valid verified work-digest (rejecting legacy
  checkpoints that saved a failed or malformed test marker)."
  [{:keys [execution]}]
  (let [{:keys [stage ready]} execution]
    (and (= :verified stage)
         (some? (:work-digest ready))
         (not (#{:failed :malformed} (test-outcome (:summary ready)))))))

(defn- fail-result
  ([reason exit obligation]
   {:status :failed :reason reason :action nil :exit exit :obligations [obligation]}))

;; ------------------------------------------------------------- :done-at policy & completion classification

(def ^:private done-at-rank
  "Completion thresholds for code items in ascending order. :no-repo items complete under
  all code thresholds and block only under :manual."
  {:commit 1 :push 2 :mr-open 3 :mr-merged 4 :manual 5})

(defn- live-done-at
  "Read live :done-at from the workspace config (default :commit). Never frozen in checkpoints."
  [ws]
  (or (get-in ws [:config :done-at]) :commit))

(defn- achieved-level
  "The highest code publication level an item's resolved grants reach (:commit, :push or
  :mr-open), or nil for :no-repo items."
  [{:keys [mode grants]}]
  (when (not= :no-repo mode)
    (cond
      (contains? grants :open-mr) :mr-open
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

(defn done-result-text
  "Build the one-line Result text for a verified item closing as :done."
  [item-facts]
  (let [mode (:mode item-facts)
        {:keys [sha summary]} (get-in item-facts [:execution :ready])
        mr-ref (get-in item-facts [:publication :mr :ref])]
    (cond
      (= :no-repo mode) summary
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
    (if (= :no-repo mode)
      "completed; confirm Done when and close manually"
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
          :mr-open (str "MR opened (" mr-ref ", " sha "); confirm Done when and close manually")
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
                  (let [waits (filter order-set (:waits (live-items id)))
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
    (when (pos? n-blocked)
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

(defn- warn-done-at-policy!
  "Print any :done-at policy mismatch warning to stderr."
  [ws {:keys [order items]}]
  (let [live-items (cmd/lookup-fn (files/load-all ws))]
    (when-let [w (done-at-warning (live-done-at ws) order items live-items)]
      (u/warn! w))))

(defn classify-completing
  "Classify live item state for 3-state crash recovery when :completion :stage is :completing.
  Distinguishes State 2 (moved, not yet rewritten) from State 3 (moved and rewritten):
  - For :done: State 2 has Result nil, Claimed == by and matching work-digest; State 3 has
    Result present and Phase removed.
  - For :blocked: State 2 has Claimed == by and matching work-digest (not nil? :blocked-by,
    because a previously unblocked item carries a historical Blocked by line); State 3 has
    Claimed removed.
  Returns :state-1-ready, :state-1-stale, :state-2-rewrite, :state-3-cleanup,
  :external-after-block, or :manual-reconciliation."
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
             (= ready-digest live-digest)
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
  #{:push :open-mr})

(def repo-only-gates
  "Gates that apply only to repository items (:shared-branch or :own-branch) and are refused
  on :no-repo items."
  #{:commit :push :open-mr})

(def class-2-gates
  "Worker-exercisable Taskdock-mediated remote write gates (Section 7 Class 2)."
  #{:mr-comment :ticket-create :ticket-note :ticket-update})

(def unconditionally-refused-gates
  "Gates refused unconditionally in agent run regardless of workspace :gates overrides."
  #{:merge :add-item :move-item :approve-mr :force-push :break-lock :bypass-checks :secrets})

(defn worker-grants
  "The subset of an item's resolved grants that the worker itself may exercise.
  Runner-owned gates (:push, :open-mr) are never written to Granted: on the item."
  [grants]
  (set/difference (set grants) runner-owned-gates))

(defn class-2-worker-grants
  "Taskdock-mediated remote write gates exercisable by the worker for this item."
  [grants]
  (set/intersection (worker-grants grants) class-2-gates))

(defn class-3-worker-grants
  "Unobservable external worker gates (everything beyond :commit and Class 2, including
  all custom workspace gates)."
  [grants]
  (set/difference (worker-grants grants) (conj class-2-gates :commit)))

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
  "Format structured Class 2 audit metadata entries (raw or already projected) as safe
  one-line summaries."
  [entries]
  (mapv (fn [entry]
          (let [{:keys [gate op ref status]} (if (contains? entry :status)
                                               entry
                                               (audit-entry-metadata entry))]
            (str "- gate=" gate " op=" op " ref=" ref " status=" status)))
        entries))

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

(defn- side-effect-failure-message
  "Build the stderr/error message when plain resume refuses auto-retry of an interrupted
  item with Class 2 and/or Class 3 worker grants."
  [run-id id c2 c3 audit-entries dirty? worktree]
  (let [c2-str (str/join ", " (sort (map name c2)))
        c3-str (str/join ", " (sort (map name c3)))
        c2-part (when (seq c2)
                  (if (seq audit-entries)
                    (str "previous worker ran with remote-write grants (" c2-str ") and recorded writes in writes.log:\n"
                         (str/join "\n" (format-audit-summary-lines audit-entries))
                         "\nInspect the server before retrying.")
                    (str "no audit entry was recorded in writes.log, but the previous worker ran with remote-write grants ("
                         c2-str ") and may have crashed before flushing writes.log. Check the server before retrying.")))
        c3-part (when (seq c3)
                  (str "previous worker started with unobservable external grants (" c3-str
                       "); verify external state before retrying."))
        cmd (str "run taskdock agent resume " run-id " --retry-item " id
                 (when dirty? (str " --recover-worktree " id)))]
    (str (str/join "\n" (keep identity [c2-part c3-part]))
         (when dirty? (str "\n" dirty (when worktree (str " in worktree " worktree)) "."))
         "\nConfirm and " cmd)))

(defn derive-item-status
  "Purely derive one item's scheduling status and recovery obligations from persistent
  checkpoint facts, shared-branch cursors, live item state, live unmet waits, git state,
  audit state, and resume options.

  Returns {:status (:runnable | :running | :waiting | :failed | :finished)
           :reason keyword-or-nil
           :action keyword-or-nil
           :obligations [{:type ... :message ...}]
           :exit exit-code-or-nil
           :detail string-or-nil
           :warning string-or-nil
           :recover? boolean
           :side-effect-retry? boolean
           :audit-entries [...]}"
  [{:keys [run-id item-facts items shared-branches live-item live-items unmet-waits now
           git-state live-work-digest resume-opts active? liveness-env audit-state]}]
  (if active?
    {:status :running :reason nil :action nil :obligations [] :exit nil}
    (let [id (:id item-facts)
          mode (:mode item-facts)
          grants (:grants item-facts)
          execution (:execution item-facts)
          completion (:completion item-facts)
          comp-stage (:stage completion)
          exec-stage (:stage execution)
          ready (:ready execution)
          ready-ok? (ready-verified? item-facts)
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
          liveness (when (and (not (run-finished-stages comp-stage))
                              (not= :completing comp-stage))
                     (classify-worker-liveness execution liveness-env))
          live-worker-fail (when (= :live (:state liveness))
                             (fail-result :live-worker u/exit-error
                                          {:type :live-worker
                                           :pid (:pid liveness)
                                           :message (str "worker process " (:pid liveness) " for " id
                                                         " is still running; wait for it to finish or stop it before resuming")}))
          uncertain-liveness-fail (when (and (= :uncertain (:state liveness))
                                             (not retry?)
                                             (not (and (= :blocked live-state) (not skip?))))
                                    (fail-result :uncertain-liveness u/exit-manual
                                                 {:type :uncertain-liveness
                                                  :message (str "cannot verify whether previous worker for " id
                                                                " exited (" (:reason liveness)
                                                                "); confirm it has stopped, then run taskdock agent resume "
                                                                run-id " --retry-item " id
                                                                (when (and (:dirty? git-state)
                                                                           (not (:other-branch-dirty? git-state)))
                                                                  (str " --recover-worktree " id)))}))]
      (cond
        ;; Live worker refuses all replacement, recovery, and --skip-item / lock release (exit 1).
        live-worker-fail
        live-worker-fail

        ;; Uncertain liveness refuses automatic replacement or lock release (exit 4) until --retry-item ID.
        uncertain-liveness-fail
        uncertain-liveness-fail

        ;; Missing item file in the workspace.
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

        ;; In-flight completion crash recovery takes precedence.
        (= :completing comp-stage)
        (let [target-state (or (:target-state completion) :done)]
          (if skip?
            {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}
            (case (classify-completing item-facts live-item live-digest)
              (:state-1-ready :state-2-rewrite :state-3-cleanup :external-after-block)
              {:status :runnable :reason nil :action :finish-completing :obligations [] :exit nil}

              :state-1-stale
              (if retry?
                {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
                (fail-result :stale-ready u/exit-manual
                             {:type :stale-ready
                              :message (str id " changed since verification. Inspect the item and commits, then run taskdock agent resume "
                                            run-id " --retry-item " id " (or --skip-item " id ")")}))

              :manual-reconciliation
              (fail-result :manual-reconciliation u/exit-manual
                           {:type :manual-reconciliation
                            :message (str id " was completing as " (name target-state)
                                          " but is now " (name live-state)
                                          " in an unexpected state. Inspect before resuming or pass --skip-item " id)}))))

        ;; An item explicitly dropped from this run via --skip-item stays skipped regardless
        ;; of its live workspace state unless the user explicitly asks to --retry-item it.
        (and (= :skipped comp-stage) (:explicit-skip? completion))
        (if retry?
          {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
          {:status :finished :reason :skipped :action nil :obligations [] :exit nil})

          ;; Live item is :done or :dropped.
        (#{:done :dropped} live-state)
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
                            :message (str id " changed since verification. Inspect the item and commits before resuming, or pass --skip-item " id)})

              :else
              {:status :runnable :reason nil :action :finish-verified-closed :obligations [] :exit nil}))

          :else
          (if behind-branch?
            {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}
            {:status :runnable :reason nil :action :reconcile-external-finish :obligations [] :exit nil}))

        ;; Live item is :blocked: never erase :execution/:publication/:completion facts so
        ;; unblocking it later automatically re-derives the exact same recovery obligations.
        (= :blocked live-state)
        (cond
          skip?
          (if (and behind-branch? (not= :pending exec-stage))
            {:status :waiting :reason :waiting-branch :action nil :obligations [] :exit nil}
            {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil})

          :else
          {:status :waiting :reason :blocked :action nil :obligations [] :exit nil
           :detail (str id " is blocked")})

        ;; Live item is :open or :in-progress.
        :else
        (let [is-interrupted? (interrupted? item-facts)
              c2 (class-2-worker-grants grants)
              c3 (class-3-worker-grants grants)
              has-side-effects? (and is-interrupted? (boolean (or (seq c2) (seq c3))))
              audit-error (:error audit-state)
              audit-entries (vec (:entries audit-state))
              dirty? (boolean (:dirty? git-state))
              publication (:publication item-facts)
              pub-stage (:stage publication)
              post-link-digest (:post-link-digest publication)
              mr-ref (get-in publication [:mr :ref])
              post-link-match? (and (= :opened pub-stage)
                                    (some? post-link-digest)
                                    (= post-link-digest live-digest))]
          (cond
            ;; State drift: previously completed, skipped or runner-blocked item was reopened.
            (shared-branch-finished-stages comp-stage)
            (cond
              skip?
              {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}

              retry?
              {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}

              :else
              (fail-result :state-drift u/exit-manual
                           {:type :state-drift
                            :message (str id " was " (name comp-stage) " in this run but is now "
                                          (name live-state) ". Restore its state, or pass --skip-item "
                                          id " or --retry-item " id)}))

            ;; Explicit skip before execution checks (head/clean check runs in execute-skip-item!).
            skip?
            {:status :runnable :reason nil :action :skip-item :obligations [] :exit nil}

            ;; Claimed by another session.
            (and (= :in-progress live-state) (not= (:by execution) (:claimed-by live-item)))
            (fail-result :claimed-by-other u/exit-error
                         {:type :claimed-by-other
                          :message (str id " claimed elsewhere")})

            ;; In-flight MR creation with uncertain outcome: always reconcile read-only first,
            ;; never auto-create or discard :ready.
            (= :opening pub-stage)
            (if (= :in-progress live-state)
              {:status :runnable :reason nil :action :reconcile-opening
               :retry? retry? :obligations [] :exit nil}
              (fail-result :manual-reconciliation u/exit-manual
                           {:type :manual-reconciliation
                            :message (str id " was opening an MR but is now " (name live-state)
                                          ". Inspect the git host before resuming or pass --skip-item " id)}))

            ;; In-flight MR linking recovery: disk must match either pre-link ready digest
            ;; or saved :post-link-digest; any other digest is an unrelated concurrent edit.
            (and (= :opened pub-stage) (some? post-link-digest)
                 (or (not= :in-progress live-state)
                     (not (or (= (:work-digest ready) live-digest) post-link-match?))))
            (fail-result :manual-reconciliation u/exit-manual
                         {:type :manual-reconciliation
                          :message (str id " changed unexpectedly while linking MR " (or mr-ref "(unknown)")
                                        ". Inspect the item before resuming or pass --skip-item " id)})

            ;; Already-opened/linked/verified MR whose claim was lost or item edited concurrently.
            (and (#{:opened :linked :verified} pub-stage)
                 (or (not= :in-progress live-state)
                     (and ready-ok? (not= (:work-digest ready) live-digest) (not post-link-match?))))
            (fail-result :manual-reconciliation u/exit-manual
                         {:type :manual-reconciliation
                          :message (str id " already opened MR " (or mr-ref "(unknown)")
                                        " but changed unexpectedly (" (name live-state)
                                        "). Inspect the item and MR before resuming or pass --skip-item " id)})

            ;; Stale :ready digest mismatch: item changed after verification.
            (and ready-ok? (not= (:work-digest ready) live-digest) (not post-link-match?))
            (if retry?
              {:status :runnable :reason nil :action :retry-item :obligations [] :exit nil}
              (fail-result :stale-ready u/exit-manual
                           {:type :stale-ready
                            :message (str id " changed since verification. Inspect the item and commits, then run taskdock agent resume "
                                          run-id " --retry-item " id " (or --skip-item " id ")")}))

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

            ;; Git branch error.
            (:error git-state)
            (fail-result :git-state u/exit-error
                         {:type :git-state
                          :message (:error git-state)})

            ;; Unreadable writes.log on an interrupted Class 2 item.
            (and has-side-effects? audit-error)
            (fail-result :audit-log-error u/exit-manual
                         {:type :audit-log-error
                          :message (str "cannot inspect writes.log for " id ": " audit-error)})

            ;; Class 2/3 side-effect retry gate: requires explicit --retry-item ID (and
            ;; --recover-worktree ID too when dirty).
            (and has-side-effects? (not retry?))
            (fail-result :uncertain-side-effects u/exit-manual
                         (cond-> {:type :uncertain-side-effects
                                  :message (side-effect-failure-message run-id id c2 c3 audit-entries dirty? (:worktree item-facts))}
                           dirty? (assoc :dirty-paths (:dirty-paths git-state))))

            ;; Post-worker verification failure (e.g. unauthorized item edit or corrupted
            ;; writes.log): never silently auto-retry on plain resume; require --retry-item ID.
            (and is-interrupted? (some? (:verify-failed execution)) (not retry?))
            (fail-result :verify-failed u/exit-manual
                         {:type :verify-failed
                          :message (str id ": " (:verify-failed execution)
                                        ". Inspect the item and commits, then run taskdock agent resume "
                                        run-id " --retry-item " id
                                        (when (and dirty? (not (:other-branch-dirty? git-state)))
                                          (str " --recover-worktree " id))
                                        " (or --skip-item " id ")")})

            ;; Dirty working tree check (still required even when --retry-item was passed).
            ;; Never allow --recover-worktree when uncommitted changes sit on a different branch.
            (and dirty? (not (and is-interrupted? recover? (not (:other-branch-dirty? git-state)))))
            (let [wt-note (when-let [wt (:worktree item-facts)] (str " in worktree " wt))]
              (if (and is-interrupted? (not (:other-branch-dirty? git-state)))
                (fail-result :dirty-worktree u/exit-error
                             {:type :dirty-worktree
                              :recoverable? true
                              :dirty-paths (:dirty-paths git-state)
                              :message (str dirty wt-note ". If all of them belong to " id
                                            ", run taskdock agent resume " run-id
                                            " --recover-worktree " id)})
                (fail-result :dirty-worktree u/exit-error
                             {:type :dirty-worktree
                              :recoverable? false
                              :dirty-paths (:dirty-paths git-state)
                              :message (str dirty wt-note
                                            (when recover?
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
             :exit nil}))))))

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

;; ------------------------------------------------------------- planning & draft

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

(defn- parse-grant-value!
  "Parse one GATES value (comma/space list or `none`) into {:none? bool :gates #{...}}."
  [raw]
  (let [gs (gates/parse-gates raw)]
    (check! (seq gs) "empty --grant value; give gate names or none")
    (let [none? (= [:none] gs)]
      (check! (or none? (not (some #{:none} gs))) "none cannot be combined with other gates")
      {:none? none? :gates (if none? #{} (set gs))})))

(defn resolve-grants!
  "Parse repeatable --grant SPEC flags (bare GATES run-wide default and IDS=GATES per-item
  overrides) and return a map of {item-id #{gate-keywords...}} covering every id in order."
  [ws order raw-specs]
  (check! (seq raw-specs) "missing required --grant")
  (let [order-set (set order)
        {:keys [has-default? default-gates per-item]}
        (reduce (fn [{:keys [has-default? default-none? default-gates per-item] :as acc} spec]
                  (if (str/includes? (str spec) "=")
                    (let [[raw-ids raw-gates] (str/split (str spec) #"=" 2)
                          _ (check! (not (str/blank? raw-ids)) (str "bad --grant override: " spec))
                          ids (cmd/id-list ws (u/split-lists raw-ids))
                          _ (check! (seq ids) (str "bad --grant override: " spec))
                          unknown (sort (remove order-set ids))
                          _ (check! (empty? unknown)
                                    (str "--grant names item not in batch: " (str/join ", " unknown)))
                          {:keys [gates]} (parse-grant-value! raw-gates)
                          updated-per-item
                          (reduce (fn [m id]
                                    (when (and (contains? m id) (not= (get m id) gates))
                                      (u/fail! u/exit-error (str "conflicting --grant overrides for " id)))
                                    (assoc m id gates))
                                  per-item ids)]
                      (assoc acc :per-item updated-per-item))
                    (let [{:keys [none? gates]} (parse-grant-value! spec)]
                      (when has-default?
                        (when (or (and default-none? (not none?))
                                  (and (not default-none?) none?))
                          (u/fail! u/exit-error "cannot combine --grant none with other gates")))
                      (assoc acc
                             :has-default? true
                             :default-none? (if has-default? (and default-none? none?) none?)
                             :default-gates (set/union default-gates gates)))))
                {:has-default? false :default-none? false :default-gates #{} :per-item {}}
                raw-specs)]
    (into {}
          (map (fn [id]
                 (cond
                   (contains? per-item id) [id (get per-item id)]
                   has-default? [id default-gates]
                   :else (u/fail! u/exit-error (str "no --grant specified for " id)))))
          order)))

(defn check-gates!
  "Verify every gate in grant-set is allowed in agent run and permitted by live workspace
  :gates (:approval, :grantable, and never :forbidden)."
  [ws grant-set]
  (let [{:keys [approval forbidden grantable]} (gates/effective (get-in ws [:config :gates]))
        approval-ids (set (map :id approval))
        forbidden-ids (set (map :id forbidden))
        grantable-ids (set grantable)]
    (doseq [g (sort grant-set)]
      (check! (not (unconditionally-refused-gates g))
              (str "not allowed in agent run: " (name g)))
      (check! (not (forbidden-ids g))
              (str "forbidden gate: " (name g)))
      (check! (and (grantable-ids g) (approval-ids g))
              (str "not grantable: " (name g))))))

(defn check-item-grants!
  "Verify an item's resolved grant set against live workspace gates and execution mode
  compatibility (no silent gate dropping)."
  [ws {:keys [id mode grants]} no-mr?]
  (check-gates! ws grants)
  (if (= :no-repo mode)
    (when-let [bad (seq (sort (set/intersection grants repo-only-gates)))]
      (u/fail! u/exit-error
               (str id ": repo-only gate(s) not allowed in no-repo mode: "
                    (str/join ", " (map name bad)))))
    (do
      (check! (contains? grants :commit) (str id ": repo items require commit in --grant"))
      (when (contains? grants :open-mr)
        (check! (= :own-branch mode) (str id ": open-mr requires --branch-per-item"))
        (check! (contains? grants :push) (str id ": open-mr requires push in --grant"))
        (check! (not no-mr?) "cannot combine --no-mr with open-mr in --grant")))))

(defn check-shared-branch-push-policy!
  "Ensure every item sharing a :shared-branch cursor agrees on whether :push is granted.
  Returns a map of {checkout-id push?}."
  [items shared-branches]
  (into {}
        (map (fn [[checkout-id {:keys [branch order]}]]
               (let [push-flags (set (map #(contains? (:grants (get items %)) :push) order))]
                 (check! (<= (count push-flags) 1)
                         (str "mixed push grants on shared branch " branch
                              ": all items on a shared branch must either grant push or omit it"))
                 [checkout-id (boolean (first push-flags))])))
        shared-branches))

(defn- matching-repo-name
  "The configured repo resource name in repo-dirs whose canonical path equals
  canonical-repo, or nil."
  [repos canonical-repo]
  (some (fn [[n p]]
          (when (and (fs/exists? p) (= canonical-repo (str (fs/canonicalize p)))) n))
        repos))

(defn resolve-checkout-overrides!
  "Parse repeatable --checkout SPEC flags (IDS=REPO or IDS=none) and return {id target}
  where target is \"none\" or a validated repo resource name in config/repo-dirs."
  [ws order raw-specs]
  (let [order-set (set order)]
    (reduce (fn [acc spec]
              (let [s (str spec)]
                (check! (str/includes? s "=")
                        (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                (let [[raw-ids raw-target] (str/split s #"=" 2)
                      _ (check! (not (str/blank? raw-ids))
                                (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                      ids (cmd/id-list ws (u/split-lists raw-ids))
                      _ (check! (seq ids) (str "bad --checkout " spec ": use IDS=REPO or IDS=none"))
                      unknown (sort (remove order-set ids))
                      _ (check! (empty? unknown)
                                (str "--checkout names item not in batch: " (str/join ", " unknown)))
                      target (config/check-checkout! ws raw-target)]
                  (reduce (fn [m id]
                            (when (and (contains? m id) (not= (get m id) target))
                              (u/fail! u/exit-error (str "conflicting --checkout overrides for " id)))
                            (assoc m id target))
                          acc ids))))
            {} raw-specs)))

(defn derive-effective-locks!
  "Compute validated effective resource locks for an item from its planned :mode, :checkout
  and private-worktree flag (:worktrees? or :worktree) plus its live :resources. Never strips
  declared Resources. Private worktrees (:own-branch with :worktrees? or :worktree) omit the
  Checkout: repo resource lock while preserving every declared resource in Resources verbatim."
  [ws {:keys [mode checkout worktree worktrees?]} live-resources]
  (let [resources (config/check-resources! ws live-resources)
        private-worktree? (and (= :own-branch mode) (or (boolean worktrees?) (some? worktree)))]
    (if (or (= :no-repo mode) private-worktree?)
      (vec (distinct resources))
      (let [co (when (and checkout (not= "none" checkout))
                 (config/check-checkout! ws checkout))]
        (vec (distinct (concat resources (when co [co]))))))))

(def ^:private max-generated-branch-len 60)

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

(defn related-ticket-refs
  "Extract distinct ticket refs from an item's Related: field using workspace :tickets config
  (which falls back to all standard tracker patterns when :adapter is :none)."
  [ws it]
  (let [entries (item/related-entries (:related it))
        tcfg (get-in ws [:config :tickets])]
    (->> entries
         (mapcat #(tickets/refs tcfg %))
         distinct
         vec)))

(defn- trim-branch-end [s]
  (str/replace (str s) #"[-/]+$" ""))

(defn- truncate-branch [s limit]
  (let [s (str s)]
    (trim-branch-end (if (> (count s) limit) (subs s 0 limit) s))))

(defn- derive-own-branch-raw!
  "Derive the un-truncated generated branch name for an :own-branch item without an explicit
  Branch: field. Never falls back to the taskdock item ID and never emits a bare prefix."
  [ws branch-prefix it]
  (let [id (:id it)
        trefs (related-ticket-refs ws it)
        title-slug (slugify (strip-title-tags (:title it)))
        ticket-slug (when (= 1 (count trefs)) (slugify (first trefs)))
        body (cond
               (and (seq ticket-slug) (seq title-slug)) (str ticket-slug "-" title-slug)
               (seq ticket-slug) ticket-slug
               :else title-slug)]
    (check! (seq body)
            (str "cannot derive branch name for " id
                 " (empty title slug); set an explicit Branch: field on " id))
    (str (or branch-prefix "") body)))

;; ------------------------------------------------------------- git host & MR helpers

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
                  clean-port (when (and (seq port) (not= port default-port)) port)
                  project (-> raw-path
                              (str/replace #"^/+" "")
                              (str/replace #"/+$" "")
                              (str/replace #"\.git$" "")
                              (str/replace #"/+$" ""))]
              {:scheme scheme-lc :host host-lc :port clean-port :project project}))
          (when-let [[_ host raw-path]
                     (re-matches #"^(?:[^/@]+@)?([^/\\:]{2,}):(.+)$" s)]
            (let [project (-> raw-path
                              (str/replace #"^/+" "")
                              (str/replace #"/+$" "")
                              (str/replace #"\.git$" "")
                              (str/replace #"/+$" ""))]
              {:scheme "ssh" :host (str/lower-case host) :port nil :project project}))))))

(defn- parse-git-host-config!
  "Normalize workspace :git-host config into {:kind :host :port :path-prefix} for same-project
  URL checks. Defaults GitHub :base-url to github.com when omitted, and maps api.github.com
  to github.com."
  [hcfg]
  (let [kind (:adapter hcfg)]
    (check! (#{:github :gitlab} kind)
            "open-mr requires :git-host :adapter (:github or :gitlab) in config.edn")
    (when (= :gitlab kind)
      (check! (and (string? (:base-url hcfg)) (not (str/blank? (:base-url hcfg))))
              ":git-host needs :base-url"))
    (let [raw-url (or (:base-url hcfg) (when (= :github kind) "https://github.com"))
          uri (try (URI. (str/trim raw-url))
                   (catch Exception _ nil))
          scheme (some-> uri .getScheme str/lower-case)
          raw-host (some-> uri .getHost str/lower-case)
          raw-port (when uri (.getPort uri))]
      (check! (and (#{"http" "https"} scheme) (seq raw-host))
              ":git-host :base-url must be a valid http(s) URL")
      (let [default-port (case scheme "http" 80 "https" 443 nil)
            port (when (and (some? raw-port) (not= -1 raw-port) (not= raw-port default-port))
                   (str raw-port))
            host (if (and (= :github kind) (nil? port) (= "api.github.com" raw-host))
                   "github.com"
                   raw-host)
            raw-path (some-> uri .getPath (str/replace #"/+$" ""))
            path-prefix (when (and (= :gitlab kind) (seq raw-path))
                          (let [p (str/replace raw-path #"/api/v4$" "")]
                            (when (seq p) p)))]
        {:kind kind :host host :port port :path-prefix path-prefix}))))

(defn- match-git-host-project!
  "Verify raw-url matches configured git-host {:kind :host :port :path-prefix} and extract
  the canonical host project path (owner/repo for GitHub, group/project... for GitLab).
  Never echoes raw-url in error messages."
  [{:keys [kind host port path-prefix]} label raw-url]
  (let [parsed (parse-git-remote-url raw-url)]
    (check! (some? parsed)
            (str label " does not match configured :git-host (" (name kind) ")"))
    (let [http? (#{"http" "https"} (:scheme parsed))
          host-ok? (= host (:host parsed))
          port-ok? (if http? (= port (:port parsed)) true)
          raw-project (:project parsed)
          prefix-clean (when path-prefix (str/replace path-prefix #"^/+" ""))
          prefix-ok? (if (and http? prefix-clean)
                       (str/starts-with? raw-project (str prefix-clean "/"))
                       true)
          project (if (and http? prefix-clean prefix-ok?)
                    (subs raw-project (inc (count prefix-clean)))
                    raw-project)
          project-re (case kind
                       :github #"^[\w.-]+/[\w.-]+$"
                       :gitlab #"^[\w.-]+(?:/[\w.-]+)+$")]
      (check! (and host-ok? port-ok? prefix-ok?)
              (str label " host does not match configured :git-host (" (name kind) ")"))
      (check! (boolean (re-matches project-re project))
              (str label " does not resolve to a valid " (name kind) " project path"))
      project)))

(defn- mr-remote-urls!
  "Read origin's single push URL and (when base-remote is non-nil) base-remote's fetch URL."
  [repo base-remote]
  {:push-url (single-push-url! repo)
   :fetch-url (when base-remote (git repo "remote" "get-url" base-remote))})

(defn- resolve-mr-target-branch!
  "Derive the MR target branch for an :own-branch item with :open-mr:
  1. Explicit --target BRANCH overrides everything.
  2. Otherwise derive from remote-tracking base ref (<remote>/<branch>, resolving <remote>/HEAD).
  3. Otherwise (tag, raw SHA, local branch) fail fast requiring --target BRANCH."
  [id repo base target-opt]
  (if target-opt
    target-opt
    (if-let [{:keys [remote branch]} (remote-tracking-ref repo base)]
      (if (= "HEAD" branch)
        (let [r (p/sh {:dir repo :extra-env {"GIT_TERMINAL_PROMPT" "0" "GIT_OPTIONAL_LOCKS" "0"}}
                      "git" "symbolic-ref" (str "refs/remotes/" remote "/HEAD"))
              sym (when (zero? (:exit r)) (str/trim (:out r)))
              prefix (str "refs/remotes/" remote "/")]
          (check! (and (seq sym) (str/starts-with? sym prefix))
                  (str id ": cannot derive MR target branch from " base "; pass --target BRANCH"))
          (subs sym (count prefix)))
        branch)
      (u/fail! u/exit-error
               (str id ": cannot derive MR target branch from non-tracking base " base
                    "; pass --target BRANCH")))))

(defn- resolve-mr-config!
  "Validate same-project remote URLs against :git-host and build the per-item :mr-config map."
  [host-info id repo base {:keys [target-opt mr-draft? reviewers assignees]}]
  (let [tracking (remote-tracking-ref repo base)
        target (resolve-mr-target-branch! id repo base target-opt)
        base-remote (:remote tracking)
        {:keys [push-url fetch-url]} (mr-remote-urls! repo base-remote)
        push-project (match-git-host-project! host-info (str id ": origin push URL") push-url)]
    (when base-remote
      (let [fetch-project (match-git-host-project! host-info
                                                   (str id ": " base-remote " fetch URL")
                                                   fetch-url)]
        (check! (= (str/lower-case fetch-project) (str/lower-case push-project))
                (str id ": " base-remote " fetch project (" fetch-project
                     ") and origin push project (" push-project
                     ") differ; open-mr requires same-project remotes"))))
    {:repo push-project
     :target target
     :draft? (boolean mr-draft?)
     :reviewers (vec reviewers)
     :assignees (vec assignees)}))

(defn- host-adapter!
  "Build the configured git-host adapter for ws, failing if not configured."
  [ws]
  (let [hcfg (get-in ws [:config :git-host])]
    (parse-git-host-config! hcfg)
    (or (githost/adapter hcfg)
        (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))))

(defn extract-mr-text
  "Extract MR {:title :text} from commits in base-sha..sha in chronological order.
  - 1 commit: title is commit subject (falling back to stripped item title if blank);
    text is commit body (nil if blank).
  - Multiple commits: title is first commit subject (falling back to stripped item title if
    blank); text formats commit subjects and bodies in chronological order."
  [repo base-sha sha item-title]
  (let [raw (run-git repo nil nil "log" "--reverse" "-z" "--format=%s%n%b"
                     (str base-sha ".." sha))
        records (nul-split raw)
        commits (mapv (fn [rec]
                        (let [[subj body] (str/split rec #"\r?\n" 2)]
                          {:subject (str/trim (or subj ""))
                           :body (str/trim (or body ""))}))
                      records)
        stripped (str/trim (strip-title-tags (or item-title "")))
        fallback (if (seq stripped) stripped (str/trim (or item-title "")))]
    (check! (seq commits) "no commits found between base and HEAD for MR content")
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

(defn- runner-mr-check-gates
  "Custom check-gates callback for runner-owned MR creation via :approval basis.
  Rechecks live workspace :gates (:open-mr must be in :grantable and :approval, and not
  in :forbidden) and live item state (:in-progress claimed by `by`). Never relies on
  open-mr appearing in Granted: on the item."
  [by]
  (fn [w current]
    (let [{:keys [approval forbidden grantable]} (gates/effective (get-in w [:config :gates]))
          approval-ids (set (map :id approval))
          forbidden-ids (set (map :id forbidden))
          grantable-ids (set grantable)
          forbidden? (contains? forbidden-ids :open-mr)
          ok? (and (not forbidden?)
                   (contains? grantable-ids :open-mr)
                   (contains? approval-ids :open-mr)
                   (some? current)
                   (= :in-progress (:state current))
                   (= by (:claimed-by current)))]
      [{:gate :open-mr
        :basis (when ok? :approval)
        :granted ok?
        :forbidden forbidden?}])))

(defn- mr-linked-on-item?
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

(defn- resolve-own-branches!
  "Resolve, deduplicate and validate branch names for every :own-branch item in order.
  - Explicit Branch: names are validated with git check-ref-format --branch and rejected on
    duplicate within any shared Git metadata identity (--git-common-dir) or shared publication
    identity destination (canonical :git-host project when :open-mr is granted, else normalized
    push URL when :push is granted).
  - Generated branch names are truncated to 60 chars (reserving room for -2, -3, ... suffixes
    before truncation), deduplicated across shared Git metadata and publication identities
    (also avoiding explicit Branch: names in the same groups), and validated.
  - Verifies locally (refs/heads/<branch>) that no planned branch already exists."
  [ws order raw-items items branch-prefix host-kind]
  (let [own-ids (vec (filter #(= :own-branch (:mode (get items %))) order))
        prefix-min-len (if (seq branch-prefix) (count (trim-branch-end branch-prefix)) 0)
        ;; Compute Git metadata identity (always) and publication identity (when :push/:open-mr).
        identities
        (into {}
              (map (fn [id]
                     (let [{:keys [repo grants mr-config]} (get items id)
                           git-key [:git-common (git-common-dir repo)]
                           pub-url-key (when (or (contains? grants :push)
                                                 (contains? grants :open-mr))
                                         [:pub (normalize-push-url repo (single-push-url! repo))])
                           pub-mr-key (when (contains? grants :open-mr)
                                        [:pub-mr host-kind (str/lower-case (:repo mr-config))])]
                       [id (cond-> [git-key]
                             pub-url-key (conj pub-url-key)
                             pub-mr-key (conj pub-mr-key))])))
              own-ids)
        ;; Pass 1: validate and reserve explicit Branch: names across their identity keys.
        [explicit-branches used-by-key]
        (reduce (fn [[chosen used] id]
                  (if-let [explicit (:branch (get raw-items id))]
                    (let [repo (get-in items [id :repo])
                          keys-for-id (get identities id)]
                      (check! (valid-branch-name? repo explicit)
                              (str id ": invalid Branch name: " explicit))
                      (doseq [k keys-for-id]
                        (when-let [other (get-in used [k explicit])]
                          (u/fail! u/exit-error
                                   (str "duplicate Branch name " explicit
                                        " on items " other " and " id
                                        " sharing a repository or push destination"))))
                      [(assoc chosen id explicit)
                       (reduce (fn [u k] (assoc-in u [k explicit] id)) used keys-for-id)])
                    [chosen used]))
                [{} {}]
                own-ids)
        taken? (fn [used keys-for-id cand]
                 (boolean (some #(contains? (get used %) cand) keys-for-id)))
        ;; Pass 2: derive, truncate, deduplicate and validate generated branch names.
        [all-branches _]
        (reduce (fn [[chosen used] id]
                  (if (contains? chosen id)
                    [chosen used]
                    (let [raw-it (get raw-items id)
                          repo (get-in items [id :repo])
                          keys-for-id (get identities id)
                          raw (derive-own-branch-raw! ws branch-prefix raw-it)
                          cand0 (truncate-branch raw max-generated-branch-len)
                          _ (check! (and (seq cand0) (> (count cand0) prefix-min-len))
                                    (str "cannot derive branch name for " id
                                         " with --branch-prefix " branch-prefix
                                         "; set an explicit Branch: field on " id))
                          final (if-not (taken? used keys-for-id cand0)
                                  cand0
                                  (loop [n 2]
                                    (let [suffix (str "-" n)
                                          limit (- max-generated-branch-len (count suffix))
                                          head (when (pos? limit) (truncate-branch raw limit))]
                                      (check! (and (seq head) (> (count head) prefix-min-len))
                                              (str "cannot derive unique branch name for " id
                                                   "; set an explicit Branch: field on " id))
                                      (let [cand (str head suffix)]
                                        (if-not (taken? used keys-for-id cand)
                                          cand
                                          (recur (inc n)))))))]
                      (check! (valid-branch-name? repo final)
                              (str id ": derived invalid branch name: " final
                                   "; set an explicit Branch: field on " id))
                      [(assoc chosen id final)
                       (reduce (fn [u k] (assoc-in u [k final] id)) used keys-for-id)])))
                [explicit-branches used-by-key]
                own-ids)]
    ;; Pass 3: verify no planned branch already exists locally in its Git metadata store.
    (doseq [id own-ids
            :let [repo (get-in items [id :repo])
                  b (get all-branches id)]]
      (check! (not (local-branch-exists? repo b))
              (str id ": local branch already exists: " b " in " repo)))
    all-branches))

(defn- resolve-item-target!
  "Run the 4-layer directory-independent checkout & mode resolution for one item:
  1. CLI override (--no-repo or --checkout IDS=REPO|none)
  2. Built-in Checkout: item field
  3. Unique repo resource fallback in Resources: ∩ config/repo-dirs
  4. Invoking cwd fallback (only when --branch or --branch-per-item is given; never silently assumes :no-repo)
  Returns {:mode (:repo | :no-repo) :checkout name-or-nil :repo canonical-path-or-nil
           :warning string-or-nil}."
  [ws repos it {:keys [no-repo? override has-branch-strategy? cwd-repo-delay]}]
  (let [id (:id it)
        resources (config/check-resources! ws (:resources it))
        item-checkout (:checkout it)]
    (cond
      ;; Layer 1: --no-repo or --checkout ID=none
      (or no-repo? (= "none" override))
      {:mode :no-repo :checkout nil :repo nil :warning nil}

      ;; Layer 1: --checkout ID=REPO
      override
      (let [repo-path (git-toplevel! (get repos override) (str "checkout " override))
            ;; Legacy warning: item had no Checkout: field and still lists another repo in Resources:.
            legacy-repos (when (nil? item-checkout)
                           (vec (distinct (filter #(and (contains? repos %) (not= % override))
                                                  resources))))
            warning (when (seq legacy-repos)
                      (str "warning: " id " overrides checkout to " override ", but "
                           (str/join ", " legacy-repos)
                           " is in Resources and stays locked; move it to Checkout: if it should be substituted"))]
        {:mode :repo :checkout override :repo repo-path :warning warning})

      ;; Layer 2: Built-in Checkout: field
      (some? item-checkout)
      (let [co (config/check-checkout! ws item-checkout)]
        (if (= "none" co)
          {:mode :no-repo :checkout nil :repo nil :warning nil}
          {:mode :repo :checkout co
           :repo (git-toplevel! (get repos co) (str "checkout " co))
           :warning nil}))

      ;; Layer 3: Unique repo resource in Resources: ∩ config/repo-dirs
      :else
      (let [repo-res (vec (distinct (filter #(contains? repos %) resources)))]
        (cond
          (= 1 (count repo-res))
          (let [rname (first repo-res)]
            {:mode :repo :checkout rname
             :repo (git-toplevel! (get repos rname) (str "checkout " rname))
             :warning nil})

          (> (count repo-res) 1)
          (u/fail! u/exit-error
                   (str id " lists multiple repo resources (" (str/join ", " repo-res)
                        "); set Checkout: or pass --checkout " id "=REPO (or " id "=none)"))

          ;; Layer 4: Invoking checkout (cwd) fallback when --branch or --branch-per-item is given.
          ;; Never silently assume :no-repo when Resources is none.
          has-branch-strategy?
          (let [repo-path @cwd-repo-delay
                co (matching-repo-name repos repo-path)]
            {:mode :repo :checkout co :repo repo-path :warning nil})

          :else
          {:mode :repo-unassigned :checkout nil :repo nil :warning nil})))))

(defn- initial-item-facts
  "Construct the initial persistent fact map for one selected item."
  [ws it {:keys [mode checkout repo branch base grants mr-config worktrees?]}]
  (let [facts (cond-> {:id (:id it)
                       :mode mode
                       :checkout checkout
                       :repo repo
                       :worktree nil
                       :branch (when (not= :no-repo mode) branch)
                       :base (when (= :own-branch mode) base)
                       :grants grants
                       :title (:title it)
                       :execution {:stage :pending
                                   :by nil
                                   :worker-proc nil
                                   :worker-exited? nil
                                   :writes-log-offset nil
                                   :base-sha nil
                                   :before-sha nil
                                   :ready nil}
                       :publication {:stage :pending
                                     :pushed-sha nil}
                       :completion {:stage :pending
                                    :target-state nil}
                       :history []}
                mr-config (assoc :mr-config mr-config))]
    (assoc facts :locks (derive-effective-locks! ws (assoc facts :worktrees? worktrees?) (:resources it)))))

(defn- plan [{:keys [opts] :as ctx}]
  (let [ws (cmd/ws! ctx)
        agent (cmd/arg! ctx 0 "AGENT")
        effort (:reasoning opts)
        no-mr? (boolean (:no-mr opts))
        no-repo? (boolean (:no-repo opts))
        parallel (if (contains? opts :parallel) (:parallel opts) 1)
        branch (when (contains? opts :branch) (cmd/opt! ctx :branch))
        branch-per-item? (boolean (:branch-per-item opts))
        worktrees? (boolean (:worktrees opts))
        has-worktree-dir? (contains? opts :worktree-dir)
        has-prefix-opt? (contains? opts :branch-prefix)
        has-base-opt? (contains? opts :base)
        has-target-opt? (contains? opts :target)
        mr-draft? (boolean (:mr-draft opts))
        has-reviewer-opt? (contains? opts :reviewer)
        has-assignee-opt? (contains? opts :assignee)
        has-any-mr-opt? (or has-target-opt? mr-draft? has-reviewer-opt? has-assignee-opt?)]
    (check! (and (integer? parallel) (<= 1 parallel 20))
            "--parallel must be an integer from 1 to 20")
    (worker/validate! {:agent agent :reasoning effort})
    (when no-repo?
      (check! (not (or branch branch-per-item? worktrees? has-worktree-dir?
                       has-prefix-opt? has-base-opt? has-any-mr-opt?))
              "cannot combine --no-repo with Git branch, MR or worktree flags"))
    (check! (not (and branch branch-per-item?))
            "cannot combine --branch and --branch-per-item")
    (when worktrees?
      (check! branch-per-item? "--worktrees requires --branch-per-item"))
    (when has-worktree-dir?
      (check! worktrees? "--worktree-dir requires --worktrees"))
    (when has-prefix-opt?
      (check! branch-per-item? "--branch-prefix requires --branch-per-item"))
    (when has-base-opt?
      (check! branch-per-item? "--base requires --branch-per-item"))
    (when has-target-opt?
      (check! branch-per-item? "--target requires --branch-per-item"))
    (when mr-draft?
      (check! branch-per-item? "--mr-draft requires --branch-per-item"))
    (when has-reviewer-opt?
      (check! branch-per-item? "--reviewer requires --branch-per-item"))
    (when has-assignee-opt?
      (check! branch-per-item? "--assignee requires --branch-per-item"))
    (let [worktree-dir (when worktrees?
                         (let [resolved (if has-worktree-dir?
                                          (let [raw (cmd/opt! ctx :worktree-dir)]
                                            (check! (not (re-find #"[\r\n]" raw))
                                                    "--worktree-dir must be a single line")
                                            (fsx/resolve-path (or config/*cwd* (fs/cwd)) raw))
                                          (fs/path (config/state-dir) "worktrees"))]
                           (check! (or (not (fs/exists? resolved)) (fs/directory? resolved))
                                   (str "--worktree-dir is not a directory: " resolved))
                           (canonicalize-existing-prefix resolved)))
          branch-prefix (when has-prefix-opt? (cmd/opt! ctx :branch-prefix))
          base-opt (when has-base-opt? (cmd/opt! ctx :base))
          target-opt (when has-target-opt? (cmd/opt! ctx :target))
          raw-reviewers (when has-reviewer-opt?
                          (let [xs (u/split-lists (:reviewer opts))]
                            (check! (seq xs) "--reviewer needs at least one username")
                            xs))
          raw-assignees (when has-assignee-opt?
                          (let [xs (u/split-lists (:assignee opts))]
                            (check! (seq xs) "--assignee needs at least one username")
                            xs))]
      (when branch-prefix
        (check! (valid-branch-name? (:root ws) (str branch-prefix "sample"))
                (str "invalid --branch-prefix: " branch-prefix)))
      (when target-opt
        (check! (and (not (re-find #"[\r\n]" target-opt))
                     (valid-branch-name? (:root ws) target-opt))
                (str "invalid --target branch: " target-opt)))
      (let [order (select-items ctx)
            checkout-overrides (resolve-checkout-overrides! ws order (:checkout opts))
            _ (when (and no-repo? (some #(not= "none" %) (vals checkout-overrides)))
                (u/fail! u/exit-error "cannot combine --no-repo with --checkout targeting a repo"))
            repos (config/repo-dirs ws)
            cwd-repo-delay (delay (git-toplevel! (str (or config/*cwd* (fs/cwd))) "working directory"))
            raw-items (into {} (map (fn [id] [id (files/get-item! ws id)])) order)
            resolved (into {}
                           (map (fn [id]
                                  [id (resolve-item-target! ws repos (get raw-items id)
                                                            {:no-repo? no-repo?
                                                             :override (get checkout-overrides id)
                                                             :has-branch-strategy? (boolean (or branch branch-per-item?))
                                                             :cwd-repo-delay cwd-repo-delay})]))
                           order)
            ;; Refuse item-level Branch: or Base: fields on :no-repo items, with --branch,
            ;; or when --branch-per-item is omitted (no implicit mode activation).
            _ (doseq [id order
                      :let [it (get raw-items id)
                            mode (:mode (get resolved id))]]
                (when (or (:branch it) (:base it))
                  (let [field (if (:branch it) "Branch" "Base")]
                    (cond
                      (= :no-repo mode)
                      (u/fail! u/exit-error (str id " is repo-free and cannot set " field))

                      (not branch-per-item?)
                      (u/fail! u/exit-error
                               (str id " sets " field " which requires --branch-per-item"
                                    (when branch (str " (cannot be used with --branch " branch ")"))))))))
            ;; Explicit branch strategy validation: omitting both --branch and --branch-per-item
            ;; is valid ONLY when every selected item resolves to :no-repo.
            repo-ids (vec (filter #(not= :no-repo (:mode (get resolved %))) order))
            _ (when (and (nil? branch) (not branch-per-item?) (seq repo-ids))
                (u/fail! u/exit-error
                         (str "repository items (" (str/join ", " repo-ids)
                              ") require --branch NAME or --branch-per-item (or pass --no-repo / --checkout ID=none / set Checkout: none for repo-free execution)")))
            strategy (cond
                       branch-per-item? :own-branch
                       branch :shared-branch
                       :else :no-repo)
            resolved-grants (resolve-grants! ws order (:grant opts))
            ;; Validate every item's grants and mode compatibility before checking :git-host
            ;; or MR flags so mode/grant errors report directly even without :git-host configured.
            _ (doseq [id order
                      :let [{:keys [mode]} (get resolved id)
                            final-mode (cond
                                         (= :no-repo mode) :no-repo
                                         branch-per-item? :own-branch
                                         :else :shared-branch)]]
                (check-item-grants! ws {:id id :mode final-mode :grants (get resolved-grants id)} no-mr?))
            any-open-mr? (boolean (some #(contains? % :open-mr) (vals resolved-grants)))
            _ (when (and has-any-mr-opt? (not any-open-mr?))
                (u/fail! u/exit-error
                         "--target, --mr-draft, --reviewer and --assignee require open-mr in --grant"))
            host-info (when any-open-mr?
                        (parse-git-host-config! (get-in ws [:config :git-host])))
            ;; Validate reviewer and assignee syntax strictly offline in draft and start.
            reviewers (if (seq raw-reviewers)
                        (mr-write/validate-usernames! (:kind host-info) :reviewer raw-reviewers)
                        [])
            assignees (if (seq raw-assignees)
                        (mr-write/validate-usernames! (:kind host-info) :assignee raw-assignees)
                        [])
            mr-opts {:target-opt target-opt :mr-draft? mr-draft?
                     :reviewers reviewers :assignees assignees}
            ;; Resolve and offline-validate base refs for :own-branch items.
            ;; Pin checkout-relative refs (HEAD, HEAD~1, @, etc.) to their concrete commit SHA
            ;; upfront before any in-place branch switch moves HEAD.
            own-bases (into {}
                            (keep (fn [id]
                                    (let [{:keys [mode repo]} (get resolved id)]
                                      (when (and branch-per-item? (not= :no-repo mode))
                                        (let [b (or base-opt
                                                    (:base (get raw-items id))
                                                    (resolve-default-base! id repo))]
                                          (validate-base-offline! id repo b)
                                          [id (pin-checkout-relative-base repo b)])))))
                            order)
            pre-items (into {}
                            (map (fn [id]
                                   (let [it (get raw-items id)
                                         {:keys [mode checkout repo]} (get resolved id)
                                         final-mode (cond
                                                      (= :no-repo mode) :no-repo
                                                      branch-per-item? :own-branch
                                                      :else :shared-branch)
                                         grants (get resolved-grants id)
                                         base (get own-bases id)
                                         mr-cfg (when (contains? grants :open-mr)
                                                  (resolve-mr-config! host-info id repo base mr-opts))
                                         facts (initial-item-facts ws it {:mode final-mode
                                                                          :checkout checkout
                                                                          :repo repo
                                                                          :branch (when (= :shared-branch final-mode) branch)
                                                                          :base base
                                                                          :grants grants
                                                                          :mr-config mr-cfg
                                                                          :worktrees? worktrees?})]
                                     [id facts])))
                            order)
            own-branches (if branch-per-item?
                           (resolve-own-branches! ws order raw-items pre-items branch-prefix (:kind host-info))
                           {})
            items (reduce-kv (fn [acc id b]
                               (assoc-in acc [id :branch] b))
                             pre-items
                             own-branches)
            ;; Build one :shared-branches cursor per distinct canonical checkout in batch order.
            raw-branches (reduce (fn [acc id]
                                   (let [{:keys [mode repo]} (get items id)]
                                     (if (= :shared-branch mode)
                                       (update acc repo
                                               (fn [cur]
                                                 (if cur
                                                   (update cur :order conj id)
                                                   {:repo repo
                                                    :branch branch
                                                    :push? false
                                                    :order [id]
                                                    :head nil
                                                    :upstream nil})))
                                       acc)))
                                 (array-map) order)
            ;; Verify every distinct checkout in :shared-branch mode is on the required branch.
            _ (doseq [[repo {:keys [branch]}] raw-branches]
                (check! (= branch (git repo "branch" "--show-current"))
                        (str "expected checked-out branch " branch " in " repo)))
            push-by-branch (check-shared-branch-push-policy! items raw-branches)
            shared-branches (into {}
                                  (map (fn [[k cursor]]
                                         [k (assoc cursor :push? (get push-by-branch k false))]))
                                  raw-branches)
            _ (check-shared-branch-push-collisions! shared-branches)
            worktree-warnings
            (when worktrees?
              (vec (keep (fn [id]
                           (let [raw-it (get raw-items id)
                                 {:keys [mode checkout]} (get items id)]
                             (when (and (= :own-branch mode)
                                        (nil? (:checkout raw-it))
                                        checkout
                                        (contains? (set (:resources raw-it)) checkout))
                               (str "warning: " id " uses --worktrees, but " checkout
                                    " is in Resources and stays locked, preventing parallel worktrees; move it to Checkout: " checkout))))
                         order)))
            warnings (vec (concat (keep #(:warning (get resolved %)) order)
                                  worktree-warnings))]
        (cond-> {:workspace (str (:root ws))
                 :agent agent
                 :reasoning effort
                 :strategy strategy
                 :parallel parallel
                 :worktrees worktrees?
                 :worktree-dir worktree-dir
                 :mr any-open-mr?
                 :no-mr no-mr?
                 :order order
                 :items items
                 :shared-branches shared-branches
                 :warnings warnings}
          branch-prefix (assoc :branch-prefix branch-prefix)
          any-open-mr? (assoc :mr-options (cond-> {:draft? mr-draft?}
                                            target-opt (assoc :target target-opt)
                                            (seq reviewers) (assoc :reviewers reviewers)
                                            (seq assignees) (assoc :assignees assignees))))))))

(defn- mode-checkout-col [{:keys [mode checkout]}]
  (if checkout
    (str (name mode) "/" checkout)
    (name mode)))

(defn- grants-col [grants]
  (if (seq grants)
    (str/join "," (sort (map name grants)))
    "none"))

(defn- mr-col [{:keys [mr-config]}]
  (if mr-config
    (str (if (:draft? mr-config) "draft" "yes") "->" (:target mr-config))
    "no"))

(defn- draft-mr-header [{:keys [mr mr-options]}]
  (if-not mr
    "no MR"
    (let [{:keys [draft? target reviewers assignees]} mr-options]
      (str/join " "
                (keep identity
                      [(if draft? "MR(draft)" "MR")
                       (when target (str "target=" target))
                       (when (seq reviewers) (str "reviewers=" (str/join "," reviewers)))
                       (when (seq assignees) (str "assignees=" (str/join "," assignees)))])))))

(defn draft
  "Validate and display the planned run without claiming, launching or pushing."
  [ctx]
  (let [ws (cmd/ws! ctx)
        done-at (live-done-at ws)
        {:keys [agent strategy parallel worktrees worktree-dir reasoning order items shared-branches warnings] :as planned} (plan ctx)
        _ (doseq [w warnings] (u/warn! w))
        _ (warn-done-at-policy! ws planned)
        header (str agent "  " (name strategy)
                    (when worktrees (str "  worktrees=" worktree-dir))
                    "  parallel=" parallel
                    "  " (draft-mr-header planned) "  " (or reasoning "default") "  " (count order) " items")
        cols "ITEM  MODE/CHECKOUT  LOCKS  GRANTS  BRANCH  BASE  MR  END-STATE  TITLE"
        rows (for [id order
                   :let [{:keys [locks grants branch base title] :as it} (get items id)
                         end-state (target-completion-state done-at it)]]
               (str/join "  " [id
                               (mode-checkout-col it)
                               (if (seq locks) (str/join "," locks) "-")
                               (grants-col grants)
                               (or branch "-")
                               (or base "-")
                               (mr-col it)
                               (name end-state)
                               title]))]
    {:data (-> planned
               (dissoc :warnings)
               (assoc :items (into {} (map (fn [[id it]]
                                             [id (cond-> (-> it
                                                             (select-keys [:id :mode :checkout :repo :worktree
                                                                           :branch :base :grants :locks :title])
                                                             (update :grants #(vec (sort (map name %))))
                                                             (assoc :mr (boolean (:mr-config it))
                                                                    :end-state (target-completion-state done-at it)))
                                                   (:mr-config it) (assoc :mr-config (:mr-config it)))])
                                           items))
                      :shared-branches shared-branches))
     :text (str/join "\n" (concat [header cols] rows))}))

;; ------------------------------------------------------------- checkpoint storage & normalization

(defn- folder [] (fs/path (config/state-dir) "runs"))
(defn- path [id suffix] (fs/path (folder) (str id suffix)))

(defn- scratch-dir
  "Private per-attempt scratch directory for a :no-repo item."
  [run-id item-id]
  (fs/path (folder) run-id "work" item-id))

(defn- reset-scratch-dir!
  "Clean and recreate a :no-repo item's private scratch directory fresh before a worker starts."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (when (fs/exists? d)
      (fs/delete-tree d))
    (fsx/ensure-dir! d)
    (str d)))

(defn- cleanup-scratch-dir!
  "Idempotently remove a :no-repo item's private scratch directory on completion or skip."
  [run-id item-id]
  (let [d (scratch-dir run-id item-id)]
    (when (fs/exists? d)
      (fs/delete-tree d))))

(defn- remove-empty-run-scratch-dir!
  "Remove empty <runs>/<run-id>/work and <runs>/<run-id> folders once no workers are active."
  [run-id]
  (when run-id
    (let [run-dir (fs/path (folder) run-id)
          work-dir (fs/path run-dir "work")]
      (when (and (fs/directory? work-dir) (empty? (fs/list-dir work-dir)))
        (try (fs/delete-if-exists work-dir) (catch Exception _ nil)))
      (when (and (fs/directory? run-dir) (empty? (fs/list-dir run-dir)))
        (try (fs/delete-if-exists run-dir) (catch Exception _ nil))))))

(defn- save! [run]
  (let [run (assoc run :updated (u/epoch-ms))]
    (fsx/atomic-write! (path (:id run) ".edn") (pr-str run))
    run))

(defn- normalize-legacy-run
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
             :updated created
             :items items-map
             :shared-branches (if repo
                                {repo {:repo repo :branch branch :push? (boolean push)
                                       :order order :head head :upstream upstream}}
                                {})}
      (:failure batch) (assoc :failure (:failure batch))
      branch (assoc :legacy-branch branch))))

(defn- normalize-run
  "Ensure a loaded checkpoint uses the v2 fact-based structure."
  [batch]
  (if (vector? (:items batch))
    (normalize-legacy-run batch)
    batch))

(defn- load-run [ctx]
  (let [id (cmd/arg! ctx 0 "RUN")]
    (check! (re-matches #"[a-f0-9-]{36}" id) "invalid run id")
    (let [raw (config/read-edn-file (path id ".edn"))]
      (check! (and (= id (:id raw)) (= (str (:root (cmd/ws! ctx))) (:workspace raw)))
              (str "unknown run in this workspace: " id))
      (normalize-run raw))))

(defn- visible-status [run]
  (if (and (= :running (:status run)) (not (u/pid-alive? (:pid run))))
    :interrupted
    (:status run)))

;; ------------------------------------------------------------- history, reporting & runs listing

(defn- update-item-attempt
  "Merge fields into the latest running attempt in item id's :history."
  [run id fields]
  (let [attempts (get-in run [:items id :history])]
    (if (= :running (:outcome (peek attempts)))
      (assoc-in run [:items id :history] (conj (pop attempts) (merge (peek attempts) fields)))
      run)))

(defn- append-item-attempt [run id entry]
  (update-in run [:items id :history] (fnil conj []) entry))

(defn- interrupt-running-attempts
  "Mark any dangling :running attempts in memory as :interrupted."
  [run]
  (reduce (fn [r id] (update-item-attempt r id {:outcome :interrupted}))
          run (:order run)))

(defn- attempt-rows [item-facts]
  (let [{:keys [id checkout branch worktree publication history]} item-facts
        mr-ref (get-in publication [:mr :ref])
        attempts (seq history)
        known? (:started (first attempts))]
    (map-indexed
     (fn [n {:keys [by session started ended outcome sha verification failure]}]
       {:item id
        :checkout checkout
        :branch branch
        :worktree worktree
        :mr mr-ref
        :retry (when known? n)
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

(defn- sanitize-item-for-report
  "Strip :history (reported separately in :attempts) and free-form worker :ready :summary
  and :publication :mr :fields so private prose never leaks into report or runs JSON."
  [item-facts]
  (cond-> (dissoc item-facts :history)
    (some? (get-in item-facts [:execution :ready]))
    (update-in [:execution :ready] dissoc :summary)

    (some? (get-in item-facts [:publication :mr]))
    (update-in [:publication :mr] dissoc :fields)))

(defn report
  "Read one workspace checkpoint without consulting Git, items or worker logs."
  [ctx]
  (let [run (load-run ctx)
        status (visible-status run)
        run (if (= :interrupted status) (interrupt-running-attempts run) run)
        has-worktrees? (boolean (some :worktree (vals (:items run))))
        rows (vec (mapcat #(attempt-rows (get-in run [:items %])) (:order run)))
        header (if has-worktrees?
                 "ITEM  CHECKOUT  BRANCH  WORKTREE  MR  RETRY  OUTCOME  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE"
                 "ITEM  CHECKOUT  BRANCH  MR  RETRY  OUTCOME  BY  SESSION  START  END  SHA  VERIFICATION  FAILURE")
        lines (for [{:keys [item checkout branch worktree mr retry by session started ended outcome sha verification failure]} rows]
                (let [cols (if has-worktrees?
                             [item checkout branch worktree mr retry (name outcome) by session
                              (timestamp started) (timestamp ended) sha verification failure]
                             [item checkout branch mr retry (name outcome) by session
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
            :attempts rows}
     :text (str/join "\n" (concat [(str (:id run) "  " (:agent run) "  " (name status))
                                   header]
                                  lines))}))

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

(defn- item-counts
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
                          (not (run-finished-stages comp-stage))
                          (or (#{:failed :interrupted} last-outcome)
                              (and (= :interrupted vis) (= :running last-outcome)))) :failed
                     (run-finished-stages comp-stage) :finished
                     :else :waiting)))
        freqs (frequencies (map bucket order))]
    {:finished (get freqs :finished 0)
     :total total
     :active (get freqs :active 0)
     :waiting (get freqs :waiting 0)
     :failed (get freqs :failed 0)}))

(defn- describe-run [run]
  (let [status (visible-status run)
        {:keys [finished total active waiting failed]} (item-counts run)
        target (target-summary run)]
    (str (:id run) "  " (name status) "  " finished "/" total "  " target "  "
         active "/" waiting "/" failed
         (when (:failure run) (str "  " (:failure run))))))

(defn- run-summary [run]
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
                    (map normalize-run)
                    (sort-by #(or (:started %) (:updated %) 0))
                    vec)]
    {:text (str/join "\n" (map describe-run loaded))
     :data (mapv run-summary loaded)}))

(defn stop
  "Request a pause via a separate .stop file so it never races checkpoint writes."
  [ctx]
  (let [run (load-run ctx)
        id (:id run)]
    (check! (= :running (visible-status run)) "run is not active")
    (fsx/create-exclusive! (path id ".stop") "")
    {:text (str id "  pause requested") :data {:id id :stop true}}))

;; ------------------------------------------------------------- worker prompt & verification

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

(defn- side-effect-retry-prompt
  "Build the non-sensitive Class 2 audit summary and/or Class 3 external-gate warning for a
  replacement worker started via --retry-item ID."
  [{:keys [grants]} {:keys [side-effect-retry? audit-entries]}]
  (when side-effect-retry?
    (let [c2 (class-2-worker-grants grants)
          c3 (class-3-worker-grants grants)
          c2-str (str/join ", " (sort (map name c2)))
          c3-str (str/join ", " (sort (map name c3)))
          c2-text (when (seq c2)
                    (if (seq audit-entries)
                      (str "An earlier worker on this item stopped after running with remote-write grants ("
                           c2-str "). Audited writes recorded in writes.log (metadata only):\n"
                           (str/join "\n" (format-audit-summary-lines audit-entries))
                           "\nReconcile live state on the server before taking any further remote write actions "
                           "so you do not duplicate writes.\n")
                      (str "An earlier worker on this item stopped after running with remote-write grants ("
                           c2-str "). No audit entries were recorded in writes.log, but the worker may have "
                           "crashed before flushing the log. Check live state on the server before repeating "
                           "any remote write actions.\n")))
          c3-text (when (seq c3)
                    (str "An earlier worker on this item stopped after starting with external grants ("
                         c3-str "). Verify current external state before repeating any non-idempotent action.\n"))]
      (str c2-text c3-text))))

(defn- worker-grants-prompt
  "Describe only this item's worker-authorized gates and enforce runner-owned boundaries."
  [{:keys [id mode grants]}]
  (let [wgrants (worker-grants grants)
        c2 (class-2-worker-grants grants)
        c3 (class-3-worker-grants grants)
        extra (disj wgrants :commit)
        c2-str (str/join ", " (sort (map name c2)))
        c3-str (str/join ", " (sort (map name c3)))]
    (if (= :no-repo mode)
      (str (if (seq wgrants)
             (str "Authorized worker gates for this item: "
                  (str/join ", " (sort (map name wgrants))) ". ")
             "No write gates are authorized for you on this item. ")
           (when (seq c2)
             (str "For Taskdock-mediated writes (" c2-str "), always pass --item " id ". "))
           (when (seq c3)
             (str "Authorized external gates: " c3-str ". "))
           "The runner owns Taskdock item lifecycle (claim, grant, done, block, release). "
           "Do not change Taskdock item state. ")
      (str "The runner owns the claim, locks, grants, push, open-mr and Taskdock item lifecycle "
           "(claim, grant, done, block, release). Do not push, open or edit MRs, or change Taskdock item state. "
           (if (seq extra)
             (str "Authorized worker gates for this item: local commit, "
                  (str/join ", " (sort (map name extra))) ". ")
             "Only local scoped commits are authorized for you. No other remote writes. ")
           (when (seq c2)
             (str "For Taskdock-mediated writes (" c2-str "), always pass --item " id ". "))
           (when (seq c3)
             (str "Authorized external gates: " c3-str ". "))))))

(defn- prompt
  [{:keys [workspace]} {:keys [mode branch] :as item-facts} {:keys [by]}
   cursor-head it current-head found retry-ctx]
  (let [id (:id it)
        work-dir (item-work-dir item-facts)]
    (str "Handle only " id " as " by ". Read " (fs/path workspace "AGENTS.md")
         " and RULES.md if present"
         (when (not= :no-repo mode) ", plus the repository instructions")
         ".\n"
         (if (= :no-repo mode)
           (str "The user chose unattended repo-free execution in an isolated scratch directory (not a Git checkout). No questions. "
                (worker-grants-prompt item-facts)
                "Finish or stop all background work before you reply, and make the READY or BLOCKED line your last message. "
                "On success reply on one line READY [tests=passed] <summary and verification> "
                "(or READY <summary>, or [tests=not-run] if you skipped tests). "
                "If any test failed reply BLOCKED tests failed. "
                "If blocked reply BLOCKED <reason>. Choose one exact reason: "
                (str/join ", " blockers) ". Never include credentials.\n")
           (str "The user chose unattended execution on " branch ". No questions, branch changes, PRs or MRs. "
                (worker-grants-prompt item-facts)
                "Do not include taskdock item IDs in commit messages or MR text. "
                (when (contains? (:grants item-facts) :open-mr)
                  "Make one clean commit whose subject and body will be used as the merge request title and description. ")
                "Verify existing behavior, implement, test, review the public diff and commit. No amend or empty commits. "
                ;; The clean-tree check does not see these files, so a stray `git add -A` would commit and
                ;; push the item's state without any warning.
                "Stage the files you commit by name, never with git add -A, git add . or git commit -a. "
                "Leave Taskdock's own files out of your commits, even if git status lists them: "
                (str/join ", " (map pr-str (own-paths {:repo work-dir :workspace workspace}))) ". "
                "Finish or stop all background work before you reply, and make the READY or BLOCKED line your last message. "
                "On success reply on one line READY <full HEAD SHA> [tests=passed] <summary and verification>. "
                "Use [tests=not-run] instead if you skipped the tests. If any test failed reply BLOCKED tests failed. "
                "If blocked reply BLOCKED <reason>. Choose one exact reason: "
                (str/join ", " blockers) ". Never include credentials.\n"))
         (when (and cursor-head (not= cursor-head current-head))
           (str "Review every commit and diff in " cursor-head ".." current-head " against this item. "
                "Reply BLOCKED if any change is unrelated or you cannot verify it. "
                "Complete only missing work. If already complete, test and report READY at the existing HEAD.\n"))
         (side-effect-retry-prompt item-facts retry-ctx)
         (when (seq found) (recovery-prompt id found))
         (item/render (:doc it)))))

(defn- check-result! [ready it]
  (check! (= (:work-digest ready) (work-digest it))
          (str (:id it) " changed since verification. Inspect the item and commits before resuming.")))

(defn- check-owner! [ws {:keys [id grants locks execution] :as item-facts}]
  (let [by (:by execution)
        it (files/get-item! ws id)
        held (into #{} (keep #(when (= by (:holder %)) (:name %)))
                   (lock/list-locks (:locks-dir ws)))
        expected-locks (if (some? locks)
                         locks
                         (derive-effective-locks! ws item-facts (:resources it)))]
    (check! (and (= :in-progress (:state it)) (= by (:claimed-by it))) (str "lost claim on " id))
    (check! (every? held expected-locks) (str "lost resource lock for " id))
    (check! (= (worker-grants grants) (writes/item-grants it)) (str "unexpected grants on " id))
    it))

(defn- release-item-session!
  "Release every lock held by `by` (including repo locks when skipping an in-progress item)
  and end the session."
  [ctx by]
  (when by
    (cmd/lock-release (assoc ctx :by by :args [] :opts {:all true}))
    (cmd/session-end (assoc ctx :by by :args [] :opts {}))))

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
            (derive-effective-locks! ws (assoc item-facts :worktrees? worktrees?) (:resources live-item))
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
        wgrants (worker-grants grants)
        current (files/get-item! ws id)
        pre-digest (work-digest pre-it)
        cur-digest (work-digest current)
        entries (try
                  (writes/read-audit-since ws (or log-offset 0))
                  (catch clojure.lang.ExceptionInfo e
                    (u/fail! u/exit-manual (ex-message e)
                             {::safe-reason "writes.log verification failed"})))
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
                 {::safe-reason (if create-unconfirmed?
                                  "unconfirmed ticket create in writes.log"
                                  "unconfirmed remote write in writes.log")})))
    (if (= cur-digest pre-digest)
      (do
        ;; Confirm zero confirmed ticket-create entries are unexpectedly missing from Related:.
        (when (seq confirmed-refs)
          (let [expected-doc (reduce (fn [doc ref] (:doc (cmd/add-related doc [ref])))
                                     (:doc current) confirmed-refs)]
            (when (not= cur-digest (work-digest {:doc expected-doc}))
              (u/fail! u/exit-manual
                       (str id ": confirmed ticket create in writes.log ("
                            (str/join ", " confirmed-refs)
                            ") is missing from Related:; inspect before resuming")
                       {::safe-reason "ticket create missing from Related:"}))))
        cur-digest)
      (do
        (when-not (contains? wgrants :ticket-create)
          (u/fail! u/exit-manual
                   (str id " changed during worker run without ticket-create grant; "
                        "inspect the item before resuming")
                   {::safe-reason "item changed during worker run"}))
        (when (empty? confirmed-refs)
          (u/fail! u/exit-manual
                   (str id " changed during worker run without a confirmed ticket-create entry in writes.log; "
                        "inspect the item before resuming")
                   {::safe-reason "item changed without confirmed ticket-create"}))
        (let [expected-doc (reduce (fn [doc ref] (:doc (cmd/add-related doc [ref])))
                                   (:doc pre-it) confirmed-refs)]
          (if (= (work-digest {:doc expected-doc}) cur-digest)
            cur-digest
            (u/fail! u/exit-manual
                     (str id " changed during worker run beyond confirmed ticket-create links ("
                          (str/join ", " confirmed-refs)
                          "); inspect the item before resuming")
                     {::safe-reason "item changed beyond ticket-create links"})))))))

(defn- registered-workspace-name
  "Return the registered workspace name if ws's canonical root is in user-config's registry,
  else nil."
  [ctx ws]
  (let [root (canonicalize-existing-prefix (:root ws))]
    (some (fn [[n p]]
            (when (= root (canonicalize-existing-prefix p)) n))
          (config/registry (:user-config ctx)))))

(defn- stop-worker! [reason recovery]
  (u/fail! u/exit-error reason {::failure (str reason ". " recovery)}))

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

(defn- worker-result [worker-ctx target prompt base-sha before found on-exit!]
  (let [mode (:mode target)
        no-repo? (= :no-repo mode)
        own-branch? (= :own-branch mode)
        answer (try
                 (worker/run worker-ctx prompt)
                 (catch Exception e
                   (stop-worker! (str "worker process failed: "
                                      (or (::worker/failure (ex-data e)) "worker crashed or could not start"))
                                 "Check the worker CLI and its access"))
                 (finally
                   (on-exit!)))
        [_ sha summary] (if no-repo?
                          (when-let [[_ s] (re-matches #"READY (.+)" (or answer ""))]
                            [answer nil (str/trim s)])
                          (re-matches #"READY ([a-f0-9]{40}|[a-f0-9]{64}) (.+)" (or answer "")))
        tests (test-outcome summary)]
    (when-let [[_ reason] (re-matches #"BLOCKED (.+)" (or answer ""))]
      (stop-worker! (str "BLOCKED: " (or (some #{reason} blockers) "other blocker"))
                    "Review the item and resolve the blocker"))
    (when (= :failed tests)
      (stop-worker! "BLOCKED: tests failed" "Review the item and resolve the blocker"))
    (when (= :malformed tests)
      (stop-worker! "malformed worker reply" "Check the READY or BLOCKED reply format"))
    (if no-repo?
      {:sha nil
       :summary summary
       :verification (str "verified"
                          (case tests
                            :passed "; worker: tests passed"
                            :not-run "; worker: tests not run"
                            nil))}
      (do
        (try
          (check! (= sha (head target)) "reported SHA differs from HEAD")
          (when own-branch?
            (check! (descends? (:repo target) base-sha sha) "HEAD does not descend from base"))
          (check! (descends? (:repo target) before sha) "worker rewrote earlier commits")
          (when own-branch?
            (check! (not= sha base-sha) "no new commits over base")
            (check-no-own-paths-committed! target base-sha sha))
          (check-no-own-paths-committed! target before sha)
          (check-recovered! (:repo target) before sha found)
          (catch Exception e
            (stop-worker! (str "verification failed: " (if (u/exit-code e) (ex-message e) "cannot check HEAD"))
                          "Inspect the branch, commits and working tree")))
        ;; Keep free-form prose out of history.
        {:sha sha
         :summary summary
         :verification (str "clean HEAD"
                            (case tests
                              :passed "; worker: tests passed"
                              :not-run "; worker: tests not run"
                              nil))}))))

(defn- found-changes!
  "The uncommitted changes to hand to the next worker. Refuse them unless the user asked to
  recover them and a worker was interrupted on this item."
  [run-id item-facts target recover?]
  (let [id (:id item-facts)
        wt-note (when-let [wt (:worktree item-facts)] (str " in worktree " wt))
        found (vec (changes target))]
    (when (seq found)
      (when-not (and recover? (interrupted? item-facts))
        (warn-paths! "uncommitted changes" (map second found)))
      (check! (interrupted? item-facts)
              (str dirty wt-note (when recover?
                                   (str ". No worker was interrupted on " id ", so there is nothing to recover"))))
      (check! recover?
              (str dirty wt-note ". If all of them belong to " id ", run taskdock agent resume " run-id
                   " --recover-worktree " id)))
    found))

;; ------------------------------------------------------------- execution actions

(defn- swap-save!
  "Persist the next run state atomically inside save-lock and update run-atom only after
  fsx/atomic-write! succeeds so an I/O error never mutates in-memory state."
  [run-atom save-lock f & args]
  (locking save-lock
    (let [saved (save! (apply f @run-atom args))]
      (reset! run-atom saved)
      saved)))

(defn- verify-item-and-record!
  "Run verify-post-worker-item!, persisting :execution :verify-failed on exit-4 failures so
  plain agent resume never silently auto-retries past an unauthorized edit or corrupt log."
  [ws run-atom save-lock id item-facts pre-it log-offset]
  (try
    (verify-post-worker-item! ws item-facts pre-it log-offset)
    (catch clojure.lang.ExceptionInfo e
      (when (= u/exit-manual (u/exit-code e))
        (swap-save! run-atom save-lock
                    assoc-in [:items id :execution :verify-failed]
                    (or (::safe-reason (ex-data e)) (ex-message e))))
      (throw e))))

(defn- work-no-repo! [{:keys [ws] :as ctx} run-atom save-lock id it retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [grants]} item-facts
        _ (when (interrupted? item-facts)
            (u/warn! (str id ": retrying no-repo item in a fresh scratch directory")))
        scratch (reset-scratch-dir! (:id run) id)
        log-offset (writes/audit-offset ws)
        updated (swap-save! run-atom save-lock
                            (fn [r]
                              (-> r
                                  (assoc-in [:items id :execution :stage] :worker-started)
                                  (assoc-in [:items id :execution :worker-exited?] false)
                                  (assoc-in [:items id :execution :worker-proc] nil)
                                  (assoc-in [:items id :execution :writes-log-offset] log-offset)
                                  (update-in [:items id :execution :first-writes-log-offset] #(if (some? %) % log-offset))
                                  (update-in [:items id :execution] dissoc :verify-failed)
                                  (assoc-in [:items id :execution :before-sha] nil)
                                  (assoc-in [:items id :execution :ready] nil)
                                  (assoc-in [:items id :publication] {:stage :pending :pushed-sha nil}))))
        updated-item (get-in updated [:items id])
        record-session! #(swap-save! run-atom save-lock update-item-attempt id {:session %})
        record-start! #(swap-save! run-atom save-lock
                                   assoc-in [:items id :execution :worker-proc] %)
        record-exit! #(swap-save! run-atom save-lock
                                  (fn [r]
                                    (-> r
                                        (assoc-in [:items id :execution :worker-proc] nil)
                                        (assoc-in [:items id :execution :worker-exited?] true))))
        worker-ctx {:id (:id updated)
                    :agent (:agent updated)
                    :reasoning (:reasoning updated)
                    :workspace (:workspace updated)
                    :workspace-name (registered-workspace-name ctx ws)
                    :grants grants
                    :repo scratch
                    :no-repo? true
                    :branch nil
                    :by (get-in updated-item [:execution :by])
                    :item id
                    :on-start record-start!
                    :on-session record-session!}
        target {:mode :no-repo :repo scratch :workspace (:workspace updated)}
        p (prompt updated updated-item (:execution updated-item) nil it nil nil retry-ctx)
        result (worker-result worker-ctx target p nil nil nil record-exit!)
        verified-digest (verify-item-and-record! ws run-atom save-lock id updated-item it log-offset)]
    (check-owner! ws updated-item)
    (swap-save! run-atom save-lock
                (fn [r]
                  (-> r
                      (update-item-attempt id (select-keys result [:sha :verification]))
                      (assoc-in [:items id :execution :stage] :verified)
                      (update-in [:items id :execution] dissoc :verify-failed :first-writes-log-offset)
                      (assoc-in [:items id :execution :ready]
                                (assoc result :work-digest verified-digest)))))))

(defn- ensure-existing-worktree!
  "Ensure a previously created :own-branch worktree exists on disk. If its directory was
  removed while its local branch still exists, recreate it cleanly under git-meta-lock and
  persist the canonical path. Returns the canonical worktree path (or nil if not a worktree)."
  [run-atom save-lock id {:keys [repo worktree branch]}]
  (when worktree
    (if (fs/exists? worktree)
      (str (fs/canonicalize worktree))
      (do
        (with-git-meta-lock repo
          (fn []
            (check! (local-branch-exists? repo branch)
                    (str "expected local branch " branch " does not exist in " repo))
            (git repo "worktree" "prune")
            (fsx/ensure-dir! (fs/parent worktree))
            (git repo "worktree" "add" (str worktree) branch)))
        (let [canon (str (fs/canonicalize worktree))]
          (swap-save! run-atom save-lock assoc-in [:items id :worktree] canon)
          canon)))))

(defn- work-own-branch!
  "Prepare or resume an :own-branch branch (in-place or in an isolated Git worktree), launch
  the worker, verify all 4 Git conditions plus taskdock own-paths and item-digest integrity,
  and checkpoint :verified."
  [{:keys [ws] :as ctx} run-atom save-lock id it recover? retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [repo worktree branch base grants execution]} item-facts
        wt-path (or worktree
                    (when (:worktrees run)
                      (planned-worktree-path (:worktree-dir run) (:id run) id)))
        push? (contains? grants :push)
        existing-base-sha (:base-sha execution)
        [work-dir base-sha before found]
        (if wt-path
          ;; Private worktree mode: never touches or checks cleanliness of main checkout :repo.
          (if (nil? existing-base-sha)
            (let [resolved-base-sha
                  (with-git-meta-lock repo
                    (fn []
                      (let [bsha (resolve-and-fetch-base-sha! repo base)]
                        (check! (not (local-branch-exists? repo branch))
                                (str "local branch already exists: " branch))
                        (when push?
                          (check! (str/blank? (remote {:repo repo :branch branch :push? true}))
                                  (str "remote branch already exists: " branch)))
                        (fsx/ensure-dir! (fs/parent wt-path))
                        (git repo "worktree" "add" "-b" branch (str wt-path) bsha)
                        bsha)))
                  canon-wt (str (fs/canonicalize wt-path))]
              (swap-save! run-atom save-lock
                          (fn [r]
                            (-> r
                                (assoc-in [:items id :worktree] canon-wt)
                                (assoc-in [:items id :execution :base-sha] resolved-base-sha)
                                (assoc-in [:items id :execution :before-sha] resolved-base-sha))))
              [canon-wt resolved-base-sha resolved-base-sha []])
            ;; Retry / resume attempt in worktree mode: reuse existing worktree or recreate it
            ;; cleanly if removed while local branch still exists.
            (let [canon-wt (ensure-existing-worktree! run-atom save-lock id
                                                      (assoc item-facts :worktree wt-path))
                  wt-target {:mode :own-branch :repo canon-wt :branch branch
                             :workspace (:workspace run) :push? push?}]
              (ensure-own-branch-checked-out! wt-target)
              (let [cur-head (branch-head wt-target)
                    found (found-changes! (:id run) (assoc item-facts :worktree canon-wt) wt-target recover?)]
                (check! (descends? canon-wt existing-base-sha cur-head)
                        (str "branch " branch " no longer descends from base " existing-base-sha))
                [canon-wt existing-base-sha cur-head found])))
          ;; In-place :own-branch mode.
          (let [target {:mode :own-branch :repo repo :branch branch :workspace (:workspace run) :push? push?}]
            (if (nil? existing-base-sha)
              ;; Fresh attempt: require clean tree, fetch remote base if remote-tracking, resolve
              ;; base-sha, verify local & (when :push) remote branch do not exist, then checkout -b.
              (let [dirty-found (vec (changes target))]
                (when (seq dirty-found)
                  (warn-paths! "uncommitted changes" (map second dirty-found))
                  (u/fail! u/exit-error dirty))
                (let [resolved-base-sha (resolve-and-fetch-base-sha! repo base)]
                  (check! (not (local-branch-exists? repo branch))
                          (str "local branch already exists: " branch))
                  (when push?
                    (check! (str/blank? (remote target))
                            (str "remote branch already exists: " branch)))
                  (git repo "checkout" "-b" branch resolved-base-sha)
                  (swap-save! run-atom save-lock
                              (fn [r]
                                (-> r
                                    (assoc-in [:items id :execution :base-sha] resolved-base-sha)
                                    (assoc-in [:items id :execution :before-sha] resolved-base-sha))))
                  [repo resolved-base-sha resolved-base-sha []]))
              ;; Retry / resume attempt: switch to branch if clean, verify HEAD still descends
              ;; from base-sha (accepting user-amended commits), and refresh :before-sha from HEAD.
              (do
                (ensure-own-branch-checked-out! target)
                (let [cur-head (branch-head target)
                      found (found-changes! (:id run) item-facts target recover?)]
                  (check! (descends? repo existing-base-sha cur-head)
                          (str "branch " branch " no longer descends from base " existing-base-sha))
                  [repo existing-base-sha cur-head found])))))
        target {:mode :own-branch :repo work-dir :branch branch :workspace (:workspace run) :push? push?}
        log-offset (writes/audit-offset ws)
        updated (swap-save! run-atom save-lock
                            (fn [r]
                              (-> r
                                  (assoc-in [:items id :execution :stage] :worker-started)
                                  (assoc-in [:items id :execution :worker-exited?] false)
                                  (assoc-in [:items id :execution :worker-proc] nil)
                                  (assoc-in [:items id :execution :writes-log-offset] log-offset)
                                  (update-in [:items id :execution :first-writes-log-offset] #(if (some? %) % log-offset))
                                  (update-in [:items id :execution] dissoc :verify-failed)
                                  (assoc-in [:items id :execution :base-sha] base-sha)
                                  (assoc-in [:items id :execution :before-sha] before)
                                  (assoc-in [:items id :execution :ready] nil)
                                  ;; Preserve any prior :pushed-sha and :mr so publish! accepts pushes
                                  ;; on top of this run's own earlier push and reuses any existing MR.
                                  (assoc-in [:items id :publication :stage] :pending)
                                  (update-in [:items id :publication] dissoc :post-link-digest))))
        updated-item (get-in updated [:items id])
        record-session! #(swap-save! run-atom save-lock update-item-attempt id {:session %})
        record-start! #(swap-save! run-atom save-lock
                                   assoc-in [:items id :execution :worker-proc] %)
        record-exit! #(swap-save! run-atom save-lock
                                  (fn [r]
                                    (-> r
                                        (assoc-in [:items id :execution :worker-proc] nil)
                                        (assoc-in [:items id :execution :worker-exited?] true))))
        worker-ctx {:id (:id updated)
                    :agent (:agent updated)
                    :reasoning (:reasoning updated)
                    :workspace (:workspace updated)
                    :workspace-name (registered-workspace-name ctx ws)
                    :grants grants
                    :repo work-dir
                    :branch branch
                    :by (get-in updated-item [:execution :by])
                    :item id
                    :on-start record-start!
                    :on-session record-session!}
        p (prompt updated updated-item (:execution updated-item) base-sha it before found retry-ctx)
        result (worker-result worker-ctx target p base-sha before found record-exit!)
        verified-digest (verify-item-and-record! ws run-atom save-lock id updated-item it log-offset)]
    (check-owner! ws updated-item)
    (swap-save! run-atom save-lock
                (fn [r]
                  (-> r
                      (update-item-attempt id (select-keys result [:sha :verification]))
                      (assoc-in [:items id :execution :stage] :verified)
                      (update-in [:items id :execution] dissoc :verify-failed :first-writes-log-offset)
                      (assoc-in [:items id :execution :ready]
                                (assoc result :work-digest verified-digest)))))))

(defn- work! [{:keys [ws] :as ctx} run-atom save-lock id it recover? retry-ctx]
  (let [run @run-atom
        item-facts (get-in run [:items id])]
    (case (:mode item-facts)
      :no-repo
      (work-no-repo! ctx run-atom save-lock id it retry-ctx)

      :own-branch
      (work-own-branch! ctx run-atom save-lock id it recover? retry-ctx)

      :shared-branch
      (let [{:keys [repo branch grants]} item-facts
            cursor (get-in run [:shared-branches repo])
            target {:mode :shared-branch :repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}
            before (branch-head target)
            found (found-changes! (:id run) item-facts target recover?)]
        ;; A worker can commit and then fail, be interrupted or report a blocker. Its retry
        ;; continues from those commits. Before the first attempt nobody may have added any.
        (check! (or (= before (:head cursor))
                    (and (has-prior-attempt? item-facts) (descends? repo (:head cursor) before)))
                "local HEAD changed since checkpoint")
        ;; An edit can invalidate a result after the push but before closing the item.
        ;; In that case the verified commit is the starting point for the new work.
        (let [current (remote target)
              prior-pushed (or (get-in item-facts [:publication :pushed-sha])
                               (get-in item-facts [:execution :ready :sha]))
              _ (check! (or (= (:upstream cursor) current) (= current before prior-pushed))
                        "remote branch changed since checkpoint")
              log-offset (writes/audit-offset ws)
              updated (swap-save! run-atom save-lock
                                  (fn [r]
                                    (-> r
                                        (assoc-in [:items id :execution :stage] :worker-started)
                                        (assoc-in [:items id :execution :worker-exited?] false)
                                        (assoc-in [:items id :execution :worker-proc] nil)
                                        (assoc-in [:items id :execution :writes-log-offset] log-offset)
                                        (update-in [:items id :execution :first-writes-log-offset] #(if (some? %) % log-offset))
                                        (update-in [:items id :execution] dissoc :verify-failed)
                                        (assoc-in [:items id :execution :before-sha] before)
                                        (assoc-in [:items id :execution :ready] nil)
                                        (assoc-in [:items id :publication] {:stage :pending :pushed-sha nil})
                                        (assoc-in [:shared-branches repo :upstream] current))))
              updated-item (get-in updated [:items id])
              record-session! #(swap-save! run-atom save-lock update-item-attempt id {:session %})
              record-start! #(swap-save! run-atom save-lock
                                         assoc-in [:items id :execution :worker-proc] %)
              record-exit! #(swap-save! run-atom save-lock
                                        (fn [r]
                                          (-> r
                                              (assoc-in [:items id :execution :worker-proc] nil)
                                              (assoc-in [:items id :execution :worker-exited?] true))))
              worker-ctx {:id (:id updated)
                          :agent (:agent updated)
                          :reasoning (:reasoning updated)
                          :workspace (:workspace updated)
                          :workspace-name (registered-workspace-name ctx ws)
                          :grants grants
                          :repo repo
                          :branch branch
                          :by (get-in updated-item [:execution :by])
                          :item id
                          :on-start record-start!
                          :on-session record-session!}
              p (prompt updated updated-item (:execution updated-item) (:head cursor) it before found retry-ctx)
              result (worker-result worker-ctx target p nil before found record-exit!)
              verified-digest (verify-item-and-record! ws run-atom save-lock id updated-item it log-offset)]
          (check-owner! ws updated-item)
          ;; On retry we can distinguish an interrupted push from an unfinished worker.
          (swap-save! run-atom save-lock
                      (fn [r]
                        (-> r
                            (update-item-attempt id (select-keys result [:sha :verification]))
                            (assoc-in [:items id :execution :stage] :verified)
                            (update-in [:items id :execution] dissoc :verify-failed :first-writes-log-offset)
                            (assoc-in [:items id :execution :ready]
                                      (assoc result :work-digest verified-digest))))))))))

(def ^:private pushed-or-beyond-stages
  "Publication stages at which :pushed-sha has already been pushed and verified on origin."
  #{:pushed :opening :open-failed :opened :linked :verified})

(defn- publish-git!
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
         (check! (= sha (head target)) "local HEAD changed before completion")
         (when (and (:push? cursor)
                    (not (and (pushed-or-beyond-stages (:stage publication))
                              (= sha (:pushed-sha publication)))))
           (let [current (remote target)]
             (when-not (= sha current)
               (check! (= current (:upstream cursor)) "remote branch changed before push")
               (push-branch! repo sha branch))
             (check! (= sha (remote target)) "remote HEAD verification failed"))
           (swap-save! run-atom save-lock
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
           (check! (= sha (local-branch-sha repo branch)) "local HEAD changed before completion")
           (do
             (ensure-own-branch-checked-out! target)
             (check! (= sha (head target)) "local HEAD changed before completion")))
         (when base-sha
           (check! (and (descends? work-dir base-sha sha) (not= sha base-sha))
                   "local HEAD no longer descends from base"))
         (when (and push?
                    (not (and (pushed-or-beyond-stages (:stage publication))
                              (= sha (:pushed-sha publication)))))
           (let [current (remote target)
                 prior-pushed (:pushed-sha publication)]
             (when-not (= sha current)
               (check! (or (str/blank? current)
                           (and (some? prior-pushed) (= current prior-pushed)))
                       "remote branch changed before push")
               (push-branch! work-dir sha branch))
             (check! (= sha (remote target)) "remote HEAD verification failed"))
           (swap-save! run-atom save-lock
                       (fn [r]
                         (let [has-mr? (some? (get-in r [:items id :publication :mr :ref]))]
                           (cond-> (-> r
                                       (assoc-in [:items id :publication :pushed-sha] sha)
                                       (assoc-in [:items id :publication :stage]
                                                 (if has-mr? :opened :pushed)))
                             has-mr?
                             (assoc-in [:items id :publication :mr :sha] sha)))))))))))

(defn- publish-mr!
  "Advance runner-owned MR publication through the linear crash-safe state machine:
  :pushed | :open-failed -> :opening -> (:open-failed | :opened) -> :linked -> :verified."
  [{:keys [ws]} run-atom save-lock id]
  (let [item-facts (get-in @run-atom [:items id])]
    (when (contains? (:grants item-facts) :open-mr)
      (let [hcfg (get-in ws [:config :git-host])
            host-delay (delay (host-adapter! ws))
            {:keys [branch mr-config execution]} item-facts
            work-dir (item-work-dir item-facts)
            {:keys [by base-sha ready]} execution
            sha (:sha ready)
            stage (get-in item-facts [:publication :stage])]
        ;; Step 1: :pushed | :open-failed -> :opening -> :opened (or :open-failed on confirmed reject)
        (when (#{:pushed :open-failed} stage)
          (let [live-it (check-owner! ws item-facts)
                _ (check-result! ready live-it)
                host @host-delay
                {:keys [title text]} (extract-mr-text work-dir base-sha sha (:title item-facts))
                plan (mr-write/plan-open
                      host
                      (cond-> {:repo (:repo mr-config)
                               :source branch
                               :target (:target mr-config)
                               :title title
                               :draft (boolean (:draft? mr-config))
                               :sha sha}
                        (some? text) (assoc :text text)
                        (seq (:assignees mr-config)) (assoc :assignees (:assignees mr-config))
                        (seq (:reviewers mr-config)) (assoc :reviewers (:reviewers mr-config))))
                mr-record {:repo (:repo plan)
                           :source (:source plan)
                           :target (:target plan)
                           :sha sha
                           :fields (:fields plan)}
                check-gates (runner-mr-check-gates by)
                checks (check-gates ws live-it)
                approved "agent run --grant open-mr"
                env {:ws ws :hcfg hcfg :host host :check-gates check-gates}]
            ;; Checkpoint :opening immediately before sending the HTTP create request so a
            ;; crash or timeout never causes a blind duplicate create on resume.
            (swap-save! run-atom save-lock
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
                      (if (true? (:http/outcome-unknown? (ex-data e)))
                        ;; Leave :publication :stage as :opening so resume runs reconcile-open!.
                        (u/fail! u/exit-manual
                                 (str "MR creation outcome uncertain for " id ": " (ex-message e)
                                      ". Run agent resume to reconcile read-only against the host")
                                 {::safe-reason "MR creation outcome uncertain"})
                        (do
                          ;; Confirmed rejection (:http/refused? or 4xx): safe for plain resume to retry.
                          (swap-save! run-atom save-lock
                                      assoc-in [:items id :publication :stage] :open-failed)
                          (u/fail! u/exit-error (ex-message e)
                                   {::safe-reason "MR creation failed"})))))]
              (when-let [pe (:people-error receipt)]
                (u/warn! (str ref " opened, but " pe)))
              (swap-save! run-atom save-lock
                          (fn [r]
                            (cond-> (-> r
                                        (assoc-in [:items id :publication :stage] :opened)
                                        (assoc-in [:items id :publication :mr :ref] ref)
                                        (assoc-in [:items id :publication :mr :url] url))
                              (:people-error receipt)
                              (assoc-in [:items id :publication :mr :people-error] (:people-error receipt))))))))

        ;; Step 2: :opened -> :linked (crash-safe via :post-link-digest)
        (let [cur-facts (get-in @run-atom [:items id])
              pub (:publication cur-facts)]
          (when (= :opened (:stage pub))
            (let [cur-ready (get-in cur-facts [:execution :ready])
                  ready-digest (:work-digest cur-ready)
                  ref (get-in pub [:mr :ref])
                  saved-post-link (:post-link-digest pub)
                  current (check-owner! ws cur-facts)
                  cur-digest (work-digest current)]
              (cond
                (and (some? saved-post-link) (= cur-digest saved-post-link))
                ;; Linking already succeeded before a crash; advance ready digest & stage.
                (swap-save! run-atom save-lock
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
                      post-link-digest (work-digest {:doc expected-doc})]
                  ;; Persist :post-link-digest before mutating the item file so a crash after
                  ;; link-mr! is unambiguously distinguished from an unrelated concurrent edit.
                  (swap-save! run-atom save-lock
                              assoc-in [:items id :publication :post-link-digest] post-link-digest)
                  (let [linked (try
                                 (mr-write/link-mr! ws current ref
                                                    {:known-issues known-issues
                                                     :check (partial check-result! cur-ready)})
                                 (catch Exception e
                                   (u/fail! (or (u/exit-code e) u/exit-error)
                                            (str "opened " ref ", but linking it to " id
                                                 " failed: " (ex-message e))
                                            {::safe-reason "MR linking failed"})))]
                    (when-let [earlier (:unclassified linked)]
                      (u/warn! (str id " already mentions " (str/join ", " earlier) ", so " ref
                                    " was added only to Related. Record the MRs this item produced: taskdock link "
                                    id " --produced-mr REF,REF")))
                    (swap-save! run-atom save-lock
                                (fn [r]
                                  (-> r
                                      (assoc-in [:items id :execution :ready :work-digest] post-link-digest)
                                      (assoc-in [:items id :publication :stage] :linked)
                                      (update-in [:items id :publication] dissoc :post-link-digest))))))

                :else
                (u/fail! u/exit-manual
                         (str id " changed unexpectedly while linking MR " ref
                              ". Inspect the item before resuming")
                         {::safe-reason "item changed while linking MR"})))))

        ;; Step 3: :linked -> :verified (read-back verification against host)
        (let [cur-facts (get-in @run-atom [:items id])
              pub (:publication cur-facts)]
          (when (= :linked (:stage pub))
            (let [mr (:mr pub)
                  ref (:ref mr)
                  url (:url mr)
                  host @host-delay]
              (try
                (mr-write/verify-mr! host (assoc mr :op :open) {:ref ref :url url})
                (catch Exception e
                  (u/fail! u/exit-manual
                           (str ref " verification failed: " (ex-message e)
                                (when-let [pe (:people-error mr)] (str " (" pe ")")))
                           {::safe-reason "MR verification failed"})))
              (swap-save! run-atom save-lock
                          (fn [r]
                            (-> r
                                (assoc-in [:items id :publication :stage] :verified)
                                (update-in [:items id :publication :mr] dissoc :people-error)))))))))))

(defn- publish!
  "Push verified commits (when requested) and run runner-owned MR publication (when granted)."
  [ctx run-atom save-lock id]
  (publish-git! run-atom save-lock id)
  (publish-mr! ctx run-atom save-lock id))

(defn- advance-cursor-and-finish!
  "Mark item completion stage (:done | :blocked | :skipped), close its running attempt, and
  advance its shared-branch cursor when applicable."
  [run-atom save-lock id {:keys [stage target-state explicit-skip? sha upstream outcome]}]
  (swap-save! run-atom save-lock
              (fn [r]
                (let [repo (get-in r [:items id :repo])
                      mode (get-in r [:items id :mode])]
                  (cond-> (-> r
                              (update-item-attempt id {:outcome outcome :ended (u/epoch-ms)})
                              (assoc-in [:items id :completion]
                                        (cond-> {:stage stage
                                                 :target-state (if (some? target-state)
                                                                 target-state
                                                                 (when (#{:done :blocked} stage) stage))}
                                          explicit-skip? (assoc :explicit-skip? true))))
                    (and (= :shared-branch mode) (some? sha))
                    (-> (assoc-in [:shared-branches repo :head] sha)
                        (assoc-in [:shared-branches repo :upstream] upstream)))))))

(defn- finish-completion-cleanup!
  "Idempotent post-transition cleanup: release remaining locks and end the item's session,
  remove any :no-repo scratch dir or clean private worktree, advance the shared-branch
  cursor (for both :done and :blocked), and record final completion."
  [ctx run-atom save-lock id final-stage]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo execution]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        by (:by execution)
        sha (get-in execution [:ready :sha])]
    (release-item-session! ctx by)
    (when (= :no-repo mode)
      (cleanup-scratch-dir! (:id run) id))
    (cleanup-worktree! run item-facts)
    (advance-cursor-and-finish! run-atom save-lock id
                                {:stage final-stage
                                 :target-state (when (#{:done :blocked} final-stage) final-stage)
                                 :sha sha
                                 :upstream (when (:push? cursor) sha)
                                 :outcome final-stage})))

(defn- execute-skip-item!
  "Drop an item from the run via --skip-item without changing its workspace state.
  Releases locks held by the item's session, removes any :no-repo scratch dir, and on
  :shared-branch verifies clean tree and cursor HEAD consistency."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode repo branch execution]} item-facts
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        closed? (#{:done :dropped} (:state live-item))
        target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}
        live-by-id (cmd/lookup-fn (files/load-all (:ws ctx)))
        need-git-check? (and (= :shared-branch mode)
                             cursor
                             (or (= id (shared-branch-head-id (:items run) cursor live-by-id))
                                 (not= :pending (:stage execution))
                                 closed?))
        [new-head new-upstream]
        (when need-git-check?
          (let [sha (head target)
                current (remote target)]
            (if closed?
              (do
                (check! (descends? repo (:head cursor) sha) "local HEAD changed since checkpoint")
                (when (:push? cursor)
                  (check! (or (= sha current) (and (= sha (:head cursor)) (= (:upstream cursor) current)))
                          (str id " is " (name (:state live-item))
                               ", but local and remote branch heads differ. "
                               "Push its commits or remove them before resuming")))
                [sha current])
              (do
                ;; Live item is still open/in-progress/blocked: never leave unverified commits
                ;; ahead of the shared-branch cursor.
                (check! (= sha (:head cursor))
                        (str "cannot skip " id ": local HEAD has unverified commits ahead of checkpoint"))
                (when (:push? cursor)
                  (check! (= current (:upstream cursor)) "remote branch changed since checkpoint"))
                [sha current]))))]
    (release-item-session! ctx (:by execution))
    (when (= :no-repo mode)
      (cleanup-scratch-dir! (:id run) id))
    (cleanup-worktree! run item-facts)
    (u/warn! (str id " skipped"))
    (let [now (u/epoch-ms)]
      (swap-save! run-atom save-lock
                  (fn [r]
                    (cond-> (-> r
                                (append-item-attempt id {:by (:by execution) :started now :ended now :outcome :skipped})
                                (assoc-in [:items id :completion] {:stage :skipped :target-state nil :explicit-skip? true}))
                      (some? new-head)
                      (-> (assoc-in [:shared-branches repo :head] new-head)
                          (assoc-in [:shared-branches repo :upstream] new-upstream))))))))

(defn- execute-reconcile-external!
  "Move past an unstarted/unverified item that was closed or dropped outside this run.
  Its commits were never verified here, so the runner does not push them."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        {:keys [mode repo branch execution]} (get-in run [:items id])
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        [sha current]
        (when (and (= :shared-branch mode) cursor)
          (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}
                s (head target)
                c (remote target)]
            (check! (descends? repo (:head cursor) s) "local HEAD changed since checkpoint")
            (when (:push? cursor)
              (check! (or (= s c) (and (= s (:head cursor)) (= (:upstream cursor) c)))
                      (str id " is " (name (:state live-item)) ", but local and remote branch heads differ. "
                           "Push its commits or remove them before resuming")))
            [s c]))]
    (release-item-session! ctx (:by execution))
    (when (= :no-repo mode)
      (cleanup-scratch-dir! (:id run) id))
    (cleanup-worktree! run (get-in run [:items id]))
    (u/warn! (str id " is already " (name (:state live-item)) ", skipped"))
    (let [now (u/epoch-ms)]
      (swap-save! run-atom save-lock
                  (fn [r]
                    (cond-> (-> r
                                (append-item-attempt id {:by (:by execution) :started now :ended now :outcome :skipped})
                                (assoc-in [:items id :completion] {:stage :skipped :target-state nil}))
                      (some? sha)
                      (-> (assoc-in [:shared-branches repo :head] sha)
                          (assoc-in [:shared-branches repo :upstream] current))))))))

(defn- execute-reconcile-blocked-finished!
  "An item previously moved to :blocked by the runner is now live :done or :dropped."
  [ctx run-atom save-lock id live-item]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        {:keys [mode execution]} item-facts
        by (:by execution)
        stage (if (= :done (:state live-item)) :done :skipped)]
    (release-item-session! ctx by)
    (when (= :no-repo mode)
      (cleanup-scratch-dir! (:id run) id))
    (cleanup-worktree! run item-facts)
    (swap-save! run-atom save-lock
                (fn [r]
                  (assoc-in r [:items id :completion] {:stage stage :target-state (when (= :done stage) :done)})))))

(defn- execute-reconcile-opening!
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
        host (host-adapter! ws)
        rec (mr-write/reconcile-open! host mr)]
    (case (:status rec)
      :match
      (let [{:keys [ref url]} rec
            check-gates (runner-mr-check-gates by)
            checks (check-gates ws live-item)
            approved "agent run --grant open-mr"]
        (mr-write/audit-adopted-open! ws by live-item approved checks (assoc mr :op :open) ref)
        (swap-save! run-atom save-lock
                    (fn [r]
                      (-> r
                          (assoc-in [:items id :publication :stage] :opened)
                          (assoc-in [:items id :publication :mr :ref] ref)
                          (assoc-in [:items id :publication :mr :url] url)))))

      :none
      (if retry?
        (do
          (when (not= (:work-digest ready) (work-digest live-item))
            (u/fail! u/exit-manual
                     (str id " changed since verification. Inspect the item and commits before resuming.")))
          (swap-save! run-atom save-lock
                      assoc-in [:items id :publication :stage] :open-failed))
        (u/fail! u/exit-manual
                 (str id ": MR creation outcome was uncertain and no matching MR was found for "
                      (:source mr) " -> " (:target mr) " in " (:repo mr)
                      ". Re-run agent resume if the host is still creating it, or confirm on the host and run taskdock agent resume "
                      (:id run) " --retry-item " id)
                 {::safe-reason "MR reconciliation found no match"}))

      :conflict
      (u/fail! u/exit-manual
               (str id ": MR reconciliation conflict: " (:details rec)
                    ". Resolve manually before resuming or pass --skip-item " id)
               {::safe-reason "MR reconciliation conflict"}))))

(defn- execute-finish-verified-closed!
  "An item with a verified :ready result was closed (:done) by hand before completion finished.
  Applies the Section 5 manual-closure recovery table without bypassing writes.clj active-claim checks."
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
                          (not (and (pushed-or-beyond-stages (:stage publication))
                                    (= sha (:pushed-sha publication)))))]
    (swap-save! run-atom save-lock
                (fn [r]
                  (append-item-attempt r id {:by by :started (u/epoch-ms) :outcome :running
                                             :sha sha :verification "reused verified result"})))
    ;; Finish any pending verified Git push first (Git does not need an active Taskdock claim).
    (when (or (not open-mr?) push-needed?)
      (check-result! ready live-item)
      (if push-needed?
        (publish-git! run-atom save-lock id {:allow-unlocked? true})
        (when (= :shared-branch mode)
          (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
            (check! (= sha (head target)) "local HEAD changed before completion")))))
    (if-not open-mr?
      (do
        (release-item-session! ctx by)
        (when (= :no-repo mode)
          (cleanup-scratch-dir! (:id run) id))
        (cleanup-worktree! @run-atom (get-in @run-atom [:items id]))
        (advance-cursor-and-finish! run-atom save-lock id
                                    {:stage :done :sha sha :upstream (when (:push? cursor) sha) :outcome :done}))
      (let [cur-facts (get-in @run-atom [:items id])
            pub (:publication cur-facts)
            stage (:stage pub)]
        (cond
          (#{:pending :pushed :open-failed} stage)
          (u/fail! u/exit-manual
                   (str id " is done, so the runner cannot open its MR. Pushed branch: "
                        branch " (" sha "). Open and link the MR manually, or pass --skip-item " id)
                   {::safe-reason "manual closure before MR open"})

          (= :opening stage)
          (let [host (host-adapter! ws)
                mr (:mr pub)
                rec (mr-write/reconcile-open! host mr)]
            (case (:status rec)
              :none
              (u/fail! u/exit-manual
                       (str id " is done and MR creation outcome was uncertain; no matching MR found on host for "
                            branch " (" sha "). Open and link the MR manually, or pass --skip-item " id)
                       {::safe-reason "manual closure with uncertain MR open"})

              :conflict
              (u/fail! u/exit-manual
                       (str id " is done and MR reconciliation found a conflict: " (:details rec)
                            ". Resolve manually or pass --skip-item " id)
                       {::safe-reason "manual closure with MR conflict"})

              :match
              (let [{:keys [ref url]} rec
                    adopted-mr (assoc mr :ref ref :url url)
                    audit-checks [{:gate :open-mr :basis :approval :granted true :forbidden false}]]
                (mr-write/audit-adopted-open! ws by live-item "agent run --grant open-mr"
                                              audit-checks (assoc mr :op :open) ref)
                (swap-save! run-atom save-lock
                            (fn [r]
                              (-> r
                                  (assoc-in [:items id :publication :stage] :opened)
                                  (assoc-in [:items id :publication :mr :ref] ref)
                                  (assoc-in [:items id :publication :mr :url] url))))
                (try
                  (mr-write/verify-mr! host (assoc adopted-mr :op :open) {:ref ref :url url})
                  (catch Exception e
                    (u/fail! u/exit-manual
                             (str id " is done, but verification of " ref " failed: " (ex-message e))
                             {::safe-reason "MR verification failed"})))
                (if (mr-linked-on-item? host ref url live-item)
                  (do
                    (swap-save! run-atom save-lock assoc-in [:items id :publication :stage] :verified)
                    (release-item-session! ctx by)
                    (cleanup-worktree! @run-atom (get-in @run-atom [:items id]))
                    (advance-cursor-and-finish! run-atom save-lock id
                                                {:stage :done :sha sha :upstream nil :outcome :done}))
                  (u/fail! u/exit-manual
                           (str id " is done, but MR " ref " is not linked on the item. Run: taskdock link "
                                id " --mr " (u/shell-quote ref) " (then agent resume " (:id run)
                                "), or pass --skip-item " id)
                           {::safe-reason "MR not linked on closed item"})))))

          (#{:opened :linked :verified} stage)
          (let [host (host-adapter! ws)
                mr (:mr pub)
                ref (:ref mr)
                url (:url mr)]
            (when (not= :verified stage)
              (try
                (mr-write/verify-mr! host (assoc mr :op :open) {:ref ref :url url})
                (catch Exception e
                  (u/fail! u/exit-manual
                           (str id " is done, but verification of " ref " failed: " (ex-message e))
                           {::safe-reason "MR verification failed"}))))
            (if (mr-linked-on-item? host ref url live-item)
              (do
                (when (not= :verified stage)
                  (swap-save! run-atom save-lock assoc-in [:items id :publication :stage] :verified))
                (release-item-session! ctx by)
                (cleanup-worktree! @run-atom (get-in @run-atom [:items id]))
                (advance-cursor-and-finish! run-atom save-lock id
                                            {:stage :done :sha sha :upstream nil :outcome :done}))
              (u/fail! u/exit-manual
                       (str id " is done, but MR " ref " is not linked on the item. Run: taskdock link "
                            id " --mr " (u/shell-quote ref) " (then agent resume " (:id run)
                            "), or pass --skip-item " id)
                       {::safe-reason "MR not linked on closed item"})))

          :else
          (u/fail! u/exit-manual
                   (str id " is done with unexpected publication stage " (name (or stage :unknown)))
                   {::safe-reason "manual closure unexpected publication stage"}))))))

(defn- execute-finish-completing!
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
        pre-digest (when (:doc pre-live) (work-digest pre-live))]
    ;; Record a recovery attempt so report and runs reflect completion cleanly after an interrupt.
    (when (not= :running (:outcome (peek (:history item-facts))))
      (swap-save! run-atom save-lock
                  (fn [r]
                    (append-item-attempt r id {:by by :started (u/epoch-ms) :outcome :running
                                               :sha sha :verification "resumed completion"}))))
    ;; Verify Git state before acquiring files/with-item-write (and without unlocked branch switches).
    (when (and (not= :no-repo mode)
               (= :state-1-ready (classify-completing item-facts pre-live pre-digest)))
      (case mode
        :shared-branch
        (let [target {:repo repo :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
          (check! (= sha (head target)) "local HEAD changed while completing"))

        :own-branch
        (if (and worktree (fs/exists? worktree))
          (let [wt-target {:repo worktree :branch branch :workspace (:workspace run)}]
            (check! (= sha (head wt-target)) "local HEAD changed while completing"))
          ;; In-place or deleted worktree: verify refs/heads/<branch> without switching branches.
          (check! (= sha (local-branch-sha repo branch)) "local HEAD changed while completing"))

        nil))
    (let [final-stage
          (files/with-item-write ws id nil
            (fn []
              (let [live (files/find-item ws id)
                    live-digest (when (:doc live) (work-digest live))]
                (case (classify-completing item-facts live live-digest)
                  :state-1-ready
                  (do
                    (check-result! ready (check-owner! ws item-facts))
                    (let [r (if (= :done target-state)
                              (cmd/done (assoc ctx :by by :args [id] :opts {:result (done-result-text item-facts)})
                                        (partial check-result! ready))
                              (let [reason (or (:reason completion)
                                               (blocked-reason-text (live-done-at ws) item-facts))]
                                (cmd/block (assoc ctx :by by :args [id] :opts {:reason reason})
                                           (partial check-result! ready))))]
                      (u/warn! (:text r)))
                    target-state)

                  :state-2-rewrite
                  ;; Crash between fsx/move! and rewrite-path!: apply only the metadata rewrite
                  ;; under the held item write lock, verifying work-digest first.
                  (do
                    (if (= :done target-state)
                      (files/rewrite! ws id {:states #{:done}
                                             :verb "close"
                                             :check (partial check-result! ready)
                                             :update (cmd/done-update (done-result-text item-facts))})
                      (let [reason (or (:reason completion)
                                       (blocked-reason-text (live-done-at ws) item-facts))]
                        (files/rewrite! ws id {:states #{:blocked}
                                               :verb "block"
                                               :check (partial check-result! ready)
                                               :update (cmd/block-update reason)})))
                    target-state)

                  :state-3-cleanup
                  target-state

                  :external-after-block
                  (if (= :done (:state live)) :done :skipped)

                  :state-1-stale
                  (u/fail! u/exit-manual
                           (str id " changed since verification. Inspect the item and commits, then run taskdock agent resume "
                                (:id run) " --retry-item " id " (or --skip-item " id ")"))

                  :manual-reconciliation
                  (u/fail! u/exit-manual
                           (str id " was completing as " (name target-state)
                                " but is now " (if live (name (:state live)) "missing")
                                " in an unexpected state. Inspect before resuming or pass --skip-item " id))))))]
      (finish-completion-cleanup! ctx run-atom save-lock id final-stage))))

(defn- apply-retry-reset!
  "Clear stale :ready or state-drift obligations on an item when --retry-item ID was given,
  keeping its claim owner if still claimed by it and preserving :pushed-sha so work! can
  recognize this run's own earlier push."
  [run-atom save-lock id live-item]
  (swap-save! run-atom save-lock
              (fn [r]
                (let [item-facts (get-in r [:items id])
                      exec (:execution item-facts)
                      comp-stage (get-in item-facts [:completion :stage])
                      keep-claim? (and (= :in-progress (:state live-item))
                                       (some? (:by exec))
                                       (= (:by exec) (:claimed-by live-item)))
                      drifted? (shared-branch-finished-stages comp-stage)
                      clear-base? (and drifted?
                                       (= :own-branch (:mode item-facts))
                                       (not (local-branch-exists? (:repo item-facts) (:branch item-facts))))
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
                        (update-in [:items id :publication] dissoc :post-link-digest))

                    drifted?
                    (update-in [:items id :execution] dissoc :first-writes-log-offset))))))

(defn- try-acquire-and-claim!
  "Non-blocking, lock-decoupled acquisition and claim for one :run-item candidate:
  1. Reuse all effective locks already held by owner (refuse partial holds).
  2. Otherwise enqueue in the FIFO queue (without creating a session file yet) when fairness
     is :fifo and call `lock/take!` with `:wait false :queue-entry me`.
  3. On external contention, keep the item in `waiters-atom` (0 locks, 0 slots, no session
     file), emit a wait notice once per blocker change, and return `{:status :waiting}`.
  4. On lock acquisition, recheck `.stop` immediately; if present, release taken locks and
     return `{:status :stopped}` without creating a session or claiming.
  5. Otherwise create/touch session, claim (:open) or verify (:in-progress), set Phase:
     working, write worker-only Granted:, and return `{:status :acquired ...}`. Releases
     just-taken locks and ends any newly created session if claiming or validation fails."
  [{:keys [ws] :as ctx} run-atom save-lock id waiters-atom since-counter]
  (let [run @run-atom
        item-facts (get-in run [:items id])
        execution (:execution item-facts)
        wgrants (worker-grants (:grants item-facts))
        locks-dir (:locks-dir ws)
        stop-file (path (:id run) ".stop")
        it (files/get-item! ws id)
        _ (check-ready! it)
        existing-owner (:by execution)
        fresh-owner? (nil? existing-owner)
        _ (case (:state it)
            :open nil
            :in-progress (check! (= existing-owner (:claimed-by it)) (str id " claimed elsewhere"))
            (u/fail! u/exit-conflict (str id " is " (name (:state it)))))
        waiter (get @waiters-atom id)
        owner (or existing-owner (:by waiter) (str (:agent run) "-" (random-uuid)))
        needed (item-locks-for ws run item-facts it)
        all-locks (lock/list-locks locks-dir)
        ;; Never wait on a lock held by another item in this same run.
        other-owners (into #{} (keep (fn [[other-id other-it]]
                                       (when (not= other-id id)
                                         (get-in other-it [:execution :by]))))
                           (:items run))
        needed-set (set needed)
        self-held (some #(when (and (needed-set (:name %)) (other-owners (:holder %))) %) all-locks)
        _ (check! (nil? self-held)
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
                                    {:by owner :since-ms since-ms :entry e :locks missing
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
                       {:by owner :since-ms since-ms :entry me :locks missing
                        :last-res r :last-key k})
                r))))]
    (cond
      (not (:ok acquire-res))
      {:status :waiting}

      (fs/exists? stop-file)
      (do
        (when (seq (:taken acquire-res))
          (lock/release-taken! locks-dir (:taken acquire-res) take-id))
        {:status :stopped})

      :else
      (let [taken (:taken acquire-res)
            created-session? (atom false)
            claim-succeeded? (atom (not fresh-owner?))
            ;; Clear legacy bad test markers before reusing a verified result (keep :sha so
            ;; work! still recognizes this run's own push).
            bad-marker? (and (:ready execution)
                             (#{:failed :malformed} (test-outcome (get-in execution [:ready :summary]))))]
        (try
          (let [cur (files/get-item! ws id)
                _ (check-ready! cur)
                _ (case (:state cur)
                    :open nil
                    :in-progress (check! (= existing-owner (:claimed-by cur)) (str id " claimed elsewhere"))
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
                        (check! (session/create! owner (:agent run))
                                (str "session id already exists: " owner))
                        (reset! created-session? true))
                    current-run (swap-save! run-atom save-lock
                                            (fn [r]
                                              (cond-> (-> r
                                                          (assoc-in [:items id :execution :by] owner)
                                                          (assoc-in [:items id :locks] needed)
                                                          (append-item-attempt id {:by owner :started (u/epoch-ms) :outcome :running}))
                                                bad-marker?
                                                (-> (assoc-in [:items id :execution :stage] :worker-started)
                                                    (update-in [:items id :execution :ready] dissoc :work-digest)))))
                    _ (u/warn! (describe-run current-run) id owner)
                    c (assoc ctx :by owner :args [id] :opts {})
                    _ (if (= :open (:state cur))
                        (let [res (cmd/claim c)]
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
                    (swap-save! run-atom save-lock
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
                                                    (check! (= owner (:claimed-by current))
                                                            (str "lost claim on " id)))
                                           :update #(item/set-field % "Phase" (files/phase-value "working" nil)
                                                                    {:after "Claimed"})})
                    (let [grants-str (if (seq wgrants) (str/join "," (sort (map name wgrants))) "none")]
                      (when (u/no-value? (:granted (files/get-item! ws id)))
                        (cmd/grant (assoc c :args [id grants-str] :opts {:note (str "agent run --grant " grants-str)}))))
                    (let [claimed (check-owner! ws (-> item-facts
                                                       (assoc-in [:execution :by] owner)
                                                       (assoc :locks needed)))]
                      (check-ready! claimed)
                      (when (= :pending (get-in @run-atom [:items id :execution :stage]))
                        (swap-save! run-atom save-lock assoc-in [:items id :execution :stage] :acquired))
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
              (swap-save! run-atom save-lock assoc-in [:items id :execution :by] existing-owner))
            (throw e)))))))

(defn- run-acquired-item!
  "Execute the worker (or reuse verified result), publish, and complete an item whose locks
  and claim have already been acquired."
  [{:keys [ws] :as ctx} run-atom save-lock id owner claimed recover? retry-ctx]
  (let [run @run-atom
        after-acq (get-in run [:items id])
        {:keys [mode repo branch publication]} after-acq
        cursor (when (= :shared-branch mode) (get-in run [:shared-branches repo]))
        claimed-digest (work-digest claimed)
        post-link-match? (and (= :opened (:stage publication))
                              (some? (:post-link-digest publication))
                              (= (:post-link-digest publication) claimed-digest))
        reuse? (and (ready-verified? after-acq)
                    (or (= (get-in after-acq [:execution :ready :work-digest]) claimed-digest)
                        post-link-match?))
        _ (if reuse?
            (do
              (when (= :own-branch mode)
                (let [wd (or (ensure-existing-worktree! run-atom save-lock id after-acq) repo)]
                  (ensure-own-branch-checked-out! {:repo wd :branch branch :workspace (:workspace run)})))
              (swap-save! run-atom save-lock update-item-attempt id
                          {:sha (get-in after-acq [:execution :ready :sha])
                           :verification "reused verified result"}))
            (work! ctx run-atom save-lock id claimed recover? retry-ctx))
        verified-item (get-in @run-atom [:items id])
        ready (get-in verified-item [:execution :ready])
        {:keys [sha]} ready
        target {:repo (item-work-dir verified-item) :branch branch :workspace (:workspace run) :push? (:push? cursor)}]
    (if post-link-match?
      (check-owner! ws verified-item)
      (check-result! ready (check-owner! ws verified-item)))
    (publish! ctx run-atom save-lock id)
    ;; Re-read item facts after publication so :work-digest (advanced on MR link) and
    ;; :publication :mr :ref are reflected in completion text and the write-lock digest check.
    (let [published-item (get-in @run-atom [:items id])
          published-ready (get-in published-item [:execution :ready])
          done-at (live-done-at ws)
          target-state (target-completion-state done-at published-item)]
      (when (not= :no-repo mode)
        (check! (= sha (head target)) "local HEAD changed while publishing"))
      (check-result! published-ready (check-owner! ws published-item))
      ;; Checkpoint :completing before the item transition so any crash before move,
      ;; between move and rewrite, or before lock/session cleanup recovers cleanly.
      (if (= :done target-state)
        (let [result-text (done-result-text published-item)]
          (swap-save! run-atom save-lock assoc-in [:items id :completion]
                      {:stage :completing :target-state :done})
          ;; Recheck under the item write lock in case an edit raced the push.
          (let [r (cmd/done (assoc ctx :by owner :args [id] :opts {:result result-text})
                            (partial check-result! published-ready))]
            (u/warn! (:text r))))
        (let [reason-text (blocked-reason-text done-at published-item)]
          (swap-save! run-atom save-lock assoc-in [:items id :completion]
                      {:stage :completing :target-state :blocked :reason reason-text})
          (let [r (cmd/block (assoc ctx :by owner :args [id] :opts {:reason reason-text})
                             (partial check-result! published-ready))]
            (u/warn! (:text r)))))
      (finish-completion-cleanup! ctx run-atom save-lock id target-state))))

;; ------------------------------------------------------------- resume options & main execution loop

(defn- parse-resume-opts!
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
    (check! (empty? unknown) (str "not in run " id ": " (str/join ", " unknown)))
    (let [skip-retry (sort (set/intersection skip retry))]
      (check! (empty? skip-retry)
              (str "cannot combine --skip-item with --retry-item for: " (str/join ", " skip-retry))))
    (let [skip-recover (sort (set/intersection skip recover))]
      (check! (empty? skip-recover)
              (str "cannot combine --skip-item with --recover-worktree for: " (str/join ", " skip-recover))))
    {:recover-worktree recover :retry-item retry :skip-item skip}))

(defn- next-step
  "The command that continues a failed run. Plain resume refuses a dirty checkout or
  interrupted Class 2/3 grants, so say what to do first."
  [run id]
  (let [item-facts (get-in run [:items id])
        wt (:worktree item-facts)
        wt-exists? (and wt (fs/exists? wt))
        work-dir (item-work-dir item-facts)
        resume-cmd (str "run taskdock agent resume " (:id run))
        has-side-effects? (and (interrupted? item-facts)
                               (boolean (or (seq (class-2-worker-grants (:grants item-facts)))
                                            (seq (class-3-worker-grants (:grants item-facts))))))
        ;; This runs while another failure is reported, so a Git error must not replace it.
        dirty? (and (not= :no-repo (:mode item-facts))
                    (interrupted? item-facts)
                    work-dir
                    (fs/exists? work-dir)
                    (boolean (try (seq (changes {:repo work-dir :workspace (:workspace run)}))
                                  (catch Exception _ nil))))
        where (if wt-exists? (str "worktree " wt) "checkout")]
    (cond
      (and dirty? has-side-effects?)
      (str "The " where " has uncommitted changes and the worker ran with external grants. "
           "Inspect changes and external state, then " resume-cmd
           " --retry-item " id " --recover-worktree " id)

      dirty?
      (str "The " where " has uncommitted changes. Move out what does not belong to " id
           ", then " resume-cmd " --recover-worktree " id)

      has-side-effects?
      (str (when wt-exists? (str "Worktree: " wt ". "))
           "Inspect external state, then " resume-cmd " --retry-item " id)

      :else
      (str (when wt-exists? (str "Worktree: " wt ". "))
           "Then " resume-cmd))))

(defn- safe-failure-reason
  "A checkpoint-safe failure reason that never contains file paths or private prose."
  [e item-facts]
  (let [msg (or (ex-message e) "")]
    (or (::failure (ex-data e))
        (::safe-reason (ex-data e))
        (when (str/starts-with? msg "git push failed in ") "git push failed")
        (when (str/starts-with? msg "git fetch failed in ") "git fetch failed")
        (when (str/starts-with? msg "git checkout failed in ") "git checkout failed")
        (when (str/starts-with? msg "git worktree failed in ") "git worktree failed")
        (when (str/starts-with? msg "local branch already exists:") "local branch already exists")
        (when (str/starts-with? msg "remote branch already exists:") "remote branch already exists")
        (when (str/starts-with? msg dirty) dirty)
        (if (get-in item-facts [:execution :ready]) "completion failed" "item setup failed"))))

(defn- safe-obligation-reason
  "A checkpoint-safe reason for a derived failure obligation."
  [{:keys [type pid message]}]
  (case type
    :live-worker (str "worker process " pid " still running")
    :uncertain-liveness "uncertain worker liveness"
    :uncertain-side-effects "uncertain external side effects"
    :verify-failed "post-worker verification failed"
    :audit-log-error "audit log unreadable"
    :dirty-worktree dirty
    :state-drift "state drift"
    :stale-ready "item changed since verification"
    :claimed-by-other "claimed elsewhere"
    :needs-from-user "item has open questions"
    :manual-reconciliation "manual reconciliation required"
    (or message "item failed")))

(defn- probe-audit-state
  "Read structured Class 2 audit metadata from writes.log since the item's earliest recorded
  writes.log offset for this attempt chain, for entries matching this item's :by and :id."
  [ws {:keys [id grants execution] :as item-facts}]
  (when (and (interrupted? item-facts)
             (seq (class-2-worker-grants grants)))
    (let [offset (or (:first-writes-log-offset execution) (:writes-log-offset execution))
          by (:by execution)]
      (if (nil? offset)
        {:entries []}
        (try
          (let [entries (writes/read-audit-since ws offset)
                matching (filter #(and (= by (:by %)) (= id (:item %))) entries)]
            {:entries (mapv audit-entry-metadata matching)})
          (catch Exception e
            {:error (or (ex-message e) "could not read writes.log")}))))))

(defn- derive-all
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
                                                    (or (interrupted? it)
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
                         (when (and cursor (= (:id item-facts) (shared-branch-head-id (:items run) cursor local)))
                           (if (contains? @git-cache repo)
                             (@git-cache repo)
                             (let [st (probe-git-state run cursor)]
                               (swap! git-cache assoc repo st)
                               st))))

                       :own-branch
                       (let [wt (:worktree item-facts)
                             exec-dir (item-exec-dir item-facts)
                             fresh? (nil? (get-in item-facts [:execution :base-sha]))]
                         (cond
                           (and wt fresh?) nil
                           (contains? active-exec-dirs exec-dir) nil
                           (and (nil? wt) fresh? (contains? occupied-own-dirs exec-dir)) nil
                           :else (probe-own-branch-git-state run item-facts)))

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
                                                                        (run-finished-stages w-stage)
                                                                        (not (item-drifted? w-facts w-live)))]
                                                     (when-not finished?
                                                       {:id wid
                                                        :state (or (:state w-live) :in-progress)}))))
                                               (:waits live-item))]
                               (into base-unmet extra)))
                     git-state (when-not active? (git-for item-facts live-item))
                     audit-state (when-not active? (probe-audit-state ws item-facts))
                     d (derive-item-status {:run-id (:id run)
                                            :item-facts item-facts
                                            :items (:items run)
                                            :shared-branches (:shared-branches run)
                                            :live-item live-item
                                            :live-items local
                                            :unmet-waits unmet
                                            :now now
                                            :git-state git-state
                                            :audit-state audit-state
                                            :resume-opts resume-opts
                                            :active? active?})]
                 (assoc acc id (assoc d :live-item live-item))))
             {} (:order run)))))

(defn- try-lock!
  "Acquire an exclusive OS lock on channel, treating same-JVM OverlappingFileLockException
  identically to a busy lock."
  [^java.nio.channels.FileChannel channel]
  (try
    (.tryLock channel)
    (catch IllegalStateException e
      ;; OverlappingFileLockException extends IllegalStateException and is not exposed
      ;; by name in babashka's SCI class table.
      (if (= "java.nio.channels.OverlappingFileLockException" (.getName (class e)))
        nil
        (throw e)))))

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
                         (not (run-finished-stages (get-in item-facts [:completion :stage])))
                         live-it
                         (not (#{:done :dropped} (:state live-it))))
                  (assoc-in r [:items id :locks]
                            (derive-effective-locks! ws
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
                                              (= oid (shared-branch-head-id
                                                      (:items run)
                                                      (get-in run [:shared-branches (:repo it)])
                                                      live-map))))
                                     (and (= :own-branch (:mode it))
                                          (nil? (:worktree it))
                                          (or (seq (get locks-by-holder by))
                                              (let [cur-branch (try (git (:repo it) "branch" "--show-current")
                                                                    (catch Exception _ nil))]
                                                (and (= (:branch it) cur-branch)
                                                     (not (checkout-clean? (:workspace run) (:repo it)))))))))
                        dir)))))
          derived)))

(defn- overlay-failed-in-pass
  "Overlay per-item exceptions caught during this execute! pass onto derived statuses so
  failed items are never retried within the same pass and paused cursors are derived."
  [derived failed-in-pass]
  (reduce-kv (fn [acc fid {:keys [exception reason exit]}]
               (assoc acc fid {:status :failed
                               :reason :execution-failed
                               :exit exit
                               :obligations [{:type :execution-failed
                                              :message (ex-message exception)
                                              :reason reason}]}))
             derived
             failed-in-pass))

(defn- apply-failure-isolation!
  "Apply per-mode lock isolation after an item fails:
  - Items already in :completion :stage :completing keep their locks so resume's
    execute-finish-completing! can finish closing/blocking without losing lock ownership.
  - :no-repo keeps its :in-progress claim and releases ALL locks so independent items continue.
  - :own-branch (in-place) releases ALL locks when its working tree is clean, or retains ALL
    locks when dirty so the checkout is paused without leaving partial locks on resume.
  - :shared-branch keeps claim and ALL locks (pausing that checkout's cursor)."
  [ctx run item-facts]
  (let [mode (:mode item-facts)
        by (get-in item-facts [:execution :by])
        completing? (= :completing (get-in item-facts [:completion :stage]))
        release-all? (and (not completing?)
                          (or (= :no-repo mode)
                              (and (= :own-branch mode)
                                   (or (some? (:worktree item-facts))
                                       (checkout-clean? (:workspace run) (:repo item-facts))))))]
    (when (and release-all? by)
      (try
        (cmd/lock-release (assoc ctx :by by :args [] :opts {:all true}))
        (catch Exception _ nil)))))

(defn- record-item-failure!
  "Apply failure isolation and append/close the failed attempt in checkpoint history.
  Returns the failure record for failed-in-pass."
  [ctx run-atom save-lock id ^Throwable e]
  (let [saved @run-atom
        item-facts (get-in saved [:items id])
        reason (safe-failure-reason e item-facts)]
    (apply-failure-isolation! ctx saved item-facts)
    (swap-save! run-atom save-lock
                (fn [r]
                  (let [attempts (get-in r [:items id :history])]
                    (if (= :running (:outcome (peek attempts)))
                      (update-item-attempt r id {:outcome :failed
                                                 :ended (u/epoch-ms)
                                                 :failure reason})
                      (let [now (u/epoch-ms)]
                        (append-item-attempt r id {:by (get-in item-facts [:execution :by])
                                                   :started now
                                                   :ended now
                                                   :outcome :failed
                                                   :failure reason}))))))
    {:item-id id
     :exception e
     :reason reason
     :exit (or (u/exit-code e) u/exit-error)}))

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

(defn- launch-worker!
  "Launch the worker/verify/publish/complete pipeline for an already-acquired item on a
  background thread. Always pushes its outcome onto completion-q and cancels @current-watch
  in finally so the scheduler wakes immediately without waiting for safety-wake-ms."
  [ctx run-atom save-lock completion-q current-watch id owner claimed recover? retry-ctx]
  (future
    (let [outcome (atom {:item-id id :err nil})]
      (try
        (run-acquired-item! ctx run-atom save-lock id owner claimed recover? retry-ctx)
        (catch Throwable e
          (reset! outcome {:item-id id
                           :err (record-item-failure! ctx run-atom save-lock id e)}))
        (finally
          (.put ^LinkedBlockingQueue completion-q @outcome)
          (watch/cancel! @current-watch))))))

(defn- finalize-run!
  "Record terminal run status (:done, :paused, :waiting or :failed) once no active workers
  and no runnable items remain."
  [run-atom save-lock id derived failed-in-pass stop-requested?]
  (remove-empty-run-worktree-dir! (:worktree-dir @run-atom) id)
  (remove-empty-run-scratch-dir! id)
  (let [run @run-atom
        {:keys [status exit]} (derive-terminal-status (:order run) derived stop-requested?)]
    (case status
      (:done :paused)
      (let [final (swap-save! run-atom save-lock
                              #(-> % (assoc :status status) (dissoc :pid :failure)))]
        {:text (describe-run final) :data (run-summary final)})

      :waiting
      (let [final (swap-save! run-atom save-lock
                              #(-> % (assoc :status :waiting) (dissoc :pid :failure)))]
        (doseq [item-id (:order final)
                :let [d (get derived item-id)]
                :when (and (= :waiting (:status d)) (:detail d))]
          (u/warn! (:detail d)))
        {:text (describe-run final) :data (run-summary final) :exit exit})

      :failed
      (let [failed-ids (vec (filter #(= :failed (:status (get derived %))) (:order run)))
            derived-only-ids (vec (remove #(contains? failed-in-pass %) failed-ids))
            ;; Print dirty paths and append history for derived-only failures.
            _ (doseq [fid derived-only-ids
                      ob (:obligations (get derived fid))
                      :when (seq (:dirty-paths ob))]
                (warn-paths! "uncommitted changes" (map second (:dirty-paths ob))))
            now (u/epoch-ms)
            _ (when (seq derived-only-ids)
                (swap-save! run-atom save-lock
                            (fn [r]
                              (reduce (fn [acc fid]
                                        (let [ob (first (:obligations (get derived fid)))
                                              by (get-in acc [:items fid :execution :by])]
                                          (append-item-attempt acc fid
                                                               {:by by :started now :ended now
                                                                :outcome :failed
                                                                :failure (safe-obligation-reason ob)})))
                                      r derived-only-ids))))
            ;; Surface any secondary failures on stderr before failing with the primary one.
            first-id (first failed-ids)
            saved @run-atom
            _ (doseq [fid (rest failed-ids)
                      :let [msg (if-let [{:keys [exception]} (get failed-in-pass fid)]
                                  (or (::failure (ex-data exception)) (ex-message exception))
                                  (:message (first (:obligations (get derived fid)))))
                            wt (get-in saved [:items fid :worktree])
                            wt-note (when (and wt (fs/exists? wt) (not (str/includes? (str msg) wt)))
                                      (str " (worktree: " wt ")"))]]
                (u/warn! (str fid ": " msg wt-note)))]
        (if-let [{:keys [item-id exception]} (get failed-in-pass first-id)]
          (if-let [worker-reason (::failure (ex-data exception))]
            (let [failure (str worker-reason ". " (next-step saved item-id))
                  full-failure (str item-id ": " failure)]
              (swap-save! run-atom save-lock
                          #(-> % (assoc :status :failed :failure full-failure) (dissoc :pid)))
              (u/fail! exit full-failure))
            (let [wt (get-in saved [:items item-id :worktree])
                  safe (str item-id ": " (safe-failure-reason exception (get-in saved [:items item-id])))]
              (swap-save! run-atom save-lock
                          #(-> % (assoc :status :failed :failure safe) (dissoc :pid)))
              (when (and wt (fs/exists? wt) (not (str/includes? (str (ex-message exception)) wt)))
                (u/warn! (str item-id ": worktree preserved at " wt)))
              (u/warn! "Stopped. Inspect before agent resume" id)
              (if (= exit (u/exit-code exception))
                (throw exception)
                (u/fail! exit (ex-message exception)))))
          (let [first-ob (first (:obligations (get derived first-id)))
                msg (str first-id ": " (:message first-ob))
                wt (get-in saved [:items first-id :worktree])]
            (swap-save! run-atom save-lock
                        #(-> % (assoc :status :failed
                                      :failure (str first-id ": " (safe-obligation-reason first-ob)))
                             (dissoc :pid)))
            (when (and wt (fs/exists? wt) (not (str/includes? msg wt)))
              (u/warn! (str first-id ": worktree preserved at " wt)))
            (u/warn! "Stopped. Inspect before agent resume" id)
            (u/fail! exit msg)))))))

(defn- execute! [ctx id]
  ;; An OS lock also releases on a crash. Re-read inside it so concurrent resumes
  ;; cannot replay a stale checkpoint with the same claim owner.
  (fsx/ensure-dir! (folder))
  (with-open [channel (java.nio.channels.FileChannel/open
                       (path id ".lock")
                       (into-array java.nio.file.OpenOption
                                   [java.nio.file.StandardOpenOption/CREATE
                                    java.nio.file.StandardOpenOption/WRITE]))]
    (check! (try-lock! channel) "run already active")
    (let [ctx (assoc ctx :args [id])
          ws (:ws ctx)
          loaded (load-run ctx)
          _ (check! (not= :done (:status loaded)) "run already complete")
          _ (check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
          parallel (let [n (or (:parallel loaded) 1)]
                     (check! (and (integer? n) (<= 1 n 20))
                             "--parallel must be an integer from 1 to 20")
                     n)
          _ (worker/validate! loaded)
          initial-resume-opts (parse-resume-opts! ws loaded (:opts ctx))
          live-before (cmd/lookup-fn (files/load-all ws))
          _ (doseq [[item-id it] (:items loaded)
                    :let [finished? (and (run-finished-stages (get-in it [:completion :stage]))
                                         (not (item-drifted? it (live-before item-id))))
                          retrying? (contains? (:retry-item initial-resume-opts) item-id)
                          skipping? (contains? (:skip-item initial-resume-opts) item-id)]
                    :when (and (not skipping?) (or (not finished?) retrying?))]
              (check-item-grants! ws it (:no-mr loaded)))
          _ (when (some (fn [[item-id it]]
                          (let [finished? (and (run-finished-stages (get-in it [:completion :stage]))
                                               (not (item-drifted? it (live-before item-id))))
                                retrying? (contains? (:retry-item initial-resume-opts) item-id)
                                skipping? (contains? (:skip-item initial-resume-opts) item-id)]
                            (and (contains? (:grants it) :open-mr)
                                 (not skipping?)
                                 (or (not finished?) retrying?))))
                        (:items loaded))
              (parse-git-host-config! (get-in ws [:config :git-host])))
          _ (check-shared-branch-push-policy! (:items loaded) (:shared-branches loaded))
          _ (check-shared-branch-push-collisions! (:shared-branches loaded))
          ;; Re-derive live :pending locks from disk and persist immediately.
          refreshed (rederive-pending-locks! ws loaded)
          stop-file (path id ".stop")
          _ (fsx/delete! stop-file)
          locks-dir (:locks-dir ws)
          qdir (queue/queue-dir locks-dir)
          fair? (= :fifo (get-in ws [:config :fairness]))
          save-lock (Object.)
          run-atom (atom (save! (-> refreshed
                                    interrupt-running-attempts
                                    (dissoc :failure)
                                    (assoc :status :running :pid (u/pid)))))
          completion-q (LinkedBlockingQueue.)
          active-atom (atom {})
          current-watch (atom nil)
          waiters-atom (atom {})
          since-counter (atom 0)
          ;; Clean up any remaining runner queue entries on Ctrl-C / SIGTERM.
          hook (Thread. ^Runnable (fn [] (dequeue-all-waiters! waiters-atom)))]
      (.addShutdownHook (Runtime/getRuntime) hook)
      (try
        (loop [resume-opts initial-resume-opts
               active {}
               failed-in-pass {}
               warned-finished #{}]
          (reset! active-atom active)
          (let [[active failed-in-pass] (drain-completions! completion-q active failed-in-pass)
                _ (reset! active-atom active)
                stop-requested? (fs/exists? stop-file)
                _ (when stop-requested?
                    (dequeue-all-waiters! waiters-atom)
                    (reset! waiters-atom {}))
                run @run-atom
                active-ids (set (keys active))
                raw-derived (derive-all ctx ws run resume-opts active-ids failed-in-pass)
                derived (overlay-failed-in-pass raw-derived failed-in-pass)
                live-map (into {} (map (fn [[k v]] [k (:live-item v)])) raw-derived)
                new-warned (reduce (fn [seen item-id]
                                     (if-let [w (and (not (contains? seen item-id))
                                                     (:warning (get derived item-id)))]
                                       (do (u/warn! w) (conj seen item-id))
                                       seen))
                                   warned-finished (:order run))]
            (if stop-requested?
              ;; Stop requested: wait for in-flight workers to finish cleanly before finalizing.
              (if (seq active)
                (let [first-done (.take completion-q)
                      [active' failed'] (apply-completion [active failed-in-pass] first-done)
                      [active'' failed''] (drain-completions! completion-q active' failed')]
                  (recur resume-opts active'' failed'' new-warned))
                (finalize-run! run-atom save-lock id derived failed-in-pass true))
              (let [retained-locks (failed-retained-locks ws run derived)
                    retained-dirs (failed-retained-dirs ws run derived live-map)
                    init-locks (into retained-locks (mapcat :locks) (vals active))
                    init-dirs (into retained-dirs (keep :exec-dir) (vals active))
                    ;; Prune waiters that are no longer runnable or now conflict with active/failed items.
                    _ (doseq [[wid _] @waiters-atom
                              :let [d (get derived wid)
                                    it (get-in run [:items wid])
                                    cursor (when (= :shared-branch (:mode it))
                                             (get-in run [:shared-branches (:repo it)]))]]
                        (cond
                          (or (not= :runnable (:status d))
                              (not= :run-item (:action d))
                              (and cursor (shared-branch-paused? (:items run) cursor derived live-map)))
                          (drop-waiter! waiters-atom wid)

                          (or (>= (count active) parallel)
                              (some init-locks (try (item-locks-for ws run it (:live-item d))
                                                    (catch Exception _ (:locks it))))
                              (contains? init-dirs (item-exec-dir it)))
                          (dequeue-waiter! waiters-atom wid)))
                    ;; Scan :order to execute reconciliation actions and launch up to parallel workers.
                    {:keys [resume-opts active failed-in-pass active-locks active-dirs progressed? stopped?]}
                    (loop [[item-id & more] (:order run)
                           ro resume-opts
                           act active
                           fip failed-in-pass
                           al init-locks
                           ad init-dirs
                           prog? false]
                      (reset! active-atom act)
                      (if-not item-id
                        {:resume-opts ro :active act :failed-in-pass fip
                         :active-locks al :active-dirs ad :progressed? prog? :stopped? false}
                        (let [d (get derived item-id)
                              it (get-in run [:items item-id])
                              cursor (when (= :shared-branch (:mode it))
                                       (get-in run [:shared-branches (:repo it)]))
                              eligible? (and (= :runnable (:status d))
                                             (or (nil? cursor)
                                                 (not (shared-branch-paused? (:items run) cursor derived live-map))))]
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
                                            (apply-retry-reset! run-atom save-lock item-id live-item)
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
                                              :reconcile-opening (update ro :retry-item disj item-id)
                                              ro)
                                        err (try
                                              (case action
                                                :skip-item (execute-skip-item! ctx run-atom save-lock item-id live-item)
                                                :reconcile-external-finish (execute-reconcile-external! ctx run-atom save-lock item-id live-item)
                                                :reconcile-blocked-finished (execute-reconcile-blocked-finished! ctx run-atom save-lock item-id live-item)
                                                :reconcile-opening (execute-reconcile-opening! ctx run-atom save-lock item-id live-item (:retry? d))
                                                :finish-verified-closed (execute-finish-verified-closed! ctx run-atom save-lock item-id live-item)
                                                :finish-completing (execute-finish-completing! ctx run-atom save-lock item-id live-item))
                                              nil
                                              (catch Throwable e
                                                (record-item-failure! ctx run-atom save-lock item-id e)))]
                                    {:resume-opts ro' :active act
                                     :failed-in-pass (if err (assoc fip item-id err) fip)
                                     :active-locks al :active-dirs ad :progressed? true :stopped? false}))

                                ;; :run-item: skip if no free worker slot or conflicts with active/failed items.
                                (or (>= (count act) parallel) conflicts?)
                                (recur more ro act fip al ad prog?)

                                :else
                                (let [res (try
                                            (try-acquire-and-claim! ctx run-atom save-lock item-id waiters-atom since-counter)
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
                                          fut (launch-worker! ctx run-atom save-lock completion-q current-watch
                                                              item-id (:owner res) (:claimed res) recover?
                                                              {:side-effect-retry? side-effect-retry?
                                                               :audit-entries audit-entries})
                                          act' (assoc act item-id {:future fut
                                                                   :locks (:locks res)
                                                                   :exec-dir (:exec-dir res)
                                                                   :by (:owner res)})
                                          al' (into al (:locks res))
                                          ad' (cond-> ad (:exec-dir res) (conj (:exec-dir res)))]
                                      (recur more ro' act' fip al' ad' true))))))))))
                    ;; Slot-aware FIFO dequeuing: when full (active == N) or stopped, remove ALL
                    ;; waiting queue entries (preserving :since-ms) so external sessions are never
                    ;; blocked behind a runner with no free slot. Also dequeue any waiter that now
                    ;; conflicts with a newly launched active item.
                    _ (cond
                        stopped?
                        (do (dequeue-all-waiters! waiters-atom)
                            (reset! waiters-atom {}))

                        (>= (count active) parallel)
                        (dequeue-all-waiters! waiters-atom)

                        :else
                        (doseq [[wid w] @waiters-atom
                                :let [it (get-in run [:items wid])]]
                          (when (or (some active-locks (:locks w))
                                    (contains? active-dirs (item-exec-dir it)))
                            (dequeue-waiter! waiters-atom wid))))
                    ;; Eligible waiters that can sleep on external locks right now (free slot available).
                    sleeping-waiters (when (and (not stopped?) (< (count active) parallel))
                                       (vec (keep (fn [[wid w]]
                                                    (let [it (get-in run [:items wid])]
                                                      (when (and (:last-res w)
                                                                 (not (some active-locks (:locks w)))
                                                                 (not (contains? active-dirs (item-exec-dir it))))
                                                        w)))
                                                  @waiters-atom)))]
                (cond
                  ;; Immediately re-derive if anything progressed, stopped, or a worker already finished.
                  (or stopped? progressed? (not (.isEmpty completion-q)))
                  (recur resume-opts active failed-in-pass new-warned)

                  ;; Free slot + external-lock waiters: sleep on ONE shared cancellable watcher.
                  ;; Lazy watch/check-available! — runs with no lock contention never need a watcher tool.
                  (seq sleeping-waiters)
                  (do
                    (watch/check-available!)
                    (fsx/ensure-dir! locks-dir)
                    (when fair? (fsx/ensure-dir! qdir))
                    (let [h (watch/cancel-handle)
                          watch-dirs (if fair? [locks-dir qdir (folder)] [locks-dir (folder)])]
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
                          (reset! current-watch nil))))
                    (recur resume-opts active failed-in-pass new-warned))

                  ;; Active workers running (at capacity or no external waiters): block on completion-q.
                  (seq active)
                  (let [first-done (.take completion-q)
                        [active' failed'] (apply-completion [active failed-in-pass] first-done)
                        [active'' failed''] (drain-completions! completion-q active' failed')]
                    (recur resume-opts active'' failed'' new-warned))

                  ;; No active workers, no runnable items, no external-lock waiters: done!
                  :else
                  (finalize-run! run-atom save-lock id derived failed-in-pass false))))))
        (catch Throwable e
          ;; Never exit with-open (dropping <run-id>.lock) while background workers are still
          ;; running, and never leave the checkpoint stuck at :status :running.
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
          (remove-empty-run-worktree-dir! (:worktree-dir @run-atom) id)
          (remove-empty-run-scratch-dir! id)
          (when (= :running (:status @run-atom))
            (try
              (let [reason (or (::safe-reason (ex-data e))
                               (when (u/exit-code e) (ex-message e))
                               "scheduler error")]
                (swap-save! run-atom save-lock
                            #(-> % (assoc :status :failed :failure reason) (dissoc :pid))))
              (catch Throwable _ nil)))
          (throw e))
        (finally
          (dequeue-all-waiters! waiters-atom)
          (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch Exception _ nil)))))))

(defn start
  "Record a planned run and execute it in the foreground."
  [ctx]
  (check! (not (get-in ctx [:opts :q])) "agent execution requires network access")
  (let [ws (cmd/ws! ctx)
        {:keys [workspace shared-branches] :as planned} (plan ctx)
        ;; Verify clean working tree and remote consistency on every shared branch before
        ;; creating a checkpoint file.
        checked-branches
        (into {}
              (map (fn [[checkout-id {:keys [repo branch push?] :as cursor}]]
                     (let [target {:repo repo :branch branch :workspace workspace :push? push?}
                           sha (head target)
                           upstream (remote target)]
                       (when (seq upstream)
                         (check! (= sha upstream) "local and remote branch heads differ"))
                       [checkout-id (assoc cursor :head sha :upstream upstream)])))
              shared-branches)
        _ (warn-done-at-policy! ws planned)
        id (str (random-uuid))
        now (u/epoch-ms)
        items-with-worktrees
        (if (:worktrees planned)
          (into {}
                (map (fn [[item-id it]]
                       [item-id (if (= :own-branch (:mode it))
                                  (assoc it :worktree (planned-worktree-path (:worktree-dir planned) id item-id))
                                  it)]))
                (:items planned))
          (:items planned))]
    (fsx/ensure-dir! (folder))
    (save! (-> planned
               (dissoc :mr :warnings)
               (assoc :id id
                      :status :new
                      :started now
                      :updated now
                      :items items-with-worktrees
                      :shared-branches checked-branches)))
    (execute! ctx id)))

(defn resume
  "Continue a paused, waiting, failed or interrupted run from its saved checkpoint."
  [ctx]
  (execute! ctx (:id (load-run ctx))))
