(ns taskdock.batch-branch-mr-test
  "Tests for --branch-per-item, --worktrees isolation, runner-opened merge requests, and crash-safe MR publication recovery."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as bstore]
            [taskdock.batch-test-util :refer [check-git-guidance command latest newest finished-count item-by report resume-draft set-done-at! init-git-repo! git-in ready-in clone-remote! init-bare-and-clone! path-in-dir?]]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.githost.write :as mr-write]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.queue :as queue]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

(def ^:private fake-mr-users {21 "alice" 22 "bob" 23 "carol"})

(defn- fake-mr-server
  "Stateful fake GitHub / GitLab HTTP server for batch open-mr tests.
  State atom keys:
  - :mrs        vector of stored MR maps (raw host format)
  - :next-num   next MR/PR number (default 12)
  - :head-sha   override head SHA returned on created/read MRs (or function of branch)
  - :post-mode  nil (201) | :422 | :503 | :503-after-create | :reject-reviewers | :drop-reviewer
  - :verify-fail? when true, GET detail returns mismatched title
  - :before-post  optional (fn [] ...) called on POST before handling"
  [kind state {:keys [uri method query json]}]
  (let [gitlab? (= :gitlab kind)
        project (if gitlab? "/api/v4/projects/group%2Fproject" "/api/v3/repos/owner/repo")
        list-path (str project (if gitlab? "/merge_requests" "/pulls"))
        params (tu/query-params query)
        head-sha-for (fn [branch]
                       (let [h (:head-sha @state)]
                         (cond
                           (fn? h) (h branch)
                           (string? h) h
                           :else "0123456789abcdef0123456789abcdef01234567")))
        build-mr (fn [num body]
                   (if gitlab?
                     (let [title (:title body)
                           draft? (str/starts-with? (str title) "Draft: ")
                           asgn (mapv (fn [id] {:id id :username (fake-mr-users id)}) (:assignee_ids body))
                           revs (cond->> (mapv (fn [id] {:id id :username (fake-mr-users id)}) (:reviewer_ids body))
                                  (= :drop-reviewer (:post-mode @state)) (take 1)
                                  true vec)]
                       {:iid num
                        :state "opened"
                        :title title
                        :description (str/trimr (or (:description body) ""))
                        :draft draft?
                        :source_branch (:source_branch body)
                        :target_branch (:target_branch body)
                        :source_project_id 6
                        :target_project_id 6
                        :sha (head-sha-for (:source_branch body))
                        :web_url (str "https://example.com/group/project/-/merge_requests/" num)
                        :assignees asgn
                        :reviewers revs})
                     {:number num
                      :node_id (str "PR_" num)
                      :state "open"
                      :title (:title body)
                      :body (:body body)
                      :draft (boolean (:draft body))
                      :html_url (str "https://example.com/owner/repo/pull/" num)
                      :head {:ref (:head body)
                             :sha (head-sha-for (:head body))
                             :repo {:full_name "owner/repo"}}
                      :base {:ref (:base body)
                             :repo {:full_name "owner/repo"}}
                      :assignees []
                      :requested_reviewers []}))]
    (cond
      ;; User lookups
      (= [uri method] ["/api/v4/users" :get])
      (let [u (str/lower-case (or (get params "username") ""))
            matches (into [] (keep (fn [[id nm]]
                                     (when (= u nm) {:id id :username nm})))
                          fake-mr-users)]
        [200 matches])

      (and (not gitlab?) (= method :get) (str/starts-with? uri "/api/v3/users/"))
      (let [u (str/lower-case (last (str/split uri #"/")))
            id (some (fn [[i nm]] (when (= u nm) i)) fake-mr-users)]
        (if id [200 {:id id :login u :type "User"}] [404 {}]))

      ;; Project / repo metadata
      (= [uri method] [project :get])
      [200 {:id 6 :default_branch "main"}]

      ;; List MRs / PRs (used by open-target and reconcile-open!)
      (= [uri method] [list-path :get])
      (let [st-filter (get params "state")
            src-filter (if gitlab?
                         (get params "source_branch")
                         (some-> (get params "head") (str/split #":" 2) second))
            tgt-filter (if gitlab? (get params "target_branch") (get params "base"))
            rows (filterv (fn [mr]
                            (let [mr-src (if gitlab? (:source_branch mr) (get-in mr [:head :ref]))
                                  mr-tgt (if gitlab? (:target_branch mr) (get-in mr [:base :ref]))
                                  mr-open? (if gitlab? (= "opened" (:state mr)) (= "open" (:state mr)))]
                              (and (or (nil? src-filter) (= src-filter mr-src))
                                   (or (nil? tgt-filter) (= tgt-filter mr-tgt))
                                   (or (nil? st-filter) (= "all" st-filter)
                                       (and (#{"open" "opened"} st-filter) mr-open?)))))
                          (or (:mrs @state) []))]
        [200 rows])

      ;; Create MR / PR
      (= [uri method] [list-path :post])
      (do
        (when-let [f (:before-post @state)] (f))
        (case (:post-mode @state)
          :422 [422 {:message "Validation failed"}]
          :503 [503 {:message "Service unavailable"}]
          :503-after-create
          (let [num (or (:next-num @state) 12)
                mr (build-mr num json)]
            (swap! state #(-> % (update :mrs (fnil conj []) mr) (assoc :next-num (inc num))))
            [503 {:message "Gateway timeout after create"}])
          (let [num (or (:next-num @state) 12)
                mr (build-mr num json)]
            (swap! state #(-> % (update :mrs (fnil conj []) mr) (assoc :next-num (inc num))))
            [201 mr])))

      ;; GitHub assignees follow-up PATCH /issues/:num
      (and (not gitlab?) (= method :patch)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote project) "/issues/(\\d+)")) uri))
      (let [num (parse-long (last (str/split uri #"/")))]
        (swap! state update :mrs
               (fn [mrs]
                 (mapv #(if (= num (:number %))
                          (assoc % :assignees (mapv (fn [u] {:login u}) (:assignees json)))
                          %)
                       mrs)))
        [200 {}])

      ;; GitHub reviewers follow-up POST /pulls/:num/requested_reviewers
      (and (not gitlab?) (= method :post)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote list-path) "/(\\d+)/requested_reviewers")) uri))
      (if (= :reject-reviewers (:post-mode @state))
        [422 {:message "Reviewer rejected"}]
        (let [[_ num-s] (re-find #"/pulls/(\d+)/requested_reviewers$" uri)
              num (parse-long num-s)]
          (swap! state update :mrs
                 (fn [mrs]
                   (mapv #(if (= num (:number %))
                            (assoc % :requested_reviewers (mapv (fn [u] {:login u}) (:reviewers json)))
                            %)
                         mrs)))
          [200 {}]))

      ;; Single MR / PR GET (used by verify-mr!)
      (and (= method :get)
           (re-matches (re-pattern (str (java.util.regex.Pattern/quote list-path) "/(\\d+)")) uri))
      (let [num (parse-long (last (str/split uri #"/")))
            mr (some #(when (= num (if gitlab? (:iid %) (:number %))) %) (:mrs @state))]
        (if mr
          (let [live-mr (if (fn? (:head-sha @state))
                          (if gitlab?
                            (assoc mr :sha (head-sha-for (:source_branch mr)))
                            (assoc-in mr [:head :sha] (head-sha-for (get-in mr [:head :ref]))))
                          mr)]
            [200 (cond-> live-mr
                   (:verify-fail? @state) (assoc :title "Tampered title on host"))])
          [404 {}]))

      :else [404 {}])))

(defn- host-cfg-for
  "Build :git-host config map for a fake server on kind (:github | :gitlab)."
  [kind srv]
  (if (= :gitlab kind)
    {:adapter :gitlab :base-url (:url srv)}
    {:adapter :github :base-url (str (:url srv) "/api/v3") :token-env "PATH"}))

(defn- fake-remote-url-for
  "Build the HTTP remote URL matching fake server `srv` and `kind`."
  [kind srv]
  (str (:url srv) (if (= :gitlab kind) "/group/project.git" "/owner/repo.git")))

(deftest branch-per-item-strategy-validation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            backend (init-git-repo! (fs/path repos-parent "backend") "main")
            unregistered (init-git-repo! (tu/temp-dir) "main")
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                       :gates {:grantable [:commit :push :open-mr]}}})
            _ (add! root "plain repo task" "--checkout" "backend")
            _ (add! root "explicit branch" "--checkout" "backend" "--branch" "feat/explicit")
            _ (add! root "explicit base" "--checkout" "backend" "--base" "main")
            _ (add! root "no-repo task" "--checkout" "none")
            _ (add! root "no-repo with branch" "--checkout" "none" "--branch" "feat/bad")
            _ (add! root "no-repo with base" "--checkout" "none" "--base" "main")
            _ (add! root "cwd fallback task")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))
            start-cmd (fn [& args] (apply command root "run" "codex" args))]
        (binding [config/*cwd* outside]
          (testing "strategy flags and item Branch:/Base: require explicit --branch-per-item"
            (doseq [[args expected]
                    [[["--branch" "main" "--branch-per-item" "--items" "T1" "--grant" "commit"]
                      "cannot combine --branch and --branch-per-item"]
                     [["--no-repo" "--branch-per-item" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--branch-prefix" "feat/" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--base" "main" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--branch-prefix" "feat/" "--items" "T1" "--grant" "commit"]
                      "--branch-prefix requires --branch-per-item"]
                     [["--branch" "main" "--branch-prefix" "feat/" "--items" "T1" "--grant" "commit"]
                      "--branch-prefix requires --branch-per-item"]
                     [["--base" "main" "--items" "T1" "--grant" "commit"]
                      "--base requires --branch-per-item"]
                     [["--branch" "main" "--base" "main" "--items" "T1" "--grant" "commit"]
                      "--base requires --branch-per-item"]
                     [["--items" "T1" "--grant" "commit"]
                      "require --branch NAME or --branch-per-item"]
                     ;; Item Branch:/Base: NEVER implicitly activate --branch-per-item.
                     [["--items" "T2" "--grant" "commit"]
                      "sets Branch which requires --branch-per-item"]
                     [["--items" "T3" "--grant" "commit"]
                      "sets Base which requires --branch-per-item"]
                     [["--branch" "main" "--items" "T2" "--grant" "commit"]
                      "sets Branch which requires --branch-per-item"]
                     [["--branch" "main" "--items" "T3" "--grant" "commit"]
                      "sets Base which requires --branch-per-item"]
                     ;; Item Branch:/Base: refused on :no-repo items even inside a mixed --branch-per-item run.
                     [["--branch-per-item" "--base" "main" "--items" "T1,T5"
                       "--grant" "T1=commit" "--grant" "T5=none"]
                      "T5 is repo-free and cannot set Branch"]
                     [["--branch-per-item" "--base" "main" "--items" "T1,T6"
                       "--grant" "T1=commit" "--grant" "T6=none"]
                      "T6 is repo-free and cannot set Base"]
                     ;; open-mr guards.
                     [["--branch" "main" "--items" "T1" "--grant" "commit,push,open-mr"]
                      "open-mr requires --branch-per-item"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,open-mr"]
                      "open-mr requires push"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr" "--no-mr"]
                      "cannot combine --no-mr with open-mr"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr"]
                      "open-mr requires :git-host :adapter"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r]))))))

          (testing "draft output columns for --branch-per-item and Layer 4 cwd fallback"
            (let [r (draft "--branch-per-item" "--base" "main" "--branch-prefix" "feat/"
                           "--items" "T1,T4" "--grant" "T1=commit" "--grant" "T4=none")
                  j (json/parse-string
                     (:out (draft "--branch-per-item" "--base" "main" "--branch-prefix" "feat/"
                                  "--items" "T1,T4" "--grant" "T1=commit" "--grant" "T4=none" "--json"))
                     true)]
              (is (zero? (:exit r)) r)
              (is (str/includes? (:out r) "own-branch/backend"))
              (is (str/includes? (:out r) "feat/plain-repo-task"))
              (is (str/includes? (:out r) "main"))
              (is (= "own-branch" (:strategy j)))
              (is (= "feat/plain-repo-task" (get-in j [:items :T1 :branch])))
              (is (= "main" (get-in j [:items :T1 :base])))
              (is (= backend (get-in j [:items :T1 :repo]))))
            ;; Layer 4 cwd fallback activates under --branch-per-item.
            (binding [config/*cwd* unregistered]
              (let [r (draft "--branch-per-item" "--base" "main" "--items" "T7" "--grant" "commit" "--json")
                    j (json/parse-string (:out r) true)]
                (is (zero? (:exit r)) r)
                (is (= unregistered (get-in j [:items :T7 :repo])))
                (is (nil? (get-in j [:items :T7 :checkout])))
                (is (= "cwd-fallback-task" (get-in j [:items :T7 :branch])))))))))))

(deftest branch-per-item-naming-and-deduplication
  (when (fs/which "git")
    (testing "ticket refs, title slugging, version tags, empty-slug refusal, --branch-prefix, and check-ref-format"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              ;; T1: single Jira ticket + version tag stripped
              _ (add! root "Fix: Handle empty response (W01, 9.1)" "--checkout" "backend" "--related" "PROJ-123")
              ;; T2: single GitHub ticket
              _ (add! root "Add retry logic" "--checkout" "backend" "--related" "org/repo#42")
              ;; T3: single Redmine ticket + non-ASCII title -> ticket slug alone
              _ (add! root "日本語タイトル (W02)" "--checkout" "backend" "--related" "#99")
              ;; T4: multiple tickets -> title slug only
              _ (add! root "Unify cache (9.1)" "--checkout" "backend" "--related" "PROJ-123" "--related" "PROJ-456")
              ;; T5: no ticket -> title slug only
              _ (add! root "Clean up logs" "--checkout" "backend")
              ;; T6, T7, T8: empty slug cases (punctuation, non-ASCII, version-tag only)
              _ (add! root "!!! --- ???" "--checkout" "backend")
              _ (add! root "日本語のみ" "--checkout" "backend")
              _ (add! root "(W01)" "--checkout" "backend")
              ;; T9: explicit Branch override (not prefixed by --branch-prefix)
              _ (add! root "日本語のみ" "--checkout" "backend" "--branch" "custom/manual-branch")
              ;; T10, T11, T12: invalid explicit Branch names
              _ (add! root "bad dots" "--checkout" "backend" "--branch" "bad..name")
              _ (add! root "bad head" "--checkout" "backend" "--branch" "HEAD")
              _ (add! root "bad dash" "--checkout" "backend" "--branch" "-leading-dash")
              draft (fn [& args] (apply command root "run" "draft" "codex" "--branch-per-item" "--base" "main" args))
              start-cmd (fn [& args] (apply command root "run" "codex" "--branch-per-item" "--base" "main" args))]
          (binding [config/*cwd* outside]
            (let [r (draft "--branch-prefix" "fix/" "--items" "T1-T5,T9" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "fix/proj-123-fix-handle-empty-response" (get-in j [:items :T1 :branch])))
              (is (= "fix/org-repo-42-add-retry-logic" (get-in j [:items :T2 :branch])))
              (is (= "fix/99" (get-in j [:items :T3 :branch])))
              (is (= "fix/unify-cache" (get-in j [:items :T4 :branch])))
              (is (= "fix/clean-up-logs" (get-in j [:items :T5 :branch])))
              (is (= "custom/manual-branch" (get-in j [:items :T9 :branch]))))
            ;; Empty slug refused in both draft and start — never falls back to T6/T7/T8 or bare prefix.
            (doseq [id ["T6" "T7" "T8"]
                    f [draft start-cmd]
                    extra [[] ["--branch-prefix" "fix/"]]]
              (let [r (apply f (concat extra ["--items" id "--grant" "commit"]))]
                (is (= 1 (:exit r)) (pr-str [id extra r]))
                (is (str/includes? (:err r) "empty title slug") (pr-str [id extra r]))
                (is (str/includes? (:err r) "Branch:") (pr-str [id extra r]))))
            ;; Invalid --branch-prefix refused upfront in draft and start.
            (doseq [bad ["bad..prefix/" "-bad/" "feat//"]
                    f [draft start-cmd]]
              (let [r (f "--branch-prefix" bad "--items" "T5" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [bad r]))
                (is (str/includes? (:err r) "invalid --branch-prefix") (pr-str [bad r]))))
            ;; Invalid explicit Branch: refused in draft and start.
            (doseq [id ["T10" "T11" "T12"]
                    f [draft start-cmd]]
              (let [r (f "--items" id "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [id r]))
                (is (str/includes? (:err r) "invalid Branch name") (pr-str [id r]))))
            ;; Existing local branch refused in draft and start.
            (git-in backend "branch" "fix/clean-up-logs" "main")
            (doseq [f [draft start-cmd]]
              (let [r (f "--branch-prefix" "fix/" "--items" "T5" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "local branch already exists: fix/clean-up-logs") r)))))))

    (testing "60-char truncation-safe -N dedup across --git-common-dir and publication identity, and NO collision across distinct forks"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-shared (tu/temp-dir)
              remote-fork (tu/temp-dir)
              clone-a (init-bare-and-clone! remote-shared (fs/path repos-parent "clone-a") "main")
              ;; clone-b: independent clone pushing to the SAME remote-shared!
              clone-b (clone-remote! remote-shared (fs/path repos-parent "clone-b"))
              ;; clone-fork: independent clone pushing to a DIFFERENT remote-fork!
              clone-fork (init-bare-and-clone! remote-fork (fs/path repos-parent "clone-fork") "main")
              ;; wt-a: linked worktree of clone-a (shares --git-common-dir with clone-a!)
              wt-a-path (fs/path repos-parent "wt-a")
              _ (git-in clone-a "worktree" "add" "-q" "-b" "wt-seed" (str wt-a-path) "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              long-title "Implement an extraordinarily verbose feature name that clearly exceeds sixty characters"
              ;; T1, T2, T3: same long title on clone-a, wt-a (shared --git-common-dir), and clone-b (shared push URL).
              _ (add! root long-title "--checkout" "clone-a")
              _ (add! root long-title "--checkout" "wt-a")
              _ (add! root long-title "--checkout" "clone-b")
              ;; T4: same long title on clone-fork (distinct git-common-dir AND distinct push URL -> NO collision!).
              _ (add! root long-title "--checkout" "clone-fork")
              ;; T5, T6, T7: collision with an explicit Branch: name in the same identity group.
              _ (add! root "same task" "--checkout" "clone-a")
              _ (add! root "same task" "--checkout" "clone-a")
              _ (add! root "explicit clash" "--checkout" "clone-a" "--branch" "same-task-2")
              ;; T8, T9, T10: duplicate explicit Branch: tests.
              _ (add! root "dup 1" "--checkout" "clone-a" "--branch" "shared-explicit")
              _ (add! root "dup 2" "--checkout" "clone-b" "--branch" "shared-explicit")
              _ (add! root "dup 3" "--checkout" "clone-fork" "--branch" "shared-explicit")
              draft (fn [& args] (apply command root "run" "draft" "codex" "--branch-per-item" "--base" "origin/main" args))]
          (binding [config/*cwd* outside]
            (let [r (draft "--items" "T1,T2,T3,T4" "--grant" "commit,push" "--json")
                  j (json/parse-string (:out r) true)
                  b1 (get-in j [:items :T1 :branch])
                  b2 (get-in j [:items :T2 :branch])
                  b3 (get-in j [:items :T3 :branch])
                  b4 (get-in j [:items :T4 :branch])]
              (is (zero? (:exit r)) r)
              (is (<= (count b1) 60) b1)
              (is (<= (count b2) 60) b2)
              (is (<= (count b3) 60) b3)
              (is (str/ends-with? b2 "-2") b2)
              (is (str/ends-with? b3 "-3") b3)
              (is (not (str/includes? b2 "--2")) b2)
              (is (not (str/includes? b3 "--3")) b3)
              (is (= 3 (count (set [b1 b2 b3]))))
              ;; clone-fork pushes to a different remote -> does NOT collide with clone-a/wt-a/clone-b!
              (is (= b1 b4)))
            ;; Generated names avoid colliding with explicit Branch: in the same identity group (T7 reserves same-task-2).
            (let [r (draft "--items" "T5,T6,T7" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "same-task" (get-in j [:items :T5 :branch])))
              (is (= "same-task-3" (get-in j [:items :T6 :branch])))
              (is (= "same-task-2" (get-in j [:items :T7 :branch]))))
            ;; Duplicate explicit Branch: across independent clones pushing to the SAME remote is rejected.
            (let [r (draft "--items" "T8,T9" "--grant" "commit,push")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "duplicate Branch name shared-explicit") r))
            ;; Duplicate explicit Branch: across independent clones pushing to DIFFERENT forks is allowed!
            (let [r (draft "--items" "T8,T10" "--grant" "commit,push" "--json")]
              (is (zero? (:exit r)) r))
            ;; Without :push, clone-a and clone-b have distinct git-common-dir and no publication identity -> allowed!
            (let [r (draft "--items" "T8,T9" "--grant" "commit" "--json")]
              (is (zero? (:exit r)) r))
            ;; Existing remote branch on push URL is refused before creating local branch or launching worker.
            (git-in clone-a "push" "-q" "origin" "HEAD:refs/heads/same-task")
            (with-redefs [worker/run (fn [& _] (is false "must not start worker when remote branch exists"))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "origin/main"
                               "--items" "T5" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "remote branch already exists: same-task") r)
                ;; Local branch was never created!
                (is (not (zero? (:exit (p/sh {:dir clone-a} "git" "show-ref" "--verify" "--quiet" "refs/heads/same-task")))))
                (is (some? clone-b))
                (is (some? clone-fork))))))))))

(deftest branch-per-item-base-resolution-and-fetch-push-separation
  (when (fs/which "git")
    (testing "base ref precedence (--base > Base: > origin/HEAD), missing origin/HEAD refusal, and offline commit-only run"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-a (tu/temp-dir)
              remote-b (tu/temp-dir)
              repo-a (init-bare-and-clone! remote-a (fs/path repos-parent "repo-a") "main")
              repo-b (init-bare-and-clone! remote-b (fs/path repos-parent "repo-b") "master")
              offline-repo (init-git-repo! (fs/path repos-parent "offline") "trunk")
              _ (git-in offline-repo "tag" "v1.0")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "uses origin head a" "--checkout" "repo-a")
              _ (add! root "uses origin head b" "--checkout" "repo-b")
              _ (add! root "uses item base" "--checkout" "repo-a" "--base" "main")
              _ (add! root "offline local base" "--checkout" "offline" "--base" "v1.0")
              _ (add! root "offline no base" "--checkout" "offline")]
          (binding [config/*cwd* outside]
            ;; Multi-repo origin/HEAD resolution: repo-a -> origin/main, repo-b -> origin/master; T3 uses Base: main.
            (let [r (command root "run" "draft" "codex" "--branch-per-item"
                             "--items" "T1,T2,T3" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "origin/main" (get-in j [:items :T1 :base])))
              (is (= "origin/master" (get-in j [:items :T2 :base])))
              (is (= "main" (get-in j [:items :T3 :base]))))
            ;; Explicit --base overrides both item Base: and origin/HEAD.
            (let [r (command root "run" "draft" "codex" "--branch-per-item" "--base" "origin/main"
                             "--items" "T1,T3" "--grant" "commit" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "origin/main" (get-in j [:items :T1 :base])))
              (is (= "origin/main" (get-in j [:items :T3 :base]))))
            ;; Missing origin/HEAD with no --base and no Base: fails cleanly in draft and start.
            (doseq [sub [["run" "draft" "codex" "--branch-per-item" "--items" "T5" "--grant" "commit"]
                         ["run" "codex" "--branch-per-item" "--items" "T5" "--grant" "commit"]]]
              (let [r (apply command root sub)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "origin/HEAD is not set") r)
                (is (str/includes? (:err r) "git remote set-head origin -a") r)))
            ;; Offline commit-only run with local tag Base: v1.0 works with ZERO remotes configured!
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (is (= "feat/offline-local-base" branch))
                                       (spit (str (fs/path repo "work.txt")) "hello\n")
                                       (git-in repo "add" "work.txt")
                                       (git-in repo "commit" "-qm" "add work")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--branch-prefix" "feat/"
                               "--items" "T4" "--grant" "commit")
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= "feat/*" (:target run)))
                (is (= (git-in offline-repo "rev-parse" "v1.0^{commit}")
                       (git-in offline-repo "rev-parse" "feat/offline-local-base^")))
                (is (some? repo-a))
                (is (some? repo-b))))))))

    (testing "separate fetch URL and push URL: fetches base from fetch URL, checks and pushes to push URL via TASKDOCK_PUSH_URL"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              fetch-remote (tu/temp-dir)
              push-remote (tu/temp-dir)
              _ (git-in push-remote "init" "--bare" "-q")
              work (init-bare-and-clone! fetch-remote (fs/path repos-parent "work") "main")
              ;; Configure separate push URL on origin.
              _ (git-in work "remote" "set-url" "--push" "origin" push-remote)
              ;; Advance fetch-remote/main via a separate clone so runtime fetch MUST pull from fetch-remote!
              upstream-clone (tu/temp-dir)
              _ (git-in (fs/parent upstream-clone) "clone" "-q" fetch-remote upstream-clone)
              _ (git-in upstream-clone "config" "user.name" "alice")
              _ (git-in upstream-clone "config" "user.email" "alice@example.com")
              _ (git-in upstream-clone "config" "commit.gpgsign" "false")
              _ (spit (str (fs/path upstream-clone "upstream.txt")) "from fetch-remote\n")
              _ (git-in upstream-clone "add" "upstream.txt")
              _ (git-in upstream-clone "commit" "-qm" "upstream update")
              _ (git-in upstream-clone "push" "-q" "origin" "main")
              expected-base (git-in fetch-remote "rev-parse" "refs/heads/main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "separate urls" "--checkout" "work")
              _ (add! root "already on push remote" "--checkout" "work")]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (is (= "separate-urls" branch))
                                       (is (fs/exists? (fs/path repo "upstream.txt"))
                                           "base must be fetched from fetch URL before creating branch")
                                       (is (= expected-base (git-in repo "rev-parse" "HEAD")))
                                       (spit (str (fs/path repo "change.txt")) "pushed\n")
                                       (git-in repo "add" "change.txt")
                                       (git-in repo "commit" "-qm" "my change")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1" "--grant" "commit,push")
                    run (latest root)
                    pushed-sha (git-in push-remote "rev-parse" "refs/heads/separate-urls")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= "own-branch" (:target run)))
                (is (= (git-in work "rev-parse" "refs/heads/separate-urls") pushed-sha))
                ;; fetch-remote must NOT have received the pushed branch!
                (is (not (zero? (:exit (p/sh {:dir fetch-remote} "git" "show-ref" "--verify" "--quiet"
                                             "refs/heads/separate-urls")))))))
            ;; Remote branch existing ONLY on push-remote (checked via TASKDOCK_PUSH_URL) is refused!
            (git-in work "push" "-q" push-remote "HEAD:refs/heads/already-on-push-remote")
            (with-redefs [worker/run (fn [& _] (is false "must not start worker when push remote already has branch"))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "remote branch already exists: already-on-push-remote") r)))
            ;; Multiple push URLs on origin are refused in draft when :push is granted.
            (add! root "multi push url" "--checkout" "work")
            (let [push-remote-2 (tu/temp-dir)]
              (git-in push-remote-2 "init" "--bare" "-q")
              (git-in work "remote" "set-url" "--add" "--push" "origin" push-remote-2)
              (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T3" "--grant" "commit,push")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "origin must have exactly one push URL") r)))))))))

(deftest branch-per-item-dependent-items-and-resume-updated-base
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            remote (tu/temp-dir)
            backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
            outside (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                       :done-at :mr-merged}})
            ws (config/load-workspace root {} nil)
            _ (add! root "first feature" "--checkout" "backend" "--base" "origin/main")
            _ (add! root "second feature" "--checkout" "backend" "--base" "origin/main" "--waits-on" "T1")]
        (binding [config/*cwd* outside]
          ;; Accepted in draft (with done-at warning).
          (let [d (command root "run" "draft" "codex" "--branch-per-item"
                           "--items" "T1,T2" "--grant" "commit,push")]
            (is (zero? (:exit d)) d)
            (is (str/includes? (:err d) "done-at is mr-merged")))
          ;; Run: T1 commits, pushes, blocks awaiting merge; T2 stays :waiting (exit 2).
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (is (= "T1" item) "T2 must not run while T1 is blocked")
                                     (spit (str (fs/path repo "t1.txt")) "feature 1\n")
                                     (git-in repo "add" "t1.txt")
                                     (git-in repo "commit" "-qm" "implement T1")
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item"
                             "--items" "T1,T2" "--grant" "commit,push")
                  run (latest root)]
              (is (= u/exit-unavailable (:exit r)) r)
              (is (= "waiting" (:status run)))
              (is (= :blocked (:state (files/get-item! ws "T1"))))
              (is (= :open (:state (files/get-item! ws "T2"))))
              (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                      "refs/heads/first-feature"))))))
          ;; Simulate squash-merge of T1 onto origin/main (new SHA, different from T1's branch commit)
          ;; and close T1 as :done.
          (let [merger (tu/temp-dir)]
            (git-in (fs/parent merger) "clone" "-q" remote merger)
            (git-in merger "config" "user.name" "alice")
            (git-in merger "config" "user.email" "alice@example.com")
            (git-in merger "config" "commit.gpgsign" "false")
            (spit (str (fs/path merger "t1.txt")) "feature 1 squashed\n")
            (git-in merger "add" "t1.txt")
            (git-in merger "commit" "-qm" "squash merge T1")
            (git-in merger "push" "-q" "origin" "main"))
          (let [updated-main (git-in remote "rev-parse" "refs/heads/main")
                run-id (:id (latest root))]
            (is (zero? (:exit (run-cli "unblock" "T1" "--root" root))))
            (is (zero? (:exit (run-cli "claim" "T1" "--root" root "--by" "human-1"))))
            (is (zero? (:exit (run-cli "done" "T1" "--root" root "--by" "human-1" "--result" "squash merged"))))
            ;; Switch done-at to :push so T2 closes :done once pushed.
            (set-done-at! root :push)
            ;; agent resume fetches updated origin/main and runs T2 from updated-main!
            (with-redefs [worker/run (fn [{:keys [item repo branch]} _]
                                       (is (= "T2" item))
                                       (is (= "second-feature" branch))
                                       (is (= updated-main (git-in repo "rev-parse" "HEAD"))
                                           "T2 must branch from fetched squash-merged origin/main")
                                       (is (= "feature 1 squashed\n" (slurp (str (fs/path repo "t1.txt")))))
                                       (spit (str (fs/path repo "t2.txt")) "feature 2\n")
                                       (git-in repo "add" "t2.txt")
                                       (git-in repo "commit" "-qm" "implement T2")
                                       (ready-in repo))]
              (let [r (command root "resume" run-id)
                    run (latest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (= updated-main (git-in backend "rev-parse" "refs/heads/second-feature^")))
                (is (= (git-in backend "rev-parse" "refs/heads/second-feature")
                       (git-in remote "rev-parse" "refs/heads/second-feature")))))))))))

(defn- advance-target! [upstream branch path]
  (spit (str (fs/path upstream path)) "upstream\n")
  (git-in upstream "add" path)
  (git-in upstream "commit" "-qm" "Advance target")
  (git-in upstream "push" "-q" "origin" (str "HEAD:refs/heads/" branch))
  (git-in upstream "rev-parse" "HEAD"))

(deftest resume-draft-closed-own-branches
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (tu/temp-dir)
            repo (init-bare-and-clone! (tu/temp-dir) (fs/path parent "backend"))
            root (tu/make-ws {:config {:resources {:git-repos-under [parent]}}})]
        (add! root "First" "--checkout" "backend")
        (add! root "Second" "--checkout" "backend")
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (if (= "T1" item)
                                     (do (git-in repo "commit" "--allow-empty" "-qm" "change")
                                         (ready-in repo))
                                     "BLOCKED tests failed"))
                      bgit/push-branch! (fn [& _] (throw (ex-info "push failed" {})))]
          (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                   "--items" "T1,T2" "--grant" "commit,push")))))
        (let [run (latest root)
              id (:id run)
              branch (get-in run [:items :T1 :branch])
              sha (get-in run [:items :T1 :execution :ready :sha])
              dropped (get-in run [:items :T2 :branch])]
          (is (zero? (:exit (run-cli "done" "T1" "--root" root "--by" (item-by run "T1") "--result" "closed"))))
          (is (zero? (:exit (run-cli "drop" "T2" "--root" root "--by" (item-by run "T2") "--result" "dropped"))))
          (git-in repo "checkout" "-q" "main")
          (git-in repo "push" "-q" "origin" (str "HEAD:refs/heads/" dropped))
          (git-in repo "branch" "-D" branch)
          (doseq [tip [nil "main"]]
            (when tip (git-in repo "branch" branch tip))
            (let [preview (resume-draft root id)]
              (is (= ["git-state"] (get-in preview [:items 0 :blockers])))
              (is (nil? (:command preview)))))
          (git-in repo "branch" "-f" branch sha)
          (let [preview (resume-draft root id)]
            (is (= "push" (get-in preview [:items 0 :action])))
            (is (= "reconcile-external-finish" (get-in preview [:items 1 :action])))
            (is (nil? (get-in preview [:items 1 :remote])))
            (is (some? (:command preview))))
          (is (zero? (:exit (command root "resume" id)))))))))

(deftest target-drift-during-dirty-recovery
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (tu/temp-dir)
            remote (tu/temp-dir)
            main (init-bare-and-clone! remote (fs/path parent "backend"))
            upstream (clone-remote! remote (tu/temp-dir))
            base (git-in main "rev-parse" "HEAD")
            root (tu/make-ws {:config {:resources {:git-repos-under [parent]}}})
            candidate-path "shared file.txt"
            pushed (atom [])
            push! bgit/push-branch!]
        (add! root "First" "--checkout" "backend")
        (add! root "Second" "--checkout" "backend")
        ;; The main checkout's index belongs to someone else in worktree mode.
        (spit (str (fs/path main candidate-path)) "independent\n")
        (git-in main "add" candidate-path)
        (with-redefs [bgit/push-branch! (fn [repo sha branch]
                                          (swap! pushed conj branch)
                                          (push! repo sha branch))]
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (let [path (if (= "T1" item) candidate-path "second.txt")]
                                       (spit (str (fs/path repo path)) "worker\n")
                                       (git-in repo "add" path)
                                       (if (= "T1" item)
                                         "BLOCKED service unavailable"
                                         (do (git-in repo "commit" "-qm" "Finish second")
                                             (ready-in repo)))))]
            (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                             "--items" "T1,T2" "--grant" "commit,push")]
              (is (= 1 (:exit r)) r)
              (is (= ["second"] @pushed))
              (is (not (str/includes? (:err r) "before publication")) "unchanged target is quiet")))
          (let [run (latest root)
                id (:id run)
                wt (get-in run [:items :T1 :worktree])
                snapshot #(vector (git-in main "show-ref")
                                  (git-in main "worktree" "list" "--porcelain")
                                  (git-in wt "diff" "--cached")
                                  (git-in wt "status" "--porcelain"))
                before (snapshot)
                advanced (advance-target! upstream "main" "other.txt")]
            (with-redefs [bgit/git-sh (fn [& _] (is false "offline resume must not run Git"))]
              (is (= 1 (:exit (command root "resume" id "-q")))))
            (let [r (command root "resume" id)]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "--recover-worktree T1"))
              (is (str/includes? (:err r) (str "T1 on resume saved base " base " target origin/main " advanced)))
              (is (str/includes? (:err r) (str "stale tracking ref " base)))
              (is (not (str/includes? (:err r) "T2 on resume")))
              (is (= before (snapshot))))
            ;; The target changes again while the recovery worker finishes. Simulate
            ;; against that tip even though neither update is in the tracking ref.
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (is (= "T1" item))
                                       (is (= before (snapshot)))
                                       (advance-target! upstream "main" candidate-path)
                                       (git-in repo "commit" "-qm" "Finish first")
                                       (ready-in repo))]
              (let [r (command root "resume" id "--recover-worktree" "T1")
                    tip (git-in remote "rev-parse" "main")
                    sha (git-in remote "rev-parse" "first")]
                (is (zero? (:exit r)) r)
                (is (str/includes? (:err r) (str "candidate " sha " target origin/main " tip " (live")))
                (is (str/includes? (:err r) (str "merge conflicts in " (pr-str candidate-path))))
                (is (= ["second" "first"] @pushed))
                (is (= "independent" (git-in main "show" (str ":" candidate-path))))
                (is (= "independent\n" (slurp (str (fs/path main candidate-path)))))
                (is (= base (get-in (latest root) [:items :T1 :execution :base-sha])
                       (git-in main "rev-parse" "first^") (git-in main "rev-parse" "origin/main")
                       (git-in main "rev-parse" "HEAD") (git-in main "rev-parse" "FETCH_HEAD")))
                (is (= "main" (git-in main "branch" "--show-current")))))))))))

(deftest unavailable-target-and-simulation-are-advisory
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (tu/temp-dir)
            remote (tu/temp-dir)
            repo (init-bare-and-clone! remote (fs/path parent "backend"))
            base (git-in repo "rev-parse" "HEAD")
            root (tu/make-ws {:config {:resources {:git-repos-under [parent]}}})
            git-sh bgit/git-sh]
        (add! root "First" "--checkout" "backend")
        (add! root "Second" "--checkout" "backend")
        (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                   (git-in repo "commit" "--allow-empty" "-qm" "Finish work")
                                   (when (= "T2" item)
                                     ;; Preserve the push destination for mandatory source history checks.
                                     (git-in repo "remote" "set-url" "--push" "origin" remote)
                                     (git-in repo "remote" "set-url" "origin" (str (fs/path parent "missing"))))
                                   (ready-in repo))]
          (with-redefs [bgit/git-sh (fn [dir & args]
                                      (if (= "merge-tree" (first (last args)))
                                        {:exit 129 :out "" :err "private diagnostic"}
                                        (apply git-sh dir args)))]
            (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1" "--grant" "commit")]
              (is (zero? (:exit r)) r)
              (is (str/includes? (:err r) "merge simulation unavailable"))
              (is (not (re-find #"merge conflicts|private diagnostic" (:err r))))))
          (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2" "--grant" "commit")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:err r) (str "target origin/main unavailable (using possibly stale tracking ref " base)))
            (is (not (str/includes? (:err r) "missing")))
            (is (empty? (git-in remote "branch" "--list" "first" "second")))))))))

(deftest own-branch-amend-boundaries
  (when (fs/which "git")
    (doseq [scenario [:resume :rewrite-start :rewrite-pushed :commit-only]]
      (testing (name scenario)
        (tu/with-isolated-config
          (let [parent (tu/temp-dir)
                remote (tu/temp-dir)
                repo (init-bare-and-clone! remote (fs/path parent "backend"))
                root (tu/make-ws {:config {:resources {:git-repos-under [parent]}}})
                _ (add! root "feature" "--checkout" "backend")
                pushed? (#{:rewrite-pushed :commit-only} scenario)
                grants (if (= :commit-only scenario) "commit" "commit,push")
                original (atom nil)]
            (binding [config/*cwd* (tu/temp-dir)]
              (with-redefs [worker/run
                            (fn [_ prompt]
                              (is (str/includes? prompt "only an unpushed commit you made in this attempt"))
                              (is (not (str/includes? prompt "No amend or empty commits.")))
                              (spit (fs/file repo "feature.txt") "feature")
                              (git-in repo "add" "feature.txt")
                              (git-in repo "commit" "-qm" "draft")
                              (reset! original (git-in repo "rev-parse" "HEAD"))
                              (when pushed?
                                (git-in repo "push" "-q" "origin" "feature"))
                              (git-in repo "commit" "--amend" "-qm" "final")
                              (if pushed?
                                (ready-in repo)
                                "BLOCKED cannot verify"))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1" "--grant" grants)]
                  (is (= 1 (:exit r)) r)
                  (when pushed?
                    (is (str/includes? (:err r) "HEAD lost commits on the remote branch") r))))
              (let [run-id (:id (latest root))
                    amended (git-in repo "rev-parse" "HEAD")]
                (is (not= @original amended))
                (with-redefs [worker/run
                              (fn [_ _]
                                (when (= :rewrite-start scenario)
                                  (git-in repo "commit" "--amend" "-qm" "rewrite previous attempt"))
                                (ready-in repo))]
                  (let [r (command root "resume" run-id)]
                    (case scenario
                      :resume
                      (do (is (zero? (:exit r)) r)
                          (is (= amended (git-in remote "rev-parse" "refs/heads/feature"))))
                      (:rewrite-pushed :commit-only)
                      (do (is (= 1 (:exit r)) r)
                          (is (= @original (git-in remote "rev-parse" "refs/heads/feature"))))
                      :rewrite-start
                      (do
                        (is (= 1 (:exit r)) r)
                        (is (str/includes? (:err r) "worker rewrote earlier commits") r)
                        ;; A second resume must not adopt the rewritten start as its own.
                        (with-redefs [worker/run (fn [& _] (is false "must refuse before launch"))]
                          (let [again (command root "resume" run-id)]
                            (is (= 1 (:exit again)) again)
                            (is (str/includes? (:err again) "worker rewrote earlier commits") again)))
                        (is (empty? (git-in repo "ls-remote" "origin" "refs/heads/feature")))))))))))))))

(deftest branch-per-item-ancestry-verification-and-amended-resume
  (when (fs/which "git")
    (testing "strict ancestry checks: sha == base-sha rejected, rebase off base rejected, own-path commit rejected"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              _ (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "no commit task" "--checkout" "backend")
              _ (add! root "rebase off base" "--checkout" "backend")
              _ (add! root "commit own path" "--checkout" "backend")]
          (binding [config/*cwd* outside]
            ;; 1. Worker replies READY <base-sha> with zero new commits -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo]} _] (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "no new commits over base") r)))
            ;; 2. Worker resets/rebases onto an orphan commit off base-sha -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo branch]} _]
                                       (git-in repo "checkout" "-q" "--orphan" "tmp-orphan")
                                       (git-in repo "commit" "--allow-empty" "-qm" "orphan")
                                       (git-in repo "branch" "-f" branch "HEAD")
                                       (git-in repo "checkout" "-q" branch)
                                       (git-in repo "branch" "-D" "tmp-orphan")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T2" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "HEAD does not descend from base") r)))
            ;; 3. Worker commits a taskdock own-path (.taskdock.edn) -> rejected!
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo ".taskdock.edn")) "{}\n")
                                       (git-in repo "add" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "accidental taskdock file")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T3" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "worker committed taskdock files") r)))))))

    (testing "interrupted :own-branch commit amended by user before agent resume refreshes :before-sha and accepts sha == before-sha"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "amendable work" "--checkout" "backend")
              first-sha (atom nil)
              seen-prompt (atom nil)]
          (binding [config/*cwd* outside]
            ;; Worker 1 commits C1 on amendable-work, then fails cleanly with BLOCKED tests failed.
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo "app.txt")) "v1\n")
                                       (git-in repo "add" "app.txt")
                                       (git-in repo "commit" "-qm" "draft commit")
                                       (reset! first-sha (git-in repo "rev-parse" "HEAD"))
                                       "BLOCKED tests failed")]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)))
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              ;; User amends the interrupted worker's commit C1 -> C1' (still descending from base-sha!).
              (spit (str (fs/path backend "app.txt")) "v1-fixed\n")
              (git-in backend "add" "app.txt")
              (git-in backend "commit" "--amend" "-qm" "amended commit")
              (let [amended-sha (git-in backend "rev-parse" "HEAD")]
                (is (not= @first-sha amended-sha))
                ;; Replacement worker verifies amended-sha without creating a new commit (sha == refreshed before-sha!).
                (with-redefs [worker/run (fn [{:keys [repo]} prompt]
                                           (reset! seen-prompt prompt)
                                           (is (= amended-sha (git-in repo "rev-parse" "HEAD")))
                                           (str "READY " amended-sha " [tests=passed] verified amended commit"))]
                  (let [r (command root "resume" run-id)
                        run (latest root)
                        ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (zero? (:exit r)) r)
                    (is (= "done" (:status run)))
                    (is (= amended-sha (get-in ckpt [:items "T1" :execution :before-sha])))
                    (is (= amended-sha (get-in ckpt [:items "T1" :execution :ready :sha])))
                    (is (str/includes? @seen-prompt "Review every commit and diff in"))))))
            ;; If user instead rebased the branch off base-sha before resume, resume refuses it cleanly.
            (add! root "rebased off base on resume" "--checkout" "backend")
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main"
                                       "--items" "T2" "--grant" "commit")))))
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              (git-in backend "checkout" "-q" "--orphan" "tmp-rebased")
              (git-in backend "commit" "--allow-empty" "-qm" "unrelated root")
              (git-in backend "branch" "-f" "rebased-off-base-on-resume" "HEAD")
              (git-in backend "checkout" "-q" "rebased-off-base-on-resume")
              (git-in backend "branch" "-D" "tmp-rebased")
              (with-redefs [worker/run (fn [& _] (is false "must not start worker when branch no longer descends from base"))]
                (let [r (command root "resume" run-id)]
                  (is (= 1 (:exit r)) r)
                  (is (str/includes? (:err r) "no longer descends from base") r))))))))))

(deftest branch-per-item-clean-failure-continuation-vs-dirty-pausing
  (when (fs/which "git")
    (testing "clean failure releases all locks so independent T2 in the SAME checkout continues while dependent T3 waits"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "fails cleanly" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "independent same repo" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "depends on T1" "--checkout" "backend" "--waits-on" "T1")
              ran (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (swap! ran conj item)
                                       (if (= "T1" item)
                                         "BLOCKED tests failed"
                                         (do
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "finish " item))
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1,T2,T3" "--grant" "commit")
                    run (latest root)
                    locks (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)]
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= ["T1" "T2"] @ran) "independent T2 ran immediately after T1 failed cleanly")
                (is (= :in-progress (:state (files/get-item! ws "T1"))) "T1 kept its claim")
                (is (= :done (:state (files/get-item! ws "T2"))) "T2 finished cleanly on its own branch")
                (is (= :open (:state (files/get-item! ws "T3"))) "dependent T3 stayed waiting")
                (is (empty? locks) "T1 released ALL locks (backend and staging-1) on clean failure")
                (is (= "independent-same-repo" (git-in backend "branch" "--show-current")))))
            ;; Resume: T1 re-acquires locks, switches back to fails-cleanly, finishes, then T3 runs and finishes!
            (let [run-id (:id (last (json/parse-string (:out (command root "runs" "--json")) true)))]
              (with-redefs [worker/run (fn [{:keys [item repo branch]} _]
                                         (swap! ran conj item)
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "finish " item " on " branch))
                                         (ready-in repo))]
                (let [r (command root "resume" run-id)
                      run (latest root)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status run)))
                  (is (= ["T1" "T2" "T1" "T3"] @ran))
                  (is (= 3 (finished-count run))))))))))

    (testing "dirty failure retains all locks and pauses only that checkout + lock-conflicting items while disjoint items continue"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              frontend (init-git-repo! (fs/path repos-parent "frontend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              ;; T1: backend + staging-1 (will fail DIRTY!)
              _ (add! root "dirty fail" "--checkout" "backend" "--resources" "staging-1")
              ;; T2: same checkout backend (must be paused!)
              _ (add! root "paused same repo" "--checkout" "backend")
              ;; T3: frontend + staging-1 (must be paused because T1 retained staging-1!)
              _ (add! root "paused shared lock" "--checkout" "frontend" "--resources" "staging-1")
              ;; T4: frontend only (disjoint -> MUST continue!)
              _ (add! root "disjoint frontend" "--checkout" "frontend")
              ;; T5: :no-repo (disjoint -> MUST continue!)
              _ (add! root "disjoint no-repo" "--checkout" "none")
              ran (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (swap! ran conj item)
                                       (cond
                                         (= "T1" item)
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "uncommitted\n")
                                           "BLOCKED tests failed")

                                         no-repo?
                                         "READY done"

                                         :else
                                         (do
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" item)
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1-T5" "--grant" "T1-T4=commit" "--grant" "T5=none")
                    run (latest root)
                    locks (set (map :name (json/parse-string
                                           (:out (run-cli "lock" "list" "--root" root "--json"))
                                           true)))]
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= "mixed" (:target run)))
                (is (= ["T1" "T4" "T5"] @ran) "T4 and T5 continued while T2 and T3 paused")
                (is (= #{"backend" "staging-1"} locks) "T1 retained ALL locks on dirty failure")
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :open (:state (files/get-item! ws "T2"))))
                (is (= :open (:state (files/get-item! ws "T3"))))
                (is (= :done (:state (files/get-item! ws "T4"))))
                (is (= :done (:state (files/get-item! ws "T5"))))
                ;; T2 and T3 must NOT have bogus failure entries in report!
                (let [rep (report root (:id run))]
                  (is (= ["pending"] (mapv :outcome (filter #(= "T2" (:item %)) (:attempts rep)))))
                  (is (= ["pending"] (mapv :outcome (filter #(= "T3" (:item %)) (:attempts rep))))))))
            ;; Plain resume refuses dirty tree and asks for --recover-worktree T1.
            (let [run-id (:id (latest root))
                  plain (command root "resume" run-id)]
              (is (= 1 (:exit plain)) plain)
              (is (str/includes? (:err plain) "--recover-worktree T1") plain)
              ;; Resume with --recover-worktree T1 recovers wip.txt, completes T1, and then runs T2 and T3!
              (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                         (swap! ran conj item)
                                         (if (= "T1" item)
                                           (do
                                             (git-in repo "add" "wip.txt")
                                             (git-in repo "commit" "-qm" "recover wip")
                                             (ready-in repo))
                                           (do
                                             (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                             (git-in repo "add" (str item ".txt"))
                                             (git-in repo "commit" "-qm" item)
                                             (ready-in repo))))]
                (let [r (command root "resume" run-id "--recover-worktree" "T1")
                      run (latest root)]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status run)))
                  (is (= 5 (finished-count run)))
                  (is (= ["T1" "T4" "T5" "T1" "T2" "T3"] @ran))
                  (is (some? backend))
                  (is (some? frontend)))))))))))

(deftest inplace-own-branch-recover-worktree-after-prior-clean-failure
  (when (fs/which "git")
    (testing "T1 failing cleanly then T2 failing dirty on same checkout allows --recover-worktree T2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first clean fail" "--checkout" "backend")
              _ (add! root "second dirty fail" "--checkout" "backend")
              calls (atom {})]
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (let [n (get (swap! calls update item (fnil inc 0)) item)]
                                       (cond
                                         (= "T1" item)
                                         (u/fail! u/exit-error "clean failure on T1")

                                         (and (= "T2" item) (= 1 n))
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "partial\n")
                                           (u/fail! u/exit-error "interrupted dirty on T2"))

                                         :else
                                         (do
                                           (git-in repo "add" "wip.txt")
                                           (git-in repo "commit" "-qm" "Finish T2")
                                           (ready-in repo)))))]
            (let [r1 (command root "run" "codex" "--branch-per-item" "--base" "main"
                              "--items" "T1,T2" "--grant" "commit")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              (is (= 1 (get @calls "T1")))
              (is (= 1 (get @calls "T2")))
              ;; Skip T1 or keep T1 failed (T1 failed cleanly so T2 owns the dirty worktree):
              ;; resume with --recover-worktree T2 must recover T2 instead of deadlocking!
              (let [r2 (command root "resume" (:id run1) "--recover-worktree" "T2")
                    run2 (newest root)]
                (is (= 1 (:exit r2)) r2) ;; T1 still failed cleanly, T2 succeeded!
                (is (= 2 (get @calls "T2")) "T2 must run its recovery attempt")
                (is (= "done" (get-in run2 [:items :T2 :completion :stage])))))))))))

(deftest publish-baseline-or-reviewed-commit
  (when (fs/which "git")
    (doseq [blocked? [false true]]
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              repo (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              state (atom {:mrs [] :next-num 55
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  _ (add! root "Reviewed change" "--checkout" "backend")
                  attempt (atom 0)]
              (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            worker/run (fn [_ prompt]
                                         (swap! attempt inc)
                                         (is (str/includes? prompt "unchanged base commit"))
                                         (is (str/includes? prompt "[tests=passed] is wrong"))
                                         (spit (str (fs/path repo "app.txt")) "change")
                                         (git-in repo "add" "app.txt")
                                         (git-in repo "commit" "-qm" "Update app")
                                         (if blocked?
                                           "BLOCKED tests failed"
                                           (str "READY " (git-in repo "rev-parse" "HEAD")
                                                " [tests=baseline-failures] suite/a,suite/b")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr")
                      id (:id (latest root))
                      sha (git-in repo "rev-parse" "HEAD")
                      summary (first (:item-summaries (report root id)))
                      text (:out (command root "report" id))]
                  (if blocked?
                    (do
                      (is (= 1 (:exit r)) r)
                      (is (= "failed" (:tests summary)))
                      (is (= sha (:blocked-sha summary)))
                      (is (str/includes? text sha))
                      (is (empty? (:mrs @state)))
                      (is (= 1 (:exit (command root "resume" id "--accept-commit"
                                               (str "T1=" (apply str (repeat 40 "0")))))))
                      (let [file (str (fs/path root "config.edn"))
                            cfg (config/read-edn-file file)]
                        (spit file (pr-str (assoc-in cfg [:gates :grantable] [:commit :push])))
                        (is (str/includes? (:err (command root "resume" id "--accept-commit" (str "T1=" sha)))
                                           "not grantable: open-mr"))
                        (is (empty? (:mrs @state)))
                        (spit file (pr-str cfg)))
                      (let [res (command root "resume" id "--accept-commit" (str "T1=" sha))]
                        (is (zero? (:exit res)) res))
                      (is (str/includes? (:out (command root "report" id)) (str "accepted commit  " sha)))
                      (is (= "failed" (-> (report root id) :item-summaries first :tests))))
                    (do
                      (is (zero? (:exit r)) r)
                      (is (= "baseline-failures" (:tests summary)))
                      (is (= ["suite/a" "suite/b"] (:baseline-tests summary)))
                      (is (str/includes? text "baseline-failures  suite/a, suite/b"))))
                  (is (= 1 @attempt))
                  (is (= 1 (count (:mrs @state))))
                  (is (= sha (git-in remote "rev-parse" (str "refs/heads/" (:branch summary))))))))))))))

(deftest retry-reopened-own-branch-preserves-publication-history
  (when (fs/which "git")
    (testing "retrying an unblocked :own-branch item preserves :pushed-sha and existing MR, pushes follow-up commit, and verifies existing MR without duplicating it"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              state (atom {:mrs [] :next-num 55
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-merged}})
                  _ (add! root "reopened mr feature" "--checkout" "backend")
                  attempt (atom 0)]
              (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            worker/run (fn [{:keys [repo]} _]
                                         (let [n (swap! attempt inc)]
                                           (spit (str (fs/path repo (str "step-" n ".txt"))) (str "v" n "\n"))
                                           (git-in repo "add" (str "step-" n ".txt"))
                                           (git-in repo "commit" "-qm" (str "Follow-up commit " n))
                                           (ready-in repo)))]
                ;; Run 1: pushes SHA-1, opens MR #55, blocks T1 under :done-at :mr-merged (exit 2 waiting).
                (let [r1 (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                  "--grant" "commit,push,open-mr")
                      run1 (newest root)
                      branch (get-in run1 [:items :T1 :branch])
                      sha1 (git-in remote "rev-parse" (str "refs/heads/" branch))]
                  (is (= 2 (:exit r1)) r1)
                  (is (= "blocked" (get-in run1 [:items :T1 :completion :stage])))
                  (is (= 1 (count (:mrs @state))))
                  ;; Reopen T1 (unblock) and retry it in the same run so the worker adds SHA-2.
                  (is (zero? (:exit (run-cli "--root" root "--by" "alice" "unblock" "T1"))))
                  ;; Update fake server's stored MR head SHA dynamically from remote on GET detail
                  ;; (verify-mr! checks the live head SHA on the host).
                  (let [r2 (command root "resume" (:id run1) "--retry-item" "T1")
                        run2 (newest root)
                        sha2 (git-in remote "rev-parse" (str "refs/heads/" branch))]
                    (is (= 2 (:exit r2)) r2)
                    (is (= 2 @attempt))
                    (is (not= sha1 sha2) "follow-up commit pushed to existing remote branch")
                    (is (= 1 (count (:mrs @state))) "existing MR reused without opening a duplicate")
                    (is (= sha2 (get-in run2 [:items :T1 :publication :pushed-sha])))
                    (is (= "verified" (get-in run2 [:items :T1 :publication :stage])))
                    (is (= "owner/repo/pull/55" (get-in run2 [:items :T1 :publication :mr :ref])))))))))))

    (testing "in-place --branch-per-item with --base HEAD resolves HEAD upfront so T2 does not branch from T1's commits"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              orig-head (git-in backend "rev-parse" "HEAD")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first from head" "--checkout" "backend")
              _ (add! root "second from head" "--checkout" "backend")]
          ;; Draft resolves --base HEAD to the concrete commit SHA upfront.
          (let [draft-j (json/parse-string
                         (:out (command root "run" "draft" "codex" "--branch-per-item"
                                        "--base" "HEAD" "--items" "T1,T2" "--grant" "commit" "--json"))
                         true)]
            (is (= orig-head (get-in draft-j [:items :T1 :base])))
            (is (= orig-head (get-in draft-j [:items :T2 :base]))))
          ;; Running T1 then T2 in-place starts BOTH branches from orig-head (T2 has no T1 files/commits).
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) (str item "\n"))
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work for " item))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item" "--base" "HEAD"
                             "--items" "T1,T2" "--grant" "commit")
                  run (newest root)
                  b1 (get-in run [:items :T1 :branch])
                  b2 (get-in run [:items :T2 :branch])]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status run)))
              (is (= orig-head (git-in backend "rev-parse" (str b1 "^"))))
              (is (= orig-head (git-in backend "rev-parse" (str b2 "^")))
                  "T2 must branch from original HEAD, not from T1's commit")
              (is (= "T2.txt" (git-in backend "diff" "--name-only" (str orig-head ".." b2))))))))

      (testing "check-no-own-paths-committed! rejects a taskdock file committed and deleted in a subsequent commit"
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                           :gates {:grantable [:commit]}}})
                _ (add! root "commit then delete taskdock file" "--checkout" "backend")]
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                     ;; Commit 1: accidentally commit .taskdock.edn alongside code.
                                       (spit (str (fs/path repo "app.txt")) "change\n")
                                       (spit (str (fs/path repo ".taskdock.edn")) "{:root \"/tmp/ws\"}\n")
                                       (git-in repo "add" "app.txt" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "Add app and stray .taskdock.edn")
                                     ;; Commit 2: delete .taskdock.edn so endpoint git diff is clean.
                                       (git-in repo "rm" "-q" ".taskdock.edn")
                                       (git-in repo "commit" "-qm" "Remove stray .taskdock.edn")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                               "--items" "T1" "--grant" "commit")]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "worker committed taskdock files") r)))))))

    (testing "resource added to pending T2 while T1 runs (or racing with cmd/claim) is locked before T2 starts"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2"]}
                                         :fairness :fifo
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first pending lock test" "--checkout" "none")
              _ (add! root "second pending lock test" "--checkout" "none")
              ws (config/load-workspace root {} nil)
              ;; Alice holds staging-1 before the batch starts.
              _ (is (:ok (lock/try-take! (:locks-dir ws) ["staging-1"]
                                         (lock/render-body {:holder "alice-1" :item "EXT"}))))
              t2-started (atom false)
              t2-held-locks (atom #{})
              orig-claim cmd/claim
              race-injected? (atom false)
              run-fut (future
                        (with-redefs [cmd/claim
                                      (fn [c]
                                        ;; On T2's first claim attempt (after lock/take! already succeeded,
                                        ;; while T2 is still :open), simulate a concurrent edit adding staging-2
                                        ;; right before cmd/claim to exercise post-claim rollback and :retry-acquire.
                                        (when (and (= "T2" (first (:args c)))
                                                   (compare-and-set! race-injected? false true))
                                          (let [p (fs/path root "open" "T2.md")]
                                            (spit (str p)
                                                  (str/replace (slurp (str p))
                                                               "- **Resources:** staging-1"
                                                               "- **Resources:** staging-1, staging-2"))))
                                        (orig-claim c))
                                      worker/run
                                      (fn [{:keys [item by]} _]
                                        (when (= "T1" item)
                                          ;; While T1 runs, add staging-1 to pending item T2!
                                          (is (zero? (:exit (run-cli "--root" root "--by" "alice-1"
                                                                     "resource" "T2" "--add" "staging-1")))))
                                        (when (= "T2" item)
                                          (reset! t2-started true)
                                          (reset! t2-held-locks
                                                  (into #{} (keep #(when (= by (:holder %)) (:name %)))
                                                        (lock/list-locks (:locks-dir ws)))))
                                        (str "READY [tests=passed] done " item))]
                          (command root "run" "codex" "--no-repo" "--items" "T1,T2" "--grant" "none")))]
          ;; Wait until T1 finishes and T2 enters the wait queue for staging-1.
          (is (tu/wait-until 10000 #(seq (queue/entries (:locks-dir ws))))
              "T2 must wait on Alice's staging-1 lock rather than bypassing it")
          (is (false? @t2-started) "T2 must not start while Alice holds staging-1")
          ;; Release Alice's lock -> T2 acquires staging-1, hits the staging-2 post-claim race,
          ;; rolls back cleanly, re-acquires both staging-1 and staging-2, and completes!
          (is (zero? (:exit (run-cli "--root" root "--by" "alice-1" "lock" "release" "staging-1"))))
          (let [r (deref run-fut 15000 :timeout)]
            (is (not= :timeout r))
            (is (zero? (:exit r)) r)
            (is (true? @t2-started))
            (is (true? @race-injected?))
            (is (= #{"staging-1" "staging-2"} @t2-held-locks)
                "T2 must hold both staging-1 and staging-2 while its worker runs")))))

    (testing "checkout-relative-base? recognizes HEAD/@ expressions including @{u} and @{-1}, and --base @{u} works across multiple items"
      (let [rel? bgit/checkout-relative-base?]
        (doseq [expr ["HEAD" "HEAD~1" "HEAD^" "HEAD^2" "HEAD@{0}" "HEAD@{u}" "HEAD@{upstream}"
                      "@" "@~1" "@^" "@{u}" "@{upstream}" "@{push}" "@{-1}" "@{0}" "@{u}~1"]]
          (is (true? (rel? expr)) (str "expected checkout-relative: " expr)))
        (doseq [expr ["main" "origin/main" "origin/HEAD" "HEAD-fix" "release/v1" "abc1234"]]
          (is (false? (rel? expr)) (str "expected non-relative: " expr))))
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              orig-upstream (git-in backend "rev-parse" "@{u}")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "first from upstream" "--checkout" "backend")
              _ (add! root "second from upstream" "--checkout" "backend")]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) (str item "\n"))
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work for " item))
                                     (ready-in repo))]
            (let [r (command root "run" "codex" "--branch-per-item" "--base" "@{u}"
                             "--items" "T1,T2" "--grant" "commit")
                  run (newest root)
                  b1 (get-in run [:items :T1 :branch])
                  b2 (get-in run [:items :T2 :branch])]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status run)))
              (is (= orig-upstream (git-in backend "rev-parse" (str b1 "^"))))
              (is (= orig-upstream (git-in backend "rev-parse" (str b2 "^"))))
              (is (= "T2.txt" (git-in backend "diff" "--name-only" (str orig-upstream ".." b2)))))))))))

(deftest worktrees-flags-effective-locks-and-legacy-warning
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            _ (init-git-repo! (fs/path repos-parent "backend") "main")
            _ (init-git-repo! (fs/path repos-parent "shared-lib") "main")
            outside (tu/temp-dir)
            custom-wt-dir (fs/path (tu/temp-dir) "my-worktrees")
            plain-file (fs/path (tu/temp-dir) "not-a-dir")
            _ (spit (str plain-file) "file")
            root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                   :git-repos-under [repos-parent]}}})
            ;; T1: Checkout: backend + Resources: staging-1 -> locks ONLY staging-1
            _ (add! root "checkout plus static" "--checkout" "backend" "--resources" "staging-1")
            ;; T2: Checkout: backend + Resources: shared-lib, staging-1 -> locks shared-lib, staging-1
            _ (add! root "checkout plus shared repo" "--checkout" "backend" "--resources" "shared-lib,staging-1")
            ;; T3: Legacy item (no Checkout:, Resources: backend, staging-1) -> keeps backend locked & warns
            _ (add! root "legacy repo in resources" "--resources" "backend,staging-1")
            ;; T4: :no-repo item in mixed run
            _ (add! root "no repo mixed" "--checkout" "none" "--resources" "staging-1")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))
            start-cmd (fn [& args] (apply command root "run" "codex" args))]
        (binding [config/*cwd* outside]
          (testing "flag validation in draft and start"
            (doseq [[args expected]
                    [[["--worktrees" "--items" "T1" "--grant" "commit"]
                      "--worktrees requires --branch-per-item"]
                     [["--branch" "main" "--worktrees" "--items" "T1" "--grant" "commit"]
                      "--worktrees requires --branch-per-item"]
                     [["--no-repo" "--worktrees" "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--no-repo" "--worktree-dir" (str custom-wt-dir) "--items" "T4" "--grant" "none"]
                      "cannot combine --no-repo"]
                     [["--branch-per-item" "--base" "main" "--worktree-dir" (str custom-wt-dir)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir requires --worktrees"]
                     [["--branch" "main" "--worktree-dir" (str custom-wt-dir)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir requires --worktrees"]
                     [["--branch-per-item" "--base" "main" "--worktrees" "--worktree-dir" "bad\nline"
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir must be a single line"]
                     [["--branch-per-item" "--base" "main" "--worktrees" "--worktree-dir" (str plain-file)
                       "--items" "T1" "--grant" "commit"]
                      "--worktree-dir is not a directory"]]]
              (doseq [f [draft start-cmd]]
                (let [r (apply f args)]
                  (is (= 1 (:exit r)) (pr-str [args r]))
                  (is (str/includes? (:err r) expected) (pr-str [args r]))))))

          (testing "effective locks omit Checkout: while preserving Resources:, and legacy Resources: warns in draft"
            (let [r (draft "--branch-per-item" "--base" "main" "--worktrees"
                           "--items" "T1,T2,T3,T4"
                           "--grant" "T1,T2,T3=commit" "--grant" "T4=none")
                  rj (draft "--branch-per-item" "--base" "main" "--worktrees"
                            "--items" "T1,T2,T3,T4"
                            "--grant" "T1,T2,T3=commit" "--grant" "T4=none" "--json")
                  j (json/parse-string (:out rj) true)]
              (is (zero? (:exit r)) r)
              (is (zero? (:exit rj)) rj)
              (is (true? (:worktrees j)))
              (is (= (str (fs/canonicalize (config/state-dir)) "/worktrees")
                     (str/replace (:worktree-dir j) "\\" "/")))
              ;; Draft header shows worktrees.
              (is (str/includes? (:out r) "worktrees="))
              ;; Effective locks match the in-place vs worktree lock rules.
              (is (= ["staging-1"] (get-in j [:items :T1 :locks])))
              (is (= ["shared-lib" "staging-1"] (get-in j [:items :T2 :locks])))
              (is (= ["backend" "staging-1"] (get-in j [:items :T3 :locks])))
              (is (= ["staging-1"] (get-in j [:items :T4 :locks])))
              (is (nil? (get-in j [:items :T4 :worktree])))
              ;; Legacy warning emitted ONLY for T3, naming backend and suggesting Checkout:.
              (is (str/includes? (:err r) "T3 uses --worktrees, but backend is in Resources"))
              (is (str/includes? (:err r) "Checkout: backend"))
              (is (not (str/includes? (:err r) "T1 uses --worktrees")))
              (is (not (str/includes? (:err r) "T2 uses --worktrees")))))

          (testing "custom --worktree-dir places worktrees at <worktree-dir>/<run-id>/<item-id> without collision across runs"
            (let [seen-dirs (atom [])]
              (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                         (swap! seen-dirs conj [item repo])
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "work " item))
                                         (ready-in repo))]
                ;; Run 1 with T1
                (let [r1 (command root "run" "codex" "--branch-per-item" "--base" "main"
                                  "--worktrees" "--worktree-dir" (str custom-wt-dir)
                                  "--items" "T1" "--grant" "commit")
                      run1 (newest root)]
                  (is (zero? (:exit r1)) r1)
                  (is (= "done" (:status run1)))
                  (is (= (str (fs/path (fs/canonicalize custom-wt-dir) (:id run1) "T1"))
                         (second (first @seen-dirs)))))
                ;; Run 2 with T2 sharing the exact same custom --worktree-dir
                (let [r2 (command root "run" "codex" "--branch-per-item" "--base" "main"
                                  "--worktrees" "--worktree-dir" (str custom-wt-dir)
                                  "--items" "T2" "--grant" "commit")
                      run2 (newest root)]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status run2)))
                  (is (= (str (fs/path (fs/canonicalize custom-wt-dir) (:id run2) "T2"))
                         (second (second @seen-dirs))))
                  ;; Distinct run-id folders never collided, and clean runs removed both run-id dirs.
                  (is (not= (fs/parent (second (first @seen-dirs)))
                            (fs/parent (second (second @seen-dirs)))))
                  (is (not (fs/exists? (fs/path custom-wt-dir (:id run2))))))))))))))

(deftest worktrees-parallel-concurrency-and-resource-serialization
  (when (fs/which "git")
    (testing "two private worktrees in the same repo execute truly concurrently under --parallel 2 even while main checkout is dirty on another branch"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-base")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "parallel worktree one" "--checkout" "backend")
              _ (add! root "parallel worktree two" "--checkout" "backend")
              ;; Put main checkout on a DIFFERENT branch with UNCOMMITTED dirty changes!
              _ (git-in backend "checkout" "-qb" "human-wip")
              _ (spit (str (fs/path backend "human-dirty.txt")) "untouched dirty work\n")
              t1-in (promise)
              t2-in (promise)
              release (promise)
              worker-dirs (atom {})]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo branch scratch]} prompt]
                                       (swap! worker-dirs assoc item repo)
                                       (is (= item (str (fs/file-name scratch))))
                                       (is (str/includes? prompt scratch))
                                       (check-git-guidance prompt)
                                       (spit (str (fs/path scratch "ticket-note.md")) item)
                                       ;; Neither worker runs in the main checkout!
                                       (is (not= backend (str (fs/canonicalize repo))))
                                       ;; Verify no backend lock is held!
                                       (is (empty? (lock/list-locks (:locks-dir ws))))
                                       (case item
                                         "T1" (do (deliver t1-in true)
                                                  (is (true? (deref t2-in 8000 :timeout))
                                                      "T2 must enter concurrently with T1 in the same repo!")
                                                  (deliver release true))
                                         "T2" (do (deliver t2-in true)
                                                  (is (true? (deref t1-in 8000 :timeout))
                                                      "T1 must enter concurrently with T2 in the same repo!")
                                                  (is (true? (deref release 8000 :timeout)))))
                                       (is (= item (slurp (str (fs/path scratch "ticket-note.md")))))
                                       (spit (str (fs/path repo (str item ".txt"))) (str "from " branch "\n"))
                                       (git-in repo "add" (str item ".txt"))
                                       (git-in repo "commit" "-qm" (str "Implement " item))
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                               "--worktree-dir" (str wt-base) "--parallel" "2"
                               "--items" "T1,T2" "--grant" "commit,push")
                    run (newest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (not= (get @worker-dirs "T1") (get @worker-dirs "T2")))
                (doseq [item ["T1" "T2"]]
                  (is (not (fs/exists? (bstore/scratch-dir (:id run) item)))))
                ;; Both branches pushed to remote!
                (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                        "refs/heads/parallel-worktree-one"))))
                (is (zero? (:exit (p/sh {:dir remote} "git" "show-ref" "--verify" "--quiet"
                                        "refs/heads/parallel-worktree-two"))))
                ;; Both worktrees and their <run-id> parent folder removed cleanly!
                (is (not (fs/exists? (get @worker-dirs "T1"))))
                (is (not (fs/exists? (get @worker-dirs "T2"))))
                (is (not (fs/exists? (fs/path wt-base (:id run)))))
                ;; Main checkout completely untouched: still on human-wip with human-dirty.txt!
                (is (= "human-wip" (git-in backend "branch" "--show-current")))
                (is (= "untouched dirty work\n" (slurp (str (fs/path backend "human-dirty.txt")))))))))))

    (testing "two worktrees sharing a declared Resources: lock still serialize under --parallel 2"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              _ (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "shared static one" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "shared static two" "--checkout" "backend" "--resources" "staging-1")
              active (atom 0)
              max-active (atom 0)
              seen-locks (atom [])]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                       (let [cur (swap! active inc)]
                                         (swap! max-active max cur)
                                         (swap! seen-locks conj (mapv :name (lock/list-locks (:locks-dir ws))))
                                         (try
                                           (Thread/sleep 80)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Finish " item))
                                           (ready-in repo)
                                           (finally
                                             (swap! active dec)))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--parallel" "2" "--items" "T1,T2" "--grant" "commit")
                    run (newest root)]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 1 @max-active) "shared staging-1 lock must serialize both worktrees")
                (is (= [["staging-1"] ["staging-1"]] @seen-locks)
                    "only staging-1 is locked, never backend")))))))))

(deftest worktrees-concurrent-with-original-checkout-lock
  (when (fs/which "git")
    (testing "private worktree runs without waiting while an external session holds the original checkout's repo lock"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "worktree while checkout held" "--checkout" "backend" "--resources" "staging-1")
              ;; External interactive session holds the backend repo lock!
              _ (is (zero? (:exit (run-cli "lock" "take" "backend" "--root" root "--by" "ext-1"))))]
          (binding [config/*cwd* outside]
            ;; Stub watch/waiter to nil to prove ZERO waiting occurs on backend lock!
            (with-redefs [watch/waiter (constantly nil)
                          worker/run (fn [{:keys [repo]} _]
                                       (is (not= backend (str (fs/canonicalize repo))))
                                       (spit (str (fs/path repo "wt.txt")) "isolated\n")
                                       (git-in repo "add" "wt.txt")
                                       (git-in repo "commit" "-qm" "work in private worktree")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--items" "T1" "--grant" "commit")
                    run (newest root)
                    remaining-locks (lock/list-locks (:locks-dir ws))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= :done (:state (files/get-item! ws "T1"))))
                ;; External session's backend lock is completely untouched!
                (is (= [{:name "backend" :holder "ext-1"}]
                       (mapv #(select-keys % [:name :holder]) remaining-locks)))))))))))

(deftest worktrees-lifecycle-dirty-isolation-reporting-and-recovery
  (when (fs/which "git")
    (testing "dirty worktree is preserved, releases all held locks so same-repo sibling continues, reports WORKTREE column & JSON, and recovers cleanly via --recover-worktree"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-recover")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:static ["staging-1"]
                                                     :git-repos-under [repos-parent]}}})
              ws (config/load-workspace root {} nil)
              _ (add! root "dirty worktree fail" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "same repo sibling" "--checkout" "backend" "--resources" "staging-1")
              run-worker worker/run
              process p/process
              ran (atom [])]
          (binding [config/*cwd* outside]
            ;; T1 leaves uncommitted wip.txt and fails; T1 releases staging-1 so T2 runs immediately in its own worktree!
            (with-redefs [worker/run (fn [{:keys [item repo scratch]} _]
                                       (swap! ran conj item)
                                       (spit (str (fs/path scratch "attempt.log")) item)
                                       (if (= "T1" item)
                                         (do
                                           (spit (str (fs/path repo "wip.txt")) "unfinished work\n")
                                           "BLOCKED tests failed")
                                         (do
                                           (spit (str (fs/path repo "t2.txt")) "done\n")
                                           (git-in repo "add" "t2.txt")
                                           (git-in repo "commit" "-qm" "finish T2")
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--worktree-dir" (str wt-base) "--items" "T1,T2" "--grant" "commit")
                    run (newest root)
                    run-id (:id run)
                    wt1 (get-in run [:items :T1 :worktree])
                    wt2 (get-in run [:items :T2 :worktree])
                    rep-text (:out (command root "report" run-id "--full" "-q"))
                    rep-json (report root run-id)]
                (is (= [:T1] (keys (:scratch rep-json))))
                (is (str/includes? rep-text (get-in rep-json [:scratch :T1])))
                (is (= 1 (:exit r)) r)
                (is (= "failed" (:status run)))
                (is (= ["T1" "T2"] @ran) "sibling T2 continued immediately after dirty T1 released staging-1")
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (is (= :done (:state (files/get-item! ws "T2"))))
                (is (empty? (lock/list-locks (:locks-dir ws))) "dirty worktree released ALL held locks")
                ;; T1's dirty worktree is preserved; T2's clean worktree was removed!
                (is (fs/exists? wt1))
                (is (not (fs/exists? wt2)))
                ;; Failure stderr names T1's exact worktree path and recovery command.
                (is (str/includes? (:err r) wt1))
                (is (str/includes? (:err r) "--recover-worktree T1"))
                ;; agent report shows WORKTREE column and :worktree JSON field!
                (is (str/includes? rep-text "WORKTREE"))
                (is (str/includes? rep-text wt1))
                (is (true? (:worktrees rep-json)))
                (is (= wt1 (get-in rep-json [:items :T1 :worktree])))
                (is (= wt1 (:worktree (first (:attempts rep-json)))))
                ;; Plain resume refuses dirty worktree and prints worktree path.
                (let [plain (command root "resume" run-id)]
                  (is (= 1 (:exit plain)) plain)
                  (is (str/includes? (:err plain) wt1))
                  (is (str/includes? (:err plain) "--recover-worktree T1")))
                ;; Resume with --recover-worktree T1 finishes in preserved worktree and removes it cleanly!
                (with-redefs [worker/run run-worker
                              p/process (fn [{:keys [dir in] :as opts} & args]
                                          (if-not (= "codex" (first args))
                                            (apply process opts args)
                                            (let [scratch (get-in rep-json [:scratch :T1])
                                                  flags (partition 2 1 args)
                                                  out (some (fn [[k v]] (when (= "-o" k) v)) flags)]
                                              (is (= [scratch] (for [[k v] flags :when (= "--add-dir" k)] v)))
                                              (is (str/includes? in scratch))
                                              (is (empty? (fs/list-dir scratch)))
                                              (is (= wt1 (str (fs/canonicalize dir))))
                                              (is (str/includes? in "wip.txt"))
                                              (is (= "unfinished work\n" (slurp (str (fs/path dir "wip.txt")))))
                                              (git-in dir "add" "wip.txt")
                                              (git-in dir "commit" "-qm" "recover T1")
                                              (process opts "bb" "-e"
                                                       "(slurp *in*) (spit (first *command-line-args*) (second *command-line-args*))"
                                                       out (ready-in dir)))))]
                  (let [res (command root "resume" run-id "--recover-worktree" "T1")
                        final-run (newest root)]
                    (is (zero? (:exit res)) res)
                    (is (not (fs/exists? (get-in rep-json [:scratch :T1]))))
                    (is (= "done" (:status final-run)))
                    (is (= :done (:state (files/get-item! ws "T1"))))
                    (is (not (fs/exists? wt1)) "clean worktree removed after recovery completion")
                    (is (not (fs/exists? (fs/path wt-base run-id))) "empty run worktree dir removed")
                    (is (some? backend))))))))))

    (testing ":done-at :mr-merged removes clean worktree on :blocked, deleted worktree recreates on resume, and --skip-item never uses --force on dirty worktree"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-life")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :done-at :mr-merged}})
              ws (config/load-workspace root {} nil)
              _ (add! root "blocks awaiting merge" "--checkout" "backend")
              _ (add! root "recreated worktree on resume" "--checkout" "backend")
              _ (add! root "skip dirty worktree" "--checkout" "backend")
              _ (add! root "skip clean worktree" "--checkout" "backend")]
          (binding [config/*cwd* outside]
            ;; 1. :blocked under :done-at :mr-merged removes clean worktree!
            (with-redefs [worker/run (fn [{:keys [repo]} _]
                                       (spit (str (fs/path repo "b.txt")) "blocked\n")
                                       (git-in repo "add" "b.txt")
                                       (git-in repo "commit" "-qm" "ready for merge")
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                               "--worktree-dir" (str wt-base) "--items" "T1" "--grant" "commit,push")
                    run (newest root)
                    wt1 (get-in run [:items :T1 :worktree])]
                (is (= u/exit-unavailable (:exit r)) r)
                (is (= "waiting" (:status run)))
                (is (= :blocked (:state (files/get-item! ws "T1"))))
                (is (not (fs/exists? wt1)) "clean worktree must be removed when item moves to :blocked")))

            ;; 2. Manually deleted worktree (while local branch exists) is recreated cleanly on resume!
            (set-done-at! root :commit)
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                                       "--worktree-dir" (str wt-base) "--items" "T2" "--grant" "commit")))))
            (let [run2 (newest root)
                  wt2 (get-in run2 [:items :T2 :worktree])]
              (is (fs/exists? wt2))
              (fs/delete-tree wt2)
              (is (not (fs/exists? wt2)))
              (with-redefs [worker/run (fn [{:keys [repo]} _]
                                         (is (fs/exists? repo))
                                         (spit (str (fs/path repo "recreated.txt")) "back\n")
                                         (git-in repo "add" "recreated.txt")
                                         (git-in repo "commit" "-qm" "commit in recreated worktree")
                                         (ready-in repo))]
                (let [r (command root "resume" (:id run2))]
                  (is (zero? (:exit r)) r)
                  (is (= "done" (:status (newest root))))
                  (is (not (fs/exists? wt2))))))

            ;; 3. --skip-item leaves a dirty worktree on disk (with stderr warning) and removes a clean one!
            (with-redefs [worker/run (fn [{:keys [item repo scratch]} _]
                                       (spit (str (fs/path scratch "build.log")) item)
                                       (when (= "T3" item)
                                         (spit (str (fs/path repo "dirty-skip.txt")) "keep me\n"))
                                       "BLOCKED tests failed")]
              (is (= 1 (:exit (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                                       "--worktree-dir" (str wt-base) "--items" "T3,T4" "--grant" "commit")))))
            (let [run3 (newest root)
                  scratch (:scratch (report root (:id run3)))
                  wt3 (get-in run3 [:items :T3 :worktree])
                  wt4 (get-in run3 [:items :T4 :worktree])]
              (is (= #{:T3 :T4} (set (keys scratch))))
              (doseq [[item dir] scratch]
                (is (= (name item) (slurp (str (fs/path dir "build.log"))))))
              (is (fs/exists? wt3))
              (is (fs/exists? wt4))
              (let [r (command root "resume" (:id run3) "--skip-item" "T3,T4")]
                (is (zero? (:exit r)) r)
                (is (not-any? fs/exists? (vals scratch)))
                (is (= "done" (:status (newest root))))
                (is (fs/exists? wt3) "dirty worktree must NEVER be force-removed on --skip-item")
                (is (str/includes? (:err r) wt3))
                (is (not (fs/exists? wt4)) "clean worktree must be removed on --skip-item")))))))

    (testing "mixed --branch-per-item --worktrees + :no-repo run works cleanly"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              backend (init-git-repo! (fs/path repos-parent "backend") "main")
              wt-base (fs/path (tu/temp-dir) "wt-mixed")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}}})
              _ (add! root "repo in worktree" "--checkout" "backend")
              _ (add! root "no-repo in scratch" "--checkout" "none")
              seen (atom {})]
          (binding [config/*cwd* outside]
            (with-redefs [worker/run (fn [{:keys [item repo no-repo?]} _]
                                       (swap! seen assoc item {:repo repo :no-repo? no-repo?})
                                       (if no-repo?
                                         "READY [tests=not-run] scratch done"
                                         (do
                                           (spit (str (fs/path repo "mixed.txt")) "ok\n")
                                           (git-in repo "add" "mixed.txt")
                                           (git-in repo "commit" "-qm" "mixed worktree commit")
                                           (ready-in repo))))]
              (let [r (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                               "--worktree-dir" (str wt-base) "--parallel" "2"
                               "--items" "T1,T2" "--grant" "T1=commit" "--grant" "T2=none")
                    run (newest root)
                    rep (report root (:id run))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status run)))
                (is (= 2 (finished-count run)))
                (is (not= backend (str (fs/canonicalize (get-in @seen ["T1" :repo])))))
                (is (true? (get-in @seen ["T2" :no-repo?])))
                (is (some? (get-in rep [:items :T1 :worktree])))
                (is (nil? (get-in rep [:items :T2 :worktree])))
                (is (not (fs/exists? (get-in rep [:items :T1 :worktree])))))))))

      (testing "relative and ~ --worktree-dir resolve to absolute paths, and --worktrees + open-mr extracts MR text from worktree and cleans up"
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                outside (tu/temp-dir)
                state (atom {:mrs [] :next-num 20
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (git-in backend "checkout" "-qb" "dirty-main")
            (spit (str (fs/path backend "local-wip.txt")) "untouched\n")
            (tu/with-fake-server [srv (partial fake-mr-server :github state)]
              (let [fake-url (fake-remote-url-for :github srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host (host-cfg-for :github srv)
                                               :done-at :mr-open}})
                    _ (add! root "worktree mr feature" "--checkout" "backend")]
                (binding [config/*cwd* outside]
                ;; Relative --worktree-dir resolves against cwd; ~ expands to home.
                  (let [rel-j (json/parse-string
                               (:out (command root "run" "draft" "codex" "--branch-per-item" "--worktrees"
                                              "--worktree-dir" "rel-wt" "--items" "T1" "--grant" "commit" "--json"))
                               true)
                        tilde-j (json/parse-string
                                 (:out (command root "run" "draft" "codex" "--branch-per-item" "--worktrees"
                                                "--worktree-dir" "~/wt-check" "--items" "T1" "--grant" "commit" "--json"))
                                 true)]
                    (is (= (str (fs/path (fs/canonicalize outside) "rel-wt")) (:worktree-dir rel-j)))
                    (is (fs/absolute? (:worktree-dir tilde-j)))
                    (is (not (str/starts-with? (:worktree-dir tilde-j) "~"))))
                ;; End-to-end --worktrees + open-mr extracts commit message from worktree and removes clean worktree!
                  (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                                worker/run (fn [{:keys [repo]} _]
                                             (is (not= backend (str (fs/canonicalize repo))))
                                             (spit (str (fs/path repo "feat.txt")) "mr work\n")
                                             (git-in repo "add" "feat.txt")
                                             (git-in repo "commit" "-qm" "Worktree MR subject\n\nWorktree MR body.")
                                             (ready-in repo))]
                    (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                                     "--worktree-dir" "rel-wt" "--items" "T1" "--grant" "commit,push,open-mr")
                          run (newest root)
                          wt (get-in run [:items :T1 :worktree])
                          mr (first (:mrs @state))]
                      (is (zero? (:exit r)) r)
                      (is (= "done" (:status run)))
                      (is (= "Worktree MR subject" (:title mr)))
                      (is (= "Worktree MR body." (:body mr)))
                      (is (not (fs/exists? wt)))
                      (is (= "dirty-main" (git-in backend "branch" "--show-current"))))))))))))))

(deftest mr-open-flags-and-offline-validation
  (when (fs/which "git")
    (testing "MR flags require --branch-per-item and open-mr, validate usernames offline, and check :git-host URLs & target derivation"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote-a (tu/temp-dir)
              remote-b (tu/temp-dir)
              repo-a (init-bare-and-clone! remote-a (fs/path repos-parent "repo-a") "main")
              repo-b (init-bare-and-clone! remote-b (fs/path repos-parent "repo-b") "master")
              _ (git-in repo-a "tag" "v1.0")
              outside (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit :push :open-mr]}
                                         :git-host {:adapter :github}
                                         :done-at :mr-open}})
              _ (add! root "first task" "--checkout" "repo-a")
              _ (add! root "second task" "--checkout" "repo-b")
              _ (add! root "local base task" "--checkout" "repo-a" "--base" "v1.0")
              _ (add! root "no-repo task" "--checkout" "none")
              draft (fn [& args] (apply command root "run" "draft" "codex" args))
              start-cmd (fn [& args] (apply command root "run" "codex" args))]
          ;; Point repo-a and repo-b at GitHub URLs (testing default github.com + HTTPS fetch / SSH push!).
          (git-in repo-a "remote" "set-url" "origin" "https://github.com/owner/repo-a.git")
          (git-in repo-a "remote" "set-url" "--push" "origin" "git@github.com:owner/repo-a.git")
          (git-in repo-b "remote" "set-url" "origin" "ssh://git@github.com/owner/repo-b.git")
          (binding [config/*cwd* outside]
            ;; 1. Flag validation in both draft and start.
            (doseq [[args expected]
                    [[["--branch" "main" "--target" "main" "--items" "T1" "--grant" "commit"] "--target requires --branch-per-item"]
                     [["--branch" "main" "--mr-draft" "--items" "T1" "--grant" "commit"] "--mr-draft requires --branch-per-item"]
                     [["--branch" "main" "--reviewer" "alice" "--items" "T1" "--grant" "commit"] "--reviewer requires --branch-per-item"]
                     [["--branch" "main" "--assignee" "alice" "--items" "T1" "--grant" "commit"] "--assignee requires --branch-per-item"]
                     [["--no-repo" "--mr-draft" "--items" "T4" "--grant" "none"] "cannot combine --no-repo"]
                     [["--no-repo" "--target" "main" "--items" "T4" "--grant" "none"] "cannot combine --no-repo"]
                     [["--target" "main" "--items" "T1" "--grant" "commit"] "--target requires --branch-per-item"]
                     ;; MR flags without open-mr granted
                     [["--branch-per-item" "--target" "main" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--mr-draft" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--reviewer" "alice" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     [["--branch-per-item" "--assignee" "alice" "--items" "T1" "--grant" "commit,push"] "require open-mr in --grant"]
                     ;; --no-mr + open-mr
                     [["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr" "--no-mr"] "cannot combine --no-mr with open-mr"]
                     ;; Offline username syntax validation (GitHub forbids --)
                     [["--branch-per-item" "--reviewer" "bad--user" "--items" "T1" "--grant" "commit,push,open-mr"] "invalid github username for --reviewer"]
                     [["--branch-per-item" "--assignee" "-leading" "--items" "T1" "--grant" "commit,push,open-mr"] "invalid github username for --assignee"]
                     ;; Tag/local/SHA base without --target fails fast!
                     [["--branch-per-item" "--items" "T3" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]
                     [["--branch-per-item" "--base" "main" "--items" "T1" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]
                     [["--branch-per-item" "--base" (git-in repo-a "rev-parse" "HEAD") "--items" "T1" "--grant" "commit,push,open-mr"] "pass --target BRANCH"]]]
              (doseq [run-fn [draft start-cmd]]
                (let [r (apply run-fn args)]
                  (is (= 1 (:exit r)) (str [args r]))
                  (is (str/includes? (:err r) expected) (str [args r])))))

            ;; 2. Valid multi-repo draft: per-repo target derivation (repo-a -> main, repo-b -> master),
            ;; HTTPS fetch + SSH push same-project allowed, END-STATE is done under :done-at :mr-open!
            (let [r (draft "--branch-per-item" "--mr-draft" "--reviewer" "alice,bob" "--assignee" "carol"
                           "--items" "T1,T2" "--grant" "commit,push,open-mr" "--json")
                  text (:out (draft "--branch-per-item" "--mr-draft" "--reviewer" "alice,bob" "--assignee" "carol"
                                    "--items" "T1,T2" "--grant" "commit,push,open-mr"))
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (true? (:mr j)))
              (is (= {:repo "owner/repo-a" :target "main" :draft? true
                      :reviewers ["alice" "bob"] :assignees ["carol"]}
                     (get-in j [:items :T1 :mr-config])))
              (is (= {:repo "owner/repo-b" :target "master" :draft? true
                      :reviewers ["alice" "bob"] :assignees ["carol"]}
                     (get-in j [:items :T2 :mr-config])))
              (is (= "done" (get-in j [:items :T1 :end-state])))
              (is (str/includes? text "draft->main"))
              (is (str/includes? text "draft->master")))

            ;; 3. Explicit --base origin/HEAD derives "main", not "HEAD"!
            (let [r (draft "--branch-per-item" "--base" "origin/HEAD" "--items" "T1"
                           "--grant" "commit,push,open-mr" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "main" (get-in j [:items :T1 :mr-config :target]))))

            ;; 4. Under :done-at :mr-merged, draft END-STATE is blocked!
            (set-done-at! root :mr-merged)
            (let [r (draft "--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "blocked" (get-in j [:items :T1 :end-state]))))

            ;; 5. Local --base v1.0 with explicit --target main succeeds checking ONLY origin push URL
            ;; (even when origin's fetch URL points to a different repo/fork!).
            (git-in repo-a "remote" "set-url" "origin" "https://github.com/upstream/other.git")
            (git-in repo-a "remote" "set-url" "--push" "origin" "git@github.com:fork/repo-a.git")
            (let [ok-local (draft "--branch-per-item" "--target" "main" "--items" "T3"
                                  "--grant" "commit,push,open-mr" "--json")
                  bad-remote (draft "--branch-per-item" "--items" "T1"
                                    "--grant" "commit,push,open-mr")]
              (is (zero? (:exit ok-local)) ok-local)
              (is (= "fork/repo-a" (get-in (json/parse-string (:out ok-local) true) [:items :T3 :mr-config :repo])))
              (is (= 1 (:exit bad-remote)) bad-remote)
              (is (str/includes? (:err bad-remote) "differ; open-mr requires same-project remotes")))

            ;; 6. Host mismatch (gitlab.com remote with :adapter :github) refused!
            (git-in repo-a "remote" "set-url" "origin" "https://gitlab.com/owner/repo-a.git")
            (git-in repo-a "remote" "set-url" "--push" "origin" "https://gitlab.com/owner/repo-a.git")
            (let [r (draft "--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "does not match configured :git-host")))

            ;; 7. GitLab nested group + custom SSH port + offline GitLab username validation + canonical
            ;; publication-identity branch deduplication across two independent clones!
            (let [clone1 (init-bare-and-clone! (tu/temp-dir) (fs/path repos-parent "gl-c1") "main")
                  clone2 (init-bare-and-clone! (tu/temp-dir) (fs/path repos-parent "gl-c2") "main")
                  gl-root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                                :gates {:grantable [:commit :push :open-mr]}
                                                :git-host {:adapter :gitlab :base-url "https://gitlab.example.com"}}})]
              (git-in clone1 "remote" "set-url" "origin" "https://gitlab.example.com/group/sub/project.git")
              (git-in clone1 "remote" "set-url" "--push" "origin" "ssh://git@gitlab.example.com:2222/group/sub/project.git")
              (git-in clone2 "remote" "set-url" "origin" "https://gitlab.example.com/group/sub/project.git")
              (add! gl-root "Same title" "--checkout" "gl-c1")
              (add! gl-root "Same title" "--checkout" "gl-c2")
              ;; GitLab username validation offline: trailing dot and double dot rejected.
              (let [bad-u (command gl-root "run" "draft" "codex" "--branch-per-item"
                                   "--reviewer" "bad..name" "--items" "T1" "--grant" "commit,push,open-mr")]
                (is (= 1 (:exit bad-u)) bad-u)
                (is (str/includes? (:err bad-u) "invalid gitlab username")))
              ;; Both clones map to canonical GitLab project group/sub/project -> branch deduplicates to same-title-2!
              (let [r (command gl-root "run" "draft" "codex" "--branch-per-item"
                               "--items" "T1,T2" "--grant" "commit,push,open-mr" "--json")
                    j (json/parse-string (:out r) true)]
                (is (zero? (:exit r)) r)
                (is (= "group/sub/project" (get-in j [:items :T1 :mr-config :repo])))
                (is (= "same-title" (get-in j [:items :T1 :branch])))
                (is (= "same-title-2" (get-in j [:items :T2 :branch])))))))))))

(deftest mr-open-end-to-end-github-and-gitlab
  (when (fs/which "git")
    (doseq [kind [:github :gitlab]]
      (testing (str "end-to-end runner-opened MRs on " (name kind))
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                outside (tu/temp-dir)
                state (atom {:mrs [] :next-num 12
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (tu/with-fake-server [srv (partial fake-mr-server kind state)]
              (let [hcfg (host-cfg-for kind srv)
                    fake-url (fake-remote-url-for kind srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host hcfg
                                               :done-at :mr-open}})
                    ws (config/load-workspace root {} nil)
                    _ (add! root "Single commit feature (v1.0)" "--checkout" "backend")
                    _ (add! root "Multi commit feature" "--checkout" "backend")
                    _ (add! root "Blocked awaiting merge" "--checkout" "backend")
                    _ (add! root "Live grantable revoked" "--checkout" "backend")
                    ref-of #(if (= :gitlab kind) (str "group/project!" %) (str "owner/repo/pull/" %))
                    seen-granted (atom nil)]
                (binding [config/*cwd* outside]
                  (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                        {:push-url fake-url
                                                         :fetch-url (when base-remote fake-url)})
                                worker/run (fn [{:keys [item repo]} _]
                                             ;; Verify open-mr is NEVER written to Granted: while worker runs!
                                             (reset! seen-granted (writes/item-grants (files/get-item! ws item)))
                                             (case item
                                               "T1"
                                               (do
                                                 (spit (str (fs/path repo "one.txt")) "hello\n")
                                                 (git-in repo "add" "one.txt")
                                                 (git-in repo "commit" "-qm" "draft")
                                                 (git-in repo "commit" "--amend" "-qm" "Add single commit feature\n\nDetailed body line.")
                                                 (ready-in repo))

                                               "T2"
                                               (do
                                                 (spit (str (fs/path repo "a.txt")) "a\n")
                                                 (git-in repo "add" "a.txt")
                                                 (git-in repo "commit" "-qm" "First step\n\nStep one rationale.")
                                                 (spit (str (fs/path repo "b.txt")) "b\n")
                                                 (git-in repo "add" "b.txt")
                                                 (git-in repo "commit" "-qm" "Second step")
                                                 (ready-in repo))

                                               (do
                                                 (spit (str (fs/path repo (str item ".txt"))) "work\n")
                                                 (git-in repo "add" (str item ".txt"))
                                                 (git-in repo "commit" "-qm" (str "Implement " item))
                                                 (ready-in repo))))]
                    ;; 1. Single-commit + Multi-commit run under :done-at :mr-open with --mr-draft, --reviewer, --assignee!
                    (let [r (command root "run" "codex" "--branch-per-item" "--mr-draft"
                                     "--reviewer" "bob" "--assignee" "alice"
                                     "--items" "T1,T2" "--grant" "commit,push,open-mr")
                          run (newest root)
                          t1 (files/get-item! ws "T1")
                          t2 (files/get-item! ws "T2")
                          rep (report root (:id run))
                          rep-text (:out (command root "report" (:id run) "-q"))
                          audit-entries (writes/read-audit-since ws 0)
                          mr1 (first (:mrs @state))
                          mr2 (second (:mrs @state))]
                      (is (zero? (:exit r)) r)
                      (is (= "done" (:status run)))
                      (is (= #{:commit} @seen-granted) "open-mr and push must NEVER be written to Granted:")
                      (is (not (contains? (writes/item-grants t1) :open-mr)))
                      (is (= :done (:state t1)))
                      (is (= :done (:state t2)))
                      (is (str/includes? (:result t1) (ref-of 12)))
                      (is (= [(ref-of 12)] (item/related-entries (:related t1))))
                      (is (= [(ref-of 12)] (item/produced-mrs (:doc t1))))
                      ;; 1-commit MR text extraction
                      (is (= (if (= :gitlab kind) "Draft: Add single commit feature" "Add single commit feature")
                             (:title mr1)))
                      (is (= "Detailed body line." (if (= :gitlab kind) (:description mr1) (:body mr1))))
                      (is (true? (:draft mr1)))
                      ;; Multi-commit MR text extraction
                      (is (= (if (= :gitlab kind) "Draft: First step" "First step") (:title mr2)))
                      (let [desc2 (if (= :gitlab kind) (:description mr2) (:body mr2))]
                        (is (str/includes? desc2 "- First step"))
                        (is (str/includes? desc2 "Step one rationale."))
                        (is (str/includes? desc2 "- Second step")))
                      ;; Audit log recorded :approval basis for runner-owned open-mr
                      (is (= 2 (count audit-entries)))
                      (is (= ["open-mr" "open-mr"] (mapv :gate audit-entries)))
                      (is (= ["approval" "approval"] (mapv :basis audit-entries)))
                      (is (= ["agent run --grant open-mr" "agent run --grant open-mr"]
                             (mapv :approval audit-entries)))
                      (is (= [(ref-of 12) (ref-of 13)] (mapv :ref audit-entries)))
                      ;; agent report shows MR ref in text and JSON!
                      (is (str/includes? rep-text (ref-of 12)))
                      (is (str/includes? rep-text (ref-of 13)))
                      (is (= [(ref-of 12) (ref-of 13)] (mapv :mr (:item-summaries rep)))))

                    ;; 2. :done-at :mr-merged blocks item with "waiting for merge of <mr-ref> (<sha>)"!
                    (set-done-at! root :mr-merged)
                    (let [r (command root "run" "codex" "--branch-per-item"
                                     "--items" "T3" "--grant" "commit,push,open-mr")
                          run (newest root)
                          t3 (files/get-item! ws "T3")
                          sha3 (get-in run [:items :T3 :execution :ready :sha])]
                      (is (= u/exit-unavailable (:exit r)) r)
                      (is (= "waiting" (:status run)))
                      (is (= :blocked (:state t3)))
                      (is (str/includes? (:blocked-by t3)
                                         (str "waiting for merge of " (ref-of 14) " (" sha3 ")"))))

                    ;; 3. Live :grantable recheck inside check-gates (http/*before-write*) refuses POST!
                    (set-done-at! root :mr-open)
                    (let [mrs-before (count (:mrs @state))
                          audit-before (count (writes/read-audit-since ws 0))
                          cfg-path (fs/path root "config.edn")
                          orig-cfg (slurp (str cfg-path))
                          orig-plan-open mr-write/plan-open]
                      (with-redefs [mr-write/plan-open
                                    (fn [host args]
                                      (let [p (orig-plan-open host args)]
                                        ;; Revoke :open-mr from workspace :gates :grantable right
                                        ;; after plan-open, immediately before create-mr! sends POST!
                                        (let [m (read-string orig-cfg)]
                                          (spit (str cfg-path)
                                                (pr-str (assoc-in m [:gates :grantable] [:commit :push]))))
                                        p))]
                        (let [r (command root "run" "codex" "--branch-per-item"
                                         "--items" "T4" "--grant" "commit,push,open-mr")
                              run (newest root)
                              ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))]
                          (is (= 1 (:exit r)) r)
                          (is (str/includes? (:err r) "authorization changed") r)
                          (is (= mrs-before (count (:mrs @state))) "no MR created when live :grantable revoked")
                          (is (= audit-before (count (writes/read-audit-since ws 0))) "no audit entry on refused write")
                          (is (= :open-failed (get-in ckpt [:items "T4" :publication :stage])))
                          (is (some? backend)))))))))))))))

(deftest reconcile-checkpointed-mr-fields
  (let [fields {:title "Fix login" :text "First\r\nSecond" :reviewers ["alice"]}
        mr {:repo "owner/repo" :source "fix" :target "main" :sha "abc"}
        live (merge mr fields {:ref "owner/repo/pull/12" :state :opened
                               :text "First\nSecond" :reviewers ["Alice"]})
        host {:mr-fields (constantly live) :find-open-candidates (constantly [live])}]
    (doseq [expected [fields (mr-write/checkpoint-fields host fields)]]
      (let [plan (assoc mr :fields expected)]
        (is (= :match (:status (mr-write/reconcile-open! host plan))))
        (is (mr-write/verify-mr! host plan {:ref (:ref live)}))
        (doseq [field [:title :text]]
          (let [changed (assoc host :find-open-candidates (constantly [(assoc live field "changed")]))]
            (is (= :conflict (:status (mr-write/reconcile-open! changed plan))))))))))

(deftest unconfirmed-mr-diagnostics
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos (tu/temp-dir)
            _ (init-bare-and-clone! (tu/temp-dir) (fs/path repos "backend") "main")
            state (atom {:mrs []})]
        (tu/with-fake-server [srv (partial fake-mr-server :github state)]
          (let [url (fake-remote-url-for :github srv)
                root (tu/make-ws {:config {:resources {:git-repos-under [repos]}
                                           :gates {:grantable [:commit :push :open-mr]}
                                           :git-host (host-cfg-for :github srv)}})
                ws (config/load-workspace root {} nil)
                host (bplan/host-adapter! ws)]
            (doseq [[id category facts] [["T1" :timeout {:http/status :unreachable :http/timeout? true}]
                                         ["T2" :unknown {:http/status "422 private status"}]
                                         ["T3" :unknown {}]]]
              (add! root (str "Unconfirmed " id) "--checkout" "backend")
              (let [calls (atom 0)
                    send! (fn [_]
                            (swap! calls inc)
                            (u/fail! 1 "private exception HTTP 401 timeout"
                                     (assoc facts :body "private body" :category "private category"
                                            :request {:headers "private headers"})))]
                (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url url :fetch-url (when br url)})
                              bplan/host-adapter! (constantly (assoc host :apply-write send!))
                              worker/run (fn [{:keys [repo]} _]
                                           (spit (str (fs/path repo "change")) id)
                                           (git-in repo "add" "change")
                                           (git-in repo "commit" "-qm" "Fix behavior\n\nprivate description")
                                           (ready-in repo))]
                  (let [result (command root "run" "codex" "--branch-per-item" "--items" id
                                        "--grant" "commit,push,open-mr")
                        run (newest root)
                        path (bstore/path (:id run) ".edn")
                        saved (config/read-edn-file path)
                        attempt (get-in saved [:items id :history 0])]
                    (is (= u/exit-manual (:exit result)) result)
                    (is (= :opening (get-in saved [:items id :publication :stage])))
                    (is (= "MR creation outcome uncertain" (:failure attempt)))
                    (is (= {:operation :create-mr :category category :outcome :unknown :next-action :reconcile-mr}
                           (:publication-error attempt)))
                    (is (true? (get-in (last (writes/read-audit-since ws 0)) [:change :unconfirmed])))
                    (doseq [out [(:err result) (slurp (str path)) (pr-str run)
                                 (pr-str (report root (:id run))) (:out (command root "report" (:id run) "--full"))]]
                      (is (not (str/includes? out "private "))))
                    (is (= u/exit-manual (:exit (command root "resume" (:id run)))))
                    (is (= 1 @calls))))))))))))

(deftest mr-open-crash-and-resume-state-machine
  (when (fs/which "git")
    (testing "confirmed 4xx (:open-failed) retries create on plain resume without re-running worker"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12 :post-mode :422
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Retryable 4xx MR" "--checkout" "backend")]
              (binding [config/*cwd* outside]
                (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo "f.txt")) "ok\n")
                                           (git-in repo "add" "f.txt")
                                           (git-in repo "commit" "-qm" "Add f")
                                           (ready-in repo))]
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T1" "--grant" "commit,push,open-mr" "--target" "release")
                        run-id (:id (newest root))
                        ckpt1 (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= 1 (:exit r1)) r1)
                    (is (str/includes? (:err r1) "target origin/release unavailable"))
                    (is (= :open-failed (get-in ckpt1 [:items "T1" :publication :stage])))
                    (is (= {:operation :create-mr :category :rejected :http-status 422
                            :outcome :rejected :next-action :review-and-resume}
                           (get-in ckpt1 [:items "T1" :history 0 :publication-error])))
                    (is (empty? (writes/read-audit-since ws 0)))
                    ;; Fix server to accept create -> plain resume creates MR without re-running worker!
                    (swap! state assoc :post-mode nil)
                    (let [release (advance-target! (clone-remote! remote (tu/temp-dir)) "release" "other.txt")
                          r2 (with-redefs [bgit/push-branch! (fn [& _] (is false "already pushed"))]
                               (command root "resume" run-id))
                          run2 (newest root)]
                      (is (zero? (:exit r2)) r2)
                      (is (str/includes? (:err r2) (str "target origin/release " release " (live) differs from saved base, clean merge")))
                      (is (not (str/includes? (:err r2) "merge conflicts")))
                      (is (= "done" (:status run2)))
                      (is (= 1 @worker-calls) "worker must NOT re-run on :open-failed resume")
                      (is (= ["owner/repo/pull/12"] (item/related-entries (:related (files/get-item! ws "T1"))))))))))))))

    (testing "uncertain :opening (503): 0 matches (plain exit 4; --retry-item creates without worker), 1 match (adopts & audits), conflicts (exit 4 even with --retry-item)"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12 :post-mode :503
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Uncertain zero match" "--checkout" "backend")
                  _ (add! root "Uncertain adopt match" "--checkout" "backend")
                  _ (add! root "Uncertain conflict" "--checkout" "backend")]
              (binding [config/*cwd* outside]
                (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [item repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Commit for " item))
                                           (ready-in repo))]
                  ;; Case A: 503 with 0 MRs created on host
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T1" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        ckpt1 (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (= :opening (get-in ckpt1 [:items "T1" :publication :stage])))
                    (let [before (count @(:requests srv))
                          repo (get-in ckpt1 [:items "T1" :repo])
                          observe #(vector (git-in repo "status" "--porcelain")
                                           (git-in repo "worktree" "list" "--porcelain")
                                           (git-in remote "show-ref"))
                          original (observe)
                          preview (resume-draft root run-id)
                          row (first (:items preview))
                          text (:out (command root "resume" "draft" run-id))]
                      (is (= ["publication" "retry-mr" "none" "match"]
                             [(:kind row) (:action row) (get-in row [:mr :status]) (get-in row [:remote :status])]))
                      (is (= (:verified-sha row) (:head row) (get-in row [:remote :sha])))
                      (is (= (str "taskdock --root " (u/shell-quote root) " agent resume " run-id " --retry-item T1")
                             (:command preview)))
                      (is (str/includes? text (:command preview)))
                      (is (str/includes? text "only if no MR was created"))
                      (is (= original (observe)))
                      (is (every? #(= :get (:method %)) (drop before @(:requests srv)))))
                    (with-redefs [bgit/remote (constantly (apply str (repeat 40 "a")))]
                      (let [preview (resume-draft root run-id)]
                        (is (= ["remote-changed"] (get-in preview [:items 0 :blockers])))
                        (is (empty? (get-in preview [:items 0 :recovery-flags])))
                        (is (nil? (:command preview)))))
                    (with-redefs [bgit/remote (fn [& _] (is false "offline remote check"))
                                  bplan/host-adapter! (fn [& _] (is false "offline host lookup"))]
                      (let [before (count @(:requests srv))
                            preview (resume-draft root run-id "-q")
                            row (first (:items preview))]
                        (is (= before (count @(:requests srv))))
                        (is (= "unknown" (get-in row [:remote :status]) (get-in row [:mr :status])))
                        (is (= "reconcile-mr" (:action row)))
                        (is (empty? (:recovery-flags row)))
                        (is (nil? (:command preview)))))
                    (let [error {:operation "create-mr" :category "server-error" :http-status 503
                                 :outcome "unknown" :next-action "reconcile-mr"}
                          data (report root run-id)]
                      (is (= error (get-in data [:attempts 0 :publication-error])))
                      (is (= error (get-in data [:item-summaries 0 :publication-error])))
                      (is (= error (get-in (newest root) [:items :T1 :publication-error])))
                      (doseq [out [(:out (command root "report" run-id))
                                   (:out (command root "report" run-id "--full"))]]
                        (is (str/includes? out "create-mr  server-error HTTP 503  write=unknown"))
                        (is (str/includes? out "Resume to reconcile"))))
                    ;; A read failure, even with retry consent, cannot authorize a second POST.
                    (with-redefs [mr-write/reconcile-open!
                                  (fn [& _] (u/fail! 1 "private lookup error" {:http/status :unreachable}))]
                      (let [preview (resume-draft root run-id)]
                        (is (= {:status "unknown" :reason "unreachable"} (get-in preview [:items 0 :mr])))
                        (is (nil? (:command preview)))
                        (is (not (str/includes? (pr-str preview) "private lookup error"))))
                      (let [before (count @(:requests srv))
                            r (command root "resume" run-id "--retry-item" "T1")]
                        (is (= 1 (:exit r)))
                        (is (= before (count @(:requests srv))))
                        (is (= {:operation "reconcile-mr" :category "transport"
                                :outcome "unknown" :next-action "reconcile-mr"}
                               (:publication-error (peek (:attempts (report root run-id))))))
                        (is (not (str/includes? (:err r) "private lookup error")))))
                    ;; Plain resume must NOT auto-create (zero POSTs) and stops with exit 4!
                    (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                          r2 (command root "resume" run-id)]
                      (is (= u/exit-manual (:exit r2)) r2)
                      (is (str/includes? (:err r2) "--retry-item T1"))
                      (is (= "no-match" (get-in (newest root) [:items :T1 :publication-error :category])))
                      (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                          "plain resume in :opening must be strictly read-only"))
                    ;; Explicit --retry-item T1 retries MR create WITHOUT re-running worker!
                    (swap! state assoc :post-mode nil)
                    (let [r3 (command root "resume" run-id "--retry-item" "T1")]
                      (is (zero? (:exit r3)) r3)
                      (is (= 1 @worker-calls) "worker must NOT re-run on :opening --retry-item")
                      (is (nil? (get-in (newest root) [:items :T1 :publication-error])))
                      (is (not (str/includes? (:out (command root "report" run-id)) "HTTP 503")))
                      (is (str/includes? (:out (command root "report" run-id "--full")) "HTTP 503"))
                      (is (= :done (:state (files/get-item! ws "T1"))))))

                  ;; Case B: 503 AFTER server created the MR -> plain resume adopts, audits, links, verifies, completes!
                  (swap! state assoc :post-mode :503-after-create)
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T2" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        posts-before (count (filter #(= :post (:method %)) @(:requests srv)))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (let [preview (resume-draft root run-id)
                          row (first (:items preview))]
                      (is (= ["publication" "adopt-mr" "match" "owner/repo/pull/13"]
                             [(:kind row) (:action row) (get-in row [:mr :status]) (:mr-ref row)]))
                      (is (= [] (:recovery-flags row)))
                      ;; Resume must query the host again even after a successful draft.
                      (swap! state update :mrs #(conj (pop %) (assoc (peek %) :state "closed")))
                      (is (= u/exit-manual (:exit (command root "resume" run-id))))
                      (swap! state update :mrs #(conj (pop %) (assoc (peek %) :state "open"))))
                    (swap! state assoc :post-mode nil)
                    (let [r2 (command root "resume" run-id)
                          audit (writes/read-audit-since ws 0)]
                      (is (zero? (:exit r2)) r2)
                      (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                          "adopting existing MR sends zero POST requests")
                      (is (= 2 @worker-calls) "worker must NOT re-run when adopting")
                      (is (= :done (:state (files/get-item! ws "T2"))))
                      (is (some #(and (= "T2" (:item %)) (= "owner/repo/pull/13" (:ref %))
                                      (true? (get-in % [:change :adopted])))
                                audit)
                          "adopted MR must be audited in writes.log")))

                  ;; Case C: Conflict (>1 matches, closed match, SHA mismatch, partial fields) stops exit 4
                  ;; even with --retry-item T3!
                  (swap! state assoc :post-mode :503-after-create)
                  (let [r1 (command root "run" "codex" "--branch-per-item" "--reviewer" "bob"
                                    "--items" "T3" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        t3-mr (last (:mrs @state))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    ;; C1: Partial fields (missing reviewer "bob") -> conflict exit 4 even with --retry-item!
                    (let [preview (resume-draft root run-id)
                          row (first (:items preview))]
                      (is (= "conflict" (get-in row [:mr :status])))
                      (is (= ["mr-conflict"] (:blockers row)))
                      (is (empty? (:recovery-flags row)))
                      (is (nil? (:command preview))))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "owner/repo/pull/14"))
                      (is (str/includes? (:err rc) "reviewers"))
                      (is (= "conflict" (get-in (newest root) [:items :T3 :publication-error :category]))))
                    ;; C2: Closed match -> conflict exit 4!
                    (swap! state update :mrs #(conj (pop %) (assoc t3-mr :state "closed" :requested_reviewers [{:login "bob"}])))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "closed")))
                    ;; C3: SHA mismatch -> conflict exit 4!
                    (swap! state update :mrs #(conj (pop %) (-> t3-mr
                                                                (assoc :requested_reviewers [{:login "bob"}])
                                                                (assoc-in [:head :sha] "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef"))))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "head SHA")))
                    ;; C4: Multiple matches -> conflict exit 4 naming both refs!
                    (swap! state update :mrs #(conj (pop %)
                                                    (assoc t3-mr :number 14 :requested_reviewers [{:login "bob"}])
                                                    (assoc t3-mr :number 15 :requested_reviewers [{:login "bob"}])))
                    (let [rc (command root "resume" run-id "--retry-item" "T3")]
                      (is (= u/exit-manual (:exit rc)) rc)
                      (is (str/includes? (:err rc) "owner/repo/pull/14"))
                      (is (str/includes? (:err rc) "owner/repo/pull/15")))))))))))

    (testing "crash before and after link-mr! (:opened + :post-link-digest) and verify-mr! failure (:linked)"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              outside (tu/temp-dir)
              state (atom {:mrs [] :next-num 12
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              worker-calls (atom 0)
              link-calls (atom 0)]
          (tu/with-fake-server [srv (partial fake-mr-server :gitlab state)]
            (let [fake-url (fake-remote-url-for :gitlab srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :gitlab srv)
                                             :done-at :mr-open}})
                  ws (config/load-workspace root {} nil)
                  _ (add! root "Crash before link" "--checkout" "backend")
                  _ (add! root "Crash after link" "--checkout" "backend")
                  _ (add! root "Concurrent edit during link" "--checkout" "backend")
                  _ (add! root "Verify failure retries verify only" "--checkout" "backend")
                  orig-link mr-write/link-mr!]
              (binding [config/*cwd* outside]
                (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [item repo]} _]
                                           (swap! worker-calls inc)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Commit " item))
                                           (ready-in repo))]
                  ;; 1. Crash right BEFORE link-mr! (checkpoint has :opened + :post-link-digest, disk has pre-link digest)
                  (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "simulated crash before link" {:taskdock/exit 1})))]
                    (let [r1 (command root "run" "codex" "--branch-per-item"
                                      "--items" "T1" "--grant" "commit,push,open-mr")
                          run-id (:id (newest root))
                          ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                      (is (= 1 (:exit r1)) r1)
                      (is (= :opened (get-in ckpt [:items "T1" :publication :stage])))
                      (is (= {:operation :link-mr :category :unknown :outcome :confirmed :next-action :check-link}
                             (get-in ckpt [:items "T1" :history 0 :publication-error])))
                      (is (not (str/includes? (pr-str ckpt) "simulated crash before link")))
                      (is (some? (get-in ckpt [:items "T1" :publication :post-link-digest])))))
                  (let [run-id (:id (newest root))
                        posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r2 (command root "resume" run-id)]
                    (is (zero? (:exit r2)) r2)
                    (is (= 1 @worker-calls) "worker must not re-run")
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv)))) "MR must not be re-created")
                    (is (= ["group/project!12"] (item/related-entries (:related (files/get-item! ws "T1"))))))

                  ;; 2. Crash right AFTER link-mr! wrote disk (checkpoint still has :opened + :post-link-digest)
                  (with-redefs [mr-write/link-mr! (fn [w it ref opts]
                                                    (swap! link-calls inc)
                                                    (orig-link w it ref opts)
                                                    (throw (ex-info "simulated crash after link" {:taskdock/exit 1})))]
                    (let [r1 (command root "run" "codex" "--branch-per-item"
                                      "--items" "T2" "--grant" "commit,push,open-mr")
                          run-id (:id (newest root))
                          ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                      (is (= 1 (:exit r1)) r1)
                      (is (= :opened (get-in ckpt [:items "T2" :publication :stage])))
                      (is (some? (get-in ckpt [:items "T2" :publication :post-link-digest])))))
                  (let [run-id (:id (newest root))
                        links-before @link-calls]
                    (with-redefs [mr-write/link-mr! (fn [& _] (swap! link-calls inc) (is false "must NOT re-link when disk matches :post-link-digest"))]
                      (let [r2 (command root "resume" run-id)]
                        (is (zero? (:exit r2)) r2)
                        (is (= links-before @link-calls))
                        (is (= 2 @worker-calls))
                        (is (= :done (:state (files/get-item! ws "T2")))))))

                  ;; 3. Unrelated concurrent edit while :opened with :post-link-digest stops exit 4!
                  (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "simulated crash before link" {:taskdock/exit 1})))]
                    (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                             "--items" "T3" "--grant" "commit,push,open-mr")))))
                  (let [run-id (:id (newest root))
                        t3-path (:path (files/get-item! ws "T3"))]
                    (spit (str t3-path) (str (slurp (str t3-path)) "\nunrelated concurrent edit\n"))
                    (let [r2 (command root "resume" run-id)]
                      (is (= u/exit-manual (:exit r2)) r2)
                      (is (str/includes? (:err r2) "changed unexpectedly while linking MR"))))

                  ;; 4. Failure at verify-mr! (:linked) retries verification ONLY (no worker, push, create, or link)!
                  (swap! state assoc :verify-fail? true)
                  (let [r1 (command root "run" "codex" "--branch-per-item"
                                    "--items" "T4" "--grant" "commit,push,open-mr")
                        run-id (:id (newest root))
                        ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str run-id ".edn")))]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (= :linked (get-in ckpt [:items "T4" :publication :stage])))
                    (is (= {:operation :verify-mr :category :mismatch :outcome :confirmed :next-action :verify-mr}
                           (get-in ckpt [:items "T4" :history 0 :publication-error])))
                    (swap! state assoc :verify-fail? false)
                    (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                          w-before @worker-calls]
                      (with-redefs [mr-write/link-mr! (fn [& _] (is false "must not re-link from :linked"))
                                    mr-write/create-mr! (fn [& _] (is false "must not re-create from :linked"))]
                        (let [r2 (command root "resume" run-id)]
                          (is (zero? (:exit r2)) r2)
                          (is (= w-before @worker-calls))
                          (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv)))))
                          (is (= :done (:state (files/get-item! ws "T4")))))))))))))))))

(deftest mr-open-manual-closure-recovery
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos-parent (tu/temp-dir)
            remote (tu/temp-dir)
            _ (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
            outside (tu/temp-dir)
            state (atom {:mrs [] :next-num 12
                         :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
        (tu/with-fake-server [srv (partial fake-mr-server :github state)]
          (let [fake-url (fake-remote-url-for :github srv)
                root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                           :gates {:grantable [:commit :push :open-mr]}
                                           :git-host (host-cfg-for :github srv)
                                           :done-at :mr-open}})
                ws (config/load-workspace root {} nil)
                _ (add! root "Closed before MR open" "--checkout" "backend")
                _ (add! root "Closed during opening" "--checkout" "backend")
                _ (add! root "Closed after MR open before link" "--checkout" "backend")]
            (binding [config/*cwd* outside]
              (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            worker/run (fn [{:keys [item repo]} _]
                                         (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "Commit " item))
                                         (ready-in repo))]
                ;; 1. Closed (:done) before MR open (:open-failed / :pushed): stops exit 4 naming branch & SHA;
                ;; --skip-item skips cleanly without sending POST!
                (swap! state assoc :post-mode :422)
                (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                         "--items" "T1" "--grant" "commit,push,open-mr"))))
                (let [run1 (newest root)
                      run-id (:id run1)
                      by1 (item-by run1 "T1")
                      sha1 (get-in run1 [:items :T1 :execution :ready :sha])]
                  (is (zero? (:exit (run-cli "done" "T1" "--root" root "--by" by1 "--result" "closed manually"))))
                  (swap! state assoc :post-mode nil)
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "closed-before-mr-open"))
                    (is (str/includes? (:err r1) sha1))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                        "must never open MR under closed item"))
                  (let [r2 (command root "resume" run-id "--skip-item" "T1")]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status (newest root))))))

                ;; 2. Closed (:done) during :opening -> read-only reconcile!
                (swap! state assoc :post-mode :503-after-create)
                (is (= u/exit-manual (:exit (command root "run" "codex" "--branch-per-item"
                                                     "--items" "T2" "--grant" "commit,push,open-mr"))))
                (let [run2 (newest root)
                      run-id (:id run2)
                      by2 (item-by run2 "T2")]
                  (is (zero? (:exit (run-cli "done" "T2" "--root" root "--by" by2 "--result" "closed manually"))))
                  (swap! state assoc :post-mode nil)
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "taskdock link T2 --mr owner/repo/pull/12"))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))))
                  ;; After user links MR manually, plain resume verifies read-only and finishes :done!
                  (is (zero? (:exit (run-cli "link" "T2" "--root" root "--mr" "owner/repo/pull/12"))))
                  (let [r2 (command root "resume" run-id)]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status (newest root))))))

                ;; 3. Closed (:done) after MR open before linking (:opened): stops exit 4 printing
                ;; `taskdock link T3 --mr owner/repo/pull/13`; after user links it, plain resume
                ;; verifies read-only against host and advances cleanly to :done!
                (with-redefs [mr-write/link-mr! (fn [& _] (throw (ex-info "crash before link" {:taskdock/exit 1})))]
                  (is (= 1 (:exit (command root "run" "codex" "--branch-per-item"
                                           "--items" "T3" "--grant" "commit,push,open-mr")))))
                (let [run3 (newest root)
                      run-id (:id run3)
                      by3 (item-by run3 "T3")]
                  (is (zero? (:exit (run-cli "done" "T3" "--root" root "--by" by3 "--result" "closed manually"))))
                  (let [r1 (command root "resume" run-id)]
                    (is (= u/exit-manual (:exit r1)) r1)
                    (is (str/includes? (:err r1) "taskdock link T3 --mr owner/repo/pull/13")))
                  ;; User links MR manually -> digest on disk now differs from :ready :work-digest,
                  ;; yet plain agent resume verifies read-only against host and completes cleanly!
                  (is (zero? (:exit (run-cli "link" "T3" "--root" root "--mr" "owner/repo/pull/13"))))
                  (let [posts-before (count (filter #(= :post (:method %)) @(:requests srv)))
                        r2 (command root "resume" run-id)
                        final-run (newest root)]
                    (is (zero? (:exit r2)) r2)
                    (is (= "done" (:status final-run)))
                    (is (= posts-before (count (filter #(= :post (:method %)) @(:requests srv))))
                        "manual closure recovery must be strictly read-only on host")
                    (is (empty? (lock/list-locks (:locks-dir ws))))))))))))))

(deftest mr-recovery-mixed-dedup-prompt-validation-and-partial-reviewers
  (when (fs/which "git")
    (testing "prompt includes commit-message-to-MR guidance, post-create writes.log failure stays :opening and reconciles, and manual closure on :opening audits adoption"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              state (atom {:mrs [] :next-num 30
                           :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})
              prompts (atom [])]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [fake-url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at :mr-open}})
                  _ (add! root "mr audit fail recover" "--checkout" "backend")
                  orig-append writes/append-audit!
                  fail-audit? (atom true)]
              (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                            writes/append-audit! (fn [& args]
                                                   (if (compare-and-set! fail-audit? true false)
                                                     (throw (ex-info "disk full" {}))
                                                     (apply orig-append args)))
                            worker/run (fn [{:keys [repo]} p]
                                         (swap! prompts conj p)
                                         (spit (str (fs/path repo "f.txt")) "ok\n")
                                         (git-in repo "add" "f.txt")
                                         (git-in repo "commit" "-qm" "MR subject\n\nMR body.")
                                         (ready-in repo))]
                ;; Run 1: MR created on host, then writes.log fails -> exit 4, stays :opening!
                (let [r1 (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                  "--grant" "commit,push,open-mr")
                      run1 (newest root)]
                  (is (= 4 (:exit r1)) r1)
                  (is (= 1 (count (:mrs @state))))
                  (is (= "opening" (get-in run1 [:items :T1 :publication :stage])))
                  (is (= "audit-failed" (get-in run1 [:items :T1 :publication-error :category])))
                  (is (not (re-find #"MR body|MR subject|disk full" (slurp (str (bstore/path (:id run1) ".edn"))))))
                  (is (str/includes? (first @prompts) "Make one clean commit whose subject and body will be used as the merge request title and description"))
                  ;; Resume adopts existing MR without creating a duplicate, audits it, links, and closes!
                  (with-redefs [worker/run (fn [& _] (is false "must not re-run worker"))]
                    (let [r2 (command root "resume" (:id run1))
                          run2 (newest root)
                          ws (config/load-workspace root {} nil)
                          audit (writes/read-audit-since ws 0)]
                      (is (zero? (:exit r2)) r2)
                      (is (= 1 (count (:mrs @state))) "no duplicate MR created")
                      (is (= "done" (:status run2)))
                      (is (some #(and (= "open" (get-in % [:change :op]))
                                      (true? (get-in % [:change :adopted])))
                                audit)))))))))))

    (testing "GitHub :reject-reviewers and GitLab :drop-reviewer partial reviewer failures stop with exit 4 on verify-mr!"
      (doseq [[kind hook-mode] [[:github :reject-reviewers] [:gitlab :drop-reviewer]]]
        (tu/with-isolated-config
          (let [repos-parent (tu/temp-dir)
                remote (tu/temp-dir)
                _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                state (atom {:mrs [] :next-num 40 :post-mode hook-mode
                             :head-sha (fn [branch] (git-in remote "rev-parse" (str "refs/heads/" branch)))})]
            (tu/with-fake-server [srv (partial fake-mr-server kind state)]
              (let [fake-url (fake-remote-url-for kind srv)
                    root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                               :gates {:grantable [:commit :push :open-mr]}
                                               :git-host (host-cfg-for kind srv)
                                               :done-at :mr-open}})
                    _ (add! root "reviewer verify" "--checkout" "backend")]
                (with-redefs [bplan/mr-remote-urls! (fn [_ br] {:push-url fake-url :fetch-url (when br fake-url)})
                              worker/run (fn [{:keys [repo]} _]
                                           (spit (str (fs/path repo "rv.txt")) "ok\n")
                                           (git-in repo "add" "rv.txt")
                                           (git-in repo "commit" "-qm" "Reviewer check")
                                           (ready-in repo))]
                  (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                   "--grant" "commit,push,open-mr" "--reviewer" "alice,bob")]
                    (is (= 4 (:exit r)) (str kind " " r))))))))))

    (testing "mixed open-mr and push-only items across two clones deduplicate branches, and offline checks reject unset origin/HEAD, bad --target, and GitLab sub-path mismatch"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              clone-a (init-bare-and-clone! remote (fs/path repos-parent "clone-a") "main")
              clone-b (let [p (str (fs/path repos-parent "clone-b"))]
                        (p/shell {:out :string :err :string} "git" "clone" "-q" remote p)
                        (git-in p "config" "user.name" "alice")
                        (git-in p "config" "user.email" "alice@example.com")
                        (git-in p "config" "commit.gpgsign" "false")
                        (str (fs/canonicalize p)))
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]}
                                         :gates {:grantable [:commit :push :open-mr]}
                                         :git-host {:adapter :github}}})
              _ (add! root "same feature title" "--checkout" "clone-a")
              _ (add! root "same feature title" "--checkout" "clone-b")]
          ;; Case-insensitive path normalization on network push URLs:
          (is (= (bgit/normalize-push-url clone-a "https://github.com/Org/Repo.git")
                 (bgit/normalize-push-url clone-b "git@github.com:org/repo.git")))
          ;; Mixed open-mr + push-only across two independent clones of the same remote deduplicates (-2)!
          (with-redefs [bgit/single-push-url! (fn [_] "https://github.com/org/repo.git")
                        bplan/mr-remote-urls! (fn [_ br] {:push-url "https://github.com/org/repo.git"
                                                          :fetch-url (when br "https://github.com/org/repo.git")})]
            (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1,T2"
                             "--grant" "T1=commit,push,open-mr" "--grant" "T2=commit,push" "--json")
                  j (json/parse-string (:out r) true)]
              (is (zero? (:exit r)) r)
              (is (= "same-feature-title" (get-in j [:items :T1 :branch])))
              (is (= "same-feature-title-2" (get-in j [:items :T2 :branch])))))
          ;; Invalid --target fails offline in draft.
          (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                           "--grant" "commit,push,open-mr" "--target" "bad..branch")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "invalid --target branch") r))
          ;; Explicit --base origin/HEAD when refs/remotes/origin/HEAD is unset fails offline.
          (git-in clone-a "remote" "set-head" "origin" "-d")
          (let [r (command root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                           "--base" "origin/HEAD" "--grant" "commit")]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "origin/HEAD is not set") r)))))

    (testing "resume skips grant validation on already-finished items, swap-save! preserves atom on write error, and minor helpers behave cleanly"
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:gates {:grantable [:commit :deploy]}}})
              _ (add! root "done item" "--checkout" "none")
              _ (add! root "pending item" "--checkout" "none")]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (if (= "T1" item)
                                       "READY [tests=passed] t1 done"
                                       (u/fail! u/exit-error "t2 failed")))]
            (let [r1 (command root "run" "codex" "--no-repo" "--items" "T1,T2"
                              "--grant" "T1=deploy" "--grant" "T2=none")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              (is (= "done" (get-in run1 [:items :T1 :completion :stage])))
              ;; Revoke :deploy from workspace :grantable before resuming T2!
              (let [cfile (str (fs/path root "config.edn"))]
                (spit cfile (pr-str (assoc (config/read-edn-file cfile) :gates {:grantable [:commit]}))))
              (with-redefs [worker/run (fn [_ _] "READY [tests=passed] t2 done")]
                (let [r2 (command root "resume" (:id run1))]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status (newest root)))))))))
        ;; swap-save! does not mutate run-atom if save! fails.
        (let [a (atom {:id "r1" :status :running})
              lk (Object.)]
          (with-redefs [bstore/save! (fn [_] (throw (ex-info "disk full" {})))]
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"disk full"
                                  (bstore/swap-save! a lk assoc :status :failed)))
            (is (= :running (:status @a)))))
        ;; classify-worker-liveness checks :worker-proc even when :worker-exited? is nil.
        (is (= :live (:state (policy/classify-worker-liveness
                              {:stage :worker-started :worker-exited? nil
                               :worker-proc {:pid 999 :start 1 :host "h" :pid-ns "ns"}}
                              {:host "h" :pid-ns "ns" :alive-fn (constantly true)}))))
        ;; sanitize-item-for-report does not inject :mr nil when :mr is absent.
        (let [s (bstore/sanitize-item-for-report {:id "T1" :execution {:ready nil} :publication {:stage :pending} :history []})]
          (is (not (contains? (:publication s) :mr))))
        ;; item-counts reports 0 failed on :paused runs even with prior failed attempt on a blocked item.
        (let [counts (bstore/item-counts {:status :paused :order ["T1"]
                                          :items {"T1" {:completion {:stage :pending}
                                                        :history [{:outcome :failed}]}}})]
          (is (= 0 (:failed counts)))
          (is (= 1 (:waiting counts))))))))

(deftest shared-mr-summary
  (let [render (fn [subjects]
                 (with-redefs [bgit/run-git (constantly (str/join "\u0000" (map #(str "abcdef1234567890 " %) subjects)))]
                   (#'bexec/shared-mr-text "repo" "base" "head" {:order ["OPS1"]})))
        subjects (mapv #(str "Update section " %) (range 1 24))
        {:keys [title text]} (render subjects)]
    (is (= "23 changes — Update section 1 · Update section 12 · Update section 23" title))
    (is (= (mapv #(str "- " %) subjects) (str/split-lines text)))
    (is (= "Parse [] and ()" (:title (render ["Parse [] and () (OPS2)"]))))
    (is (<= (count (:title (render (repeat 23 (apply str (repeat 200 "a")))))) 100))
    (is (= "- Index results\n- Fix pagination\n- Commit abcdef123456\n- Commit abcdef123456\n- Commit abcdef123456"
           (:text (render ["[OPS1] Index results" "ops002: Fix pagination" "OPS3"
                           "Inspect /home/alice/private" "Use token=example"]))))))

(deftest shared-mr-input-validation
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          _ (add! root "First")
          shared ["--branch" "feature" "--shared-mr" "--target" "main"]
          run (fn [draft? flags]
                (apply command root "run" (concat (when draft? ["draft"])
                                                  ["codex" "--items" "T1" "--grant" "commit,push,open-mr"] flags)))]
      (doseq [draft? [true false]
              mode [["--branch" "feature"] ["--branch-per-item"] ["--no-repo"] ["--review-only"] ["--existing-mr"]]
              flag ["--mr-title" "--mr-text" "--mr-text-file"]]
        (let [r (run draft? (conj mode flag "sample"))]
          (is (= 1 (:exit r)) r)
          (is (str/includes? (:err r) (str flag " requires --shared-mr")) r)))
      (doseq [draft? [true false]
              flags [["--mr-text" "a" "--mr-text-file" "file.md"] ["--mr-title" "a" "--mr-title" "b"]]]
        (is (= 1 (:exit (run draft? (into shared flags))))))
      (is (nil? (latest root))))))

(deftest single-item-shared-mr
  (when (fs/which "git")
    (doseq [[flags title text] [[[] "Index results" "- Index results"]
                                [["--mr-title" "Improve search"] "Improve search" "- Index results"]
                                [["--mr-text" "Faster lookups"] "Index results" "Faster lookups"]]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              remote (tu/temp-dir)
              repo (fs/path parent "backend")
              _ (init-bare-and-clone! remote repo)
              _ (git-in repo "checkout" "-qb" "feature")
              state (atom {:mrs [] :head-sha #(git-in remote "rev-parse" (str "refs/heads/" %))})]
          (tu/with-fake-server [srv (partial fake-mr-server :gitlab state)]
            (let [root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :gitlab srv)
                                             :done-at :mr-open}})
                  args ["codex" "--branch" "feature" "--shared-mr" "--target" "main"
                        "--items" "T1" "--grant" "commit,push,open-mr"]]
              (add! root "Private title" "--checkout" "backend")
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url (fake-remote-url-for :gitlab srv)})
                            worker/run (fn [{:keys [repo scratch]} prompt]
                                         (is (str/includes? prompt "follow-ups.json"))
                                         (spit (fs/file scratch "follow-ups.json")
                                               (json/generate-string
                                                {:proposals [{:title "Document the index format" :ready true
                                                              :prompt "Add an index example to the backend README."
                                                              :location "README.md" :reason "Help new users."
                                                              :evidence "The usage section omits indexing."
                                                              :reproduction "Compare usage with the index command."
                                                              :acceptance "The example produces a readable index."}]}))
                                         (spit (str (fs/path repo "index")) "ok")
                                         (git-in repo "add" "index")
                                         (git-in repo "commit" "-qm" "T1: Index results\n\nPrivate body")
                                         (str (ready-in repo) " private worker notes"))]
                (when (empty? flags)
                  (spit (str (fs/path config/*cwd* "empty.md")) "  ")
                  (doseq [invalid [["--mr-title" " "] ["--mr-title" "multi\nline"] ["--mr-text" " "]
                                   ["--mr-text-file" "missing.md"] ["--mr-text-file" "empty.md"]
                                   ["--mr-text" "/merge"] ["--mr-title" "Draft: Search"]]
                          r [(apply command root "run" "draft" (into args invalid))
                             (apply command root "run" (into args invalid))]]
                    (is (= 1 (:exit r)) (pr-str [invalid r])))
                  (is (nil? (latest root))))
                (let [r (apply command root "run" (into args flags))]
                  (is (zero? (:exit r)) r)
                  (let [ws (config/load-workspace root)]
                    (is (= (str "T1, " (:related (files/get-item! ws "T1")))
                           (:related (files/get-item! ws "T2")))))
                  (is (= [{:title title :description text}]
                         (mapv #(select-keys % [:title :description]) (:mrs @state)))))))))))))

(deftest shared-mr-finalization-output
  (when (fs/which "git")
    (doseq [done-at [:mr-open :manual]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              remote (tu/temp-dir)
              repo (fs/path parent "backend")
              _ (init-bare-and-clone! remote repo)
              _ (git-in repo "checkout" "-qb" "feature")
              state (atom {:mrs [] :head-sha #(git-in remote "rev-parse" (str "refs/heads/" %))})
              calls (atom [])]
          (tu/with-fake-server [srv (partial fake-mr-server :github state)]
            (let [root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :gates {:grantable [:commit :push :open-mr]}
                                             :git-host (host-cfg-for :github srv)
                                             :done-at done-at}})
                  ws (config/load-workspace root {} nil)
                  manual? (= :manual done-at)]
              (doseq [title ["First" "Second" "Third"]]
                (add! root title "--checkout" "backend"))
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url (fake-remote-url-for :github srv)})
                            worker/run (fn [{:keys [item repo]} _]
                                         (swap! calls conj item)
                                         (spit (str (fs/path repo item)) "ok")
                                         (git-in repo "add" item)
                                         (git-in repo "commit" "-qm" (str item ": " ({"T1" "Index results" "T2" "Fix pagination" "T3" "Add filters"} item)
                                                                          "\n\nPrivate details"))
                                         (ready-in repo))]
                (let [{:keys [exit err out]} (command root "run" "codex" "--branch" "feature" "--shared-mr"
                                                      "--target" "main" "--items" "T1-T3" "--grant" "commit,push,open-mr")
                      lines (str/split-lines err)
                      paths (mapv #(str (:path (files/get-item! ws %))) ["T3" "T1" "T2"])
                      finalizing #(str/includes? % "finalizing shared MR owner/repo/pull/12")]
                  (is (= (if manual? u/exit-unavailable 0) exit) err)
                  (is (= "3 changes — Index results · Fix pagination · Add filters" (:title (first (:mrs @state)))))
                  (is (= "- Index results\n- Fix pagination\n- Add filters" (:body (first (:mrs @state)))))
                  (is (= ["T1" "T2" "T3"] @calls (mapv second (re-seq #" (T\d+) codex-" err))))
                  (is (= 1 (count (filter finalizing lines))) err)
                  (is (= paths (take 3 (rest (drop-while (complement finalizing) lines)))) err)
                  (is (not (str/includes? err "released:")))
                  (is (empty? (lock/list-locks (:locks-dir ws))))
                  (is (str/includes? out (str "publication=verified  completed=" (if manual? 0 3)
                                              "/3  failed=0  shared-mr=owner/repo/pull/12")) out)
                  (when manual? (is (str/includes? err "T1 is blocked"))))))))))))

(deftest shared-mr-publication
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (tu/temp-dir)
            remote (tu/temp-dir)
            repo (fs/path parent "backend")
            _ (init-bare-and-clone! remote repo)
            _ (git-in repo "checkout" "-qb" "feature")
            state (atom {:mrs [] :post-mode :503-after-create
                         :head-sha #(git-in remote "rev-parse" (str "refs/heads/" %))})
            calls (atom [])
            pushes (atom 0)
            push bgit/push-branch!
            link mr-write/link-mr!]
        (tu/with-fake-server [srv (partial fake-mr-server :github state)]
          (let [root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                           :gates {:grantable [:commit :push :open-mr]}
                                           :git-host (host-cfg-for :github srv)
                                           :done-at :mr-open}})
                ws (config/load-workspace root {} nil)
                defaults ["--branch" "feature" "--shared-mr" "--target" "main" "--items" "T1-T2" "--grant" "commit,push,open-mr"]
                title "Improve search and filtering"
                description "## Search\n\nIndex results and add filters."
                file (str (fs/path config/*cwd* "summary.md"))
                args (conj defaults "--mr-title" title "--mr-text-file" "summary.md")]
            (spit file description)
            (add! root "First" "--checkout" "backend")
            (add! root "Second" "--checkout" "backend" "--waits-on" "T1")
            (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url (fake-remote-url-for :github srv)})
                          bgit/push-branch! (fn [& xs]
                                              (apply push xs)
                                              (when (= 1 (swap! pushes inc)) (throw (ex-info "lost response" {}))))
                          worker/run (fn [{:keys [item repo]} _]
                                       (is (= #{:commit} (writes/item-grants (files/get-item! ws item))))
                                       (swap! calls conj item)
                                       (if (= 2 (count @calls))
                                         "BLOCKED tests failed"
                                         (do
                                           (spit (str (fs/path repo item)) "ok")
                                           (git-in repo "add" item)
                                           (git-in repo "commit" "-qm" (str "Change " item))
                                           (ready-in repo))))]
              (let [draft (apply command root "run" "draft" "codex" args)
                    preview #(-> (apply command root "run" "draft" "codex" (conj % "--json")) :out
                                 (json/parse-string true) :mr-options)]
                (is (= ["commit-subjects" "commit-subjects"] ((juxt :title-source :text-source) (preview defaults))))
                (is (= [title description] ((juxt :title :text) (preview args))))
                (is (str/includes? (:out draft) title))
                (is (str/includes? (:out draft) description))
                (is (str/includes? (:out draft) "push once") draft)
                (is (str/includes? (:out draft) "done"))
                (doseq [done-at [:mr-merged :manual]]
                  (set-done-at! root done-at)
                  (let [d (apply command root "run" "draft" "codex" args)]
                    (is (zero? (:exit d)) d)
                    (is (= 2 (count (re-seq #"\bblocked\b" (:out d)))) d)
                    (is (not (str/includes? (:err d) "dependent item")) d)))
                (set-done-at! root :mr-open)
                (is (pos? (:exit (apply command root "run" "draft" "codex" (conj args "--grant" "T1=commit,push"))))))
              (let [r (apply command root "run" "codex" args)
                    id (:id (newest root))
                    resume #(command root "resume" id)]
                (is (pos? (:exit r)) r)
                (spit file "Changed since the run started")
                (is (= ["T1" "T2"] @calls) r)
                (is (str/includes? (:err r) "running  feature  verified-workers=1/2  commits=1  publication=pending  completed=0/2"))
                (is (str/includes? (:err r) "failed  feature  verified-workers=1/2  commits=1  publication=pending  completed=0/2  failed=1"))
                (is (zero? @pushes))
                (let [path (str (fs/path root "config.edn"))
                      saved (config/read-edn-file path)]
                  (spit path (pr-str (assoc-in saved [:gates :grantable] [:commit :push])))
                  (is (str/includes? (:err (resume)) "not grantable: open-mr"))
                  (is (zero? @pushes))
                  (spit path (pr-str saved)))
                (is (= :in-progress (:state (files/get-item! ws "T1"))))
                (let [checkpoint (bstore/path id ".edn")
                      before (slurp (str checkpoint))]
                  (with-redefs [bstore/closed-items (constantly {"T1" :done})]
                    (is (nil? (:reconcile-items (newest root))))
                    (let [r (command root "reconcile" id)]
                      (is (= u/exit-manual (:exit r)) r)
                      (is (str/includes? (:err r) "unpublished shared MR"))))
                  (is (= before (slurp (str checkpoint)))))
                (let [original (:doc (files/get-item! ws "T1"))]
                  (doseq [field ["Claimed" "Needs"]]
                    (files/rewrite! ws "T1" {:update #(item/set-field % field "changed")})
                    (let [r (resume)]
                      (is (= u/exit-manual (:exit r)) r)
                      (is (= ["T1" "T2"] @calls)))
                    (files/rewrite! ws "T1" {:update (constantly original)})))
                (let [r (resume)]
                  (is (= 1 @pushes) r)
                  (is (str/includes? (:err r) "running  feature  verified-workers=2/2  commits=2  publication=push-pending  completed=0/2"))
                  (is (pos? (:exit r))))
                (let [r (resume)]
                  (is (= u/exit-manual (:exit r)) r)
                  (is (str/includes? (:err r) "publication=pushed  completed=0/2"))
                  (is (str/includes? (:err r) "failed  feature  verified-workers=2/2  commits=2  publication=open-uncertain  completed=0/2"))
                  (is (= 1 (count (:mrs @state))) r))
                (with-redefs [mr-write/reconcile-open! (fn [& _] {:status :conflict :details "different target"})]
                  (let [r (resume)]
                    (is (= u/exit-manual (:exit r)) r)
                    (is (str/includes? (:err r) "Resolve manually") r)
                    (is (not (str/includes? (:err r) "--skip-item")) r)))
                ;; Interrupt the final item after verification but before :completing.
                (with-redefs [policy/done-result-text (fn [_] (throw (ex-info "interrupted" {})))]
                  (is (pos? (:exit (resume)))))
                (is (= :verified (get-in (config/read-edn-file (bstore/path id ".edn"))
                                         [:items "T2" :publication :stage])))
                (swap! state update-in [:mrs 0] assoc :state "closed" :merged true)
                (git-in remote "update-ref" "-d" "refs/heads/feature")
                (is (= "complete" (get-in (resume-draft root id) [:items 1 :action])))
                ;; Crash before the move, tighten the policy, then interrupt the
                ;; block too. Both the new target and its reason must survive.
                (with-redefs [cmd/done (fn [& _] (throw (ex-info "before done" {})))]
                  (is (pos? (:exit (resume)))))
                (set-done-at! root :manual)
                (with-redefs [cmd/block (fn [& _] (throw (ex-info "before block" {})))]
                  (is (pos? (:exit (resume)))))
                (let [completion (get-in (config/read-edn-file (bstore/path id ".edn")) [:items "T2" :completion])]
                  (is (= :blocked (:target-state completion)))
                  (is (str/includes? (str (:reason completion)) "close manually")))
                (is (= :in-progress (:state (files/get-item! ws "T2"))))
                (set-done-at! root :mr-open)
                (with-redefs [mr-write/link-mr! (fn [ws it & xs]
                                                  (let [res (apply link ws it xs)]
                                                    (when (= "T1" (:id it)) (throw (ex-info "interrupted" {})))
                                                    res))]
                  (let [{:keys [exit err]} (resume)]
                    (is (pos? exit))
                    (is (str/includes? err "finalizing shared MR owner/repo/pull/12"))
                    (is (str/includes? err (str (:path (files/get-item! ws "T2")))))
                    (is (not (re-find #"released:| T\d+ codex-" err)))
                    (is (str/includes? err "completed=1/2  failed=1  shared-mr=owner/repo/pull/12"))
                    (is (str/includes? err "T1: MR linking failed"))
                    (is (str/includes? err "agent resume"))))
                (is (= "link-mr" (get-in (resume-draft root id) [:items 0 :action])))
                ;; The move can succeed before done returns its path. Resume
                ;; must finish the rewrite under the same lock and show the path.
                (let [rewrite @#'files/rewrite-path!]
                  (with-redefs [files/rewrite-path! (fn [path f]
                                                      (if (path-in-dir? path "done")
                                                        (u/fail! 1 "interrupted after move")
                                                        (rewrite path f)))]
                    (let [{:keys [exit err]} (resume)]
                      (is (pos? exit))
                      (is (str/includes? err "T1: interrupted after move"))
                      (is (not (re-find #"released:| T\d+ codex-" err)))
                      (is (= ["T1"] (mapv :item (lock/list-locks (:locks-dir ws))))))))
                (let [r (resume)]
                  (is (str/includes? (:err r) "publication=verified  completed=1/2"))
                  (let [[header & paths] (str/split-lines (:err r))]
                    (is (str/includes? header "finalizing shared MR owner/repo/pull/12"))
                    (is (= [(str (:path (files/get-item! ws "T1")))] paths)))
                  (is (str/includes? (:out r) "verified-workers=2/2  commits=2  publication=verified  completed=2/2"))
                  (is (str/includes? (:out r) "failed=0  shared-mr=owner/repo/pull/12"))
                  (is (empty? (lock/list-locks (:locks-dir ws))))
                  (is (zero? (:exit r)) r))
                (is (= 1 @pushes))
                (is (= ["T1" "T2" "T2"] @calls))
                (is (= 1 (count (:mrs @state))))
                (is (= [title description] ((juxt :title :body) (first (:mrs @state)))))
                (is (not (str/includes? (str (newest root) (report root id)) "Index results and add filters.")))
                (doseq [id ["T1" "T2"]]
                  (let [it (files/get-item! ws id)]
                    (is (= :done (:state it)))
                    (is (= ["owner/repo/pull/12"] (item/related-entries (:related it))))))))))))))

(defn- review-server [remote state {:keys [uri method json]}]
  (let [path "/api/v3/repos/owner/repo/pulls/12"
        reviews (str path "/reviews")
        tip (git-in remote "rev-parse" "feature")]
    (cond
      (= uri path)
      [200 {:number 12 :state (or (:status @state) "open")
            :head {:ref "feature" :sha (or (:sha @state) tip)
                   :repo {:full_name (or (:fork @state) "owner/repo")}}
            :base {:ref "main" :repo {:full_name "owner/repo"}}}]
      (= uri "/api/v3/user") [200 {:id 7}]
      (= uri (str reviews "/1")) [200 (:review @state)]
      (= uri reviews)
      (if (= method :post)
        (let [review (assoc json :state "COMMENTED" :id 1 :user {:id 7})]
          (swap! state #(-> % (assoc :review review) (update :posts inc)))
          (if (:lost? @state) [503 {}] [201 review]))
        [200 [(:review @state)]])
      :else [404 {}])))

(deftest local-repository-review
  (when (fs/which "git")
    (doseq [change [:none :dirty :commit :manual :resume]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              repo (init-git-repo! (fs/path parent "backend"))
              sha (git-in repo "rev-parse" "HEAD")
              root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                         :gates {:grantable [:commit :mr-comment]}}})
              draft #(command root "run" "draft" "codex" "--review-only" "--items" "T1" "--grant" %)]
          (add! root "Inspect backend" "--checkout" "backend")
          (doseq [bad ["commit" "mr-comment"]]
            (is (not (zero? (:exit (draft bad))))))
          (let [preview (draft "none")]
            (is (zero? (:exit preview)) preview)
            (is (every? #(str/includes? (:out preview) %) [sha "none" "done"])))
          (with-redefs [worker/run
                        (fn [{:keys [repo grants]} prompt]
                          (is (empty? grants))
                          (is (str/includes? prompt "Review only"))
                          (is (= "" (git-in repo "branch" "--show-current")))
                          (case change
                            :dirty (spit (fs/file repo "new") "unexpected")
                            :commit (do (spit (fs/file repo "new") "unexpected")
                                        (git-in repo "add" "new")
                                        (git-in repo "commit" "-qm" "Unexpected"))
                            :manual (set-done-at! root :manual)
                            nil)
                          (str (ready-in repo) " Found a missing check"))]
            (let [start #(command root "run" "codex" "--items" "T1" "--review-only" "--grant" "none")
                  r (if (= :resume change)
                      (with-redefs [cmd/done (fn [& _] (throw (ex-info "interrupted" {})))] (start))
                      (start))
                  id (:id (latest root))
                  _ (when (= :resume change)
                      (is (not (zero? (:exit r))))
                      (set-done-at! root :manual)
                      (is (str/includes? (:out (command root "resume" "draft" id)) "target=blocked"))
                      (command root "resume" id))
                  data (report root id)
                  summary (first (:item-summaries data))]
              (is (= sha (git-in repo "rev-parse" "HEAD")))
              (if (#{:none :manual :resume} change)
                (do
                  (is (= sha (:reviewed-sha summary)))
                  (is (= "local" (:review-status summary)))
                  (is (= ["not-applicable" "not-applicable"] (mapv (:outcomes summary) [:push :mr])))
                  (is (= 0 (get-in summary [:commits :commit-count])))
                  (is (= (if (= :none change) "done" "blocked") (get-in summary [:outcomes :completion])) r)
                  (is (str/includes? (:out (command root "report" id "-q")) (str "reviewed  " sha))))
                (do (is (not (zero? (:exit r))) r)
                    (is (nil? (:reviewed-sha summary)))
                    (is (not= "done" (get-in summary [:outcomes :completion]))))))))))))

(deftest pinned-source-push
  (when (fs/which "git")
    (let [remote (tu/temp-dir)
          repo (init-bare-and-clone! remote (fs/path (tu/temp-dir) "backend"))
          base (git-in repo "rev-parse" "HEAD")
          commit! (fn [msg]
                    (git-in repo "commit" "--allow-empty" "-qm" msg)
                    (git-in repo "rev-parse" "HEAD"))
          source (commit! "source")
          tip (commit! "candidate")
          ref "refs/heads/feature"]
      (git-in repo "push" "-q" "origin" (str source ":" ref))
      ;; The lease alone would allow a rewind. Ancestry must still hold.
      (is (thrown-with-msg? Exception #"does not descend" (bgit/push-branch! repo base "feature" source)))
      (is (= source (git-in remote "rev-parse" ref)))
      (git-in remote "update-ref" ref base)
      (is (thrown-with-msg? Exception #"git push failed" (bgit/push-branch! repo tip "feature" source)))
      (is (= base (git-in remote "rev-parse" ref)))
      (git-in remote "update-ref" "-d" ref)
      (is (thrown-with-msg? Exception #"git push failed" (bgit/push-branch! repo tip "feature" source)))
      (is (empty? (git-in repo "ls-remote" "origin" ref))))))

(deftest existing-mr-review
  (when (fs/which "git")
    (doseq [conflict? [false true]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              remote (tu/temp-dir)
              repo (init-bare-and-clone! remote (fs/path parent "backend"))
              edit! (fn [s]
                      (spit (fs/file repo "README.md") s)
                      (git-in repo "commit" "-qam" s))
              _ (git-in repo "branch" "feature")
              _ (when conflict? (edit! "target") (git-in repo "push" "-q" "origin" "main"))
              target (git-in repo "rev-parse" "main")
              _ (git-in repo "checkout" "-q" "feature")
              _ (edit! "source")
              _ (git-in repo "push" "-q" "origin" "feature")
              source (git-in repo "rev-parse" "HEAD")
              _ (spit (fs/file repo "README.md") "private")
              state (atom {:posts 0 :lost? true})
              pushes (atom 0)
              calls (atom [])
              push! bgit/push-branch!]
          (tu/with-fake-server [srv (partial review-server remote state)]
            (let [url (fake-remote-url-for :github srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [parent] :static ["device"]}
                                             :git-host (host-cfg-for :github srv)
                                             :gates {:grantable [:commit :push :mr-comment]} :done-at :mr-open}})
                  add-review! #(add! root % "--checkout" "backend" "--related" "owner/repo/pull/12" "--resources" "device")
                  _ (add-review! "Review changes")
                  _ (add-review! "Duplicate")
                  agent (if conflict? "copilot" "codex")
                  draft #(command root "run" "draft" "codex" "--existing-mr" "--items" % "--grant" "none")]
              (spit (fs/file root "AGENTS.md") "Workspace review instructions")
              (spit (fs/file root "RULES.md") "Workspace review rules")
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                            bgit/push-branch! (fn [& args]
                                                (is (= source (nth args 3)))
                                                (when (= 1 (swap! pushes inc))
                                                  (throw (ex-info "push refused" {})))
                                                (apply push! args)
                                                (throw (ex-info "lost push response" {})))
                            worker/run
                            (fn [{:keys [repo scratch grants]} prompt]
                              (when (= agent "copilot")
                                (is (str/includes? prompt "Workspace review instructions"))
                                (is (str/includes? prompt "Workspace review rules")))
                              (is (= "" (git-in repo "branch" "--show-current")))
                              (is (not (contains? grants :mr-comment)))
                              (if (str/includes? prompt "Resolve conflicts only")
                                (do
                                  (swap! calls conj :resolve)
                                  (is (= 1 (:exit (bgit/git-sh repo ["merge" "--no-commit" target]))))
                                  (spit (fs/file repo "README.md") "resolved")
                                  (git-in repo "commit" "-qam" "Resolve conflict"))
                                (do
                                  (swap! calls conj :review)
                                  (is (= (git-in repo "rev-parse" "HEAD") (git-in remote "rev-parse" "feature")))
                                  (is (str/includes? prompt (str target "...")))
                                  (spit (fs/file scratch "review.md") "No findings.")))
                              (ready-in repo))]
                (let [preview (draft "T1")]
                  (is (zero? (:exit preview)) preview)
                  (is (every? #(str/includes? (:out preview) %) [source target "device" "feature"])))
                (is (not (zero? (:exit (draft "T1-T2")))))
                (doseq [bad [{:status "closed"} {:fork "alice/repo"} {:sha target}]]
                  (swap! state merge bad)
                  (is (not (zero? (:exit (draft "T1")))))
                  (swap! state dissoc (first (keys bad))))
                (is (nil? (latest root)))
                (let [r (command root "run" agent "--existing-mr" "--items" "T1"
                                 "--grant" "commit,push,mr-comment")
                      id (:id (latest root))]
                  (is (not (zero? (:exit r))) r)
                  (when conflict?
                    (is (= [:resolve] @calls))
                    (is (= source (git-in remote "rev-parse" "feature")))
                    (is (str/includes? (:out (command root "resume" "draft" id "--existing-mr")) "MR match"))
                    (is (not (zero? (:exit (command root "resume" id "--existing-mr")))))
                    (is (= 2 @pushes))
                    (is (not= source (git-in remote "rev-parse" "feature")))
                    (is (str/includes? (:out (command root "resume" "draft" id "--existing-mr")) "MR match"))
                    (is (not (zero? (:exit (command root "resume" id "--existing-mr"))))))
                  (is (= 1 (:posts @state)))
                  (let [pending (first (:item-summaries (report root id)))]
                    (is (= "uncertain" (:review-status pending)))
                    (is (not= "done" (get-in pending [:outcomes :completion]))))
                  (let [res (command root "resume" id)
                        data (report root id)
                        summary (first (:item-summaries data))]
                    (is (zero? (:exit res)) res)
                    (is (= "posted" (:review-status summary)))
                    (is (= [1 0] ((juxt :posted :private-drafts) (get-in data [:summary :reviews :totals]))))
                    (is (= (get-in @state [:review :commit_id]) (:reviewed-sha summary)))
                    (is (= (if conflict? 1 0) (get-in summary [:commits :commit-count])))
                    (is (= (if conflict? "verified" "not-applicable") (get-in summary [:outcomes :push]))))
                  (is (= (if conflict? [:resolve :review] [:review]) @calls))
                  (is (= (if conflict? 2 0) @pushes))
                  (is (= 1 (:posts @state)))
                  (is (= (git-in remote "rev-parse" "feature") (get-in @state [:review :commit_id])))
                  (is (= target (git-in remote "rev-parse" "main")))
                  (is (= source (git-in repo "rev-parse" "HEAD")))
                  (is (= "private" (slurp (fs/file repo "README.md"))))
                  (is (= 1 (count (re-seq #"(?m)^worktree " (git-in repo "worktree" "list" "--porcelain"))))))))))))))

(deftest existing-mr-publication-guards
  (when (fs/which "git")
    (doseq [change [:none :head :permission :missing :findings :refused]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              remote (tu/temp-dir)
              repo (init-bare-and-clone! remote (fs/path parent "backend"))
              _ (git-in repo "push" "-q" "origin" "HEAD:refs/heads/topic")
              sha (atom (git-in repo "rev-parse" "HEAD"))
              note (atom nil)
              refuse? (atom (= :refused change))
              path "/api/v4/projects/group%2Fproject/merge_requests/12"
              handler (fn [{:keys [uri method json]}]
                        (cond
                          (= uri path) [200 {:iid 12 :state "opened" :source_project_id 6 :target_project_id 6
                                             :source_branch "topic" :target_branch "main" :sha @sha}]
                          (and (= method :post) @refuse?) [422 {}]
                          (= method :post) [201 (reset! note {:id 7 :body (:body json)})]
                          (= uri (str path "/notes/7")) [200 @note]
                          :else [404 {}]))]
          (tu/with-fake-server [srv handler]
            (let [url (fake-remote-url-for :gitlab srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :git-host (host-cfg-for :gitlab srv)
                                             :gates {:grantable [:mr-comment]}}})
                  file (fs/file root "config.edn")
                  _ (add! root "Review" "--checkout" "backend" "--related" "group/project!12")
                  _ (add! root "Missing" "--checkout" "backend")
                  _ (add! root "Ambiguous" "--checkout" "backend" "--related" "group/project!12" "--related" "group/project!13")]
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                            worker/run (fn [{:keys [scratch repo grants]} _]
                                         (is (empty? grants))
                                         (when-not (= change :missing)
                                           (spit (fs/file scratch "review.md") (if (= :findings change) "Missing guard." "No findings.")))
                                         (case change
                                           :permission (spit file (pr-str (assoc-in (config/read-edn-file file) [:gates :grantable] [:commit])))
                                           :head (reset! sha (apply str (repeat 40 "a")))
                                           nil)
                                         (ready-in repo))]
                (doseq [[id gates] [["T1" "commit,push"] ["T2" "none"] ["T3" "none"]]]
                  (is (not (zero? (:exit (command root "run" "draft" "codex" "--existing-mr" "--items" id "--grant" gates))))))
                (let [draft (command root "run" "draft" "codex" "--review-only" "--existing-mr" "--items" "T1" "--grant" "mr-comment")]
                  (is (zero? (:exit draft)) draft)
                  (is (every? #(str/includes? (:out draft) %) [@sha "mr-comment" "done"])))
                (let [ok? (boolean (#{:none :findings} change))
                      r (command root "run" "codex" "--review-only" "--existing-mr" "--items" "T1" "--grant" "mr-comment")
                      summary (first (:item-summaries (report root (:id (latest root)))))]
                  (is (= ok? (zero? (:exit r))) r)
                  (is (= ok? (= "done" (get-in summary [:outcomes :completion]))))
                  (is (= ok? (some? @note)))
                  (when (= :refused change)
                    (reset! refuse? false)
                    (is (zero? (:exit (command root "resume" (:id (latest root))))))
                    (is (some? @note)))
                  (when ok?
                    (is (= "posted" (:review-status summary)))
                    (is (str/includes? (:body @note) (if (= :findings change) "Missing guard." "No findings.")))
                    (is (str/includes? (:body @note) @sha))))))))))))

(defn- without-assessments [data]
  ;; Only the private assessment inside an attempt may contain finding text.
  (let [strip (fn [attempts] (mapv #(dissoc % :assessment) attempts))]
    (update-in data [:summary :reviews :results]
               (fn [rows] (mapv #(update % :attempts strip) rows)))))

(deftest private-review-attempts
  (when (fs/which "git")
    (doseq [kind [:github :gitlab]]
      (tu/with-isolated-config
        (let [parent (tu/temp-dir)
              repo (init-bare-and-clone! (tu/temp-dir) (fs/path parent "backend"))
              target (git-in repo "rev-parse" "HEAD")
              _ (spit (fs/file repo "README.md") "changed\n")
              _ (git-in repo "commit" "-qam" "Update example")
              _ (git-in repo "push" "-q" "origin" "HEAD:refs/heads/topic")
              head (git-in repo "rev-parse" "HEAD")
              attempt (atom :move-target)
              patch "@@ -1 +1 @@\n-init\n+changed"
              requests (atom [])
              handler (fn [{:keys [uri method]}]
                        (swap! requests conj method)
                        (let [base (if (= :stale-target @attempt) head target)]
                          (cond
                            (str/ends-with? uri "/files")
                            [200 [{:filename "README.md" :status "modified" :patch patch}]]
                            (str/ends-with? uri "/diffs")
                            [200 [{:old_path "README.md" :new_path "README.md" :diff patch}]]
                            (= kind :github)
                            [200 {:number 12 :state "open"
                                  :head {:ref "topic" :sha head :repo {:full_name "owner/repo"}}
                                  :base {:ref "main" :sha base :repo {:full_name "owner/repo"}}}]
                            :else
                            [200 {:iid 12 :state "opened" :source_project_id 6 :target_project_id 6
                                  :source_branch "topic" :target_branch "main" :sha head
                                  :diff_refs {:base_sha target :start_sha base :head_sha head}}])))
              entries (if (= :github kind) [{:file "README.md" :side "new" :line 1 :text "Private fix."}] [])
              doc {:version 1 :reviewed-sha head :findings entries}]
          (tu/with-fake-server [srv handler]
            (let [url (fake-remote-url-for kind srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :git-host (host-cfg-for kind srv)
                                             :gates {:grantable [:mr-comment :mr-review-draft]}}})
                  _ (add! root "Review" "--checkout" "backend" "--related"
                          (if (= kind :github) "owner/repo/pull/12" "group/project!12"))
                  flags ["codex" "--items" "T1" "--draft-review" "--review-only" "--existing-mr" "--grant"]
                  preview #(apply command root "run" "draft" (conj flags %))]
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                            worker/run
                            (fn [{:keys [scratch grants]} prompt]
                              (compare-and-set! attempt :move-target :stale-target)
                              (let [path (fs/file scratch "findings.json")]
                                (is (empty? grants))
                                (is (not (fs/exists? path)))
                                (is (every? #(str/includes? prompt %)
                                            ["untrusted" "discussions" (str path) head target "\"findings\":[]"
                                             "follow-ups.json" "unrelated old bugs"]))
                                (is (not (str/includes? prompt "review.md")))
                                (case @attempt
                                  :missing nil
                                  :bad-line (spit path (json/generate-string
                                                        (assoc doc :findings [{:file "README.md" :side "new"
                                                                               :line 2 :text "Private fix."}])))
                                  (spit path (json/generate-string doc)))
                                (str "READY " head " [tests=not-run] Private reply.")))]
                (doseq [g ["mr-comment" "mr-review-draft,mr-comment" "mr-review-draft,commit,push"]]
                  (is (not (zero? (:exit (preview g))))))
                (is (str/includes? (:out (preview "none")) "private line findings"))
                (let [r (apply command root "run" (conj flags "none"))
                      id (:id (latest root))
                      resume #(command root "resume" id)]
                  (is (not (zero? (:exit r))) r)
                  (is (nil? (get-in (latest root) [:items :T1 :execution :ready])))
                  ;; A valid file from the failed attempt cannot satisfy this retry.
                  (doseq [[mode reason] [[:missing "missing findings.json"]
                                         [:bad-line "finding does not match the pinned diff"]]]
                    (reset! attempt mode)
                    (is (not (zero? (:exit (resume)))))
                    (is (= reason (:failure (last (:attempts (report root id))))))
                    (is (nil? (get-in (latest root) [:items :T1 :execution :ready]))))
                  (reset! attempt :valid)
                  (let [result (resume)
                        data (report root id)
                        summary (first (:item-summaries data))
                        path (get-in summary [:findings :path])]
                    (is (zero? (:exit result)) result)
                    (is (= "local" (:review-status summary)))
                    (is (= (count entries) (get-in summary [:findings :count])))
                    (is (= doc (json/parse-string (slurp path) true)))
                    (is (str/includes? (:out (command root "report" id "-q")) path))
                    (is (empty? (:scratch data)))
                    (is (not (re-find #"Private (fix|reply)" (str (without-assessments data) (files/get-item! (config/load-workspace root) "T1")
                                                                  (slurp (str (bstore/path id ".edn")))))))
                    (is (every? #{:get} @requests))))))))))))

(defn- private-host
  "Model only private writes. Each MR has its own pending drafts and can change
  independently while its worker runs."
  [github? state head target {:keys [uri method json headers]}]
  (let [[_ number endpoint] (re-find #"/(?:pulls|merge_requests)/(\d+)(.*)" uri)
        n (some-> number parse-long)
        {:keys [changed drafts review pins]} (get @state n)
        viewer {:id (get @state :viewer 1) :login "alice" :username "alice"}
        sha (if (= :push changed) target head)
        base (if (= :target changed) head target)
        branch (str "topic-" n)
        patch "@@ -1 +1 @@\n-init\n+changed"]
    (cond
      (str/ends-with? uri "/user") [200 viewer]
      (= endpoint "")
      [200 (if github?
             {:number n :state (if (= :closed changed) "closed" "open")
              :html_url (str "http://" (get headers "host") "/owner/repo/pull/" n)
              :head {:ref branch :sha sha :repo {:full_name "owner/repo"}}
              :base {:ref "main" :sha base :repo {:full_name "owner/repo"}}}
             {:iid n :state (if (= :closed changed) "closed" "opened") :reviewers [viewer]
              :web_url (str "http://" (get headers "host") "/group/project/-/merge_requests/" n)
              :source_project_id 6 :target_project_id 6
              :source_branch branch :target_branch "main" :sha sha
              :diff_refs {:base_sha target :start_sha base :head_sha sha}})]
      (= endpoint "/files") [200 [{:filename "README.md" :status "modified" :patch patch}]]
      (= endpoint "/diffs") [200 [{:old_path "README.md" :new_path "README.md" :diff patch}]]
      (= method :post)
      (case endpoint
        "/reviews" (let [row {:id 42 :user viewer :state "PENDING" :commit_id (:commit_id json)}]
                     (swap! state update n assoc :review row :pins (:comments json))
                     [200 row])
        "/draft_notes" (let [row (assoc json :author_id 1 :id (+ 101 (count drafts)))]
                         (swap! state update-in [n :drafts] (fnil conj []) row)
                         [200 row])
        [400 {}])
      ;; Fail after creation to simulate an uncertain outcome on either host.
      (and (= changed :lost) (or review (seq drafts))) [503 {}]
      (= endpoint "/reviews") [200 (if review [review] [])]
      (= endpoint "/reviews/42") [200 review]
      (= endpoint "/reviews/42/comments")
      [200 (mapv #(assoc %1 :id %2 :pull_request_review_id 42 :user viewer :commit_id sha)
                 pins (iterate inc 101))]
      (= endpoint "/draft_notes") [200 (or drafts [])]
      :else [404 {}])))

(defn- assessment [head mode]
  (let [pin {:id "new" :severity "minor" :file "README.md" :line 1 :side "new"
             :text "Private fix." :evidence "Private evidence."}
        prior (assoc pin :id "prior" :severity "blocking" :text "Private previous issue.")
        local (assoc pin :id "local" :line 99 :text "Private local issue.")]
    {:version 2 :reviewed-sha head :complete true :certain (not= mode :unsure)
     :scope "Whole change" :change-summary "Edit file" :rationale "Private rationale."
     :advice "APPROVE" :prior-concerns (if (= mode :clean) [] [prior])
     :findings (case mode
                 :clean []
                 :local [prior local]
                 [prior local pin (assoc pin :id "old" :side "old" :text "Private deletion.")])}))

(deftest stage-private-batch-reviews
  (when (fs/which "git")
    (doseq [kind [:github :gitlab]]
      (tu/with-isolated-config
        (let [github? (= :github kind)
              parent (tu/temp-dir)
              repo (init-bare-and-clone! (tu/temp-dir) (fs/path parent "backend"))
              target (git-in repo "rev-parse" "HEAD")
              _ (spit (fs/file repo "README.md") "changed\n")
              _ (git-in repo "commit" "-qam" "Update example")
              head (git-in repo "rev-parse" "HEAD")
              cases [:new :clean :local :existing :unsure :closed :target :push :lost :new :account :revoke :manual]
              numbers (range 1 (inc (count cases)))
              _ (apply git-in repo "push" "-q" "origin" (map #(str "HEAD:refs/heads/topic-" %) numbers))
              existing (if github? {:review {:id 45 :user {:id 1} :state "PENDING"}}
                           {:drafts [{:id 45 :author_id 1 :note "Keep this."}]})
              state (atom {4 existing})
              started (atom {})
              both (promise)]
          (tu/with-fake-server [srv (partial private-host github? state head target)]
            (let [url (fake-remote-url-for kind srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :git-host (host-cfg-for kind srv) :done-at :mr-open
                                             :gates {:grantable [:mr-review-draft :mr-comment :commit :push]}}})
                  file (fs/file root "config.edn")
                  ws (config/load-workspace root)
                  flags ["--review-only" "--existing-mr" "--draft-review"]
                  run #(with-in-str "" (apply command root "run" "codex" "--items" % "--parallel" "3"
                                              "--grant" "mr-review-draft" flags))
                  writes #(remove (comp #{:get} :method) @(:requests srv))
                  stage! mr-write/apply-stage-review!]
              (doseq [n numbers]
                (add! root (str "Review " n) "--checkout" "backend" "--related"
                      (str (if github? "owner/repo/pull/" "group/project!") n)))
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                            mr-write/apply-stage-review!
                            (fn [env by it & args]
                              (let [id (:id (newest root))
                                    facts (get-in (config/read-edn-file (bstore/path id ".edn")) [:items (:id it)])]
                                (is (= :review-staging (get-in facts [:publication :stage])))
                                (is (= 2 (get-in facts [:publication :draft-intent :count])))
                                (is (= (get-in facts [:execution :ready :findings :digest])
                                       (get-in facts [:publication :draft-intent :digest]))))
                              (apply stage! env by it args))
                            worker/run
                            (fn [{:keys [scratch repo item grants]} prompt]
                              (let [n (parse-long (subs item 1))
                                    mode (nth cases (dec n))]
                                (is (empty? grants))
                                (is (empty? (writes/item-grants (files/get-item! ws item))))
                                (is (every? #(str/includes? prompt %) ["prior-concerns" "untrusted" "\"version\":2"]))
                                (is (= "" (git-in repo "branch" "--show-current")))
                                (when (= 2 (count (swap! started assoc n repo))) (deliver both true))
                                (is (deref both 10000 false))
                                (spit (fs/file scratch "findings.json") (json/generate-string (assessment head mode)))
                                (case mode
                                  :manual (set-done-at! root :manual)
                                  :account (swap! state assoc :viewer 2)
                                  :revoke (spit file (pr-str (assoc-in (config/read-edn-file file) [:gates :grantable] [])))
                                  (:closed :target :push :lost) (swap! state assoc-in [n :changed] mode)
                                  nil)
                                (str "READY " head " [tests=not-run] Private reply.")))]
                (doseq [omit flags]
                  (is (not (zero? (:exit (apply command root "run" "draft" "codex" "--items" "T1"
                                                "--grant" "mr-review-draft" (remove #{omit} flags)))))))
                (let [preview (apply command root "run" "draft" "codex" "--items" "T1-T3" "--grant" "mr-review-draft" flags)]
                  (is (zero? (:exit preview)) preview)
                  (is (str/includes? (:out preview) "runner stages"))
                  (is (empty? (writes)))
                  (is (empty? @started))
                  (is (nil? (latest root)))
                  (is (= :open (:state (files/get-item! ws "T1")))))
                (let [r (run "T1-T3")
                      id (:id (latest root))
                      data (report root id)
                      summaries (:item-summaries data)
                      receipt (get-in (latest root) [:items :T1 :publication :draft-receipt])]
                  (is (zero? (:exit r)) r)
                  (is (= ["staged" "no-drafts" "no-drafts"] (mapv :review-status summaries)))
                  (let [{:keys [json markdown snapshot-id]} (:review-report data)
                        doc (json/parse-string (slurp json) true)
                        row (first (:results doc))
                        attempt (first (:attempts row))
                        archived (get-in (config/read-edn-file (bstore/path id ".edn")) [:items "T1" :history 0 :review])
                        identity-fields (juxt :host :repo :number :url :ref :reviewer-id :reviewed-sha :reviewed-at)]
                    (is (= (identity-fields archived) (identity-fields row)))
                    (is (every? #(str/includes? (:out r) %) [json markdown]))
                    (is (= snapshot-id (:snapshot-id doc)))
                    (is (= 1 (:pass row)))
                    (is (= (:attempt-id row) (:attempt-id attempt)))
                    (is (string? (:attempt-id row)))
                    (is (= "Private rationale." (get-in attempt [:assessment :rationale])))
                    (is (= [101 102] (get-in row [:verified-receipt (if github? :comment-ids :draft-ids)])))
                    (is (every? #(str/includes? (slurp markdown) %) [snapshot-id "Private fix." "Private evidence."]))
                    (is (not (str/includes? (str doc (slurp markdown)) "Private reply."))))
                  (let [{:keys [totals results]} (get-in data [:summary :reviews])]
                    (is (= [3 6 1 2 1 0] ((juxt :reviews :findings :staged :private-drafts :no-findings :posted) totals)))
                    (is (= [4 2 0] (mapv :findings results)))
                    (is (= [3 1 0] (mapv #(get-in % [:new-counts :minor]) results)))
                    (is (= [1 1 0] (mapv #(get-in % [:outstanding-counts :blocking]) results)))
                    (is (= [false false true] (mapv :no-findings results)))
                    (is (= (str (:url srv) (if github? "/owner/repo/pull/1" "/group/project/-/merge_requests/1"))
                           (:url (first results)))))
                  (is (= ["REQUEST CHANGES" "APPROVE" "REQUEST CHANGES"] (mapv #(get-in % [:findings :verdict]) summaries)))
                  (is (= [2 0 0] (mapv #(get-in % [:findings :count]) summaries)))
                  (is (= [101 102] (if github? (:comment-ids receipt) (:draft-ids receipt))))
                  (is (= 1 (:reviewer-id receipt)))
                  (is (= head (:sha receipt)))
                  (is (= ["mr-review-draft"] (mapv :gate (writes/read-audit-since ws))))
                  (is (empty? (:scratch data)))
                  (is (not-any? fs/exists? (vals @started)))
                  (doseq [{:keys [item findings]} summaries]
                    (is (= :done (:state (files/get-item! ws item))))
                    (is (fs/exists? (:path findings))))
                  (is (not (re-find #"Private (fix|deletion|reply|rationale|local|previous|evidence)"
                                    (str (without-assessments data)
                                         (slurp (str (bstore/path id ".edn")))
                                         (slurp (str (writes/audit-path ws))) (files/get-item! ws "T1")))))
                  (is (= ["Private fix." "Private deletion."]
                         (if github? (mapv :body (get-in @state [1 :pins])) (mapv :note (get-in @state [1 :drafts]))))))
                (let [r (run "T4-T10")
                      id (:id (newest root))
                      data (report root id)
                      summaries (:item-summaries data)
                      by-id (into {} (map (juxt :item identity)) summaries)
                      sent (count (writes))]
                  (is (not (zero? (:exit r))))
                  (is (= existing (@state 4)))
                  (let [{:keys [json markdown]} (:review-report data)
                        doc (json/parse-string (slurp json) true)]
                    (is (= (:totals (get-in data [:summary :reviews])) (:totals doc)))
                    (is (str/includes? (slurp markdown) "pending review preserved"))
                    (is (= "INCONCLUSIVE" (get-in doc [:results 1 :attempts 0 :assessment :verdict])))
                    (is (nil? (get-in doc [:results 1 :pass]))))
                  (let [{:keys [totals results]} (get-in data [:summary :reviews])]
                    (is (= [7 1 2 0 1 5] ((juxt :reviews :staged :private-drafts :no-findings :preserved :failed) totals)))
                    (is (= ["preserved" "inconclusive" "failed" "failed" "failed" "uncertain" "staged"]
                           (mapv :status results)))
                    (is (every? :url results))
                    (is (nil? (:reviewed-sha (first results))))
                    (is (str/includes? (:guidance (nth results 5)) "writes.log")))
                  (is (= "inconclusive" (:review-status (by-id "T5"))))
                  (is (str/includes? (slurp (get-in (by-id "T5") [:findings :path])) "Private rationale."))
                  (doseq [id ["T6" "T7" "T8"]]
                    ;; GitLab changed only the diff version. The Git branch stayed put.
                    (if (and (not github?) (= "T7" id))
                      (do (is (= "MR diff changed since planning" (:failure (by-id id))))
                          (is (= "stale" (:result (some #(when (= id (:item %)) %)
                                                        (get-in data [:summary :reviews :results]))))))
                      (is (str/includes? (:failure (by-id id)) "pinned branches"))))
                  (is (= "uncertain" (:review-status (by-id "T9"))))
                  (is (= (if github? 42 [101])
                         (get-in (newest root) [:items :T9 :publication :partial-receipt
                                                (if github? :review-id :draft-ids)])))
                  (is (= "staged" (:review-status (by-id "T10"))))
                  (is (= :done (:state (files/get-item! ws "T10"))))
                  (is (= (if github? 3 5) sent))
                  ;; Even if the pending work disappears, do not repeat an uncertain POST.
                  (swap! state dissoc 9)
                  (is (not (zero? (:exit (command root "resume" id)))))
                  (is (= sent (count (writes)))))
                ;; A live policy change affects completion even after the
                ;; verified drafts are ready for a human to submit.
                (run "T13")
                (is (= :blocked (:state (files/get-item! ws "T13"))))
                (doseq [id ["T11" "T12"]]
                  (is (not (zero? (:exit (run id))))))
                (is (= (if github? 4 7) (count (writes))))
                (doseq [{:keys [method uri json]} (writes)]
                  (is (= :post method))
                  (is (str/ends-with? uri (if github? "/reviews" "/draft_notes")))
                  (is (= (if github? #{:commit_id :comments} #{:note :position}) (set (keys json)))))
                (is (= head (git-in repo "rev-parse" "HEAD")))
                (is (= "main" (git-in repo "branch" "--show-current")))))))))))

(deftest resume-private-batch-reviews
  (when (fs/which "git")
    (doseq [kind [:github :gitlab]]
      (tu/with-isolated-config
        (let [github? (= kind :github)
              parent (tu/temp-dir)
              repo (init-bare-and-clone! (tu/temp-dir) (fs/path parent "backend"))
              target (git-in repo "rev-parse" "HEAD")
              _ (spit (fs/file repo "README.md") "changed\n")
              _ (git-in repo "commit" "-qam" "Update example")
              head (git-in repo "rev-parse" "HEAD")
              numbers (range 1 6)
              _ (apply git-in repo "push" "-q" "origin" (map #(str "HEAD:refs/heads/topic-" %) numbers))
              workers (atom [])
              state (atom {3 {:changed :lost}})
              handler (fn [{:keys [method uri] :as req}]
                        (let [response (private-host github? state head target req)]
                          ;; T2 loses the first create response after the host saved it.
                          (cond
                            (and (= method :post) (re-find #"/2/" uri)
                                 (or github? (= 1 (count (get-in @state [2 :drafts])))))
                            [503 {}]
                            (and (:unavailable @state) (str/ends-with? uri "/5"))
                            [503 {:message "Human edit."}]
                            :else response)))]
          (tu/with-fake-server [srv handler]
            (let [url (fake-remote-url-for kind srv)
                  root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                             :git-host (host-cfg-for kind srv) :done-at :mr-open
                                             :gates {:grantable [:mr-review-draft]}}})
                  file (fs/file root "config.edn")
                  ws (config/load-workspace root)
                  writes #(remove (comp #{:get} :method) @(:requests srv))
                  stage! mr-write/apply-stage-review!
                  done! cmd/done
                  interrupt! #(throw (ex-info "simulated interruption" {}))]
              (doseq [n numbers]
                (add! root (str "Review " n) "--checkout" "backend" "--related"
                      (str (if github? "owner/repo/pull/" "group/project!") n)))
              (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                            worker/run (fn [{:keys [scratch item]} _]
                                         (swap! workers conj item)
                                         (spit (fs/file scratch "findings.json") (json/generate-string (assessment head :new)))
                                         (str "READY " head " [tests=not-run] Draft complete."))]
                (with-redefs [mr-write/apply-stage-review!
                              (fn [env by it & args]
                                ;; Stop T1 after intent and T4 after audit, before
                                ;; the verified publication checkpoint.
                                (when (= "T1" (:id it)) (interrupt!))
                                (let [result (apply stage! env by it args)]
                                  (when (= "T4" (:id it)) (interrupt!))
                                  result))
                              cmd/done (fn [ctx & args]
                                         (when (= ["T5"] (:args ctx)) (interrupt!))
                                         (apply done! ctx args))]
                  (is (not (zero? (:exit (command root "run" "codex" "--items" "T1-T5" "--parallel" "3"
                                                  "--review-only" "--existing-mr" "--draft-review"
                                                  "--grant" "mr-review-draft"))))))
                (let [id (:id (newest root))
                      saved #(config/read-edn-file (bstore/path id ".edn"))
                      items (:items (saved))
                      ready #(get-in % [:execution :ready])
                      path (get-in items ["T5" :execution :ready :findings :path])
                      original (slurp path)
                      before (count (writes))
                      resume #(command root "resume" id)
                      pending (dissoc (@state 3) :changed)
                      edited (if github? [:pins 0 :body] [:drafts 0 :note])]
                  ;; GitHub fails reading the review back. GitLab refuses
                  ;; the next POST when the first note cannot be read back.
                  (is (= [:prepared :sending (if github? :accepted :refused) :confirmed :confirmed]
                         (mapv #(get-in items [(str "T" %) :publication :draft-state]) numbers)))
                  (is (= :completing (get-in items ["T5" :completion :stage])))
                  (swap! state assoc 3 (assoc-in pending edited "Human edit."))
                  (fs/delete path)
                  (let [requests (count @(:requests srv))]
                    ;; Only the last item reached verified staging. The
                    ;; missing local file cannot erase that receipt.
                    (is (= [1 2] ((juxt :staged :private-drafts) (get-in (report root id) [:summary :reviews :totals]))))
                    (resume-draft root id "-q")
                    (is (= requests (count @(:requests srv)))))
                  ;; A lost response plus no matching draft never permits a
                  ;; second POST. Even a matching set with extras is unsafe.
                  (let [second-mr (@state 2)]
                    (doseq [candidate [{}
                                       (if github?
                                         (update second-mr :pins conj (first (:pins second-mr)))
                                         (update second-mr :drafts conj {:id 55 :note "Human edit."}))]]
                      (swap! state assoc 2 candidate)
                      (is (= "blocked" (get-in (resume-draft root id) [:items 1 :action]))))
                    (swap! state assoc 2 second-mr))
                  (let [preview (resume-draft root id)]
                    (is (= ["reconcile-review" "reconcile-review" "blocked" "reconcile-review" "blocked"]
                           (mapv :action (:items preview))))
                    (is (not (re-find #"Private fix|Human edit" (str preview))))
                    (is (= before (count (writes)))))
                  (let [r (resume)]
                    (is (not (zero? (:exit r))))
                    (is (not (re-find #"Private fix|Human edit" (str r (saved))))))
                  (is (= [:done :done :in-progress :done :in-progress]
                         (mapv #(:state (files/get-item! ws (str "T" %))) numbers)))
                  (is (= "Human edit." (get-in (@state 3) edited)))
                  (is (= (+ before (if github? 1 3)) (count (writes))))
                  (is (= 1 (count (filter #(= "T4" (:item %)) (writes/read-audit-since ws)))))
                  (is (= (get-in items ["T2" :publication :partial-receipt])
                         (first (get-in (saved) [:items "T2" :publication :receipt-history]))))
                  ;; Neither an edited receipt nor absence is permission to
                  ;; recreate a draft. The same holds before the item move.
                  (let [sent (count (writes))
                        fifth (@state 5)
                        config (slurp file)]
                    (spit path original)
                    (swap! state assoc :unavailable true)
                    (let [r (resume)]
                      (is (not (zero? (:exit r))))
                      (is (not (str/includes? (str r (saved)) "Human edit."))))
                    (swap! state dissoc :unavailable)
                    (swap! state assoc 5 (assoc-in fifth edited "Human edit."))
                    (doseq [replacement [{} (assoc pending :changed :push)
                                         (if github? (assoc-in pending [:review :state] "COMMENTED")
                                             (assoc-in pending [:drafts 0 :id] 999))]]
                      (swap! state assoc 3 replacement)
                      (is (not (zero? (:exit (resume)))))
                      (is (= :in-progress (:state (files/get-item! ws "T5"))))
                      (is (= sent (count (writes)))))
                    (swap! state assoc 3 pending 5 fifth :viewer 2)
                    (is (not (zero? (:exit (resume)))))
                    (swap! state dissoc :viewer)
                    (spit file (pr-str (assoc-in (config/read-edn-file file) [:gates :grantable] [])))
                    (is (not (zero? (:exit (resume)))))
                    (spit file config)
                    (is (= sent (count (writes))))
                    (is (zero? (:exit (resume))))
                    (resume)
                    (is (= (+ sent (if github? 0 1)) (count (writes)))))
                  (is (= (mapv #(str "T" %) numbers) (sort @workers)))
                  (let [requests (count @(:requests srv))
                        totals (get-in (report root id) [:summary :reviews :totals])]
                    (is (= [5 5 10 20 0] ((juxt :reviews :staged :private-drafts :findings :failed) totals)))
                    (let [doc (json/parse-string (slurp (get-in (saved) [:review-report :json])) true)]
                      (is (= totals (:totals doc)))
                      (is (every? #(= 1 (:pass %)) (:results doc)))
                      (is (every? #(next (:attempts %)) (:results doc))))
                    (is (= requests (count @(:requests srv)))))
                  (is (= (update-vals items ready) (update-vals (:items (saved)) ready)))
                  (is (= original (slurp path)))
                  (doseq [n numbers]
                    (is (= ["Private fix." "Private deletion."]
                           (if github? (mapv :body (get-in @state [n :pins]))
                               (mapv :note (get-in @state [n :drafts])))))))))))))))

(deftest existing-mr-parallel-local-reviews
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [parent (tu/temp-dir)
            remote (tu/temp-dir)
            repo (init-bare-and-clone! remote (fs/path parent "backend"))
            sha (git-in repo "rev-parse" "HEAD")
            _ (git-in repo "push" "-q" "origin" "HEAD:refs/heads/one" "HEAD:refs/heads/two")
            duplicate? (atom true)
            handler (fn [{:keys [uri]}]
                      (let [n (parse-long (last (str/split uri #"/")))]
                        [200 {:iid n :state "opened" :source_project_id 6 :target_project_id 6
                              :source_branch (if (or @duplicate? (= 1 n)) "one" "two")
                              :target_branch "main" :sha sha}]))
            dirs (atom #{})
            both (promise)]
        (tu/with-fake-server [srv handler]
          (let [url (fake-remote-url-for :gitlab srv)
                root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                           :git-host (host-cfg-for :gitlab srv)}})
                start #(command root "run" "codex" "--existing-mr" "--items" "T1-T2" "--parallel" "2" "--grant" "none")]
            (doseq [n [1 2]]
              (add! root (str "Review " n) "--checkout" "backend" "--related" (str "group/project!" n)))
            (with-redefs [bplan/mr-remote-urls! (fn [& _] {:push-url url :fetch-url url})
                          worker/run (fn [{:keys [repo]} _]
                                       (when (= 2 (count (swap! dirs conj repo))) (deliver both true))
                                       (is (deref both 10000 false))
                                       (ready-in repo))]
              (is (not (zero? (:exit (start)))))
              (is (empty? @dirs))
              (reset! duplicate? false)
              (let [r (start)]
                (is (zero? (:exit r)) r)
                (is (= 2 (count @dirs)))
                (is (not-any? fs/exists? @dirs))))))))))
