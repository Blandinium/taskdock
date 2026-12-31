(ns taskdock.batch-ticket-note-test
  "Regression tests for runner-owned post-MR ticket note publication in `agent run`."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.plan :as bplan]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as bstore]
            [taskdock.batch-test-util :refer [command latest newest report git-in init-bare-and-clone!]]
            [taskdock.config :as config]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

(defn- fake-github-server
  "Stateful fake GitHub server supporting both Pull Requests (open-mr) and Issues (ticket-note).
  State atom keys:
  - :mrs               vector of stored PR maps
  - :next-pr           next PR number (default 12)
  - :head-sha          optional fn of branch -> sha (or fixed sha)
  - :pr-post-mode      nil | :422 | :verify-fail
  - :issues            map of {num {:title :body :state :pull_request?}}
  - :comments          map of {comment-id {:issue-num :body :html_url}}
  - :next-comment-id   next comment id (default 500)
  - :note-post-mode    nil | :422 | :503
  - :note-verify-fail? boolean
  - :note-posts        count of POST .../comments requests received
  - :pr-posts          count of POST .../pulls requests received"
  [state {:keys [uri method query json]}]
  (let [repo-prefix "/api/v3/repos/owner/repo"
        pulls-path (str repo-prefix "/pulls")
        params (tu/query-params query)
        head-sha-for (fn [branch]
                       (let [h (:head-sha @state)]
                         (cond
                           (fn? h) (h branch)
                           (string? h) h
                           :else "0123456789abcdef0123456789abcdef01234567")))]
    (cond
      ;; Repo metadata
      (= [uri method] [repo-prefix :get])
      [200 {:id 6 :default_branch "main"}]

      ;; List PRs
      (= [uri method] [pulls-path :get])
      (let [src-filter (some-> (get params "head") (str/split #":" 2) second)
            tgt-filter (get params "base")
            rows (filterv (fn [pr]
                            (and (or (nil? src-filter) (= src-filter (get-in pr [:head :ref])))
                                 (or (nil? tgt-filter) (= tgt-filter (get-in pr [:base :ref])))))
                          (or (:mrs @state) []))]
        [200 rows])

      ;; Create PR
      (= [uri method] [pulls-path :post])
      (do
        (swap! state update :pr-posts (fnil inc 0))
        (if (= :422 (:pr-post-mode @state))
          [422 {:message "Validation Failed"}]
          (let [num (or (:next-pr @state) 12)
                pr {:number num
                    :node_id (str "PR_" num)
                    :state "open"
                    :title (:title json)
                    :body (:body json)
                    :draft (boolean (:draft json))
                    :html_url (str "https://example.com/owner/repo/pull/" num)
                    :head {:ref (:head json)
                           :sha (head-sha-for (:head json))
                           :repo {:full_name "owner/repo"}}
                    :base {:ref (:base json)
                           :repo {:full_name "owner/repo"}}
                    :assignees []
                    :requested_reviewers []}]
            (swap! state #(-> % (assoc :next-pr (inc num)) (update :mrs (fnil conj []) pr)))
            [201 pr])))

      ;; Get single PR
      (and (= method :get) (re-matches (re-pattern (str pulls-path "/(\\d+)")) uri))
      (let [num (parse-long (second (re-matches (re-pattern (str pulls-path "/(\\d+)")) uri)))
            pr (some #(when (= num (:number %)) %) (:mrs @state))]
        (if pr
          [200 (if (= :verify-fail (:pr-post-mode @state))
                 (assoc pr :title "MISMATCHED TITLE")
                 pr)]
          [404 {:message "Not Found"}]))

      ;; Get issue
      (and (= method :get) (re-matches (re-pattern (str repo-prefix "/issues/(\\d+)")) uri))
      (let [num (parse-long (second (re-matches (re-pattern (str repo-prefix "/issues/(\\d+)")) uri)))
            issue (get-in @state [:issues num])]
        (if issue
          [200 (cond-> {:number num
                        :title (:title issue)
                        :body (or (:body issue) "")
                        :state (or (:state issue) "open")
                        :repository_url "https://example.com/api/v3/repos/owner/repo"
                        :html_url (str "https://example.com/owner/repo/issues/" num)}
                 (:pull_request? issue) (assoc :pull_request {:url "..."}))]
          [404 {:message "Not Found"}]))

      ;; Post issue comment
      (and (= method :post) (re-matches (re-pattern (str repo-prefix "/issues/(\\d+)/comments")) uri))
      (let [num (parse-long (second (re-matches (re-pattern (str repo-prefix "/issues/(\\d+)/comments")) uri)))
            mode (:note-post-mode @state)]
        (swap! state update :note-posts (fnil inc 0))
        (cond
          (= :422 mode) [422 {:message "Unprocessable Entity"}]
          (= :503 mode) [503 {:message "Service Unavailable"}]
          :else
          (let [cid (or (:next-comment-id @state) 500)
                comment {:id cid
                         :issue-num num
                         :body (:body json)
                         :html_url (str "https://example.com/owner/repo/issues/" num "#issuecomment-" cid)}]
            (swap! state #(-> %
                              (assoc :next-comment-id (inc cid))
                              (assoc-in [:comments cid] comment)))
            [201 comment])))

      ;; Read back issue comment
      (and (= method :get) (re-matches (re-pattern (str repo-prefix "/issues/comments/(\\d+)")) uri))
      (let [cid (parse-long (second (re-matches (re-pattern (str repo-prefix "/issues/comments/(\\d+)")) uri)))
            comment (get-in @state [:comments cid])]
        (if comment
          [200 (if (:note-verify-fail? @state)
                 (assoc comment :body "DIFFERENT BODY")
                 comment)]
          [404 {:message "Not Found"}]))

      :else
      [404 {:message (str "unhandled " method " " uri)}])))

(defn- fake-redmine-server
  "Minimal stateful fake Redmine server for testing journal-ids ticket-note verification."
  [state {:keys [uri method json]}]
  (cond
    (and (= method :get) (= uri "/issues/42.json"))
    [200 {:issue {:id 42
                  :subject "Redmine ticket 42"
                  :status {:id 1 :name "New"}
                  :journals (vec (:journals @state))}}]

    (and (= method :put) (= uri "/issues/42.json"))
    (do
      (swap! state update :note-posts (fnil inc 0))
      (let [jid (or (:next-journal-id @state) 10)]
        (swap! state #(-> %
                          (assoc :next-journal-id (inc jid))
                          (update :journals (fnil conj [])
                                  {:id jid
                                   :notes (get-in json [:issue :notes])
                                   :user {:id 1 :name "alice"}
                                   :created_on "2026-12-31T10:00:00Z"})))
        [204 {}]))

    :else
    [404 {:error (str "unhandled " method " " uri)}]))

(defn- make-batch-env!
  "Create a bare remote + clone + workspace configured for GitHub MR + ticket-note tests."
  ([server-url] (make-batch-env! server-url {}))
  ([server-url extra-cfg]
   (let [base-dir (tu/temp-dir)
         remote (str (fs/path base-dir "remote.git"))
         repos-dir (str (fs/path base-dir "repos"))
         clone (str (fs/path repos-dir "app"))
         _ (fs/create-dirs repos-dir)
         _ (init-bare-and-clone! remote clone "main")
         fake-url (str server-url "/owner/repo.git")
         root (tu/make-ws {:config (merge {:resources {:git-repos-under [repos-dir]}
                                           :gates {:grantable [:commit :push :open-mr :ticket-note :ticket-update]}
                                           :git-host {:adapter :github
                                                      :base-url (str server-url "/api/v3")
                                                      :token-env "PATH"}
                                           :tickets {:adapter :github
                                                     :base-url (str server-url "/api/v3")
                                                     :repo "owner/repo"
                                                     :token-env "PATH"}}
                                          extra-cfg)})]
     {:root root :clone clone :remote remote :repos-dir repos-dir :fake-url fake-url})))

(defn- commit-in! [dir file content msg]
  (let [p (fs/path dir file)]
    (fs/create-dirs (fs/parent p))
    (spit (str p) content)
    (git-in dir "add" file)
    (git-in dir "commit" "-qm" msg)
    (git-in dir "rev-parse" "HEAD")))

(defn- read-checkpoint [run-id]
  (config/read-edn-file (bstore/path run-id ".edn")))

(defn- audit-entries [root]
  (writes/read-audit-since {:root (fs/path root)} 0))

;; ------------------------------------------------------------- 1. pure policy helpers

(deftest policy-post-mr-ticket-note-helpers
  (testing "activation and runner-owned grant stripping"
    (is (false? (policy/post-mr-ticket-note? #{:commit :push :open-mr})))
    (is (false? (policy/post-mr-ticket-note? #{:commit :ticket-note})))
    (is (true? (policy/post-mr-ticket-note? #{:commit :push :open-mr :ticket-note})))
    (is (= #{:commit} (policy/worker-grants #{:commit :push :open-mr :ticket-note})))
    (is (= #{} (policy/audited-worker-grants #{:commit :push :open-mr :ticket-note})))
    (is (= #{:commit :ticket-update}
           (policy/worker-grants #{:commit :push :open-mr :ticket-note :ticket-update})))
    (is (= #{:ticket-update}
           (policy/audited-worker-grants #{:commit :push :open-mr :ticket-note :ticket-update})))
    (is (= #{:commit :ticket-note} (policy/worker-grants #{:commit :ticket-note})))
    (is (= #{:ticket-note} (policy/audited-worker-grants #{:commit :ticket-note}))))

  (testing "placeholder substitution and prepending when omitted"
    (let [url "https://example.com/owner/repo/pull/12"]
      (is (nil? (policy/render-ticket-note nil url)))
      (is (nil? (policy/render-ticket-note "" url)))
      (is (nil? (policy/render-ticket-note "   \n\t  " url)))
      (is (= (str "Implemented fix in " url ".\nReady for review.")
             (policy/render-ticket-note "  Implemented fix in {{MR_URL}}.\nReady for review.  \n" url)))
      ;; Literal replacement even with $ in URL and multiple placeholders.
      (let [dollar-url "https://example.com/$1/pull/9"]
        (is (= (str "See " dollar-url " (" dollar-url ")")
               (policy/render-ticket-note "See {{MR_URL}} ({{MR_URL}})" dollar-url))))
      ;; Prepend at top when placeholder omitted; no runner-added tests or SHA.
      (is (= (str url "\n\nImplemented the fix.\nFollow-up notes here.")
             (policy/render-ticket-note "\nImplemented the fix.\nFollow-up notes here.\n" url))))))

;; ------------------------------------------------------------- 2. offline draft validation & targeting

(deftest post-mr-ticket-note-draft-validation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [base-dir (tu/temp-dir)
            remote (str (fs/path base-dir "remote.git"))
            repos-dir (str (fs/path base-dir "repos"))
            clone (str (fs/path repos-dir "app"))
            _ (fs/create-dirs repos-dir)
            _ (init-bare-and-clone! remote clone "main")
            _ (git-in clone "remote" "set-url" "origin" "https://example.com/owner/repo.git")
            root (tu/make-ws {:config {:resources {:git-repos-under [repos-dir]}
                                       :gates {:grantable [:commit :push :open-mr :ticket-note]}
                                       :git-host {:adapter :github :base-url "https://example.com/api/v3"}
                                       :tickets {:adapter :github :base-url "https://example.com/api/v3"
                                                 :repo "owner/repo"}}})
            _ (add! root "Fix login timeout" "--checkout" "app" "--ticket" "#46" "-q")
            _ (add! root "Title mentions #99 only" "--checkout" "app" "--field" "Tracker=#88" "-q")
            _ (add! root "Two tickets in related" "--checkout" "app" "--ticket" "#10,#20" "-q")
            _ (add! root "Duplicate spelling in related" "--checkout" "app" "--ticket" "#46,owner/repo#46" "-q")
            _ (add! root "Plain MR without ticket" "--checkout" "app" "-q")
            draft (fn [& args] (apply command root "run" "draft" "codex" args))]

        (testing "single ticket in Related: succeeds and previews TICKET-NOTE column and JSON"
          (let [r (draft "--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr,ticket-note")
                j (json/parse-string (:out (draft "--branch-per-item" "--items" "T1"
                                                  "--grant" "commit,push,open-mr,ticket-note" "--json")) true)]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "ITEM  MODE/CHECKOUT  LOCKS  GRANTS  BRANCH  BASE  MR  TICKET-NOTE  END-STATE  TITLE"))
            (is (str/includes? (:out r) "#46"))
            (is (= "#46" (get-in j [:items :T1 :ticket-note-target])))))

        (testing "refuses when Related: has 0 tickets (even if title or extra fields name a ticket) in both draft and run"
          (doseq [sub [["run" "draft" "codex"] ["run" "codex"]]]
            (let [r (apply command root (concat sub ["--branch-per-item" "--items" "T2"
                                                     "--grant" "commit,push,open-mr,ticket-note"]))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "T2"))
              (is (str/includes? (:err r) "Related:")))))

        (testing "refuses when Related: names multiple distinct tickets in both draft and run"
          (doseq [sub [["run" "draft" "codex"] ["run" "codex"]]]
            (let [r (apply command root (concat sub ["--branch-per-item" "--items" "T3"
                                                     "--grant" "commit,push,open-mr,ticket-note"]))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "multiple tickets"))
              (is (str/includes? (:err r) "#10"))
              (is (str/includes? (:err r) "#20")))))

        (testing "deduplicates short and qualified spelling of the same ticket in Related:"
          (let [r (draft "--branch-per-item" "--items" "T4" "--grant" "commit,push,open-mr,ticket-note")]
            (is (zero? (:exit r)) r)))

        (testing "--ticket override resolves 0-ticket and multi-ticket items and previews target"
          (let [r (draft "--branch-per-item" "--items" "T2,T3"
                         "--grant" "commit,push,open-mr,ticket-note"
                         "--ticket" "T2=46" "--ticket" "T3=owner/repo#20" "--json")
                j (json/parse-string (:out r) true)]
            (is (zero? (:exit r)) r)
            (is (= "#46" (get-in j [:items :T2 :ticket-note-target])))
            (is (= "owner/repo#20" (get-in j [:items :T3 :ticket-note-target])))))

        (testing "mixed batch: T1 has post-MR ticket note, T5 has open-mr only"
          (let [r (draft "--branch-per-item" "--items" "T1,T5"
                         "--grant" "commit,push,open-mr"
                         "--grant" "T1=commit,push,open-mr,ticket-note")
                bad (draft "--branch-per-item" "--items" "T1,T5"
                           "--grant" "commit,push,open-mr"
                           "--grant" "T1=commit,push,open-mr,ticket-note"
                           "--ticket" "T5=#46")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "TICKET-NOTE"))
            (is (= 1 (:exit bad)))
            (is (str/includes? (:err bad) "T5"))))

        (testing "ticket-note without open-mr does not activate post-MR ticket note"
          (let [r (draft "--branch-per-item" "--items" "T2" "--grant" "commit,ticket-note")]
            (is (zero? (:exit r)) r)
            (is (not (str/includes? (:out r) "TICKET-NOTE")))))

        (testing "invalid --ticket combinations and syntax fail offline"
          (doseq [[label args pattern]
                  [["without --branch-per-item"
                    ["--branch" "main" "--items" "T1" "--grant" "commit,ticket-note" "--ticket" "T1=#46"]
                    #"--ticket requires --branch-per-item"]
                   ["with --no-repo"
                    ["--no-repo" "--items" "T1" "--grant" "ticket-note" "--ticket" "T1=#46"]
                    #"cannot combine --no-repo"]
                   ["without ticket-note grant"
                    ["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr" "--ticket" "T1=#46"]
                    #"--ticket requires open-mr and ticket-note"]
                   ["bad format"
                    ["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr,ticket-note" "--ticket" "T1"]
                    #"bad --ticket"]
                   ["item not in batch"
                    ["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr,ticket-note" "--ticket" "T5=#46"]
                    #"not in batch"]
                   ["conflicting overrides"
                    ["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr,ticket-note"
                     "--ticket" "T1=#46" "--ticket" "T1=#47"]
                    #"conflicting --ticket"]
                   ["invalid ref"
                    ["--branch-per-item" "--items" "T1" "--grant" "commit,push,open-mr,ticket-note" "--ticket" "T1=not-a-ref"]
                    #"not a ticket ref"]]]
            (let [r (apply draft args)]
              (is (= 1 (:exit r)) (str label ": " r))
              (is (re-find pattern (:err r)) (str label ": " (:err r))))))

        (testing "missing :tickets config, bare ref without default repo, and forbidden ticket-note are refused offline"
          (let [no-t-root (tu/make-ws {:config {:resources {:git-repos-under [repos-dir]}
                                                :gates {:grantable [:commit :push :open-mr :ticket-note]}
                                                :git-host {:adapter :github :base-url "https://example.com/api/v3"}}})
                _ (add! no-t-root "Item" "--checkout" "app" "--ticket" "#46" "-q")
                r1 (command no-t-root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                            "--grant" "commit,push,open-mr,ticket-note")
                no-repo-root (tu/make-ws {:config {:resources {:git-repos-under [repos-dir]}
                                                   :gates {:grantable [:commit :push :open-mr :ticket-note]}
                                                   :git-host {:adapter :github :base-url "https://example.com/api/v3"}
                                                   :tickets {:adapter :github :base-url "https://example.com/api/v3"}}})
                _ (add! no-repo-root "Item" "--checkout" "app" "--ticket" "#46" "-q")
                r2 (command no-repo-root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                            "--grant" "commit,push,open-mr,ticket-note")
                r2-ok (command no-repo-root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                               "--grant" "commit,push,open-mr,ticket-note" "--ticket" "T1=owner/repo#46")
                forbid-root (tu/make-ws {:config {:resources {:git-repos-under [repos-dir]}
                                                  :gates {:grantable [:commit :push :open-mr]
                                                          :forbidden [:ticket-note]}
                                                  :git-host {:adapter :github :base-url "https://example.com/api/v3"}
                                                  :tickets {:adapter :github :base-url "https://example.com/api/v3"
                                                            :repo "owner/repo"}}})
                _ (add! forbid-root "Item" "--checkout" "app" "--ticket" "#46" "-q")
                r3 (command forbid-root "run" "draft" "codex" "--branch-per-item" "--items" "T1"
                            "--grant" "commit,push,open-mr,ticket-note")]
            (is (= 1 (:exit r1)))
            (is (str/includes? (:err r1) ":tickets :adapter"))
            (is (= 1 (:exit r2)))
            (is (str/includes? (:err r2) ":tickets :repo"))
            (is (zero? (:exit r2-ok)) r2-ok)
            (is (= 1 (:exit r3)))
            (is (str/includes? (:err r3) "forbidden gate: ticket-note"))))))))

;; ------------------------------------------------------------- 3. happy path, placeholder, prepend, grants, audit, secrecy

(deftest post-mr-ticket-note-happy-path-and-formatting
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [state (atom {:issues {46 {:title "Issue 46"}
                                  47 {:title "Issue 47"}}})]
        (tu/with-fake-server [srv (partial fake-github-server state)]
          (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv))
                _ (add! root "Fix timeout" "--checkout" "app" "--ticket" "#46" "-q")
                _ (add! root "Add retry" "--checkout" "app" "-q")
                _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))
                observed (atom {})
                secret-prose-1 "SUPER_SECRET_DRAFT_PROSE_ONE {{MR_URL}} ready for review"
                secret-prose-2 "SUPER_SECRET_DRAFT_PROSE_TWO without placeholder"]
            (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                  {:push-url fake-url
                                                   :fetch-url (when base-remote fake-url)})
                          worker/run
                          (fn [{:keys [id item repo grants by] :as batch} prompt]
                            (let [live (files/get-item! {:root (fs/path root)} item)
                                  env (worker/build-env {"TASKDOCK_BY" "leaked"} batch)
                                  draft-file (bstore/ticket-note-draft-path id item)
                                  sha (commit-in! repo (str item ".txt") (str "change " item "\n")
                                                  (str "Implement " item "\n\nBody for " item))]
                              (swap! observed assoc item
                                     {:prompt prompt
                                      :granted (:granted live)
                                      :has-taskdock-by? (contains? env "TASKDOCK_BY")
                                      :draft-path (str draft-file)
                                      :scratch-exists? (fs/directory? (bstore/scratch-dir id item))
                                      :by by
                                      :grants grants})
                              (spit (str draft-file) (if (= "T1" item) secret-prose-1 secret-prose-2))
                              (str "READY " sha " [tests=passed] implemented " item)))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1,T2"
                               "--grant" "commit,push,open-mr,ticket-note"
                               "--ticket" "T2=#47")]
                (is (zero? (:exit r)) r)
                (let [run-id (:id (latest root))
                      ckpt (read-checkpoint run-id)
                      ckpt-text (slurp (str (bstore/path run-id ".edn")))
                      rep-text (:out (command root "report" run-id))
                      rep-json (:out (command root "report" run-id "--json"))
                      entries (audit-entries root)
                      note-entries (filterv #(= "note" (get-in % [:change :op])) entries)
                      comments (vals (:comments @state))
                      c46 (first (filter #(= 46 (:issue-num %)) comments))
                      c47 (first (filter #(= 47 (:issue-num %)) comments))]
                  ;; Both items closed as done and scratch draft files cleaned up.
                  (is (= :done (:state (files/get-item! {:root (fs/path root)} "T1"))))
                  (is (= :done (:state (files/get-item! {:root (fs/path root)} "T2"))))
                  (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T1"))))
                  (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T2"))))
                  (is (not (fs/exists? (bstore/scratch-dir run-id "T1"))))
                  (is (not (fs/exists? (bstore/scratch-dir run-id "T2"))))

                  ;; Worker prompt instructions, Granted: line, and TASKDOCK_BY isolation.
                  (doseq [item ["T1" "T2"]]
                    (let [obs (get @observed item)]
                      (is (:scratch-exists? obs) item)
                      (is (str/includes? (:prompt obs) (:draft-path obs)) item)
                      (is (str/includes? (:prompt obs) "{{MR_URL}}") item)
                      (is (str/includes? (:prompt obs) "post-MR ticket-note") item)
                      (is (false? (:has-taskdock-by? obs)) item)
                      (is (= #{:commit} (writes/item-grants {:doc (:doc (files/get-item! {:root (fs/path root)} item))})) item)))

                  ;; Placeholder substituted in #46; MR URL prepended in #47; no test results or commit SHA added.
                  (is (= "SUPER_SECRET_DRAFT_PROSE_ONE https://example.com/owner/repo/pull/12 ready for review"
                         (:body c46)))
                  (is (= "https://example.com/owner/repo/pull/13\n\nSUPER_SECRET_DRAFT_PROSE_TWO without placeholder"
                         (:body c47)))

                  ;; Checkpoint publication state and writes.log auditing.
                  (is (= :note-verified (get-in ckpt [:items "T1" :publication :stage])))
                  (is (= :note-verified (get-in ckpt [:items "T2" :publication :stage])))
                  (is (= "owner/repo#46" (get-in ckpt [:items "T1" :publication :ticket-note :ref])))
                  (is (= (:html_url c46) (get-in ckpt [:items "T1" :publication :ticket-note :url])))
                  (is (= 2 (count note-entries)))
                  (is (every? #(= "ticket-note" (:gate %)) note-entries))
                  (is (every? #(= "approval" (:basis %)) note-entries))

                  ;; No free-form note prose in checkpoint EDN or reports.
                  (doseq [prose ["SUPER_SECRET_DRAFT_PROSE_ONE" "SUPER_SECRET_DRAFT_PROSE_TWO"]]
                    (is (not (str/includes? ckpt-text prose)))
                    (is (not (str/includes? rep-text prose)))
                    (is (not (str/includes? rep-json prose)))))))))))))

;; ------------------------------------------------------------- 4. all :done-at policies

(deftest post-mr-ticket-note-all-done-at-policies
  (when (fs/which "git")
    (doseq [[done-at expected-state]
            [[:commit :done]
             [:push :done]
             [:mr-open :done]
             [:mr-merged :blocked]
             [:manual :blocked]]]
      (tu/with-isolated-config
        (let [state (atom {:issues {46 {:title "Issue 46"}}})]
          (tu/with-fake-server [srv (partial fake-github-server state)]
            (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv) {:done-at done-at})
                  _ (add! root "Policy item" "--checkout" "app" "--ticket" "#46" "-q")
                  _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))]
              (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                    {:push-url fake-url
                                                     :fetch-url (when base-remote fake-url)})
                            worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "p.txt" "x\n" "Policy commit")]
                                (spit (str (bstore/ticket-note-draft-path id item))
                                      "Opened {{MR_URL}} for review.")
                                (str "READY " sha " [tests=passed] done")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr,ticket-note")
                      expected-exit (if (= :done expected-state) 0 2)]
                  (is (= expected-exit (:exit r)) (str done-at ": " r))
                  (let [run-id (:id (latest root))
                        live (files/get-item! {:root (fs/path root)} "T1")]
                    (is (= expected-state (:state live)) done-at)
                    (is (= 1 (:note-posts @state)) done-at)
                    (is (= :note-verified (get-in (read-checkpoint run-id) [:items "T1" :publication :stage])) done-at)
                    (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T1"))) done-at)))))))))))

;; ------------------------------------------------------------- 5. missing or blank draft keeps MR and fails item

(deftest post-mr-ticket-note-missing-and-blank-draft
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [state (atom {:issues {46 {:title "Issue 46"}
                                  47 {:title "Issue 47"}}})]
        (tu/with-fake-server [srv (partial fake-github-server state)]
          (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv))
                _ (add! root "Missing draft item" "--checkout" "app" "--ticket" "#46" "-q")
                _ (add! root "Blank draft item" "--checkout" "app" "--ticket" "#47" "-q")
                _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))
                worker-calls (atom 0)]
            (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                  {:push-url fake-url
                                                   :fetch-url (when base-remote fake-url)})]
              ;; T1: missing draft file -> MR kept, nothing posted, item stays in-progress, fails cleanly.
              (with-redefs [worker/run
                            (fn [{:keys [repo]} _]
                              (swap! worker-calls inc)
                              (let [sha (commit-in! repo "a.txt" "a\n" "Implement T1")]
                                (str "READY " sha " [tests=passed] implemented")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) "missing or blank ticket note draft"))
                  (is (str/includes? (:err r) "https://example.com/owner/repo/pull/12"))
                  (is (= 1 (:pr-posts @state)))
                  (is (= 0 (or (:note-posts @state) 0)))
                  (let [run-id (:id (latest root))
                        ckpt (read-checkpoint run-id)
                        live (files/get-item! {:root (fs/path root)} "T1")]
                    (is (= :in-progress (:state live)))
                    (is (= :note-missing (get-in ckpt [:items "T1" :publication :stage])))
                    (is (= "https://example.com/owner/repo/pull/12"
                           (get-in ckpt [:items "T1" :publication :mr :url])))
                    (is (= "T1: missing ticket note draft" (:failure ckpt)))
                    ;; Writing the draft file and resuming posts the note without re-running worker or opening another PR.
                    (spit (str (bstore/ticket-note-draft-path run-id "T1"))
                          "Added note for {{MR_URL}}.")
                    (let [res (command root "resume" run-id)]
                      (is (zero? (:exit res)) res)
                      (is (= 1 @worker-calls))
                      (is (= 1 (:pr-posts @state)))
                      (is (= 1 (:note-posts @state)))
                      (is (= :done (:state (files/get-item! {:root (fs/path root)} "T1"))))
                      (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T1"))))))))

              ;; T2: blank (whitespace-only) draft file -> MR kept, nothing posted, fails, and --skip-item cleans up draft.
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "b.txt" "b\n" "Implement T2")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "   \n\t\n  ")
                                (str "READY " sha " [tests=passed] implemented")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) "missing or blank ticket note draft"))
                  (is (= 2 (:pr-posts @state)))
                  (is (= 1 (:note-posts @state)))
                  (is (= :in-progress (:state (files/get-item! {:root (fs/path root)} "T2"))))
                  (let [run-id (:id (newest root))]
                    (is (fs/exists? (bstore/ticket-note-draft-path run-id "T2")))
                    (let [skip (command root "resume" run-id "--skip-item" "T2")]
                      (is (zero? (:exit skip)) skip)
                      (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T2")))))))))))))))

;; ------------------------------------------------------------- 6. failed verification/push/MR leaves no ticket note

(deftest post-mr-ticket-note-earlier-failures-post-nothing
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [state (atom {:issues {46 {:title "Issue 46"}
                                  47 {:title "Issue 47"}
                                  48 {:title "Issue 48"}
                                  49 {:title "Issue 49"}}})]
        (tu/with-fake-server [srv (partial fake-github-server state)]
          (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv))
                _ (add! root "Bad verify" "--checkout" "app" "--ticket" "#46" "-q")
                _ (add! root "Bad push" "--checkout" "app" "--ticket" "#47" "-q")
                _ (add! root "Bad MR open" "--checkout" "app" "--ticket" "#48" "-q")
                _ (add! root "Bad MR verify" "--checkout" "app" "--ticket" "#49" "-q")
                _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))]
            (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                  {:push-url fake-url
                                                   :fetch-url (when base-remote fake-url)})]
              ;; (a) Worker verification fails (wrong SHA) even though draft file was written.
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (commit-in! repo "v.txt" "v\n" "Verify fail commit")
                              (spit (str (bstore/ticket-note-draft-path id item)) "Draft {{MR_URL}}")
                              "READY 0000000000000000000000000000000000000000 [tests=passed] wrong sha")]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 1 (:exit r)))
                  (is (= 0 (or (:pr-posts @state) 0)))
                  (is (= 0 (or (:note-posts @state) 0)))))

              ;; (b) Push fails -> no MR, no ticket note posted.
              (git-in clone "config" "remote.origin.receivepack" "missing-receive-pack")
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "p.txt" "p\n" "Push fail commit")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Draft {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 1 (:exit r)))
                  (is (= 0 (or (:pr-posts @state) 0)))
                  (is (= 0 (or (:note-posts @state) 0)))))
              (git-in clone "config" "--unset" "remote.origin.receivepack")

              ;; (c) MR creation rejected (422) -> no ticket note posted.
              (swap! state assoc :pr-post-mode :422)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "m.txt" "m\n" "MR fail commit")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Draft {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T3"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 1 (:exit r)))
                  (is (= 1 (:pr-posts @state)))
                  (is (= 0 (or (:note-posts @state) 0)))))

              ;; (d) MR read-back verification fails -> no ticket note posted.
              (swap! state assoc :pr-post-mode :verify-fail)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "mv.txt" "mv\n" "MR verify fail commit")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Draft {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T4"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (= 4 (:exit r)))
                  (is (= 2 (:pr-posts @state)))
                  (is (= 0 (or (:note-posts @state) 0))))))))))))

;; ------------------------------------------------------------- 7. live workspace gates recheck

(deftest post-mr-ticket-note-live-gate-revocation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [state (atom {:issues {46 {:title "Issue 46"}}})]
        (tu/with-fake-server [srv (partial fake-github-server state)]
          (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv))
                _ (add! root "Revoked gate" "--checkout" "app" "--ticket" "#46" "-q")
                _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))]
            (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                  {:push-url fake-url
                                                   :fetch-url (when base-remote fake-url)})
                          worker/run
                          (fn [{:keys [id item repo]} _]
                            (let [sha (commit-in! repo "g.txt" "g\n" "Gate commit")
                                  cfile (str (fs/path root "config.edn"))
                                  cfg (config/read-edn-file cfile)]
                              (spit (str (bstore/ticket-note-draft-path id item)) "Draft {{MR_URL}}")
                              ;; Revoke ticket-note in live config.edn while worker runs.
                              (spit cfile (pr-str (assoc-in cfg [:gates :forbidden] [:ticket-note])))
                              (str "READY " sha " [tests=passed] ok")))]
              (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                               "--grant" "commit,push,open-mr,ticket-note")]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) "missing or forbidden gates: ticket-note"))
                (is (= 1 (:pr-posts @state)))
                (is (= 0 (or (:note-posts @state) 0)))
                (is (= :in-progress (:state (files/get-item! {:root (fs/path root)} "T1"))))))))))))

;; ------------------------------------------------------------- 8. crash & resume reconciliation

(deftest post-mr-ticket-note-crash-and-resume-reconciliation
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [state (atom {:issues {46 {:title "Issue 46"}
                                  47 {:title "Issue 47"}
                                  48 {:title "Issue 48"}
                                  49 {:title "Issue 49"}}})]
        (tu/with-fake-server [srv (partial fake-github-server state)]
          (let [{:keys [root clone fake-url]} (make-batch-env! (:url srv))
                _ (add! root "422 then retry" "--checkout" "app" "--ticket" "#46" "-q")
                _ (add! root "503 uncertain" "--checkout" "app" "--ticket" "#47" "-q")
                _ (add! root "Verify fail then resume" "--checkout" "app" "--ticket" "#48" "-q")
                _ (add! root "Manual closure on note-posted" "--checkout" "app" "--ticket" "#49" "-q")
                _ (swap! state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))
                worker-calls (atom 0)]
            (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                  {:push-url fake-url
                                                   :fetch-url (when base-remote fake-url)})]

              ;; (a) Confirmed 422 rejection -> :note-failed; plain resume retries only the note.
              (swap! state assoc :note-post-mode :422)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (swap! worker-calls inc)
                              (let [sha (commit-in! repo "r1.txt" "1\n" "Commit R1")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Note R1 {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr,ticket-note")
                      run-id (:id (newest root))]
                  (is (= 1 (:exit r)))
                  (is (= :note-failed (get-in (read-checkpoint run-id) [:items "T1" :publication :stage])))
                  (is (empty? (filter #(= "note" (get-in % [:change :op])) (audit-entries root))))
                  (swap! state assoc :note-post-mode nil)
                  (let [res (command root "resume" run-id)]
                    (is (zero? (:exit res)) res)
                    (is (= 1 @worker-calls))
                    (is (= 1 (:pr-posts @state)))
                    (is (= 2 (:note-posts @state)))
                    (is (= :done (:state (files/get-item! {:root (fs/path root)} "T1")))))))

              ;; (b) Uncertain 503 outcome -> :note-posting + :unconfirmed audit entry; plain resume refuses (exit 4),
              ;;     --retry-item T2 retries ONLY the note without re-running worker or MR open.
              (reset! worker-calls 0)
              (swap! state assoc :note-post-mode :503 :note-posts 0 :pr-posts 0)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (swap! worker-calls inc)
                              (let [sha (commit-in! repo "r2.txt" "2\n" "Commit R2")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Note R2 {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T2"
                                 "--grant" "commit,push,open-mr,ticket-note")
                      run-id (:id (newest root))]
                  (is (= 4 (:exit r)))
                  (is (= :note-posting (get-in (read-checkpoint run-id) [:items "T2" :publication :stage])))
                  (is (some #(and (= "T2" (:item %))
                                  (= "note" (get-in % [:change :op]))
                                  (true? (get-in % [:change :unconfirmed])))
                            (audit-entries root)))
                  (let [posts-before (:note-posts @state)
                        plain (command root "resume" run-id)]
                    ;; Plain resume refuses without double-posting.
                    (is (= 4 (:exit plain)))
                    (is (= posts-before (:note-posts @state)))
                    (is (str/includes? (:err plain) "--retry-item T2"))
                    ;; Explicit --retry-item T2 retries only the note and completes.
                    (swap! state assoc :note-post-mode nil)
                    (let [retried (command root "resume" run-id "--retry-item" "T2")]
                      (is (zero? (:exit retried)) retried)
                      (is (= 1 @worker-calls))
                      (is (= 1 (:pr-posts @state)))
                      (is (= (inc posts-before) (:note-posts @state)))
                      (is (= :done (:state (files/get-item! {:root (fs/path root)} "T2"))))
                      (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T2"))))))))

              ;; (c) Crash/failure after POST (:note-posted, verify fails) -> plain resume verifies read-back ONLY.
              (reset! worker-calls 0)
              (swap! state assoc :note-post-mode nil :note-verify-fail? true :note-posts 0 :pr-posts 0)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (swap! worker-calls inc)
                              (let [sha (commit-in! repo "r3.txt" "3\n" "Commit R3")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Note R3 {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T3"
                                 "--grant" "commit,push,open-mr,ticket-note")
                      run-id (:id (newest root))]
                  (is (= 4 (:exit r)))
                  (is (= :note-posted (get-in (read-checkpoint run-id) [:items "T3" :publication :stage])))
                  (is (= 1 (:note-posts @state)))
                  ;; Fix read-back and run plain resume: zero new POSTs!
                  (swap! state assoc :note-verify-fail? false)
                  (let [res (command root "resume" run-id)]
                    (is (zero? (:exit res)) res)
                    (is (= 1 @worker-calls))
                    (is (= 1 (:pr-posts @state)))
                    (is (= 1 (:note-posts @state)))
                    (is (= :done (:state (files/get-item! {:root (fs/path root)} "T3"))))
                    (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T3")))))))

              ;; (d) Manual closure (:done) while in :note-posted finishes read-back verification and cleanup.
              (swap! state assoc :note-post-mode nil :note-verify-fail? true :note-posts 0 :pr-posts 0)
              (with-redefs [worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "r4.txt" "4\n" "Commit R4")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Note R4 {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T4"
                                 "--grant" "commit,push,open-mr,ticket-note")
                      run-id (:id (newest root))
                      owner (get-in (read-checkpoint run-id) [:items "T4" :execution :by])]
                  (is (= 4 (:exit r)))
                  (is (= :note-posted (get-in (read-checkpoint run-id) [:items "T4" :publication :stage])))
                  (is (zero? (:exit (run-cli "done" "--root" root "--by" owner "T4" "--result" "closed manually"))))
                  (swap! state assoc :note-verify-fail? false)
                  (let [res (command root "resume" run-id)]
                    (is (zero? (:exit res)) res)
                    (is (= 1 (:note-posts @state)))
                    (is (= :note-verified (get-in (read-checkpoint run-id) [:items "T4" :publication :stage])))
                    (is (not (fs/exists? (bstore/ticket-note-draft-path run-id "T4")))))))

              ;; (e) Manual closure (:done) while in :note-posting stops with exit 4 (never silently ignores).
              (let [_ (add! root "Manual closure on note-posting" "--checkout" "app" "--ticket" "#49" "-q")]
                (swap! state assoc :note-post-mode :503 :note-verify-fail? false :note-posts 0 :pr-posts 0)
                (with-redefs [worker/run
                              (fn [{:keys [id item repo]} _]
                                (let [sha (commit-in! repo "r5.txt" "5\n" "Commit R5")]
                                  (spit (str (bstore/ticket-note-draft-path id item)) "Note R5 {{MR_URL}}")
                                  (str "READY " sha " [tests=passed] ok")))]
                  (let [r (command root "run" "codex" "--branch-per-item" "--items" "T5"
                                   "--grant" "commit,push,open-mr,ticket-note")
                        run-id (:id (newest root))
                        owner (get-in (read-checkpoint run-id) [:items "T5" :execution :by])]
                    (is (= 4 (:exit r)))
                    (is (zero? (:exit (run-cli "done" "--root" root "--by" owner "T5" "--result" "closed manually"))))
                    (let [res (command root "resume" run-id)]
                      (is (= 4 (:exit res)))
                      (is (str/includes? (:err res) "uncertain outcome")))))))))))))

;; ------------------------------------------------------------- 9. Redmine journal-ids & sanitized report

(deftest post-mr-ticket-note-redmine-and-sanitized-report
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [gh-state (atom {})
            rm-state (atom {:journals [{:id 5 :notes "Earlier note"}]})]
        (tu/with-fake-server [gh-srv (partial fake-github-server gh-state)]
          (tu/with-fake-server [rm-srv (partial fake-redmine-server rm-state)]
            (let [{:keys [root clone fake-url]}
                  (make-batch-env! (:url gh-srv)
                                   {:tickets {:adapter :redmine
                                              :base-url (:url rm-srv)
                                              :token-env "PATH"}})
                  _ (add! root "Redmine note" "--checkout" "app" "--ticket" "#42" "-q")
                  _ (swap! gh-state assoc :head-sha (fn [b] (git-in clone "rev-parse" b)))]
              (with-redefs [bplan/mr-remote-urls! (fn [_ base-remote]
                                                    {:push-url fake-url
                                                     :fetch-url (when base-remote fake-url)})
                            worker/run
                            (fn [{:keys [id item repo]} _]
                              (let [sha (commit-in! repo "rm.txt" "rm\n" "Redmine commit")]
                                (spit (str (bstore/ticket-note-draft-path id item)) "Fixed in {{MR_URL}}")
                                (str "READY " sha " [tests=passed] ok")))]
                (let [r (command root "run" "codex" "--branch-per-item" "--items" "T1"
                                 "--grant" "commit,push,open-mr,ticket-note")]
                  (is (zero? (:exit r)) r)
                  (let [run-id (:id (latest root))
                        ckpt (read-checkpoint run-id)
                        rep (report root run-id)]
                    (is (= 1 (:note-posts @rm-state)))
                    (is (= "Fixed in https://example.com/owner/repo/pull/12"
                           (:notes (last (:journals @rm-state)))))
                    (is (= :note-verified (get-in ckpt [:items "T1" :publication :stage])))
                    (is (= 10 (get-in ckpt [:items "T1" :publication :ticket-note :comment-id])))
                    (is (nil? (get-in rep [:items :T1 :publication :ticket-note :journal-ids])))
                    (is (nil? (get-in rep [:items :T1 :publication :ticket-note :note-digest])))))))))))))
