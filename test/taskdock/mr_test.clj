(ns taskdock.mr-test
  "Merge request detail, discussion and alias checks through the CLI against both hosts."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as client]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.config :as config]
            [taskdock.githost.core :as githost]
            [taskdock.githost.diff :as diff]
            [taskdock.githost.gitlab :as gitlab]
            [taskdock.githost.read :as mr-read]
            [taskdock.githost.write :as mr-write]
            [taskdock.http :as http]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-approved run-cli]]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(def ^:private date "2026-12-11T12:00:00Z")

(deftest mr-url-hosts
  (doseq [[ref live same?] [["https://git.example.com/a" "https://git.example.com:443/a" true]
                            ["https://GIT.example.com:443/a" "https://git.example.com/a" true]
                            ["http://git.example.com/a" "https://git.example.com/a" true]
                            ["https://git.example.com/a" "https://git.example.com:8443/a" true]
                            ["https://git.example.com:8443/a" "https://git.example.com:8443/a" true]
                            ["https://git.example.com:9000/a" "https://git.example.com:8443/a" false]
                            ["https://git.example.com:8443/a" "https://git.example.com/a" false]
                            ["https://git.example.com.other.example/a" "https://git.example.com/a" false]
                            ["https://git.example.com@other.example/a" "https://git.example.com/a" false]
                            ["group/app!1" "https://git.example.com/a" true]]]
    (is (= same? (boolean (githost/same-host? ref live))) (str ref " " live))))

(deftest gitlab-checks
  (tu/with-isolated-config
    (let [head (atom "current")
          warning "Warning: could not read source commit statuses. Checks may be incomplete."
          status-code (atom 200)]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query method]}]
               (if (not= :get method)
                 [405 {}]
                 (case uri
                   "/api/v4/projects/group%2Frepo/merge_requests/12"
                   [200 {:sha @head :source_branch "feature" :source_project_id 8 :target_project_id 9
                         :head_pipeline (when-not (= "fork" @head)
                                          {:id 90 :project_id 9 :sha "current"})}]
                   "/api/v4/projects/9/pipelines/90/jobs"
                   (if (= "1" (get (tu/query-params query) "page"))
                     [200 [{:id 21 :name "build" :status "success"}] {"X-Next-Page" "2"}]
                     [200 [{:id 22 :name "test suite" :status "failed"
                            :web_url "https://example.com/jobs/22"}]])
                   "/api/v4/projects/9/jobs/22/trace"
                   [200 "start\r\n\u001b[31mfailed\u001b[0m\r\nfake-ci-token\r\n"
                    {"Content-Type" "text/plain"}]
                   "/api/v4/projects/8/repository/commits/current/statuses"
                   (cond
                     (not= "external" (get (tu/query-params query) "stage")) [400 {}]
                     (= 200 @status-code) [200 [{:id 23 :name "external" :status "failed"
                                                 :target_url "https://ci.example.com/23"}]]
                     :else [@status-code {}])
                   "/api/v4/projects/8/repository/commits/new/statuses" [200 []]
                   "/api/v4/projects/8/repository/commits/fork/statuses" [@status-code []]
                   [404 {}])))]
        (let [token-file (str (fs/path (tu/temp-dir) "token"))
              _ (spit token-file "fake-ci-token\n")
              root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                    :project-aliases {"repo" "group/repo"}
                                                    :token-file token-file}}})
              cli #(apply run-cli "--root" root "mr" "checks" "repo!12" %&)]
          (is (= "21  build  success  -\n22  test suite  failed  https://example.com/jobs/22\n23  external  failed  https://ci.example.com/23"
                 (:out (cli))))
          (is (= ["22" "23"] (mapv :id (json/parse-string (:out (cli "--failed" "--json")) true))))
          (is (= {:exit 0 :out "22  test suite  failed  https://example.com/jobs/22\nfailed\n***" :err ""}
                 (cli "--log" "test suite" "--tail" "2")))
          (is (= "23  external  failed  https://ci.example.com/23\nNo log available from the git host."
                 (:out (cli "--log" "23"))))
          (doseq [status [403 404]]
            (reset! status-code status)
            (is (= {:exit 0 :out "22  test suite  failed  https://example.com/jobs/22" :err warning}
                   (cli "--failed"))))
          (reset! status-code 429)
          (is (str/includes? (:err (cli)) "HTTP 429"))
          (let [n (count @(:requests srv))]
            (doseq [args [["-q"] ["--tail" "3"] ["--log" "22" "--tail" "0"] ["--log" "22" "--tail" "bad"]]]
              (is (= 1 (:exit (apply cli args)))))
            (is (= n (count @(:requests srv)))))
          (reset! head "new")
          (reset! status-code 200)
          (is (= {:exit 0 :out "No checks reported yet for the head." :err ""} (cli)))
          (reset! head "fork")
          (is (= {:exit 0 :out "No checks reported yet for the head." :err ""} (cli)))
          (doseq [status [403 404]]
            (reset! status-code status)
            (is (= {:exit 0 :out "" :err warning} (cli)))
            (is (= {:exit 0 :out "[]" :err warning} (cli "--json"))))
          (reset! status-code 200)
          (is (= {:exit 0 :out "[]" :err ""} (cli "--json"))))))))

(deftest github-checks
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri query headers method]}]
             (if (not= :get method)
               [405 {}]
               (case uri
                 "/api/v3/repos/owner/repo/pulls/12" [200 {:head {:sha "current"}}]
                 "/api/v3/repos/owner/repo/commits/current/check-runs"
                 (if (= "1" (get (tu/query-params query) "page"))
                   [200 {:check_runs [{:id 30 :name "test" :conclusion "failure" :app {:slug "github-actions"}
                                       :details_url "https://example.com/owner/repo/actions/runs/90/job/91"}]}
                    {"Link" "<https://example.com/next>; rel=\"next\""}]
                   [200 {:check_runs [{:id 31 :name "test" :conclusion "timed_out"
                                       :details_url "https://ci.example.com/test"
                                       :output {:title "Test" :summary "Timed out" :text "fake-ci-token"}}
                                      {:id 32 :name "lint" :status "in_progress"}]}])
                 "/api/v3/repos/owner/repo/commits/current/status"
                 [200 {:statuses [{:id 30 :context "external" :state "error"
                                   :target_url "https://ci.example.com/30"}]}]
                 "/api/v3/repos/owner/repo/actions/jobs/91/logs"
                 (if (= "Bearer fake-ci-token" (get headers "authorization"))
                   [302 "" {"Location" "/signed-logs?sig=fake-signature"}]
                   [401 {}])
                 "/signed-logs"
                 (if (get headers "authorization")
                   [400 "unexpected authorization"]
                   [200 "build\nfake-ci-token failed\n" {"Content-Type" "text/plain"}])
                 [404 {}])))]
      (let [token-file (str (fs/path (tu/temp-dir) "token"))
            _ (spit token-file "fake-ci-token\n")
            root (tu/make-ws {:config {:git-host {:adapter :github :base-url (str (:url srv) "/api/v3")
                                                  :token-file token-file}}})
            cli #(apply run-cli "--root" root "mr" "checks" "owner/repo/pull/12" %&)]
        (is (= ["check:30" "check:31" "status:30"]
               (mapv :id (json/parse-string (:out (cli "--failed" "--json")) true))))
        (is (str/includes? (:err (cli "--log" "test")) "use an ID: check:30, check:31"))
        (is (= "*** failed" (:log (json/parse-string (:out (cli "--log" "check:30" "--tail" "1" "--json")) true))))
        (let [fixtures (atom [])]
          (binding [http/*recorder* #(swap! fixtures conj %)]
            (is (= "Test\nTimed out\n***" (:log (json/parse-string (:out (cli "--log" "check:31" "--json")) true)))))
          (is (not-any? #(str/includes? (:url %) "/check-runs") @fixtures)))
        (is (str/includes? (:out (cli "--log" "status:30")) "https://ci.example.com/30"))
        (is (= "sig=fake-signature" (:query (first (filter #(= "/signed-logs" (:uri %)) @(:requests srv))))))
        (is (= 1 (:exit (cli "--failed" "--log" "lint"))))))))

(deftest find-by-source-branch
  (doseq [kind [:gitlab :github]]
    (testing (name kind)
      (tu/with-isolated-config
        (let [gitlab? (= kind :gitlab)
              calls (atom [])
              branch "feature/docs+format"
              states [["opened" "OPEN"] ["merged" "MERGED"] ["closed" "CLOSED"]]
              rows (mapv (fn [num [gitlab-state github-state]]
                           (if gitlab?
                             {:iid num :state gitlab-state :title "Docs update" :target_branch "main"}
                             {:number num :state github-state :title "Docs update" :baseRefName "main"}))
                         [1 2 3] states)]
          (tu/with-fake-server
            [srv (fn [{:keys [method uri query json]}]
                   (let [params (tu/query-params query)
                         {:keys [source after] :as vars} (:variables json)
                         second-page? (if gitlab? (= "2" (get params "page")) (= "next" after))
                         selected (if gitlab? (get params "state") (first (:states vars)))
                         requested (if gitlab? (get params "source_branch") source)
                         rows (cond
                                (and requested (not= branch requested)) []
                                (or (nil? selected) (= "all" selected)) rows
                                :else (filterv #(= selected (:state %)) rows))
                         more? (and (not second-page?) (> (count rows) 1))
                         slice (cond second-page? (subvec rows 1) more? (subvec rows 0 1) :else rows)]
                     (swap! calls conj [method uri (if gitlab? params vars)])
                     (if gitlab?
                       [200 slice (when more? {"X-Next-Page" "2"})]
                       [200 {:data {:repository {:nameWithOwner "owner/repo"
                                                 :pullRequests {:nodes slice
                                                                :pageInfo {:hasNextPage more?
                                                                           :endCursor "next"}}}}}])))]
            (let [cfg {:adapter kind
                       :base-url (str (:url srv) (when-not gitlab? "/api/v3"))
                       :token-env "PATH"
                       :project-aliases {"docs" "owner/repo"}}
                  root (tu/make-ws {:config {:git-host cfg}})
                  repo (if gitlab? "docs" "owner/repo")
                  cli #(apply run-cli "--root" root "mr" "find" "--repo" repo %&)
                  ref #(str "owner/repo" (if gitlab? "!" "/pull/") %)
                  expected (mapv (fn [num [state _]]
                                   {:ref (ref num) :state state :target "main" :title "Docs update"})
                                 [1 2 3] states)]
              (is (= {:exit 0 :out (str "no merge requests for source no-match in " repo " (state: all)") :err ""}
                     (cli "--source" "no-match")))
              (is (= {:exit 0 :out (str "no merge requests for source fix/docs in " repo " (state: opened)") :err ""}
                     (cli "--source" "fix/docs" "--state" "opened")))
              (is (= {:exit 0 :out "[]" :err ""} (cli "--source" "no-match" "--json")))
              (let [all (cli "--source" branch "--json")]
                (is (= 0 (:exit all)))
                (is (= expected (json/parse-string (:out all) true))))
              (doseq [[num [state _]] (map vector [1 2 3] states)]
                (is (= {:exit 0 :out (str (ref num) "  " state "  main  Docs update") :err ""}
                       (cli "--source" branch "--state" state))))
              (is (every? (fn [[method uri params]]
                            (if gitlab?
                              (and (= :get method) (= "/api/v4/projects/owner%2Frepo/merge_requests" uri)
                                   (= "all" (get params "scope")))
                              (and (= :post method) (= "/api/graphql" uri)
                                   (= ["owner" "repo"] ((juxt :owner :repo) params)))))
                          @calls))
              (is (= {:exit 0 :out (str (ref 1) "  opened  main  Docs update") :err ""}
                     (cli "--state" "opened")))
              (let [n (count @calls)
                    {:keys [exit out err]} (cli "--json")]
                (is (= 0 exit))
                (is (= [(first expected)] (json/parse-string out true)))
                (is (str/includes? err "owner/repo: listing truncated"))
                (is (= (inc n) (count @calls))))
              (let [n (count @calls)]
                (is (= 1 (:exit (cli "--source" branch "--state" "open"))))
                (is (= 1 (:exit (cli "--source" branch "-q"))))
                (is (= 1 (:exit (run-cli "--root" root "mr" "find" "--state" "opened"))))
                (is (= n (count @calls)))))))))))

(deftest find-stops-on-refused-token
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [401 {:message "invalid_token"}])]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                  :token-env "PATH"
                                                  :project-aliases {"a" "team/a" "b" "team/b" "c" "team/c"}}}})
            {:keys [exit out err]} (run-cli "--root" root "mr" "find" "--search" "widget")]
        (is (= 1 exit))
        (is (= "" out))
        (is (= (str (.getHost (java.net.URI. (:url srv))) ": HTTP 401 (check token variable PATH)") err))
        (is (= 1 (count @(:requests srv))))))))

(deftest find-keeps-results-before-refused-token
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri]}]
             (if (str/includes? uri "docs")
               [200 [{:iid 7 :state "opened" :title "Update docs" :target_branch "main"}]]
               [401 {:message "fake-token"}]))]
      (let [file (str (fs/path (tu/temp-dir) "token"))
            _ (spit file "fake-token\n")
            root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv) :token-file file}}})
            {:keys [exit out err]} (run-cli "--root" root "mr" "find" "--json"
                                            "--repo" "team/docs,team/tools,team/widget")]
        (is (= 1 exit))
        (is (= ["team/docs!7"] (mapv :ref (json/parse-string out true))))
        (is (= (str (.getHost (java.net.URI. (:url srv))) ": HTTP 401 (check token file " file ")") err))
        (is (= 2 (count @(:requests srv))))))))

(deftest find-across-gitlab-projects
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri query]}]
             (let [{:strs [search state source_branch]} (tu/query-params query)]
               (cond
                 (= uri "/api/v4/projects") [200 [{:path_with_namespace "team/widget"}]]
                 (str/includes? uri "broken") [403 {}]
                 (str/includes? uri "empty") [200 []]
                 (or (= [search state source_branch] [nil "all" "fix"])
                     (= [search state source_branch] ["retry + delay" "opened" "fix"])
                     (= [search state source_branch] ["retry" "all" nil]))
                 [200 [{:iid 7 :state "opened" :title "Update docs"
                        :description "retry + delay" :target_branch "main"}]]
                 :else [200 []])))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                  :project-aliases {"docs" "team/docs" "empty" "team/empty"}}}})
            cli #(apply run-cli "--root" root "mr" "find" %&)
            row "team/docs!7  opened  main  Update docs"]
        (is (= {:exit 0 :out "no merge requests in empty (state: all)" :err ""}
               (cli "--repo" "empty")))
        (is (= {:exit 0 :out (str "searched: team/docs, team/empty\n" row) :err ""}
               (cli "--source" "fix")))
        (is (= row (:out (cli "--repo" "docs" "--search" "retry + delay" "--source" "fix" "--state" "opened"))))
        (is (str/includes? (:out (cli "--repo" "widget" "--search" "retry")) "team/widget!7"))
        (is (= "no merge requests for text absent in team/docs, team/empty (state: all)"
               (:out (cli "--search" "absent"))))
        (let [{:keys [exit out err]} (cli "--repo" "team/broken,docs" "--repo" "team/docs" "--search" "retry" "--json")]
          (is (= 1 exit))
          (is (= ["team/docs!7"] (mapv :ref (json/parse-string out true))))
          (is (re-find #"team/broken: .*403" err)))))))

(deftest find-by-any-term
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [query]}]
             (let [{:strs [search state source_branch]} (tu/query-params query)
                   ids (case [search state source_branch]
                         ["1234" "opened" "fix"] [7 8]
                         ["cache, prune" "opened" "fix"] [8 9]
                         [])]
               [200 (mapv #(hash-map :iid % :state "opened" :title search :target_branch "main") ids)]))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
            cli #(apply run-cli "--root" root "mr" "find" "--repo" "team/docs" "--source" "fix"
                        "--state" "opened" "--search" "1234" "--search" %&)]
        (is (= 1 (:exit (cli " "))))
        (is (empty? @(:requests srv)))
        (let [{:keys [exit out]} (cli "cache, prune")]
          (is (= 0 exit))
          (is (= ["team/docs!7" "team/docs!8" "team/docs!9"] (re-seq #"team/docs!\d+" out))))
        (let [{:keys [exit out]} (cli "cache, prune" "--search" "1234" "--json")]
          (is (= 0 exit))
          (is (= ["team/docs!7" "team/docs!8" "team/docs!9"] (mapv :ref (json/parse-string out true)))))
        (is (= 4 (count @(:requests srv))))))))

(deftest find-github-text
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [json]}]
             (let [{:keys [after repo]} (:variables json)
                   pr {:number 4 :title "Update docs" :state "CLOSED" :headRefName "fix"
                       :baseRefName "main" :repository {:nameWithOwner "Owner/Repo"}}]
               [200 {:data {:repository (when (#{"repo" "old-name"} (str/lower-case repo)) (:repository pr))
                            :search {:issueCount 2
                                     :nodes [(if after pr (assoc pr :number 3 :headRefName "fix-more"))]
                                     :pageInfo {:hasNextPage (nil? after) :endCursor "next"}}}}]))]
      (let [root (tu/make-ws {:config {:tickets {:adapter :github :repo "owner/repo"}
                                       :git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})
            cli #(apply run-cli "--root" root "mr" "find" %&)]
        (is (= 1 (:exit (cli "--search" " "))))
        (is (= {:exit 0 :out "searched: owner/repo\nOwner/Repo/pull/4  closed  main  Update docs" :err ""}
               (cli "--search" "retry delay" "--source" "fix" "--state" "closed")))
        (is (= ["is:pr repo:owner/repo in:title,body \"retry delay\" is:closed is:unmerged head:\"fix\""]
               (distinct (map #(get-in % [:json :variables :q]) @(:requests srv)))))
        (let [{:keys [exit out err]} (cli "--search" "retry" "--json")]
          (is (= 0 exit))
          (is (= "searched: owner/repo" err))
          (is (= ["Owner/Repo/pull/3" "Owner/Repo/pull/4"] (mapv :ref (json/parse-string out true)))))
        ;; GitHub finds a renamed repository by its old name, but the search needs the new one.
        (is (str/includes? (:out (cli "--search" "retry" "--repo" "owner/old-name")) "Owner/Repo/pull/4"))
        (is (str/includes? (get-in (last @(:requests srv)) [:json :variables :q]) "repo:Owner/Repo "))
        (let [{:keys [exit out err]} (cli "--search" "retry" "--repo" "owner/missing,owner/repo")]
          (is (= 1 exit))
          (is (str/includes? err "owner/missing: repository not found"))
          (is (str/includes? out "Owner/Repo/pull/4")))))))

(deftest ticket-mrs-search
  (doseq [kind [:gitlab :github]]
    (testing (name kind)
      (tu/with-isolated-config
        (let [gitlab? (= kind :gitlab)
              calls (atom [])
              record (fn [num state title body branch]
                       (if gitlab?
                         {:iid num :state state :title title :description body
                          :source_branch branch :target_branch "main"}
                         {:number num :state (if (= state "opened") "open" "closed")
                          :merged_at (when (= state "merged") date)
                          :title title :body body :head {:ref branch}
                          :base {:ref "main"}}))
              title-hit (record 1 "opened" "Fix #123" nil "fix")
              description-hit (record 2 "opened" "Add docs"
                                      (if gitlab? "See #123." "See owner/repo#123.") "docs")
              branch-hit (record 3 "opened" "Change defaults" nil "fix/123-defaults")
              closed-hit (record 4 "merged" "Finish #123" nil "done")
              miss (record 5 "opened" "Timeout 123 ms; fix #1234"
                           (str "Released 2026-12-21 (v1.5.0). Depends on !123. "
                                "See other/repo#123, other-owner/repo#123 or "
                                "https://example.com/other/repo/issues/123.")
                           "fix/9123")]
          (tu/with-fake-server
            [srv (fn [{:keys [method uri query]}]
                   (let [{:strs [state page] :as params} (tu/query-params query)
                         next-header (if gitlab?
                                       {"X-Next-Page" "2"}
                                       {"Link" "<https://example.com/next>; rel=\"next\""})]
                     (swap! calls conj [method uri params])
                     (cond
                       (str/includes? uri "unreadable") [403 {}]
                       (str/includes? uri "extra") [200 []]
                       (= page "1") [200 [title-hit miss] next-header]
                       :else [200 (cond-> [description-hit branch-hit]
                                    (= state "all") (conj closed-hit))])))]
            (let [root (tu/make-ws
                        {:config {:tickets (if gitlab? {:adapter :redmine :base-url (:url srv)}
                                               {:adapter :github :repo "owner/repo"})
                                  :git-host {:adapter kind :base-url (:url srv)
                                             :project-aliases {"docs" "owner/repo"
                                                               "duplicate" "owner/repo"
                                                               "extra" "owner/extra"}}}})
                  cli #(apply run-cli "--root" root "ticket" "mrs" %&)
                  ref (if gitlab? "123" "#123")
                  mr-ref #(str "owner/repo" (if gitlab? "!" "/pull/") %)
                  open-rows (mapv (fn [num title]
                                    {:ref (mr-ref num) :state "opened" :target "main" :title title})
                                  [1 2 3] ["Fix #123" "Add docs" "Change defaults"])
                  parse-rows #(json/parse-string (:out %) true)]
              (is (= 2 (:exit (cli ref "-q"))))
              (is (empty? @calls))
              (is (= open-rows (parse-rows (cli ref "--json"))))
              (is (= (if gitlab? 3 2) (count @calls)))
              (let [n (count @calls)]
                (is (= open-rows (parse-rows (cli ref "--json" "-q"))))
                (is (= open-rows (parse-rows (cli ref "--json"))))
                (is (= n (count @calls))))
              (let [rows (parse-rows (cli ref "--json" "--state" "all"
                                          "--repo" (if gitlab? "docs,owner/repo" "owner/repo")
                                          "--repo" "owner/extra"))]
                (is (= (conj open-rows {:ref (mr-ref 4) :state "merged" :target "main" :title "Finish #123"})
                       rows)))
              (is (= [] (parse-rows (cli (if gitlab? "#77" "owner/repo#77") "--json"))))
              (is (= [] (parse-rows (cli "#21" "--json"))))
              (is (= [] (parse-rows (cli "#5" "--json"))))
              (when-not gitlab?
                (is (= open-rows (parse-rows (cli "OWNER/REPO#123" "--json" "-q")))))
              (is (= 1 (:exit (cli ref "--repo" "owner/unreadable"))))
              (is (= 2 (:exit (cli ref "--repo" "owner/unreadable" "-q"))))
              (is (= 1 (:exit (cli ref "--state" "merged"))))
              (is (every? (fn [[method uri params]]
                            (and (= :get method) (= "100" (get params "per_page"))
                                 (if gitlab?
                                   (and (str/ends-with? uri "/merge_requests")
                                        (= "all" (get params "scope")))
                                   (and (str/ends-with? uri "/pulls")
                                        (#{"open" "all"} (get params "state"))))))
                          @calls)))))))))

(deftest ticket-mrs-jira-key-in-branch
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [200 [{:number 1 :state "open" :title "Update docs"
                              :head {:ref "fix/proj-123-docs"}}
                             {:number 2 :state "open" :title "Update defaults"
                              :head {:ref "fix/PROJ-1234-defaults"}}]])]
      (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)}
                                       :git-host {:adapter :github :base-url (:url srv)}}})]
        (is (= 1 (:exit (run-cli "--root" root "ticket" "mrs" "PROJ-123"))))
        (is (= {:exit 0 :out "owner/repo/pull/1  opened  -  Update docs" :err ""}
               (run-cli "--root" root "ticket" "mrs" "PROJ-123" "--repo" "owner/repo")))))))

(def ^:private merge-head "0123456789abcdef0123456789abcdef01234567")
(def ^:private sha256-head (str merge-head "89abcdef0123456789abcdef"))

(def ^:private gitlab-viewer {:id 1 :username "alice"})

(def ^:private line-patch
  "@@ -10,3 +20,3 @@\n-old\n+new\n context\n tail\n\\ No newline at end of file\n@@ -40 +50,2 @@\n next\n+added")

(defn- gitlab-inline-server
  "Model renamed-file diffs, staged draft notes and the new IDs assigned on publication."
  [state {:keys [uri method json query]}]
  (let [[_ suffix] (re-matches #"/api/v4/projects/group%2Fproject/merge_requests/12(.*)" uri)
        head (get @state :head merge-head)
        refs {:base_sha (get @state :base "base") :start_sha "start" :head_sha head}]
    (case [method suffix]
      [:get ""] [200 {:state "opened" :sha head :diff_refs refs :web_url "https://example.com/group/project/-/merge_requests/12"
                      :reviewers (get @state :reviewers [gitlab-viewer])}]
      [:get "/diffs"] [200 [{:old_path (get @state :old-path "old.clj") :new_path "new.clj" :diff line-patch}]]
      [:post "/discussions"] (let [note (assoc json :id 101 :author {:id 1})]
                               (swap! state assoc :single {:id "line" :notes [note]})
                               [201 (:single @state)])
      [:get "/discussions/line"] [200 (cond-> (:single @state)
                                        (:misplace? @state) (assoc-in [:notes 0 :position :new_line] 25))]
      [:get "/discussions"] [200 (cond-> (:published @state) (:single @state) (conj (:single @state)))]
      [:get "/draft_notes"] (let [pending (:pending @state)]
                              (cond
                                (re-find #"(?:^|&)page=2(?:&|$)" (or query "")) [200 (vec (drop 20 pending))]
                                (> (count pending) 20) [200 (vec (take 20 pending)) {"X-Next-Page" "2"}]
                                :else [200 pending]))
      [:post "/draft_notes"] (if (and (:fail-stage? @state) (seq (:pending @state)))
                               [422 {}]
                               (let [draft (assoc json :id (+ 40 (count (:pending @state))) :author_id 1
                                                  :position (or (:position json) {:position_type "text" :new_line nil}))]
                                 (swap! state update :pending conj draft)
                                 [201 draft]))
      [:delete "/draft_notes/40"] (do (swap! state update :pending #(filterv (fn [d] (not= 40 (:id d))) %))
                                      [204 ""])
      [:post "/draft_notes/bulk_publish"]
      (do (swap! state (fn [{:keys [pending] :as s}]
                         (assoc s :pending []
                                :published (mapv (fn [{:keys [id note position]}]
                                                   {:id (str "d" id)
                                                    :notes [{:id (+ 100 id) :body note
                                                             :author {:id 1} :position position}]})
                                                 pending))))
          [204 ""])
      (cond
        (= uri "/api/v4/user") [200 (get @state :viewer gitlab-viewer)]
        (and (= uri "/api/graphql") (str/includes? (:query json "") "__type")) [200 {:data {:__type nil}}]
        :else [404 {}]))))

(defn- github-inline-server
  "Model PR diffs and record the single comment or review accepted by GitHub. `:tamper` in the
  state changes the review's comments as read back."
  [state {:keys [uri method json query]}]
  (case [method (str/replace uri "/api/v3/repos/owner/repo/pulls" "")]
    [:get "/12"] [200 {:state "open" :head {:sha (get @state :head merge-head)} :html_url "https://example.com/owner/repo/pull/12"}]
    [:get "/12/files"] [200 [{:previous_filename "old.clj" :filename "new.clj" :patch line-patch}]]
    [:post "/12/comments"] (do (swap! state assoc :single (assoc json :id 101)) [201 {:id 101}])
    [:get "/comments/101"] [200 (cond-> (:single @state) (:misplace? @state) (assoc :side "LEFT"))]
    [:post "/12/reviews"] (do (swap! state assoc :review json) [200 {:id 42}])
    [:get "/12/reviews/42"] (let [{:keys [event commit_id body]} (:review @state)]
                              [200 {:id 42 :commit_id commit_id :body body
                                    :state (case event "COMMENT" "COMMENTED" "REQUEST_CHANGES" "CHANGES_REQUESTED")}])
    ;; As on GitHub, a review's own comments come without their line fields.
    [:get "/12/reviews/42/comments"]
    [200 (mapv #(assoc % :original_commit_id (get @state :head merge-head) :pull_request_review_id 42 :position 1
                       :line nil :original_line nil :side nil)
               (get-in @state [:review :comments]))]
    ;; All comments of the PR, on two pages, with one of another review on the first.
    [:get "/12/comments"]
    (let [[comment & more] (map #(assoc % :original_commit_id (get @state :head merge-head) :original_line (:line %)
                                        :pull_request_review_id 42)
                                ((:tamper @state identity) (get-in @state [:review :comments])))]
      (if (re-find #"(?:^|&)page=2(?:&|$)" (or query ""))
        [200 (vec more)]
        [200 [{:path "new.clj" :line 21 :original_line 21 :side "RIGHT" :body "Earlier remark"
               :original_commit_id "older" :pull_request_review_id 41}
              comment]
         {"Link" "<https://example.com/comments?page=2>; rel=\"next\""}]))
    [404 {}]))

(deftest mr-diff-shows-control-characters
  (let [patch "@@ -1 +1,5 @@\n a\n+// \u001b]0;\n+hidden();\n+// \u0007\n+b\rc\u009b2K secret\r\n"
        files [{:old-path "a.js" :new-path "a.js" :status :modified :patch patch}]
        c {:secrets ["secret"]}
        shown (get-in (diff/result c "abc" nil files false {}) [:files 0])]
    (is (= "@@ -1 +1,5 @@\n a\n+// \\x1b]0;\n+hidden();\n+// \\x07\n+b\\x0dc\\x9b2K ***\n" (:patch shown)))
    (is (nil? (:warning shown)))
    (testing "the code shown with a line comment"
      (is (= "// \\x1b]0;"
             (:code (first (diff/resolve-lines files [{:file "a.js" :line 2}]
                                               (partial http/visible-text c)))))))))

(deftest mr-diff-shows-invisible-characters
  (let [cp #(String. (Character/toChars %))
        hidden (apply str (map cp [0x202e 0x2066 0x200b 0xfeff 0x2028 0xe0001]))
        shown "\\u202e\\u2066\\u200b\\ufeff\\u2028\\u{e0001}"
        path (str "caf\u00e9" hidden ".clj")
        files [{:old-path path :new-path path :status :modified
                :patch (str "@@ -1 +1 @@\n-old\n+\u00e9 \u65e5 " hidden "\n")}]
        file (get-in (diff/result {} "abc" nil files false {}) [:files 0])]
    (is (= (str "@@ -1 +1 @@\n-old\n+\u00e9 \u65e5 " shown "\n") (:patch file)))
    (is (= (str "caf\u00e9" shown ".clj") (:new-path file)))))

(deftest mr-diff-distinguishes-literal-escapes-from-controls
  (let [literal "\\u202e\\x1b\\u{e0001}"
        controls (str "\u202e\u001b" (String. (Character/toChars 0xe0001)))
        escaped "\\\\u202e\\\\x1b\\\\u{e0001}"
        files [{:old-path "a" :new-path "a" :patch (str "@@ -1 +1 @@\n-" literal "\n+" controls)}]
        result (diff/result {} "abc" nil files false {})]
    (is (= (str "@@ -1 +1 @@\n-" escaped "\n+" literal) (get-in result [:files 0 :patch])))
    (is (= [escaped literal]
           (mapv :code (diff/resolve-lines files [{:file "a" :old-line 1} {:file "a" :line 1}]
                                           (partial http/visible-text {})))))))

(deftest mr-diff-keeps-paths-on-one-line
  (let [path "dir/a\tb\r\n+fake\\n\u001b"
        shown "dir/a\\tb\\r\\n+fake\\\\n\\x1b"
        patch "@@ -1 +1 @@\n-old\n+\tnew"
        files [{:old-path path :new-path path :status :modified :patch patch}]
        result (diff/result {} "abc" nil files false {:file [path]})]
    (is (= shown (get-in result [:files 0 :new-path])))
    (is (= (str "abc\ndiff --git a/" shown " b/" shown "\n--- a/" shown "\n+++ b/" shown "\n" patch)
           (diff/render result false)))
    (is (= (str "abc\n+1  -1  " shown)
           (diff/render (diff/result {} "abc" nil files false {:stat true}) true)))
    (is (= [(str "--file " shown " matches no file in this diff")]
           (:warnings (diff/result {} "abc" nil [] false {:file [path]}))))))

(deftest gitlab-mr-diff-includes-mode-changes
  (tu/with-isolated-config
    (let [file {:old_path "run" :new_path "run" :a_mode "100644" :b_mode "100755"
                :diff "@@ -1 +1 @@\n-old\n+new"}
          state (atom {})]
      (tu/with-fake-server
        [srv (fn [req]
               (if (str/ends-with? (:uri req) "/diffs")
                 [200 [file]]
                 (gitlab-inline-server state req)))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-cli "--root" root "mr" "diff" "group/project!12" %&)]
          (is (str/includes? (:out (cli)) "\nold mode 100644\nnew mode 100755\n--- a/run"))
          (is (str/includes? (:out (cli "--stat")) "run  mode 100644 => 100755"))
          (doseq [args [["--json"] ["--stat" "--json"]]]
            (let [data (json/parse-string (:out (apply cli args)) true)]
              (is (= ["100644" "100755"] (mapv (first (:files data)) [:old-mode :new-mode]))))))))))

(deftest mr-diff
  (doseq [[adapter ref handler] [[:gitlab "group/project!12" gitlab-inline-server]
                                 [:github "owner/repo/pull/12" github-inline-server]]]
    (tu/with-isolated-config
      (let [state (atom {})
            lab? (= adapter :gitlab)
            before "abcdef1234567890abcdef1234567890abcdef12"
            target (apply str (repeat 40 "a"))
            merge-sha (apply str (repeat 40 "b"))
            commit (fn [id parents title]
                     (if lab?
                       {:id id :parent_ids parents :title title}
                       {:sha id :parents (mapv #(hash-map :sha %) parents) :commit {:message title}}))
            upstream (commit target ["base"] "Update target")
            merged (commit merge-sha [before target] "Merge main")
            fix (commit merge-head [merge-sha] "Fix widget")
            patch "@@ -1 +1 @@\n-old\n+updated"
            compared (if lab? {:old_path "one" :new_path "one" :diff patch}
                         {:filename "one" :patch patch :additions 1 :deletions 1})
            respond
            (fn [{:keys [uri query] :as req}]
              (let [params (tu/query-params query)]
                (cond
                  (and (not lab?) (str/ends-with? uri "/pulls/12"))
                  [200 {:head {:sha (get @state :head merge-head)} :base {:sha target}}]
                  (str/ends-with? uri "/commits")
                  [200 [fix merged (commit before ["base"] "Already reviewed")]]
                  (str/ends-with? uri (str "/compare/" target "..." merge-head))
                  [200 {:commits [(commit before ["base"] "Already reviewed") merged fix]}]
                  (str/ends-with? uri "/user") [200 gitlab-viewer]
                  (str/ends-with? uri "/discussions")
                  [200 [{:notes [{:author gitlab-viewer :created_at date :type "DiffNote"
                                  ;; GitLab moved this line comment to the newest diff.
                                  :position {:head_sha merge-head}}
                                 {:author gitlab-viewer :system true :created_at "2026-12-13T00:00:00Z"}]}]]
                  (str/ends-with? uri "/versions")
                  [200 [{:head_commit_sha merge-head :created_at (if (:plain @state) date "2026-12-12T00:00:00Z")}
                        {:head_commit_sha before :created_at "2026-12-10T00:00:00Z"}]]
                  (str/ends-with? uri "/merge_base")
                  (if (= query (str "refs%5B%5D=" before "&refs%5B%5D=" merge-head))
                    [200 {:id (if (:rebased @state) "different" before)}] [400 {}])
                  (str/ends-with? uri "/compare")
                  (if (= {"from" before "to" merge-head "straight" "true"} params)
                    [200 {:diffs [compared] :compare_timeout (:cut @state)
                          :commits (when (:merged @state) [fix merged upstream])}] [400 {}])
                  (str/ends-with? uri "/reviews")
                  [200 [{:user gitlab-viewer :submitted_at date :commit_id before}]]
                  (str/ends-with? uri "/comments")
                  [200 (if (and (:plain @state) (str/includes? uri "/issues/"))
                         [{:user gitlab-viewer :created_at "2026-12-12T00:00:00Z"}] [])]
                  (str/ends-with? uri (str "/compare/" before "..." merge-head))
                  (if (= "2" (get params "page"))
                    [200 {:commits [merged fix]}]
                    (cond-> [200 {:status (if (:rebased @state) "diverged" "ahead")
                                  :commits [upstream]
                                  :files [(cond-> compared (:cut @state) (assoc :deletions 20))]}]
                      (:merged @state) (conj {"Link" "<next>; rel=\"next\""})))
                  (or (str/ends-with? uri "/diffs") (str/ends-with? uri "/files"))
                  (if (= "1" (get params "page"))
                    (conj (handler state req) (if lab? {"X-Next-Page" "2"} {"Link" "<next>; rel=\"next\""}))
                    (do (when (:race @state) (swap! state assoc :head before))
                        [200 [(if lab? {:old_path "large" :new_path "large" :too_large true}
                                  {:filename "large"})]]))
                  :else (handler state req))))]
        (tu/with-fake-server [srv respond]
          (let [cfg {:adapter adapter :base-url (str (:url srv) (when-not lab? "/api/v3"))}
                root (tu/make-ws {:config {:git-host cfg}})
                cli #(apply run-cli "--root" root "mr" "diff" ref %&)]
            (is (= (str merge-head "\ndiff --git a/old.clj b/new.clj\n--- a/old.clj\n+++ b/new.clj\n" line-patch)
                   (:out (cli "--file" "old.clj"))))
            (is (= (str merge-head "\nWARNING: --file typo.clj matches no file in this diff")
                   (str/trim (:out (cli "--file" "typo.clj")))))
            (let [stat (:out (cli "--stat" "--file" "new.clj" "--file" "large"))]
              (is (not (str/includes? stat "matches no file")))
              (is (str/includes? stat "+2  -1  old.clj => new.clj"))
              (is (str/includes? stat "large  WARNING"))
              (is (not (str/includes? stat "@@"))))
            (let [r (json/parse-string (:out (cli "--json")) true)]
              (is (= merge-head (:sha r)))
              (is (= line-patch (get-in r [:files 0 :patch])))
              (is (string? (get-in r [:files 1 :warning]))))
            (is (= 1 (:exit (cli "--since" before "--since-review"))))
            (let [explicit (:out (cli "--since" before))]
              (is (= (str merge-head "\ndiff --git a/one b/one\n--- a/one\n+++ b/one\n" patch) explicit))
              (is (= explicit (:out (cli "--since-review")))))
            (swap! state assoc :merged true)
            (doseq [args [["--since-review"] ["--since" before "--stat"]]]
              (let [out (:out (apply cli args))]
                (is (str/includes? out "WARNING: range contains a merge"))
                (is (str/includes? out (str merge-head "  Fix widget")))
                (is (not (re-find #"Update target|Merge main|Already reviewed" out)))
                (is (str/includes? out (if (= "--stat" (last args)) "+1  -1  one" patch)))))
            (is (= [{:sha merge-head :title "Fix widget"}]
                   (:source-commits (json/parse-string (:out (cli "--since-review" "--json")) true))))
            (swap! state assoc :merged false :cut true :plain true)
            (is (str/includes? (:out (cli "--since" before)) "WARNING"))
            (is (str/includes? (:err (cli "--since-review")) "cannot determine"))
            (swap! state assoc :rebased true)
            (is (str/includes? (:err (cli "--since" before)) "no longer in the branch"))
            (swap! state assoc :race true)
            (is (str/includes? (:err (cli)) "changed"))
            (is (every? #(= :get (:method %)) @(:requests srv)))))))))

(deftest inline-comments
  (doseq [[adapter ref handler] [[:gitlab "group/project!12" gitlab-inline-server]
                                 [:github "owner/repo/pull/12" github-inline-server]]
          head [merge-head sha256-head]]
    (testing (str (name adapter) " " (count head) " digits")
      (tu/with-isolated-config
        (let [state (atom {:pending [] :published [] :head head})]
          (tu/with-fake-server [srv (partial handler state)]
            (let [gitlab? (= :gitlab adapter)
                  cfg {:adapter adapter :base-url (if gitlab? (:url srv) (str (:url srv) "/api/v3"))}
                  root (tu/make-ws {:config {:git-host cfg}})
                  cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                  batch (str (fs/path root "review.json"))
                  pin ["--file" "new.clj" "--line" "21" "--text" "Check context"]
                  review ["--comment" "--text" "Review summary" "--comments-file" batch]]
              (spit batch (json/generate-string [{:file "old.clj" :old-line 10 :text "Keep the old case"}
                                                 {:file "new.clj" :line 51 :text "Check the added line"}]))
              (let [note-draft (apply cli "draft" "note" ref pin)
                    review-draft (apply cli "draft" "review" ref review)]
                (is (str/includes? (:out note-draft) "new.clj:new 21, old 11\n  | context\nCheck context"))
                (doseq [draft [note-draft review-draft]]
                  (is (= 0 (:exit draft)))
                  (is (str/ends-with? (:out draft) (str "\nTo post, use --sha " head)))))
              (testing "general comments need no SHA"
                (doseq [draft [(cli "draft" "note" ref "--text" "Note")
                               (cli "draft" "review" ref "--comment" "--text" "Summary")]]
                  (is (= 0 (:exit draft)))
                  (is (not (str/includes? (:out draft) "--sha")))))
              (testing "a write requires the head from its draft"
                (doseq [[op args] [["note" pin] ["review" review]]]
                  (let [missing (apply cli op ref "--approved" "post it" args)]
                    (is (= 1 (:exit missing)))
                    (is (str/includes? (:err missing) (str "head shown by mr draft " op)))))
                (swap! state assoc :head "new-head")
                (doseq [[op args] [["note" pin] ["review" review]]]
                  (let [stale (apply cli op ref "--approved" "post it" "--sha" head args)]
                    (is (= 3 (:exit stale)))
                    (is (str/includes? (:err stale) "the merge request head changed"))))
                (swap! state assoc :head head))
              (let [bad (cli "note" ref "--approved" "post it" "--sha" head
                             "--file" "new.clj" "--line" "24" "--text" "Gap")
                    context (cli "draft" "note" ref "--file" "old.clj" "--old-line" "11" "--text" "Context")]
                (is (= 1 (:exit bad)))
                (is (str/includes? (:err bad) "outside the available diff"))
                (is (= 1 (:exit context)))
                (is (str/includes? (:err context) "context line; use --line 21 with --file new.clj")))
              (is (not-any? #(= :post (:method %)) @(:requests srv)))
              (is (= 1 (:exit (apply cli "note" ref "--sha" head pin))))
              (is (= 1 (:exit (apply cli "review" ref "--sha" head review))))
              (let [result (apply cli "note" ref "--approved" "post it" "--sha" (subs head 0 7) pin)]
                (is (zero? (:exit result)) (:err result))
                (is (str/includes? (:out result) head)))
              (if gitlab?
                (is (= {:base_sha "base" :start_sha "start" :head_sha head :position_type "text"
                        :new_path "new.clj" :old_path "old.clj" :new_line 21 :old_line 11}
                       (get-in @state [:single :notes 0 :position])))
                (is (= {:id 101 :commit_id head :path "new.clj" :line 21 :side "RIGHT" :body "Check context"}
                       (:single @state))))
              (swap! state assoc :misplace? true)
              (is (= 4 (:exit (apply cli "note" ref "--approved" "post it" "--sha" head pin))))
              (swap! state dissoc :misplace?)
              (when gitlab?
                (swap! state assoc :pending [{:id 99}])
                (is (= 1 (:exit (apply cli "review" ref "--approved" "post review" "--sha" head review))))
                (is (= [{:id 99}] (:pending @state)))
                (swap! state assoc :pending [] :fail-stage? true)
                (let [failed (apply cli "review" ref "--approved" "post review" "--sha" head review)]
                  (is (= 1 (:exit failed)))
                  (is (str/includes? (:err failed) "Review was not submitted")))
                (is (some #(and (= :delete (:method %)) (str/ends-with? (:uri %) "/draft_notes/40"))
                          @(:requests srv)))
                (is (empty? (:pending @state)))
                (is (empty? (:published @state)))
                (swap! state dissoc :fail-stage?))
              (let [result (apply cli "review" ref "--approved" "post review" "--sha" (subs head 0 10) review)]
                (is (zero? (:exit result)) (:err result))
                (is (str/includes? (:out result) head)))
              (if gitlab?
                (do
                  (is (= 1 (count (filter #(str/ends-with? (:uri %) "/bulk_publish") @(:requests srv)))))
                  (is (= [head head]
                         (mapv #(get-in % [:notes 0 :position :head_sha]) (take 2 (:published @state)))))
                  (is (= [{:old_path "old.clj" :new_path "new.clj" :old_line 10}
                          {:old_path "old.clj" :new_path "new.clj" :new_line 51}]
                         (mapv #(select-keys (get-in % [:notes 0 :position]) [:old_path :new_path :old_line :new_line])
                               (take 2 (:published @state))))))
                (is (= {:event "COMMENT" :commit_id head :body "Review summary"
                        :comments [{:path "new.clj" :line 10 :side "LEFT" :body "Keep the old case"}
                                   {:path "new.clj" :line 51 :side "RIGHT" :body "Check the added line"}]}
                       (:review @state))))
              (when-not gitlab?
                (doseq [[what tamper] {"missing" (comp vec butlast)
                                       "extra" #(conj % (first %))
                                       "on another line" #(assoc-in % [1 :line] 52)
                                       "on the other side" #(assoc-in % [1 :side] "LEFT")}]
                  (testing (str "the read-back fails when a review comment is " what)
                    (swap! state assoc :tamper tamper)
                    (is (= 4 (:exit (apply cli "review" ref "--approved" "post review"
                                           "--sha" head review))))))))))))))

(deftest gitlab-inline-review-with-paged-drafts-and-no-request-changes
  (tu/with-isolated-config
    (let [state (atom {:pending [] :published []})]
      (tu/with-fake-server [srv (partial gitlab-inline-server state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
              batch (str (fs/path root "review.json"))
              comments (mapv #(hash-map :file "new.clj" :line 51 :text (str "Comment " %)) (range 20))
              args ["group/project!12" "--request-changes" "--text" "Review summary" "--comments-file" batch]]
          (spit batch (json/generate-string comments))
          (let [draft (apply cli "draft" "review" args)]
            (is (= 0 (:exit draft)))
            (is (str/includes? (:out draft) "request changes unavailable; submit a comment review")))
          (let [review (apply cli "review" "--approved" "post review" "--sha" merge-head args)]
            (is (= 0 (:exit review)))
            (is (str/includes? (:out review) "20 line comments (request changes unavailable)")))
          (is (some #(and (str/ends-with? (:uri %) "/draft_notes")
                          (re-find #"(?:^|&)page=2(?:&|$)" (or (:query %) "")))
                    @(:requests srv)))
          (is (not-any? #(str/includes? (get-in % [:json :query] "") "mergeRequestRequestChanges")
                        @(:requests srv)))
          (is (= (conj (mapv :text comments) "Review summary")
                 (mapv #(get-in % [:notes 0 :body]) (:published @state)))))))))

(deftest approval-handoff
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:user {:by "alice"}}})
          args ["--root" root "mr" "approve" "group/project!12"
                "--unapprove" "--keep-threads"]
          result (tu/result (apply tu/spawn (assoc (tu/env) "TASKDOCK_BY" "") args))]
      (is (= 1 (:exit result)))
      (is (= (str "taskdock: Ask the user to run this themselves: "
                  "taskdock mr approve 'group/project!12' --by alice"
                  " --unapprove --keep-threads")
             (:err result))))
    (let [root (tu/make-ws {:config {:user {}}})
          result (run-cli "--root" root "--by" "agent" "mr" "approve" "group/project!12")]
      (is (= 1 (:exit result)))
      (is (= "taskdock: :user :by is not set in config.edn. Ask the user to set it before approving."
             (:err result))))))

(defn- gitlab
  "GitLab detail, approvals, reviewers and two pages of discussions."
  [{:keys [uri query]}]
  (let [[_ suffix] (re-matches #"/api/v4/projects/group%2Fproject/merge_requests/12(.*)" uri)
        note {:id 90 :author {:username "alice"} :body "Update this line" :created_at date}
        event {:system true :author {:username "bob"} :created_at date}]
    (case suffix
      "" [200 {:references {:full "group/project!12"} :state "opened" :draft true
               :title "Update export" :description "Export details" :web_url "https://example.com/mr/12"
               :source_branch "export" :target_branch "main" :author {:username "alice"}
               :sha merge-head :head_pipeline {:status "running" :sha merge-head} :detailed_merge_status "conflict"
               :assignee {:username "alice"}
               :reviewers [{:id 2 :username "bob"} {:id 3 :username "carol"}
                           {:id 4 :username "dana"} {:id 5 :username "erin"}]}]
      "/approvals" [200 {:approved_by [{:user {:id 2}}] :approvals_required 2}]
      "/reviewers" (if (re-find #"(?:^|&)page=2(?:&|$)" query)
                     [200 [{:user {:id 4} :state "reviewed"}]]
                     [200 [{:user {:id 2} :state "approved"}
                           {:user {:id 3} :state "requested_changes"}]
                      {"X-Next-Page" "2"}])
      "/discussions" (if (re-find #"(?:^|&)page=2(?:&|$)" query)
                       [200 [{:id "event" :notes [(assoc event :id 92 :body "requested review from @alice")]}
                             {:id "note" :notes [note]}]]
                       [200 [{:id "open" :notes [(assoc note :system false :resolvable true :resolved false
                                                        :position {:old_path "old.clj" :old_line 3
                                                                   :new_path "new.clj"})
                                                 (assoc event :id 91 :body "changed this line in version 2 of the diff")]}
                             {:id "resolved" :notes [(assoc note :resolvable true :resolved true)]}]
                        {"X-Next-Page" "2"}])
      [404 {}])))

(defn- github
  "GitHub GraphQL detail and cursors for threads and replies, plus REST comments."
  [{:keys [uri json]}]
  (let [{:keys [query variables]} json
        note {:id "PRRC_a" :body "Update this line" :createdAt date :author {:login "alice"}}
        pr #(vector 200 {:data {:repository {:pullRequest %}}})]
    (cond
      (= uri "/api/v3/repos/owner/repo/issues/12/comments")
      [200 [{:id 3 :node_id "IC_a" :user {:login "alice"} :created_at date :body "Thanks"}]]

      (= uri "/api/graphql")
      (cond
        (= (:after variables) "requests")
        (pr {:reviewRequests {:nodes [{:requestedReviewer {:login "frank"}}]}})

        (= (:after variables) "reviews")
        (pr {:latestOpinionatedReviews {:nodes [{:author {:login "carol"} :state "CHANGES_REQUESTED"}]}})

        (str/includes? query "latestOpinionatedReviews")
        (pr {:title "Update export" :state "OPEN" :isDraft false
             :headRefOid merge-head :headRefName "export" :baseRefName "main" :author {:login "alice"}
             :statusCheckRollup {:state "SUCCESS"} :mergeable "MERGEABLE"
             :baseRef {:refUpdateRule {:requiredApprovingReviewCount 2}}
             :url "https://example.com/owner/repo/pull/12" :body "Export details"
             :assignees {:nodes [{:login "alice"}]}
             :latestReviews {:nodes [{:author {:login "bob"} :state "COMMENTED"}
                                     {:author {:login "dana"} :state "COMMENTED"}]}
             :latestOpinionatedReviews {:nodes [{:author {:login "bob"} :state "APPROVED"}]
                                        :pageInfo {:hasNextPage true :endCursor "reviews"}}
             :reviewRequests {:nodes [{:requestedReviewer {:login "carol"}}
                                      {:requestedReviewer {:slug "qa" :organization {:login "owner"}}}]
                              :pageInfo {:hasNextPage true :endCursor "requests"}}})

        (= (:after variables) "reply")
        [200 {:data {:node {:comments {:nodes [(assoc note :id "PRRC_b" :body "Done")]}}}}]

        (= (:after variables) "thread")
        (pr {:reviewThreads {:nodes [{:id "PRRT_b" :isResolved true :comments {:nodes [note]}}]}})

        :else
        (pr {:reviewThreads {:nodes [{:id "PRRT_a" :isResolved false :path "new.clj" :originalLine 3
                                      :comments {:nodes [note]
                                                 :pageInfo {:hasNextPage true :endCursor "reply"}}}]
                             :pageInfo {:hasNextPage true :endCursor "thread"}}}))
      :else [404 {}])))

(defn- as-json
  "Decode successful command output, showing stderr if the command failed."
  [r]
  (is (zero? (:exit r)) (:err r))
  (when (zero? (:exit r)) (json/parse-string (:out r) true)))

(deftest brief-many-pull-requests
  (tu/with-isolated-config
    (let [active (atom 0)
          peak (atom 0)
          overlap (promise)]
      (tu/with-fake-server
        [srv (fn [{:keys [uri json]}]
               (case uri
                 "/api/v3/user" [200 {:login "bob"}]
                 "/api/graphql"
                 (let [n (get-in json [:variables :number])
                       running (swap! active inc)]
                   (swap! peak max running)
                   ;; Hold the first request until another arrives, with a bound for a serial regression.
                   (if (> running 1) (deliver overlap true) (deref overlap 2000 nil))
                   (swap! active dec)
                   [200 {:data {:repository
                                {:pullRequest {:title (str "Change\n" n) :baseRefName "main"
                                               :state (if (odd? n) "MERGED" "OPEN")
                                               :statusCheckRollup {:state "SUCCESS"} :mergeable "MERGEABLE"
                                               :latestOpinionatedReviews
                                               {:nodes [{:author {:login "alice"} :state "CHANGES_REQUESTED"}
                                                        {:author {:login "bob"} :state "APPROVED"}]}}}}}])
                 [404 {}]))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :github :token-env "PATH"
                                                    :base-url (str (:url srv) "/api/v3")}}})
              nums (range 1 31)
              ref #(str "owner/repo/pull/" %)
              r (apply run-cli "--root" root "mr" "show" "--brief" (map ref nums))
              expected (for [n nums]
                         (str (ref n) "  " (if (odd? n) "merged" "opened")
                              "  main  success  mergeable  approved  Change " n))]
          (is (= 0 (:exit r)) (:err r))
          (is (= (concat expected ["15 not merged"]) (str/split-lines (:out r))))
          (is (<= 2 @peak http/pool-size))
          (is (= {"/api/v3/user" 1 "/api/graphql" 30}
                 (frequencies (map :uri @(:requests srv))))))))))

(deftest brief-mixed-results
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri] :as req}]
             (case uri
               "/api/v4/user" [200 {:id 3 :username "carol"}]
               "/api/v4/projects/group%2Fproject/merge_requests/13" [500 {:message "Read\nfailed"}]
               "/api/v4/projects/group%2Fproject/merge_requests/14" [200 {:iid 14 :state "merged" :title "Done"}]
               "/api/v4/projects/group%2Fproject/merge_requests/14/approvals" [200 {:user_has_approved true}]
               "/api/v4/projects/group%2Fproject/merge_requests/15" [200 {:iid 15 :state "closed" :title "Closed"}]
               (gitlab req)))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                  :project-aliases {"project" "group/project"}}}})
            cli #(apply run-cli "--root" root "mr" "show" %&)]
        (doseq [args [["project!12" "project!14"] ["--brief"] ["--brief" "-"] ["--brief" "-" "-"]
                      ["--brief" "-q" "project!12"]]]
          (is (= 1 (:exit (with-in-str "  \n" (apply cli args))))))
        (is (empty? @(:requests srv)))
        (let [r (with-in-str "project!99,project!13\r\n\n bad  project!14\n"
                  (cli "--brief" "project!12" "-" "project!15"))
              lines (str/split-lines (:out r))]
          (is (= 1 (:exit r)))
          (is (= 7 (count lines)))
          (is (= "group/project!12  draft  main  running  conflicts  requested-changes  Update export" (first lines)))
          (is (str/starts-with? (nth lines 1) "project!99  error  merge request not found"))
          (is (re-find #"project!13  error  .*HTTP 500.*Read failed" (nth lines 2)))
          (is (str/starts-with? (nth lines 3) "bad  error  not a GitLab"))
          (is (= ["group/project!14  merged  -  -  -  approved  Done"
                  "group/project!15  closed  -  -  -  -  Closed"
                  "2 not merged, 3 failed"] (drop 4 lines))))
        (let [r (cli "--brief" "--json" "project!14,project!99" "project!14")
              row {:ref "group/project!14" :state "merged" :title "Done" :review-state "approved"
                   :checks nil :target nil :mergeability nil}]
          (is (= 1 (:exit r)))
          (is (= {:rows [row {:ref "project!99" :error "merge request not found: project!99"} row]
                  :not-merged 0 :failed 1}
                 (json/parse-string (:out r) true))))
        (is (every? #(= :get (:method %)) @(:requests srv)))))))

(deftest gitlab-mr-reads
  (tu/with-isolated-config
    (tu/with-fake-server [srv gitlab]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                  :project-aliases {"project" "group/project"}}}})
            cli #(apply run-cli "--root" root "mr" %&)
            detail (as-json (cli "show" "project!12" "--json"))
            text (:out (cli "show" "project!12"))
            all (as-json (cli "threads" "group/project!12" "--json"))
            open (cli "threads" "project!12" "--unresolved")]
        (is (= merge-head (:sha detail)))
        (is (str/includes? text (str "\nHead: " merge-head "\n")))
        (is (= ["draft" "export" "main" "alice" "running" "conflicts"]
               ((juxt :state :source :target :author :checks :mergeability) detail)))
        (is (= {:given 1 :required 2} (:approvals detail)))
        (is (= ["alice"] (:assignees detail)))
        (is (= [{:username "bob" :state "approved"}
                {:username "carol" :state "requested-changes"}
                {:username "dana" :state "reviewed"}
                {:username "erin" :state "unknown"}]
               (:reviewers detail)))
        (is (str/includes? text "Assignees: alice\nReviewers: bob (approved), carol (requested-changes), dana (reviewed), erin (unknown)"))
        (is (str/ends-with? text "\n\nExport details"))
        (is (= ["open" "resolved" "event" "note"] (mapv :id all)))
        (is (= ["old.clj" 3] ((juxt :file :line) (first all))))
        (is (= [false true false true false] (mapv :system (mapcat :notes all))))
        (is (= [(first all)] (as-json (cli "threads" "project!12" "--unresolved" "--json"))))
        (is (= (str "open  unresolved  old.clj:3\nalice  " date "\nUpdate this line") (:out open)))
        (let [plain (:out (cli "threads" "project!12"))
              events (:out (cli "threads" "project!12" "--include-system"))]
          (is (= (str (:out open) "\n\nresolved  resolved\nalice  " date "\nUpdate this line"
                      "\n\nnote  note\nalice  " date "\nUpdate this line") plain))
          (is (str/includes? events (str "event  note\nbob  " date "  [system]\nrequested review from @alice")))
          (is (= (str (:out open) "\nbob  " date "  [system]\nchanged this line in version 2 of the diff")
                 (:out (cli "threads" "project!12" "--unresolved" "--include-system")))))
        (let [before (count @(:requests srv))]
          (is (= 1 (:exit (cli "show" "project!12" "-q"))))
          (is (= before (count @(:requests srv)))))
        (is (= 1 (:exit (cli "threads" "group/project!99"))))
        (is (every? #(= :get (:method %)) @(:requests srv)))))))

(deftest github-pr-reads
  (tu/with-isolated-config
    (tu/with-fake-server [srv github]
      (let [root (tu/make-ws {:config {:git-host {:adapter :github
                                                  :base-url (str (:url srv) "/api/v3")
                                                  :token-env "PATH"}}})
            cli #(apply run-cli "--root" root "pr" %&)
            detail (as-json (cli "show" "owner/repo/pull/12" "--json"))
            text (:out (cli "show" "owner/repo/pull/12"))
            all (as-json (cli "threads" "owner/repo#12" "--json"))
            open (as-json (cli "threads" "owner/repo#12" "--json" "--unresolved"))]
        (is (= merge-head (:sha detail)))
        (is (str/includes? text (str "\nHead: " merge-head "\n")))
        (is (= ["opened" "export" "main" "alice" "success" "mergeable"]
               ((juxt :state :source :target :author :checks :mergeability) detail)))
        (is (= {:given 1 :required 2} (:approvals detail)))
        (is (= ["alice"] (:assignees detail)))
        (is (= [{:username "bob" :state "approved"}
                {:username "carol" :state "unreviewed"}
                {:username "dana" :state "reviewed"}
                {:username "frank" :state "unreviewed"}
                {:username "owner/qa" :state "unreviewed"}]
               (:reviewers detail)))
        (is (str/includes? text "Assignees: alice\nReviewers: bob (approved), carol (unreviewed), dana (reviewed), frank (unreviewed), owner/qa (unreviewed)"))
        (is (= ["PRRT_a" "PRRT_b" "IC_a"] (mapv :id all)))
        (is (= ["PRRT_a"] (mapv :id open)))
        (is (= ["Update this line" "Done"] (mapv :text (:notes (first open)))))
        (is (= 3 (:line (first open))))))))

(deftest github-pr-show-without-people
  (tu/with-isolated-config
    (doseq [[scenario response]
            [["team data forbidden"
              [200 {:data {:repository {:pullRequest {:reviewRequests nil}}}
                    :errors [{:type "FORBIDDEN"
                              :path ["repository" "pullRequest" "reviewRequests"]}]}]]
             ["older GraphQL schema"
              [200 {:errors [{:message "No such type Mannequin"}]}]]]]
      (testing scenario
        (tu/with-fake-server [srv (fn [request]
                                    (if (str/includes? (get-in request [:json :query] "") "reviewRequests")
                                      response
                                      (github request)))]
          (let [root (tu/make-ws {:config {:git-host {:adapter :github
                                                      :base-url (str (:url srv) "/api/v3")
                                                      :token-env "PATH"}}})
                args ["--root" root "mr" "show" "owner/repo/pull/12"]
                detail (as-json (apply run-cli (conj args "--json")))
                text (apply run-cli args)]
            (is (= "Update export" (:title detail)))
            (is (= "success" (:checks detail)))
            (is (= {:given 1 :required 2} (:approvals detail)))
            (is (= {:assignees nil :reviewers nil} (select-keys detail [:assignees :reviewers])))
            (is (zero? (:exit text)) (:err text))
            (is (str/includes? (:out text) "Assignees: unknown\nReviewers: unknown"))))))))

(deftest alias-dispatch
  (is (= (run-cli "mr" "threads" "-h") (run-cli "pr" "threads" "-h")))
  (is (= (run-cli "mr" "-h") (run-cli "pr" "-h")))
  (is (= (run-cli "mr" "unknown") (run-cli "pr" "unknown")))
  (is (= (run-cli "mrs" "-h") (run-cli "prs" "-h")))
  (is (= (run-cli "mr" "draft" "reply" "-h") (run-cli "pr" "draft" "reply" "-h"))))

(defn- gitlab-writes
  "Model the GitLab note and discussion endpoints, including their read-back state."
  [state {:keys [uri method query json]}]
  (let [[_ suffix] (re-matches #"/api/v4/projects/group%2Fproject/merge_requests/12(.*)" uri)]
    (case [method suffix]
      [:get ""] [200 {:references {:full "group/project!12"} :state "opened"
                      :author {:id 2 :username "bob"}
                      :sha (get @state :head merge-head)
                      :reviewers (get @state :reviewers [gitlab-viewer])
                      :title "Update export" :web_url "https://example.com/group/project/-/merge_requests/12"}]
      [:post "/notes"] (let [note {:id 55 :body (str/trimr (:body json))}]
                         (swap! state assoc :note note)
                         [201 note])
      [:get "/notes/55"] [200 (cond-> (:note @state)
                                (:mismatch? @state) (update :body str/triml))]
      [:post "/discussions"]
      (let [discussion {:id "general" :individual_note false
                        :notes [{:id 57 :body (str/trimr (:body json))
                                 :resolvable (not (:nonresolvable? @state)) :resolved false}]}]
        (if (contains? json :position)
          [400 {}]
          (do (swap! state assoc :general discussion)
              [201 discussion])))
      [:get "/discussions/general"] [200 (:general @state)]
      [:put "/discussions/general"]
      (if (= "true" (get (tu/query-params query) "resolved"))
        [200 (:general (swap! state assoc-in [:general :notes 0 :resolved] true))]
        [400 {}])
      [:post "/discussions/thread%2F1/notes"] (let [reply {:id 56 :body (str/trimr (:body json))}]
                                                (swap! state assoc :reply reply)
                                                [201 reply])
      [:post "/discussions/plain/notes"]
      (let [reply {:id 58 :body (str/trimr (:body json)) :resolvable true :resolved false}]
        (swap! state assoc :plain-reply reply)
        [201 reply])
      [:put "/discussions/thread%2F1"] (let [resolved (get (tu/query-params query) "resolved")]
                                         (if (#{"true" "false"} resolved)
                                           (do (swap! state assoc :resolved (= resolved "true"))
                                               [200 {:id "thread/1"}])
                                           [400 {}]))
      [:get "/discussions"]
      [200 (cond-> [{:id "thread/1" :individual_note false
                     :notes (cond-> [{:id 1 :body "Update this line" :resolvable true
                                      :resolved (:resolved @state)}
                                     {:id 4 :system true :body "changed this line"}]
                              (:reply @state) (conj (:reply @state)))}
                    (if-let [reply (:plain-reply @state)]
                      {:id "plain" :individual_note false
                       :notes [{:id 2 :body "Thanks" :resolvable true :resolved false} reply]}
                      {:id "plain" :individual_note true :notes [{:id 2 :body "Thanks"}]})
                    {:id "event" :individual_note true :notes [{:id 3 :system true :body "changed title"}]}]
             (:general @state) (conj (:general @state)))]
      [404 {}])))

(defn- github-writes
  "Model the GitHub comment endpoints and GraphQL mutations and read-back queries."
  [state {:keys [uri method json]}]
  (let [{:keys [query variables]} json
        {:keys [pullRequestReviewThreadId threadId body]} (:input variables)]
    (case [method uri]
      [:get "/api/v3/repos/owner/repo/pulls/12"]
      [200 {:base {:repo {:full_name "owner/repo"}} :state "open" :number 12
            :head {:sha (get @state :head merge-head)} :user {:id 2 :login "bob"}
            :title "Update export" :html_url "https://example.com/owner/repo/pull/12"}]
      [:post "/api/v3/repos/owner/repo/issues/12/comments"]
      (do (swap! state assoc :note {:id 55 :body (:body json)}) [201 (:note @state)])
      [:get "/api/v3/repos/owner/repo/issues/comments/55"]
      [200 (cond-> (:note @state) (:mismatch? @state) (assoc :body "Different text"))]
      [:get "/api/v3/repos/owner/repo/issues/12/comments"]
      [200 [{:id 4 :node_id "plain" :body "Thanks"}]]
      [:post "/api/graphql"]
      (cond
        (and (str/includes? query "AddPullRequestReviewThreadReplyInput!") (= "PRRT_a" pullRequestReviewThreadId))
        (do (swap! state assoc :reply {:id "PRRC_a" :body body})
            [200 {:data {:addPullRequestReviewThreadReply {:comment {:id "PRRC_a"}}}}])
        (and (str/includes? query "ResolveReviewThreadInput!") (= "PRRT_a" threadId))
        (do (swap! state assoc :resolved true)
            [200 {:data {:resolveReviewThread {:thread {:id "PRRT_a"}}}}])
        (and (str/includes? query "UnresolveReviewThreadInput!") (= "PRRT_a" threadId))
        (do (swap! state assoc :resolved false)
            [200 {:data {:unresolveReviewThread {:thread {:id "PRRT_a"}}}}])
        (str/includes? query "query(")
        [200 {:data {:repository {:pullRequest {:reviewThreads
                                                {:nodes [{:id "PRRT_a" :isResolved (:resolved @state)
                                                          :comments {:nodes (if-let [reply (:reply @state)]
                                                                              [reply] [])}}]}}}}}]
        :else [200 {:errors [{:message "Mutation failed"}]}])
      [404 {}])))

(defn- remote-write?
  "Recognize writes without counting GitHub's read-only GraphQL POSTs."
  [{:keys [uri method json]}]
  (or (#{:put :patch :delete} method)
      (and (= method :post) (or (not= uri "/api/graphql")
                                (str/starts-with? (:query json) "mutation")))))

(deftest mr-close-and-reopen
  (doseq [[adapter handler ref path method opened]
          [[:gitlab gitlab-writes "group/project!12" "/api/v4/projects/group%2Fproject/merge_requests/12" :put "opened"]
           [:github github-writes "owner/repo#12" "/api/v3/repos/owner/repo/pulls/12" :patch "open"]]
          delayed? [false true]]
    (tu/with-isolated-config
      (let [state (atom {:state opened :reject true})
            change (fn [close?] (if (= adapter :gitlab)
                                  {:state_event (if close? "close" "reopen")}
                                  {:state (if close? "closed" "open")}))
            serve (fn [req]
                    (cond
                      (not= path (:uri req)) (handler state req)
                      (= :get (:method req))
                      [200 (merge (second (handler state req)) (select-keys @state [:state :merged_at]))]
                      (:reject @state) [422 {}]
                      :else (do (when-not (:ignore @state)
                                  (swap! state assoc :state (if (= (change true) (:json req)) "closed" opened)))
                                [200 {}])))]
        (tu/with-fake-server [srv serve]
          (let [cfg (case adapter
                      :gitlab {:base-url (:url srv)}
                      :github {:base-url (str (:url srv) "/api/v3") :token-env "PATH"})
                root (tu/make-ws {:config {:git-host (assoc cfg :adapter adapter)
                                           :gates {:grantable [:mr-close :mr-comment]}}})
                cli #(apply run-cli "--root" root "--by" "alice" %&)
                item (tu/add! root (str "Replace " (if (= adapter :github)
                                                     "https://example.com/owner/repo/pull/12" ref)))
                writes #(filter remote-write? @(:requests srv))
                text "Superseded by the new export"
                draft (as-json (cli "mr" "draft" "close" ref "--text" text "--json"))
                hash (:draft-hash draft)
                close #(cli "mr" "close" ref "--text" text "--approved" "yes" "--draft-hash" hash)]
            (is (= ["mr-close" "mr-comment"] (mapv :gate (:gates draft))))
            (is (zero? (:exit (cli "claim" item))))
            (is (zero? (:exit (cli "grant" item "mr-close" "--note" "close granted"))))
            (is (str/includes? (:err (cli "mr" "close" ref "--text" text "--item" item)) "mr-comment"))
            (is (= 1 (:exit (cli "mr" "close" ref "--text" text "--approved" "yes"))))
            (is (= 3 (:exit (cli "mr" "close" ref "--text" "changed" "--approved" "yes" "--draft-hash" hash))))
            (is (empty? (writes)))
            (is (str/includes? (:err (close)) "comment 55 posted, but close failed"))
            ;; An edited comment cannot be silently reused or replaced on retry.
            (swap! state assoc-in [:note :body] "Edited")
            (is (= 4 (:exit (close))))
            (is (= 2 (count (writes))))
            (swap! state assoc-in [:note :body] text)
            (swap! state assoc :reject false :ignore true)
            (is (= 4 (:exit (close))))
            ;; The change becomes visible after the failed read-back.
            (swap! state assoc :ignore false :state (if delayed? "closed" opened))
            (when delayed?
              (let [audit (writes/read-audit-since {:root root})]
                ;; An independent close proves nothing about an uncertain POST.
                (with-redefs [writes/read-audit-since
                              (constantly [{:change {:op "note" :transition-hash hash :unconfirmed true}}])]
                  (is (str/includes? (:err (close)) "comment outcome unknown")))
                (swap! state assoc-in [:note :body] "Edited")
                (is (= 4 (:exit (close))))
                (is (= audit (writes/read-audit-since {:root root})))
                (swap! state assoc-in [:note :body] text)))
            (is (zero? (:exit (close))))
            (is (str/includes? (:out (cli "mr" "close" ref "--text" text)) "already closed"))
            (is (= (if delayed? [:post method method] [:post method method method]) (mapv :method (writes))))
            (is (every? #(= (change true) (:json %)) (rest (writes))))
            (is (= ["mr-close"] (mapv :gate (:gates (as-json (cli "mr" "draft" "reopen" ref "--json"))))))
            (is (zero? (:exit (cli "mr" "reopen" ref "--item" item))))
            (is (= (change false) (:json (last (writes)))))
            (is (= opened (:state @state)))
            ;; A completed close does not suppress the same comment in a new cycle.
            (is (zero? (:exit (close))))
            (is (= 2 (count (filter #(= :post (:method %)) (writes)))))
            (is (zero? (:exit (cli "grant" item "mr-comment" "--note" "comment granted"))))
            (let [file (fs/path root "comment.txt")]
              (spit (str file) "Restoring export")
              (is (zero? (:exit (cli "mr" "reopen" ref "--item" item "--text-file" (str file)))))
              (is (= "Restoring export" (get-in @state [:note :body]))))
            (swap! state assoc :state (if (= adapter :gitlab) "merged" "closed") :merged_at date)
            (doseq [verb ["close" "reopen"]]
              (is (str/includes? (:err (cli "mr" "draft" verb ref)) "merged"))
              (is (str/includes? (:err (cli "mr" verb ref "--text" text "--approved" "yes" "--draft-hash" hash)) "merged")))
            (is (= (if delayed? 8 9) (count (writes))))
            (is (= ["mr-comment" "mr-close" (when-not delayed? "mr-close") "mr-close"
                    "mr-comment" "mr-close" "mr-comment" "mr-close"]
                   (mapv :gate (writes/read-audit-since {:root root}))))))))))

(defn- merge-server
  "Serve live readiness and accept a merge only when its SHA still matches the head."
  [adapter state {:keys [uri method json]}]
  (let [{:keys [closed draft checks approvals conflicts unknown-head head moved merged
                branch-moved unverified pipeline-sha pipeline-ref pipeline-parents
                mergeable merge-status required review-decision ce check-data commit-statuses
                check-suites private-fork target]} @state
        sha (when-not unknown-head (or head merge-head))
        gitlab-path "/api/v4/projects/group%2Fproject/merge_requests/12"
        github-path "/api/v3/repos/owner/repo/pulls/12"]
    (cond
      (and (= method :put) (#{(str gitlab-path "/merge") (str github-path "/merge")} uri))
      (if (or moved (not= sha (:sha json)))
        [409 {}]
        (do (swap! state assoc :merged true)
            [200 {:merged true :state "merged"}]))

      (= uri gitlab-path)
      [200 (cond-> {:title "Merge export" :web_url "https://example.com/group/project/-/merge_requests/12"
                    :state (cond (and merged (not unverified)) "merged" closed "closed" :else "opened")
                    :target_branch (or target "main")
                    :draft draft :sha sha :has_conflicts conflicts
                    :detailed_merge_status (or merge-status (if approvals "mergeable" "not_approved"))}
             private-fork (assoc :source_project_id 99 :target_project_id 12)
             (not= :missing check-data)
             (assoc :head_pipeline (when-not (= :none check-data)
                                     {:id 90 :status checks :sha (or pipeline-sha sha) :ref pipeline-ref})))]

      (= uri (str gitlab-path "/approvals"))
      [200 (case ce
             ;; GitLab CE gives no rule counts: only the approved flag and the approvers.
             :flag {:approved true :approved_by [{}]}
             :status {:approved false :approved_by []}
             {:approvals_required 1 :approved_by [{}] :approvals_left (if approvals 0 1)})]

      (= uri "/api/v4/projects/group%2Fproject")
      [200 {:merge_method "merge" :squash_option "default_off"
            :remove_source_branch_after_merge false}]

      (= uri "/api/v4/projects/group%2Fproject/repository/commits/merge-result")
      (if (= :hidden pipeline-parents) [404 {}] [200 {:parent_ids pipeline-parents}])

      (= uri (str "/api/v4/projects/group%2Fproject/repository/commits/" sha "/statuses"))
      [200 (or commit-statuses [])]

      (= uri (str "/api/v4/projects/99/repository/commits/" sha "/statuses"))
      [404 {}]

      (= uri (str "/api/v3/repos/owner/repo/commits/" sha "/check-suites"))
      [200 (if (= :missing check-suites) {} {:check_suites (or check-suites [])})]

      (= uri github-path)
      [200 {:state "closed" :merged_at (when (and merged (not unverified)) date)}]

      (and (= uri "/api/graphql") (str/starts-with? (:query json) "mutation"))
      (if branch-moved
        [200 {:errors [{:message "head changed"}]}]
        [200 {:data {:updateRefs {:clientMutationId nil}}}])

      (and (= :github adapter) (= uri "/api/graphql"))
      [200 {:data {:repository
                   {:pullRequest (cond-> {:title "Merge export" :url "https://example.com/owner/repo/pull/12"
                                          :state (if closed "CLOSED" "OPEN") :isDraft draft
                                          :headRefOid sha :headRefName "topic/export"
                                          :baseRefName (or target "main")
                                          :isCrossRepository true :headRepository {:id "fork-repo"}
                                          :reviewDecision (cond (= :none review-decision) nil
                                                                approvals "APPROVED"
                                                                :else "REVIEW_REQUIRED")
                                          :baseRef (when required
                                                     {:refUpdateRule {:requiredApprovingReviewCount required}})
                                          :latestOpinionatedReviews {:nodes [{:state "APPROVED"}]}
                                          :mergeable (if conflicts "CONFLICTING" (or mergeable "MERGEABLE"))
                                          :mergeStateStatus (if conflicts "DIRTY" (or merge-status "CLEAN"))}
                                   (not= :missing check-data)
                                   (assoc :statusCheckRollup (when-not (= :none check-data)
                                                               {:state (some-> checks str/upper-case)})))}}}]

      :else [404 {}])))

(deftest gitlab-mergeability-timeout
  ;; Simulate a slow retry without relying on the speed of a local HTTP server.
  (let [host (gitlab/adapter {:base-url "https://example.com"})
        timeouts (atom [])
        response (fn [body] {:status 200 :headers {"content-type" "application/json"}
                             :body (json/generate-string body)})]
    (binding [gitlab/*sleep!* identity]
      (with-redefs [client/request
                    (fn [{:keys [uri timeout]}]
                      (cond
                        (str/ends-with? uri "/approvals") (response {})
                        (= 1 (count (swap! timeouts conj timeout)))
                        (response {:state "opened" :iid 12 :merge_status "unchecked"})
                        :else (throw (java.net.http.HttpTimeoutException. "timed out"))))]
        (let [result ((:mr-show host) "group/project!12")]
          (is (= 2 (count @timeouts)))
          (is (< 0 (last @timeouts) 3001))
          (is (= "unchecked" (:mergeability result)))
          (is (= "Run the command again shortly." (:mergeability-hint result))))))))

(deftest gitlab-mergeability
  (tu/with-isolated-config
    (let [ready {:checks "success" :approvals true}
          state (atom ready)
          rounds (atom [])
          path "/api/v4/projects/group%2Fproject/merge_requests/12"
          handler (fn [request]
                    (when (= path (:uri request))
                      (when-let [changes (first @rounds)]
                        (swap! state merge changes)
                        (swap! rounds next)))
                    (merge-server :gitlab state request))]
      (tu/with-fake-server [srv handler]
        (let [cfg {:adapter :gitlab :base-url (:url srv)}
              root (tu/make-ws {:config {:git-host cfg}})
              ref "group/project!12"
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
              apply! #(cli "merge" ref "--sha" merge-head "--approved" "merge the reviewed head")
              start! (fn [& responses]
                       (reset! state ready)
                       (reset! rounds responses)
                       (reset! (:requests srv) []))
              reads #(count (filter (fn [r] (= path (:uri r))) @(:requests srv)))
              unchecked {:merge-status "unchecked"}
              checking {:merge-status "checking"}
              mergeable {:merge-status "mergeable"}]
          (binding [gitlab/*sleep!* identity]
            (testing "show uses the latest response and reads approvals only once"
              (start! unchecked checking (assoc mergeable :head "new-head"))
              (let [detail (as-json (cli "show" ref "--json"))]
                (is (= ["mergeable" "new-head"] ((juxt :mergeability :sha) detail)))
                (is (= [path path path (str path "/approvals")] (mapv :uri @(:requests srv))))))
            (testing "stop on a conflict, a closed request or an already known answer"
              (start! checking {:merge-status "conflict"} mergeable)
              (is (str/includes? (:out (cli "show" ref)) "Mergeability: conflicts"))
              (is (= 2 (reads)))
              (doseq [answer [mergeable (assoc unchecked :closed true) (assoc checking :merged true)]]
                (start! answer)
                (is (zero? (:exit (cli "show" ref))))
                (is (= 1 (reads)))))
            (testing "overview lookups and mr wait do not wait for mergeability"
              (start! unchecked)
              (is (= :opened (:state ((:mr-info (gitlab/adapter cfg)) ref))))
              (is (= 1 (reads)))
              (is (zero? (:exit (cli "wait" ref))))
              (is (= 2 (reads))))
            (testing "pending after all retries gives guidance and never writes, even without approval counts"
              (start! (assoc unchecked :ce :status) checking)
              (is (str/includes? (:out (cli "show" ref)) "Mergeability: unknown (checking). Run the command again"))
              (is (= 4 (reads)))
              (doseq [result [(cli "draft" "merge" ref) (apply!)]]
                (is (= 1 (:exit result)))
                (is (str/includes? (:err result) "checking. Run the command again")))
              (is (= 12 (reads)))
              (is (empty? (filter remote-write? @(:requests srv)))))
            (testing "both merge plans retry and enforce the final reviewed head"
              (start! unchecked mergeable)
              (is (str/includes? (:out (cli "draft" "merge" ref)) "Readiness: mergeable"))
              (is (= 2 (reads)))
              (start! checking (assoc mergeable :head "new-head"))
              (is (= 3 (:exit (apply!))))
              (is (empty? (filter remote-write? @(:requests srv))))
              (start! checking mergeable)
              (is (zero? (:exit (apply!))))
              (is (= 1 (count (filter remote-write? @(:requests srv))))))))))))

(deftest gitlab-show-head-checks
  (tu/with-isolated-config
    (let [state (atom {:checks "success" :pipeline-sha "previous-head"})]
      (tu/with-fake-server [srv (partial merge-server :gitlab state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :token-env "PATH" :base-url (:url srv)}}})
              show #(apply run-cli "--root" root "mr" "show" "group/project!12" %&)]
          (is (str/includes? (:out (show)) "Checks: none yet\n"))
          (is (str/includes? (:out (show "--brief")) "  main  none yet  "))
          (swap! state assoc :pipeline-sha "merge-result" :pipeline-ref "refs/merge-requests/12/merge"
                 :pipeline-parents :hidden)
          (is (str/includes? (:out (show)) "Checks: unknown\n"))
          (is (str/includes? (:out (show "--brief")) "  main  unknown  "))
          (doseq [flags [[] ["--json"]]]
            (let [r (apply run-cli "--root" root "mr" "checks" "group/project!12" flags)]
              (is (= 0 (:exit r)))
              (is (= (if (seq flags) "[]" "") (:out r)))
              (is (str/includes? (:err r) "could not verify the pipeline"))))
          (swap! state assoc :pipeline-parents ["target-head" merge-head])
          (is (str/includes? (:out (show)) "Checks: success\n"))
          (is (str/includes? (:out (show "--brief")) "  main  success  ")))))))

(deftest mr-merge-checks-and-writes
  (doseq [[adapter ref host-url] [[:gitlab "group/project!12" ""]
                                  [:github "owner/repo/pull/12" "/api/v3"]]]
    (tu/with-isolated-config
      (let [ready {:checks "success" :approvals true}
            state (atom ready)]
        (tu/with-fake-server [srv (partial merge-server adapter state)]
          (let [root (tu/make-ws {:config {:git-host {:adapter adapter :token-env "PATH"
                                                      :base-url (str (:url srv) host-url)}}})
                cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                apply! #(apply cli "merge" ref "--sha" merge-head
                               "--approved" "merge the reviewed head" %&)
                writes #(filter remote-write? @(:requests srv))
                audit (fs/path root "writes.log")]
            (let [missing (cli "merge" ref "--approved" "merge the reviewed head")]
              (is (= 1 (:exit missing)))
              (is (str/includes? (:err missing) "give --sha")))
            (is (empty? @(:requests srv)))
            (doseq [[condition value reason] [[:closed true "must be open"]
                                              [:draft true "draft"]
                                              [:checks "failed" "checks have not passed"]
                                              [:checks nil "unknown"]
                                              [:approvals false "required approvals"]
                                              [:conflicts true "has conflicts"]
                                              [:unknown-head true "head SHA"]]]
              (reset! state (assoc ready condition value))
              (doseq [result [(cli "draft" "merge" ref) (apply!)]]
                (is (= 1 (:exit result)) (pr-str [adapter condition result]))
                (is (str/includes? (:err result) reason) (:err result))))
            (when (= :github adapter)
              (doseq [field [:mergeable :merge-status]]
                (reset! state (assoc ready field "UNKNOWN"))
                (doseq [result [(cli "draft" "merge" ref) (apply!)]]
                  (is (= 1 (:exit result)))
                  (is (str/includes? (:err result) "UNKNOWN. Retry shortly.")))))
            (when (= :gitlab adapter)
              (reset! state (assoc ready :pipeline-sha "previous-head"))
              (doseq [result [(cli "draft" "merge" ref) (apply!)]]
                (is (str/includes? (:err result) "pipeline does not match")))
              (reset! state (assoc ready :pipeline-sha "merge-result"
                                   :pipeline-ref "refs/merge-requests/12/merge"
                                   :pipeline-parents ["target-head" merge-head]))
              (let [draft (cli "draft" "merge" ref)]
                (is (zero? (:exit draft)) (:err draft))
                (is (str/includes? (:out draft) merge-head))))
            (reset! state ready)
            (let [draft (cli "draft" "merge" ref "--squash" "--delete-source-branch")]
              (is (zero? (:exit draft)) (:err draft))
              (is (str/includes? (:out draft) "squash"))
              (is (str/includes? (:out draft) "\nTarget branch: main\n"))
              (is (str/includes? (:out draft) "Delete source branch: yes"))
              (is (str/includes? (:out draft) merge-head))
              (is (str/includes? (:out draft) "merge: not granted"))
              (is (str/includes? (:out draft)
                                 (if (= :gitlab adapter)
                                   "\nChecks: success\nApprovals: 1 given, 1 required\nReadiness: mergeable\n"
                                   (str "\nChecks: success\nApprovals: 1 given; confirmed by review decision APPROVED"
                                        "\nReadiness: mergeable, merge state CLEAN\n")))
                  (:out draft)))
            (doseq [[adapter* condition expected]
                    [[:github {:required 1} "Approvals: 1 given, 1 required; confirmed by review decision APPROVED\n"]
                     [:github {:review-decision :none :required 0} "Approvals: 1 given, 0 required\n"]
                     [:github {:merge-status "HAS_HOOKS"} "Readiness: mergeable, merge state HAS_HOOKS\n"]
                     [:gitlab {:ce :flag} "Approvals: 1 given; confirmed by approved flag\n"]
                     [:gitlab {:ce :status} "Approvals: 0 given; confirmed by merge status mergeable\n"]]
                    :when (= adapter* adapter)]
              (reset! state (merge ready condition))
              (let [draft (cli "draft" "merge" ref)]
                (is (zero? (:exit draft)) (:err draft))
                (is (str/includes? (:out draft) expected) (:out draft))))
            (reset! state ready)
            (doseq [sha [merge-head (str/upper-case merge-head) (subs merge-head 0 7)]]
              (let [draft (as-json (cli "draft" "merge" ref "--sha" sha "--json"))]
                (is (= merge-head (get-in draft [:changes 0 :sha])))))
            (doseq [sha ["012345" "012345g" (str sha256-head "a")]]
              (let [invalid (cli "merge" ref "--sha" sha "--approved" "merge the reviewed head")]
                (is (= 1 (:exit invalid)))
                (is (str/includes? (:err invalid) "--sha takes 7 to 64 hexadecimal characters"))))
            (doseq [sha ["012345f" (str (subs merge-head 0 39) "f") sha256-head]]
              (let [stale (cli "merge" ref "--sha" sha "--approved" "merge the reviewed head")]
                (is (= 3 (:exit stale)))
                (is (str/includes? (:err stale) "head changed"))))
            (doseq [head [(subs merge-head 0 10) (subs sha256-head 0 41) (subs sha256-head 0 63)
                          (str (subs sha256-head 0 63) "g") (str sha256-head "a")]]
              (reset! state (assoc ready :head head))
              (doseq [result [(cli "draft" "merge" ref)
                              (cli "merge" ref "--sha" (subs head 0 7) "--approved" "merge the reviewed head")]]
                (is (= 1 (:exit result)))
                (is (str/includes? (:err result) "full merge request head SHA"))))
            (reset! state (assoc ready :head (str (subs sha256-head 0 63) "0")))
            (is (= 3 (:exit (cli "merge" ref "--sha" sha256-head "--approved" "merge the reviewed head"))))
            (reset! state (assoc ready :head "new-head"))
            (doseq [result [(cli "draft" "merge" ref "--sha" merge-head) (apply!)]]
              (is (= 3 (:exit result)) (pr-str [adapter result]))
              (is (str/includes? (:err result) "head changed")))
            (reset! state ready)
            (is (str/includes? (:err (cli "merge" ref "--sha" merge-head))
                               "missing or forbidden gates: merge"))
            (is (empty? (writes)))
            (is (not (fs/exists? audit)))
            (reset! state (assoc ready :moved true))
            (is (= 1 (:exit (apply!))))
            (is (= merge-head (get-in (first (writes)) [:json :sha])))
            (is (not (:merged @state)))
            (is (not (fs/exists? audit)))
            (reset! state (assoc ready :unverified true))
            (is (= 4 (:exit (apply!))))
            (is (fs/exists? audit))
            (when (= :github adapter)
              (reset! state (assoc ready :branch-moved true))
              (is (str/includes? (:err (apply! "--delete-source-branch"))
                                 "merged, but source branch deletion failed"))
              (is (:merged @state)))
            (doseq [head [merge-head sha256-head]]
              (reset! state (assoc ready :head head))
              (is (str/includes? (:out (cli "draft" "merge" ref "--sha" head)) head))
              (let [start (count (writes))
                    result (cli "merge" ref "--sha" (subs head 0 (dec (count head))) "--approved" "merge the reviewed head"
                                "--squash" "--delete-source-branch")
                    [merge-request delete-request] (drop start (writes))]
                (is (zero? (:exit result)) (:err result))
                (is (= (str ref " merged\nHead: " head) (:out result)))
                (is (= (if (= :gitlab adapter)
                         {:sha head :squash true :should_remove_source_branch true}
                         {:sha head :merge_method "squash"})
                       (:json merge-request)))
                (when (= :github adapter)
                  (is (= {:repositoryId "fork-repo"
                          :refUpdates [{:name "refs/heads/topic/export" :beforeOid head
                                        :afterOid (str/replace head #"." "0")}]}
                         (get-in delete-request [:json :variables :input]))))
                (is (str/includes? (slurp (str audit)) head))))))))))

(deftest mr-writes-recheck-authorization-before-a-retry
  (tu/with-isolated-config
    (doseq [[adapter ref host-url] [[:gitlab "group/project!12" ""]
                                    [:github "owner/repo/pull/12" "/api/v3"]]
            [op gate args] [["merge" :merge ["--sha" merge-head]]
                            ["note" :mr-comment ["--text" "Ready"]]]
            change [:release :forbid :none]]
      (testing (str (name adapter) " " op " " (name change))
        (let [state (atom {:checks "success" :approvals true})
              on-write (atom nil)]
          (tu/with-fake-server
            [srv (fn [req]
                   (if-let [f (and (remote-write? req) (first (reset-vals! on-write nil)))]
                     (do (f) [429 {} {"Retry-After" "0"}])
                     (if (and (= "note" op) (remote-write? req))
                       [201 {:id 7}]
                       (merge-server adapter state req))))]
            (let [config {:git-host {:adapter adapter :token-env "PATH" :base-url (str (:url srv) host-url)}
                          :gates {:grantable [gate]}}
                  root (tu/make-ws {:config config})
                  id (tu/add! root "Export")
                  cli #(apply run-approved "--root" root "--by" "alice" %&)
                  writes #(count (filter remote-write? @(:requests srv)))]
              (is (zero? (:exit (cli "claim" id))))
              (is (zero? (:exit (cli "link" id "--mr" ref "-q"))))
              (is (zero? (:exit (cli "grant" id (name gate) "--note" "approved"))))
              (reset! on-write
                      (case change
                        :release #(cli "release" id)
                        :forbid #(spit (str (fs/path root "config.edn"))
                                       (pr-str (assoc-in config [:gates :forbidden] [gate])))
                        :none (fn [])))
              (let [r (apply cli "mr" op ref "--item" id args)]
                (if (= :none change)
                  (is (= 2 (writes)) (:err r))
                  (do (is (= 3 (:exit r)) (:err r))
                      (is (= 1 (writes)))
                      (is (not (fs/exists? (fs/path root "writes.log"))))))))))))))

(deftest mr-merge-with-an-unknown-outcome-is-audited
  (tu/with-isolated-config
    (doseq [[adapter ref host-url] [[:gitlab "group/project!12" ""]
                                    [:github "owner/repo/pull/12" "/api/v3"]]
            change [:release :forbid :none]
            ;; A 429 after the 503 says nothing about the first attempt.
            statuses [[503] [503 429]]]
      (testing (str (name adapter) " " (name change) " " statuses)
        (let [state (atom {:checks "success" :approvals true})
              pending (atom statuses)
              end-authorization (atom nil)]
          (tu/with-fake-server
            [srv (fn [req]
                   (let [status (when (remote-write? req) (ffirst (swap-vals! pending (comp vec rest))))]
                     (when (= 503 status)
                       ;; The host merges, but its proxy answers 503.
                       (merge-server adapter state req))
                     (when (and status (empty? @pending)) (@end-authorization))
                     (if status
                       [status {} {"Retry-After" "0"}]
                       (merge-server adapter state req))))]
            (let [config {:git-host {:adapter adapter :token-env "PATH" :base-url (str (:url srv) host-url)}
                          :gates {:grantable [:merge]}}
                  root (tu/make-ws {:config config})
                  id (tu/add! root "Export")
                  cli #(apply run-approved "--root" root "--by" "alice" %&)
                  audit (fs/path root "writes.log")]
              (is (zero? (:exit (cli "claim" id))))
              (is (zero? (:exit (cli "link" id "--mr" ref "-q"))))
              (is (zero? (:exit (cli "grant" id "merge" "--note" "approved"))))
              ;; Cache the open state, so the last check fails if the write leaves it there.
              (is (not (str/includes? (:out (cli "refs" id)) "MERGED")))
              (reset! end-authorization
                      (case change
                        :release #(cli "release" id)
                        :forbid #(spit (str (fs/path root "config.edn"))
                                       (pr-str (assoc-in config [:gates :forbidden] [:merge])))
                        :none (fn [])))
              (let [r (cli "mr" "merge" ref "--item" id "--sha" merge-head)
                    writes (count (filter remote-write? @(:requests srv)))
                    entries (when (fs/exists? audit)
                              (map #(json/parse-string % true) (str/split-lines (slurp (str audit)))))]
                (is (:merged @state))
                (if (= :none change)
                  (do (is (= (inc (count statuses)) writes) (:err r))
                      (is (not-any? (comp :unconfirmed :change) entries)))
                  (do (is (= 4 (:exit r)) (:err r))
                      (is (str/includes? (:err r) "may have taken effect"))
                      (is (= (count statuses) writes))
                      (is (= [[ref id "merge" "grant" "merge" true]]
                             (map (juxt :ref :item :gate :basis (comp :op :change) (comp :unconfirmed :change))
                                  entries)))
                      ;; The next view reads the merged state from the host.
                      (is (str/includes? (:out (cli "refs" id)) "MERGED"))))))))))))

(deftest gitlab-review-deletes-its-drafts-when-authorization-ends
  (tu/with-isolated-config
    (doseq [stop-at ["/draft_notes" "/bulk_publish"]]
      (testing stop-at
        (let [state (atom {:pending [] :published []})
              forbid (atom nil)]
          (tu/with-fake-server
            [srv (fn [{:keys [method uri] :as req}]
                   (cond
                     (= :delete method)
                     (let [id (parse-long (last (str/split uri #"/")))]
                       (swap! state update :pending (partial filterv #(not= id (:id %))))
                       [204 nil])
                     (not (and (= :post method) (str/ends-with? uri stop-at))) (gitlab-inline-server state req)
                     ;; Refused while publishing: GitLab answers 429, so taskdock tries again.
                     (= "/bulk_publish" stop-at) (do (@forbid) [429 {} {"Retry-After" "0"}])
                     ;; Refused while staging: the first draft exists, the second is never sent.
                     :else (let [response (gitlab-inline-server state req)] (@forbid) response)))]
            (let [config {:git-host {:adapter :gitlab :base-url (:url srv)}}
                  root (tu/make-ws {:config config})
                  batch (str (fs/path root "review.json"))]
              (reset! forbid #(spit (str (fs/path root "config.edn"))
                                    (pr-str (assoc config :gates {:forbidden [:mr-comment]}))))
              (spit batch (json/generate-string [{:file "new.clj" :line 51 :text "One"}
                                                 {:file "new.clj" :line 21 :text "Two"}]))
              (let [r (run-approved "--root" root "--by" "alice" "mr" "review" "group/project!12" "--comment"
                                    "--comments-file" batch "--sha" merge-head "--approved" "post review")]
                (is (= 3 (:exit r)) (:err r))
                (is (str/includes? (:err r) "authorization changed"))
                (is (str/includes? (:err r) "Review was not submitted"))
                (is (= 1 (count (filter #(str/ends-with? (:uri %) stop-at)
                                        (filter #(= :post (:method %)) @(:requests srv))))))
                (is (some #(= :delete (:method %)) @(:requests srv)))
                (is (empty? (:pending @state)))
                (is (empty? (:published @state)))))))))))

(deftest mr-merge-without-checks
  (doseq [[adapter ref host-url] [[:gitlab "group/project!12" ""]
                                  [:github "owner/repo/pull/12" "/api/v3"]]]
    (tu/with-isolated-config
      (let [ready {:check-data :none :approvals true}
            state (atom ready)]
        (tu/with-fake-server [srv (partial merge-server adapter state)]
          (let [root (tu/make-ws {:config {:git-host {:adapter adapter :token-env "PATH"
                                                      :base-url (str (:url srv) host-url)}}})
                cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                draft #(apply cli "draft" "merge" ref %&)
                apply! #(apply cli "merge" ref "--sha" merge-head
                               "--approved" "merge without CI" %&)]
            (doseq [result [(draft) (apply!)]]
              (is (= 1 (:exit result)))
              (is (str/includes? (:err result) "no pipeline or checks found; use --no-checks")))
            (let [result (draft "--no-checks")]
              (is (zero? (:exit result)) (:err result))
              (is (str/includes? (:out result) "Checks: none ran (explicit --no-checks)"))
              (is (str/includes? (:out result) merge-head)))
            (doseq [[changes reason] [[{:check-data :missing} "checks have not passed"]
                                      [{:check-data :present} "checks have not passed"]
                                      [{:check-data :present :checks "failed"} "checks have not passed"]
                                      [{:check-data :present :checks "pending"} "checks have not passed"]
                                      [{:check-data :present :checks "running"} "checks have not passed"]
                                      [{:check-data :present :checks "success"} "checks exist"]
                                      [{:closed true} "must be open"]
                                      [{:draft true} "draft merge request"]
                                      [{:approvals false} "required approvals"]
                                      [{:conflicts true} "has conflicts"]
                                      [{:merge-status "checking"} "has not confirmed merge readiness"]]]
              (reset! state (merge ready changes))
              (doseq [result (binding [gitlab/*sleep!* identity]
                               [(draft "--no-checks") (apply! "--no-checks")])]
                (is (= 1 (:exit result)) (pr-str [adapter changes result]))
                (is (str/includes? (:err result) reason) (:err result))))
            (doseq [[changes reason]
                    (case adapter
                      :gitlab [[{:commit-statuses [{:status "pending"}]} "head has commit statuses"]
                               [{:private-fork true} "could not confirm the head has no commit statuses"]]
                      :github [[{:check-suites [{:app {:slug "github-actions"} :status "completed"
                                                 :conclusion "action_required" :latest_check_runs_count 0}]}
                                "GitHub reports check suites"]
                               [{:check-suites [{:app {:slug "github-actions"} :status "queued"
                                                 :conclusion nil :latest_check_runs_count 0}]}
                                "GitHub reports check suites"]
                               [{:check-suites [{:app {:slug "example-ci"} :status "completed"
                                                 :conclusion "failure" :latest_check_runs_count 0}]}
                                "GitHub reports check suites"]
                               [{:check-suites :missing} "did not return the head's check suites"]])]
              (reset! state (merge ready changes))
              (doseq [result [(draft) (draft "--no-checks") (apply! "--no-checks")]]
                (is (= 1 (:exit result)) (pr-str [adapter changes result]))
                (is (str/includes? (:err result) reason) (:err result))))
            (reset! state (assoc ready :head "new-head"))
            (is (= 3 (:exit (apply! "--no-checks"))))
            (reset! state ready)
            (is (str/includes? (:err (cli "merge" ref "--sha" merge-head "--no-checks"))
                               "missing or forbidden gates: merge"))
            (is (empty? (filter remote-write? @(:requests srv))))
            (when (= :github adapter)
              (swap! state assoc :check-suites [{:app {:slug "example-app"} :status "queued"
                                                 :conclusion nil :latest_check_runs_count 0}])
              (is (zero? (:exit (draft "--no-checks")))))
            (let [result (apply! "--no-checks")]
              (is (zero? (:exit result)) (:err result))
              (is (= (str ref " merged\nHead: " merge-head) (:out result)))
              (is (= merge-head (get-in (first (filter remote-write? @(:requests srv))) [:json :sha])))
              (is (str/includes? (slurp (str (fs/path root "writes.log"))) "\"no-checks\":true")))))))))

(defn- gitlab-reviews
  "Offer request changes when enabled and model the authenticated user's approval."
  [state {:keys [uri method json] :as req}]
  (cond
    (= uri "/api/v4/user") [200 (get @state :viewer gitlab-viewer)]
    (= uri "/api/graphql")
    (let [query (:query json)]
      (cond
        (str/includes? query "__type")
        (let [input-type (when (:supported @state) {:name "MergeRequestRequestChangesInput"})]
          [200 {:data (if (:full-schema @state)
                        {:__schema {:types (cond-> [{:name "Query"}]
                                             input-type (conj input-type))}}
                        {:__type input-type})}])
        (str/starts-with? query "mutation")
        (do (swap! state assoc :requested true)
            [200 {:data {:mergeRequestRequestChanges {:errors [] :mergeRequest {:id "mr"}}}}])
        (and (:reviewer-fallback @state) (str/includes? query "changeRequesters("))
        [200 {:errors [{:message "Field 'changeRequesters' doesn't exist on type 'MergeRequest'"
                        :extensions {:code "undefinedField"}}]}]
        (and (:reviewer-fallback @state) (str/includes? query "reviewers("))
        (let [after (get-in json [:variables :after])
              own-state (:reviewer-fallback @state)]
          (if (= :unavailable own-state)
            [200 {:errors [{:message "Cannot read reviewer states"}]}]
            [200 {:data {:currentUser {:id "alice"}
                         :project {:mergeRequest
                                   {:reviewers
                                    (if (= "page-2" after)
                                      {:nodes [{:id "alice" :mergeRequestInteraction {:reviewState own-state}}]
                                       :pageInfo {:hasNextPage false}}
                                      {:nodes [{:id "bob" :mergeRequestInteraction {:reviewState "REQUESTED_CHANGES"}}]
                                       :pageInfo {:hasNextPage true :endCursor "page-2"}})}}}}]))
        (:read-back-error @state)
        [200 {:errors [{:message "Cannot read change requesters"}]}]
        :else
        [200 {:data {:currentUser {:id "alice"}
                     :project {:mergeRequest {:changeRequesters
                                              {:nodes (if (:requested @state) [{:id "alice"}] [])
                                               :pageInfo {:hasNextPage false}}}}}}]))
    (and (= method :post) (str/ends-with? uri "/approve"))
    (if (and (not (:approved @state)) (not (:move-on-approve @state)) (= (get @state :head merge-head) (:sha json)))
      (do (swap! state assoc :approved true) [201 {}])
      [409 {}])
    (and (= method :post) (str/ends-with? uri "/unapprove"))
    (do (swap! state assoc :approved false) [201 {}])
    (str/ends-with? uri "/approvals")
    (do
      (when-let [next-head (:move-after-approval-check @state)]
        (swap! state assoc :head next-head))
      [200 {:user_has_approved (boolean (:approved @state))}])
    (and (:fail-resolve @state) (= method :put)) [403 {}]
    :else (gitlab-writes state req)))

(defn- github-reviews
  "Accept review events and allow dismissal only of the authenticated user's approval."
  [state {:keys [uri method json] :as req}]
  (let [reviews "/api/v3/repos/owner/repo/pulls/12/reviews"]
    (cond
      (= uri "/api/v3/user") [200 {:id 1}]
      (and (= uri reviews) (= method :post))
      (let [review {:id 87 :user {:id 1} :body (:body json) :commit_id (:commit_id json)
                    :submitted_at "2026-12-11T12:00:00Z"
                    :state (case (:event json)
                             "COMMENT" "COMMENTED" "REQUEST_CHANGES" "CHANGES_REQUESTED" "APPROVE" "APPROVED")}]
        (swap! state assoc :review review)
        [200 review])
      (= uri reviews) [200 (into [{:id 88 :user {:id 2} :state "APPROVED"}]
                                 (cons (:review @state) (:extra-reviews @state)))]
      (= uri (str reviews "/87")) [200 (:review @state)]
      (and (= uri (str reviews "/87/dismissals")) (= method :put) (= "DISMISS" (:event json)))
      (do (swap! state assoc-in [:review :state] "DISMISSED") [200 (:review @state)])
      :else (github-writes state req))))

(defn- inline-review-server
  "Handle both the diff and the change-request state for an inline review."
  [adapter state {:keys [uri] :as req}]
  (case adapter
    :gitlab (if (= uri "/api/graphql") (gitlab-reviews state req) (gitlab-inline-server state req))
    :github (github-inline-server state req)))

(defn- private-review-server
  "For GitHub, keep a pending review separate from submitted reviews. GitLab's
  inline fake already models drafts and publication as distinct steps."
  [adapter state {:keys [uri method json] :as req}]
  (let [viewer (get @state :viewer {:id 1 :login "alice"})
        path "/api/v3/repos/owner/repo/pulls/12/reviews"]
    (condp = [method uri]
      [:get "/api/v3/user"] [200 viewer]
      [:get path] [200 (:pending @state)]
      [:post path] (let [review {:id 42 :user viewer :state "PENDING" :commit_id (:commit_id json)}]
                     (swap! state assoc :pending [review] :pins (:comments json))
                     [200 review])
      [:get (str path "/42")] [200 (first (:pending @state))]
      [:get (str path "/42/comments")]
      [200 (mapv #(assoc %1 :id %2 :pull_request_review_id 42 :user viewer
                         :commit_id (if (:misplace? @state) "other" merge-head))
                 (:pins @state) (iterate inc 101))]
      (inline-review-server adapter state req))))

(deftest read-only-review-previews
  (tu/with-isolated-config
    (let [state (atom {:pending []})]
      (tu/with-fake-server [srv (partial gitlab-inline-server state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}
                                         :locks-dir "new-locks" :gates {:forbidden [:mr-review-draft]}}})
              cli #(with-in-str (json/generate-string [{:file "new.clj" :line 51 :text "Check input"}])
                     (apply run-cli "--root" root "--by" "agent" "mr" (concat %& ["--comments-file" "-" "--json"])))
              public (as-json (cli "draft" "review" "group/project!12"))
              private (as-json (cli "draft" "stage-review" "group/project!12"))]
          (is (= "mr-comment" (get-in public [:gates 0 :gate])))
          (is (true? (get-in private [:gates 0 :forbidden])))
          (is (not (fs/exists? (session/session-path "agent"))))
          (is (not (fs/exists? (fs/path root "new-locks"))))
          (is (str/includes? (:err (cli "stage-review" "group/project!12" "--sha" merge-head
                                        "--approved" "stage privately" "--draft-hash" (:draft-hash private)))
                             "missing or forbidden gates: mr-review-draft"))
          (is (every? #(= :get (:method %)) @(:requests srv)))
          (is (not (fs/exists? (fs/path root "writes.log")))))))))

(deftest stage-private-review
  (doseq [[adapter ref] [[:gitlab "group/project!12"] [:github "owner/repo/pull/12"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [state (atom {:pending [] :supported true})
              lab? (= adapter :gitlab)]
          (tu/with-fake-server [srv (partial private-review-server adapter state)]
            (let [cfg {:adapter adapter :base-url (str (:url srv) (when-not lab? "/api/v3"))}
                  root (tu/make-ws {:config {:git-host cfg :gates {:grantable [:mr-comment :mr-review-draft]}}})
                  cli #(apply run-cli "--root" root "--by" "agent" %&)
                  item (tu/add! root (str "Review " ref))
                  public (tu/add! root (str "Post to " ref))
                  other (tu/add! root "Review unrelated changes")
                  file (str (fs/path root "comments.json"))
                  comments [{:file "old.clj" :old_line 10 :body "Private fallback"}
                            {:file "new.clj" :line 51 :text "Private addition"}]
                  save! #(spit file (json/generate-string %))
                  draft #(apply cli "mr" "draft" "stage-review" ref "--comments-file" file %&)
                  stage #(apply cli "mr" "stage-review" ref "--comments-file" file "--sha" merge-head %&)
                  posts #(filterv remote-write? @(:requests srv))
                  audit #(writes/read-audit-since {:root root})]
              (save! comments)
              (doseq [[id gate] [[item "mr-review-draft"] [public "mr-comment"] [other "mr-review-draft"]]]
                (is (zero? (:exit (cli "claim" id))))
                (is (zero? (:exit (cli "grant" id gate "--note" "granted")))))
              (let [preview (draft "--item" item)
                    data (as-json (draft "--item" item "--json"))
                    hash (:draft-hash data)
                    approved #(stage "--approved" "stage privately" "--draft-hash" hash)]
                (is (= hash (tu/draft-hash (:out preview))))
                (is (str/includes? (:out preview) "Private inline drafts for alice (account 1)"))
                (is (str/ends-with? (:out preview) (str "To stage privately, use --sha " merge-head)))
                (is (= ["old" "added"] (mapv :code (get-in data [:changes 0 :comments]))))
                (is (= [{:gate "mr-review-draft" :basis "grant" :granted true :forbidden false}] (:gates data)))
                (is (nil? (get-in data [:changes 0 :event])))
                (testing "a public preview stays read-only and its approval cannot be reused"
                  (let [review (cli "mr" "draft" "review" ref "--comments-file" file "--text" "Summary")]
                    (is (zero? (:exit review)))
                    (is (= 3 (:exit (stage "--item" item "--draft-hash" (tu/draft-hash (:out review)))))))
                  (is (every? #(= :get (:method %)) @(:requests srv))))
                (testing "neither grant substitutes for the other"
                  (doseq [id [public other]]
                    (is (str/includes? (:err (stage "--item" id)) "missing or forbidden gates: mr-review-draft")))
                  (doseq [mode ["--comment" "--request-changes"]]
                    (is (str/includes? (:err (cli "mr" "review" ref mode "--text" "Summary"
                                                  "--comments-file" file "--sha" merge-head "--item" item))
                                       "missing or forbidden gates: mr-comment")))
                  (is (= 1 (:exit (cli "mr" "approve" ref "--sha" merge-head "--item" item))))
                  (is (str/includes? (:err (stage "--approved" "stage privately")) "--draft-hash")))
                (testing "only a complete batch of new inline comments can be staged"
                  (is (= 1 (:exit (cli "mr" "stage-review" ref "--comments-file" file "--item" item))))
                  (is (= 1 (:exit (cli "mr" "stage-review" ref "--sha" merge-head "--item" item))))
                  (doseq [flag ["--comment" "--request-changes" "--thread" "--resolve" "--approve"]]
                    (is (= 1 (:exit (stage "--item" item flag))) flag))
                  (doseq [bad [[] (assoc-in comments [1 :line] 99) (assoc-in comments [1 :text] " ")
                               (assoc-in comments [1 :verdict] "APPROVE")
                               (assoc-in comments [1 :thread] "reply")
                               (assoc-in comments [1 :resolve] true)]]
                    (save! bad)
                    (is (= 1 (:exit (stage "--item" item)))))
                  (spit file (str (json/generate-string comments) " {}"))
                  (is (= 1 (:exit (stage "--item" item)))))
                (testing "approval binds the comments, reviewer and revision"
                  (save! (assoc-in comments [1 :text] "Changed"))
                  (is (= 3 (:exit (approved))))
                  (save! comments)
                  (swap! state assoc :viewer {:id 2})
                  (is (= 3 (:exit (approved))))
                  (swap! state dissoc :viewer)
                  (swap! state assoc :head (str "f" (subs merge-head 1)))
                  (is (= 3 (:exit (stage "--item" item))))
                  ;; A new head may even share the entire supplied prefix.
                  (swap! state assoc :head sha256-head)
                  (is (= 3 (:exit (approved))))
                  (swap! state dissoc :head)
                  (when lab?
                    (swap! state assoc :base "moved")
                    (is (= 3 (:exit (approved))))
                    (swap! state dissoc :base)))
                (is (empty? (posts)))
                (is (empty? (audit)))
                (let [result (as-json (if lab? (stage "--item" item "--json")
                                          (stage "--approved" "stage privately" "--draft-hash" hash "--json")))
                      ids (if lab? {:draft-ids [40 41]} {:review-id 42 :comment-ids [101 102]})
                      entry (first (audit))]
                  (is (= (merge ids {:sha merge-head :reviewer-id 1 :op "stage-review"})
                         (dissoc result :ref :diff-refs)))
                  (is (= "mr-review-draft" (:gate entry)))
                  (is (= (if lab? "grant" "approval") (:basis entry)))
                  (is (= ids (select-keys (:change entry) (keys ids))))
                  (is (= merge-head (get-in entry [:change :sha])))
                  (is (not (str/includes? (pr-str entry) "Private")))
                  (is (= (if lab? 2 1) (count (posts))))
                  (doseq [{:keys [method uri json]} (posts)]
                    (is (= :post method))
                    (is (str/ends-with? uri (if lab? "/draft_notes" "/reviews")))
                    (is (= (if lab? #{:note :position} #{:commit_id :comments}) (set (keys json))))))
                (testing "existing drafts stop the preview and write without cleanup"
                  (let [before (posts)]
                    (is (= 3 (:exit (draft))))
                    (is (= 3 (:exit (approved))))
                    (is (= before (posts)))
                    (is (= 1 (count (audit))))))
                (testing "a partial or unverified write preserves known IDs without logging comment text"
                  (swap! state assoc :pending [] :misplace? true :fail-stage? true)
                  (is (= 4 (:exit (approved))))
                  (let [change (:change (second (audit)))]
                    (is (:unconfirmed change))
                    (is (if lab? (= [40] (:draft-ids change)) (= 42 (:review-id change))))
                    (is (not (str/includes? (pr-str change) "Private"))))
                  (is (= 1 (count (:pending @state)))))))))))))

(deftest gitlab-request-changes-requires-assigned-reviewer
  (tu/with-isolated-config
    (let [state (atom {:supported true :reviewers [{:id 2 :username "bob"} {:id 3 :username "carol"}]})]
      (tu/with-fake-server [srv (partial gitlab-reviews state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-approved "--root" root "--by" "bob" "mr" %&)
              ref "group/project!12"
              args [ref "--request-changes" "--text" "Please revise"]]
          ;; The agent name matches a reviewer, but the GitLab token belongs to alice.
          (doseq [result [(cli "draft" "review" ref "--request-changes")
                          (apply cli "draft" "review" args)
                          (apply cli "review" "--approved" "post review" args)]]
            (is (= 1 (:exit result)))
            (is (str/includes? (:err result) "alice is not a reviewer"))
            (is (str/includes? (:err result) "Current reviewers: bob, carol"))
            (is (str/includes? (:err result) "mr edit 'group/project!12' --reviewer alice"))
            (is (str/includes? (:err result) "GitLab Community Edition")))
          (swap! state assoc :supported false :reviewers [])
          (is (str/includes? (:err (apply cli "review" "--approved" "post review" args))
                             "Current reviewers: none"))
          (swap! state assoc :reviewers nil)
          (is (str/includes? (:err (apply cli "review" "--approved" "post review" args))
                             "did not report the reviewers"))
          (swap! state assoc :viewer {} :reviewers [gitlab-viewer])
          (is (str/includes? (:err (apply cli "review" "--approved" "post review" args))
                             "did not identify the authenticated user"))
          (is (not-any? remote-write? @(:requests srv)))
          (is (not (fs/exists? (fs/path root "writes.log"))))
          (is (= 0 (:exit (cli "review" ref "--comment" "--text" "Please revise" "--approved" "post it")))))))))

(deftest request-changes-with-line-comments
  (doseq [[adapter ref] [[:gitlab "group/project!12"] [:github "owner/repo/pull/12"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [state (atom {:pending [] :published [] :supported true})]
          (tu/with-fake-server [srv (partial inline-review-server adapter state)]
            (let [gitlab? (= :gitlab adapter)
                  cfg {:adapter adapter :base-url (if gitlab? (:url srv) (str (:url srv) "/api/v3"))}
                  root (tu/make-ws {:config {:git-host cfg}})
                  batch (str (fs/path root "review.json"))
                  comments [{:file "old.clj" :old_line 10 :body "Keep this case"}
                            {:file "new.clj" :line 51 :body "Check the addition"}]
                  cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                  args [ref "--comments-file" batch "--text" "Please revise"]
                  draft #(apply cli "draft" "review" "--request-changes" %)
                  write #(apply cli "review" "--request-changes" "--approved" "post review" "--sha" merge-head args)]
              (doseq [bad [(assoc-in comments [1 :line] 24)
                           (assoc-in comments [1 :text] "Other text")
                           (assoc-in comments [0 :old-line] 11)]]
                (spit batch (json/generate-string bad))
                (is (= 1 (:exit (draft args))))
                (is (= 1 (:exit (write)))))
              (spit batch (json/generate-string comments))
              (let [preview (:out (draft args))
                    data (as-json (draft (conj args "--json")))]
                (is (str/includes? preview "old.clj:old 10\n  | old\nKeep this case"))
                (is (str/includes? preview "new.clj:new 51\n  | added\nCheck the addition"))
                (is (= ["old" "added"] (mapv :code (get-in data [:changes 0 :comments]))))
                (is (= "REQUEST_CHANGES" (get-in data [:changes 0 :event])))
                (is (= "mr-comment" (get-in data [:gates 0 :gate]))))
              (is (str/includes? (:out (apply cli "draft" "review" args)) "Review: COMMENT"))
              (when gitlab?
                (testing "losing reviewer assignment after the draft prevents even staging a note"
                  (swap! state assoc :reviewers [])
                  (is (= 1 (:exit (write))))
                  (swap! state dissoc :reviewers)))
              (is (empty? (filter remote-write? @(:requests srv))))
              (let [result (write)]
                (is (= 0 (:exit result)) (:err result)))
              (if gitlab?
                (do
                  (is (:requested @state))
                  (is (= ["Keep this case" "Check the addition" "Please revise"]
                         (mapv #(get-in % [:notes 0 :body]) (:published @state))))
                  (is (= 1 (count (filter #(str/ends-with? (:uri %) "/bulk_publish") @(:requests srv))))))
                (do
                  (is (= 1 (count (filter remote-write? @(:requests srv)))))
                  (is (= {:event "REQUEST_CHANGES" :commit_id merge-head :body "Please revise"
                          :comments [{:path "new.clj" :line 10 :side "LEFT" :body "Keep this case"}
                                     {:path "new.clj" :line 51 :side "RIGHT" :body "Check the addition"}]}
                         (:review @state))))))))))))

(deftest line-only-reviews
  (doseq [[adapter ref] [[:gitlab "group/project!12"] [:github "owner/repo/pull/12"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [state (atom {:pending [] :published [] :supported true})
              gitlab? (= :gitlab adapter)]
          (tu/with-fake-server [srv (partial inline-review-server adapter state)]
            (let [cfg {:adapter adapter :base-url (if gitlab? (:url srv) (str (:url srv) "/api/v3"))}
                  root (tu/make-ws {:config {:git-host cfg}})
                  cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                  batch (str (fs/path root "review.json"))
                  line {:file "new.clj" :line 51 :text "Check the added line"}]
              (is (= 1 (:exit (cli "draft" "review" ref "--comment"))))
              (spit batch "[]")
              (is (str/includes? (:err (cli "draft" "review" ref "--comment" "--comments-file" batch))
                                 "nonempty JSON array"))
              (spit batch (json/generate-string [line]))
              (doseq [flag ["--comment" "--request-changes"]]
                (let [args [ref flag "--comments-file" batch]
                      draft (apply cli "draft" "review" args)
                      result (apply cli "review" "--approved" "post review" "--sha" merge-head args)]
                  (if gitlab?
                    (do
                      (is (= 0 (:exit draft)) (:err draft))
                      (is (str/includes? (:out draft) "No overall text."))
                      (is (= 0 (:exit result)) (:err result))
                      (is (= [(:text line)] (mapv #(get-in % [:notes 0 :body]) (:published @state))))
                      (is (= (= flag "--request-changes") (boolean (:requested @state)))))
                    (doseq [refused [draft result]]
                      (is (= 1 (:exit refused)))
                      (is (str/includes? (:err refused) "GitHub requires overall review text"))))
                  ;; A new submission gets new note IDs on the real host.
                  (swap! state assoc :published [])))
              (when-not gitlab?
                (is (not-any? #(= :post (:method %)) @(:requests srv)))))))))))

(deftest gitlab-request-changes-reviewer-read-back
  (doseq [[own-state exit message] [["REQUESTED_CHANGES" 0 nil]
                                    ["REVIEWED" 4 "read-back did not show the review write"]
                                    [:unavailable 0 "change request read-back unavailable"]]]
    (testing (str own-state)
      (tu/with-isolated-config
        (let [state (atom {:supported true :reviewer-fallback own-state})]
          (tu/with-fake-server [srv (partial gitlab-reviews state)]
            (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
                  result (run-approved "--root" root "--by" "alice" "mr" "review" "group/project!12"
                                       "--request-changes" "--text" "Please update" "--approved" "post it")
                  cursors (for [req @(:requests srv)
                                :when (str/includes? (get-in req [:json :query] "") "reviewers(")]
                            (get-in req [:json :variables :after]))]
              (is (:requested @state))
              (is (= exit (:exit result)) (:err result))
              (if message
                (is (str/includes? (str (:out result) (:err result)) message))
                (is (not (str/includes? (:out result) "unavailable"))))
              (is (= (if (= :unavailable own-state) [nil] [nil "page-2"]) cursors)))))))))

(deftest batch-approval
  (tu/with-isolated-config
    (let [approved (atom #{})
          heads {"1" merge-head "2" merge-head "3" sha256-head "4" merge-head}
          handler (fn [{:keys [uri json]}]
                    (let [[_ n suffix] (re-find #"/merge_requests/(\d+)(.*)" uri)]
                      (cond
                        (= uri "/api/v4/user") [200 gitlab-viewer]
                        (= suffix "") [200 {:title (str "Change " n) :web_url (str "https://example.com/" n)
                                            :author (if (= n "4") gitlab-viewer {:id 2 :username "bob"})
                                            :source_branch "feature" :target_branch "main" :state "opened"
                                            :draft true :has_conflicts true :sha (heads n)}]
                        (= suffix "/approvals") [200 {:user_has_approved (contains? @approved n)}]
                        (= suffix "/approve") (if (or (= n "2") (not= (heads n) (:sha json)))
                                                [409 {}]
                                                (do (swap! approved conj n) [201 {}]))
                        :else [404 {}])))]
      (tu/with-fake-server [srv handler]
        (let [root (tu/make-ws {:config {:user {:by "alice"}
                                         :git-host {:adapter :gitlab :base-url (:url srv)
                                                    :project-aliases {"widget" "group/widget"}}}})
              cli #(apply run-cli "--root" root "--by" "alice" "mr" %&)
              refs ["widget" "!1" (subs merge-head 0 7) "widget!2" "widget!3" sha256-head]]
          (doseq [args [["widget!1" "typo"] ["widget!1" "123456"]
                        ["widget!1" "widget!2" "--sha" merge-head]
                        ["widget!1" merge-head "--sha" merge-head]
                        ["widget!1" "widget!2" "--unapprove"]
                        ["widget!1" "--resolve" "--keep-threads"]]]
            (is (= 1 (:exit (apply cli "approve" args)))))
          (is (empty? @(:requests srv)))
          (let [result (cli "draft" "approve" "widget!1" "0000000" "widget!4" "widget!3")]
            (is (= 3 (:exit result)))
            (is (= (str "taskdock mr approve 'widget!3' " sha256-head " --by alice")
                   (last (str/split-lines (:out result))))))
          (let [result (apply cli "draft" "approve" refs)]
            (is (zero? (:exit result)) (:err result))
            (is (str/ends-with? (:out result)
                                (str "taskdock mr approve 'widget!1' " merge-head " 'widget!2' " merge-head
                                     " 'widget!3' " sha256-head " --by alice")))
            (is (empty? (filter remote-write? @(:requests srv)))))
          (let [result (apply cli "approve" refs)]
            (is (= 1 (:exit result)) (:err result))
            (is (str/includes? (:err result) "widget!2"))
            (is (= #{"1" "3"} @approved))
            (doseq [s ["Change 2" "https://example.com/2" "feature -> main" "bob" "opened" "draft" "conflicts" sha256-head]]
              (is (str/includes? (:out result) s))))
          (reset! approved #{})
          (let [result (cli "approve" "widget!1" "0000000" "widget!4" "widget!3" "--json")]
            (is (= 3 (:exit result)))
            (is (str/includes? (:err result) "head changed"))
            (is (str/includes? (:err result) "own merge request"))
            (is (= #{"3"} @approved))
            (is (= sha256-head (:sha (last (json/parse-string (:out result) true)))))))))))

(deftest mr-reviews-and-approval
  (doseq [[adapter handler ref thread] [[:gitlab gitlab-reviews "group/project!12" "thread/1"]
                                        [:github github-reviews "owner/repo/pull/12" "PRRT_a"]]]
    (tu/with-isolated-config
      (let [state (atom {:resolved false :supported true})]
        (tu/with-fake-server [srv (partial handler state)]
          (let [root (tu/make-ws {:config {:user {:by "alice"}
                                           :gates {:forbidden [] :grantable [:approve-mr]}
                                           :git-host (cond-> {:adapter adapter :base-url (:url srv)}
                                                       (= :github adapter)
                                                       (assoc :base-url (str (:url srv) "/api/v3")
                                                              :token-env "PATH"))}})
                cli #(apply run-approved "--root" root "--by" %&)
                human #(apply cli "alice" %&)
                approve #(apply human "mr" "approve" ref "--sha" merge-head %&)
                agent #(apply cli "agent" %&)
                approval? #(if (= :gitlab adapter) (:approved @state)
                               (= "APPROVED" (get-in @state [:review :state])))]
            (let [refused (agent "mr" "approve" ref "--approved" "yes")]
              (is (= 1 (:exit refused)))
              (is (str/includes? (:err refused) (str "taskdock mr approve "
                                                     (if (= :gitlab adapter) (str "'" ref "'") ref)
                                                     " --by alice")))
              (is (empty? @(:requests srv))))
            (let [draft (as-json (agent "mr" "draft" "approve" ref "--resolve" "--json"))]
              (is (= merge-head (get-in draft [:changes 0 :sha])))
              (is (= [thread] (get-in draft [:changes 0 :threads])))
              (is (= true (get-in draft [:gates 0 :forbidden]))))
            (is (empty? (filter remote-write? @(:requests srv))))
            (is (str/includes? (:out (agent "mr" "draft" "approve" ref)) (str "Head: " merge-head)))
            (swap! state assoc :head (apply str (repeat 40 "a")))
            (is (= 3 (:exit (approve))))
            (is (empty? (filter remote-write? @(:requests srv))))
            (is (not (approval?)))
            (swap! state dissoc :head)
            (when (= :gitlab adapter)
              (swap! state assoc :move-on-approve true)
              (is (= 1 (:exit (human "mr" "approve" ref))))
              (is (not (approval?)))
              (is (false? (:resolved @state)))
              (swap! state dissoc :move-on-approve))
            (doseq [[flag event] [["--comment" "COMMENT"] ["--request-changes" "REQUEST_CHANGES"]]]
              (let [draft (as-json (agent "mr" "draft" "review" ref flag "--text" "Please update" "--json"))]
                (is (= event (get-in draft [:changes 0 :event])))
                (is (= "mr-comment" (get-in draft [:gates 0 :gate]))))
              (is (= 1 (:exit (agent "mr" "review" ref flag "--text" "Please update"))))
              (is (zero? (:exit (agent "mr" "review" ref flag "--text" "Please update\n"
                                       "--approved" "yes")))))
            (when (= :gitlab adapter)
              (is (:requested @state))
              (testing "a GraphQL read-back error leaves the accepted review unverified"
                (swap! state assoc :read-back-error true :requested false)
                (let [review #(apply agent "mr" "review" ref "--request-changes" "--text" "Update"
                                     "--approved" "yes" %&)
                      result (review)]
                  (is (zero? (:exit result)) (:err result))
                  (is (str/includes? (:out result) "change request read-back unavailable"))
                  (is (:requested @state))
                  (is (= "unavailable" (:read-back (as-json (review "--json"))))))
                (swap! state dissoc :read-back-error))
              (let [count-before (count (filter remote-write? @(:requests srv)))]
                (doseq [[args text] [[["review" ref "--comment"] "Looks good\n /approve"]
                                     [["note" ref] "/submit_review approve"]
                                     [["reply" ref thread] "/unapprove"]
                                     [["note" ref] "Ready to go.\n/merge"]]]
                  (let [result (apply agent "mr" (concat args ["--text" text "--approved" "yes"]))]
                    (is (= 1 (:exit result)))
                    (is (str/includes? (:err result) "quick action"))))
                (is (= count-before (count (filter remote-write? @(:requests srv))))))
              (doseq [[full-schema supported] [[false false] [true true] [true false]]]
                (testing (str "full schema: " full-schema ", request changes supported: " supported)
                  (swap! state assoc :full-schema full-schema :supported supported :requested false)
                  (let [args ["review" ref "--request-changes" "--text" "Update"]
                        draft (apply agent "mr" "draft" args)]
                    (is (zero? (:exit draft)) (:err draft))
                    (is (= (not supported)
                           (str/includes? (:out draft) "request changes unavailable")))
                    (is (false? (:requested @state)))
                    (let [result (apply agent "mr" (concat args ["--approved" "yes"]))]
                      (is (zero? (:exit result)) (:err result))
                      (is (= (not supported) (str/includes? (:out result) "posted as a note")))
                      (is (= supported (:requested @state)))))))
              (swap! state assoc :fail-resolve true)
              (let [result (approve "--resolve")]
                (is (= 1 (:exit result)))
                (is (str/includes? (:err result) (str "Still open: " thread)))
                (is (approval?)))
              (swap! state dissoc :fail-resolve))
            (is (zero? (:exit (human "mr" "approve" ref))))
            (is (str/includes? (:err (approve "--keep-threads")) "deprecated"))
            (is (false? (:resolved @state)))
            (is (approval?))
            (when (= :gitlab adapter)
              (testing "a full head from the plan cannot become a prefix on recheck"
                (swap! state assoc :move-after-approval-check sha256-head)
                (let [start (count @(:requests srv))]
                  (is (= 3 (:exit (approve "--resolve"))))
                  (is (not-any? remote-write? (drop start @(:requests srv)))))
                (swap! state dissoc :head :move-after-approval-check)))
            (let [start (count @(:requests srv))
                  result (approve "--resolve")
                  writes (filter remote-write? (drop start @(:requests srv)))]
              (is (zero? (:exit result)) (:err result))
              (is (str/includes? (:out result) (str ref " already approved; resolved " thread)))
              (is (= [(if (= :gitlab adapter) :put :post)] (mapv :method writes)))
              (is (:resolved @state)))
            (swap! state assoc :resolved false)
            (when (= :github adapter)
              (testing "a later change request on the same head requires a fresh approval"
                (swap! state assoc :extra-reviews [{:id 89 :user {:id 1}
                                                    :state "CHANGES_REQUESTED" :commit_id merge-head
                                                    :submitted_at "2026-12-11T12:01:00Z"}])
                (let [start (count @(:requests srv))
                      result (approve "--keep-threads")
                      writes (filter remote-write? (drop start @(:requests srv)))]
                  (is (zero? (:exit result)) (:err result))
                  (is (= ["APPROVE"] (mapv #(get-in % [:json :event]) writes)))
                  (is (= merge-head (get-in (first writes) [:json :commit_id]))))
                (swap! state dissoc :extra-reviews))
              (swap! state assoc-in [:review :commit_id] (apply str (repeat 40 "a")))
              (is (zero? (:exit (approve "--keep-threads"))))
              (is (= merge-head (get-in @state [:review :commit_id]))))
            (is (zero? (:exit (human "mr" "approve" ref "--unapprove"))))
            (is (false? (:resolved @state)))
            (is (false? (approval?)))
            (let [start (count @(:requests srv))]
              (doseq [args [["draft" "approve" ref "--unapprove"] ["approve" ref "--unapprove"]]]
                (let [result (apply human "mr" args)]
                  (is (zero? (:exit result)) (:err result))
                  (is (= (str ref ": nothing to withdraw") (:out result)))))
              (is (empty? (filter remote-write? (drop start @(:requests srv))))))
            (doseq [head [merge-head sha256-head]]
              (reset! state {:resolved false :supported true :head head})
              (is (str/includes? (:out (agent "mr" "draft" "approve" ref)) (str "Head: " head)))
              (let [start (count @(:requests srv))
                    result (human "mr" "approve" ref "--sha" (str/upper-case (subs head 0 12)) "--resolve" "--json")
                    writes (filter remote-write? (drop start @(:requests srv)))]
                (is (= head (:sha (as-json result))))
                (is (= [:post (if (= :gitlab adapter) :put :post)] (mapv :method writes)))
                (is (= head (get-in (first writes) [:json (if (= :gitlab adapter) :sha :commit_id)])))
                (is (approval?))
                (is (:resolved @state))))
            (is (nil? (session/read-session "alice")) "approving never records the human")))))))

(deftest gitlab-offline-refs
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:tickets {:adapter :gitlab}
                                     :git-host {:adapter :gitlab :project-aliases {"alias" "group/project"}}}})
          item (tu/add! root "Track review" "--mr" "alias!12,group/project!13" "-q")
          cli #(apply run-cli "--root" root %&)]
      (is (str/includes? (:out (cli "show" item)) "**Related:** alias!12, group/project!13"))
      (is (str/includes? (:err (cli "link" item "--mr" "project!14" "-q")) "unknown project project offline")))))

(deftest gitlab-discovered-refs
  (tu/with-isolated-config
    (let [project (atom "group/project")
          state (atom {})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri] :as request}]
               (case uri
                 "/api/v4/user" [200 gitlab-viewer]
                 "/api/v4/projects" [200 [{:path_with_namespace @project}]]
                 "/api/v4/projects/group%2Fproject/merge_requests/12/approvals" [200 {:user_has_approved false}]
                 "/api/v4/projects/other%2Fproject/merge_requests/12" [200 {:iid 12 :title "Other"}]
                 (gitlab-writes state request)))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}
                                         :gates {:grantable [:mr-comment]}}})
              cli #(apply run-approved "--root" root "--by" "alice" %&)
              short "project!12"
              full "group/project!12"
              item (tu/add! root "Track review" "--mr" short)
              other (tu/add! root "Link later")
              note #(cli "mr" "note" short "--item" item "--text" "Note")
              searches #(count (filter (fn [r] (= "/api/v4/projects" (:uri r))) @(:requests srv)))]
          (is (str/includes? (:out (cli "show" item)) (str "**Related:** " full)))
          (is (= [full] (:related (as-json (cli "link" other "--mr" short "--json")))))
          (let [n (count @(:requests srv))]
            (is (= 1 (:exit (cli "link" other "--mr" short "-q"))))
            (is (= 0 (:exit (cli "link" other "--mr" full "-q"))))
            (is (= full (get-in (as-json (cli "refs" item "--json" "-q")) [:mrs 0 :ref])))
            (is (= n (count @(:requests srv)))))
          (is (str/includes? (:out (cli "mr" "show" short)) (str "Ref: " full)))
          (let [draft (:out (cli "mr" "draft" "approve" short))]
            (is (str/includes? draft full))
            (is (str/includes? draft (str "Head: " merge-head))))
          (is (zero? (:exit (cli "claim" item))))
          (is (zero? (:exit (cli "grant" item "mr-comment" "--note" "review granted"))))
          (let [before (searches)]
            (is (= (str full " comment 55") (:out (note))))
            (is (= (inc before) (searches))))
          (is (= full (:ref (json/parse-string (slurp (str (fs/path root "writes.log"))) true))))
          (reset! project "other/project")
          (is (str/includes? (:err (note)) "missing or forbidden gates"))
          (reset! project "group/project-docs")
          (is (= 1 (:exit (cli "link" other "--mr" short))))
          (is (= 1 (count (filter remote-write? @(:requests srv))))))))))

(deftest grants-cover-short-gitlab-refs-in-item-text
  (tu/with-isolated-config
    (let [full "group/project!12"
          found (atom nil)
          on-search (atom nil)
          state (atom {})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri] :as request}]
               (if (= "/api/v4/projects" uri)
                 (do (when-let [f @on-search] (f))
                     (if (= :fail @found)
                       [500 {}]
                       [200 (mapv #(hash-map :path_with_namespace %) @found)]))
                 (gitlab-writes state request)))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                    :project-aliases {"pinned" "other/project"}}
                                         :gates {:grantable [:commit :mr-comment]}}})
              cli #(apply run-approved "--root" root "--by" "alice" %&)
              item! (fn [related & [gate]]
                      (let [id (tu/add! root "Track review" "--related" related)]
                        (is (zero? (:exit (cli "claim" id))))
                        (is (zero? (:exit (cli "grant" id (or gate "mr-comment") "--note" "granted"))))
                        id))
              ;; Run one note command and count its searches and writes.
              note (fn [projects id ref & args]
                     (reset! found projects)
                     (reset! (:requests srv) [])
                     (let [r (apply cli "mr" "note" ref "--item" id "--text" "Note" args)]
                       (assoc r
                              :searches (count (filter #(= "/api/v4/projects" (:uri %)) @(:requests srv)))
                              :writes (count (filter remote-write? @(:requests srv))))))
              refused? (fn [{:keys [exit err writes]}]
                         (and (= 1 exit) (zero? writes)
                              (str/includes? err "missing or forbidden gates: mr-comment")))
              item (item! "review of project!12")]
          (testing "a unique match is covered, with one search for the plan and its rechecks"
            (doseq [ref ["project!12" full]
                    :let [r (note ["group/project" "group/project-docs"] item ref)]]
              (is (= (str full " comment 55") (:out r)) (:err r))
              (is (= [1 1] ((juxt :searches :writes) r)))
              (is (= "" (:err r))))
            (is (= "grant" (:basis (json/parse-string (last (str/split-lines (slurp (str (fs/path root "writes.log")))))
                                                      true)))))
          (testing "the draft shows the grant"
            (is (str/includes? (:out (cli "mr" "draft" "note" full "--item" item "--text" "Note"))
                               "mr-comment: granted")))
          (testing "ambiguous names and failed searches are refused with a hint"
            (doseq [[projects why] [[["group/project" "other/project"] "ambiguous GitLab project project"]
                                    [[] "unknown project project"]
                                    [:fail "HTTP 500"]]
                    :let [r (note projects item full)]]
              (is (refused? r))
              (is (str/includes? (:err r) why))
              (is (str/includes? (:err r) (str "taskdock link " item " --mr '" full "'")))))
          (testing "a unique match in another project is refused"
            (let [r (note ["other/project"] item full)]
              (is (refused? r))
              (is (= 1 (:searches r)))))
          (testing "an approval needs no search"
            (let [r (note :fail item full "--approved" "yes, post it")]
              (is (zero? (:exit r)) (:err r))
              (is (= [0 1] ((juxt :searches :writes) r)))))
          (testing "refs that cannot match, and items without the grant, cause no search"
            (doseq [id [(item! "widget!12, project!13, project!121, my-project!12, sub/project!12, pinned!12")
                        (item! "review of project!12" "commit")]
                    :let [r (note ["group/project"] id full)]]
              (is (refused? r))
              (is (zero? (:searches r)))))
          (testing "the rechecks still need the short ref in the item"
            (let [path (:out (cli "path" item))]
              (reset! on-search #(spit path (str/replace (slurp path) "project!12" "nothing")))
              (let [r (note ["group/project"] item full)]
                (is (not (zero? (:exit r))))
                (is (str/includes? (:err r) "authorization changed"))
                (is (= [1 0] ((juxt :searches :writes) r)))))))))))

(deftest mr-comment-writes
  (doseq [[adapter handler ref named-ref thread]
          [[:gitlab gitlab-writes "project!12" "group/project!12" "thread/1"]
           [:github github-writes "owner/repo#12" "https://example.com/owner/repo/pull/12" "PRRT_a"]]]
    (tu/with-isolated-config
      (let [state (atom {:resolved false})]
        (tu/with-fake-server [srv (partial handler state)]
          (let [cfg (case adapter
                      :gitlab {:base-url (:url srv) :project-aliases {"project" "group/project"}}
                      :github {:base-url (str (:url srv) "/api/v3") :token-env "PATH"})
                root (tu/make-ws {:config {:git-host (assoc cfg :adapter adapter)
                                           :gates {:grantable [:mr-comment]}}})
                item (tu/add! root (str "Review " named-ref))
                other (tu/add! root "Review unrelated changes")
                audit (fs/path root "writes.log")
                cli #(apply run-approved "--root" root "--by" "alice" %&)
                writes #(filter remote-write? @(:requests srv))]
            (doseq [id [item other]]
              (is (zero? (:exit (cli "claim" id))))
              (is (zero? (:exit (cli "grant" id "mr-comment" "--note" "review granted")))))
            (let [refused (cli "mr" "note" ref "--text" "Note")]
              (is (= 1 (:exit refused)))
              (is (str/includes? (:err refused) "missing or forbidden gates: mr-comment")))
            (is (empty? (writes)))
            (let [draft (as-json (cli "mr" "draft" "note" ref "--text" "Note" "--item" item "--json"))]
              (when (= adapter :github)
                (is (= "owner/repo/pull/12" (get-in draft [:changes 0 :ref]))))
              (is (= [{:gate "mr-comment" :granted true :basis "grant" :forbidden false}] (:gates draft)))
              (is (= "Note" (get-in draft [:changes 0 :text]))))
            (is (= 1 (:exit (cli "mr" "note" ref "--text" "Note" "--item" other))))
            (is (= 1 (:exit (cli "mr" "reply" ref "missing" "--text" "Reply" "--approved" "yes"))))
            (let [[id message] (case adapter
                                 :gitlab ["event" "system note"]
                                 :github ["plain" "Use mr note"])]
              (doseq [result [(cli "mr" "draft" "reply" ref id "--text" "Reply")
                              (cli "mr" "reply" ref id "--text" "Reply" "--approved" "yes")]]
                (is (= 1 (:exit result)))
                (is (str/includes? (:err result) message))))
            (is (= 1 (:exit (cli "mr" "resolve" ref "plain" "--approved" "yes"))))
            (is (empty? (writes)))
            (is (not (fs/exists? audit)))
            (let [cache (fs/path root "cache" "lookups-mrs.edn")
                  key (case adapter :gitlab named-ref :github "owner/repo/pull/12")]
              (fs/create-dirs (fs/parent cache))
              (spit (str cache) (pr-str {key :stale "other" :keep}))
              (is (= 55 (:id (as-json (cli "mr" "note" ref "--text" " Note\n" "--item" item "--json")))))
              (is (= {"other" :keep} (read-string (slurp (str cache))))))
            (let [path (fs/path root "reply.txt")]
              (spit (str path) "Reply\n")
              (is (zero? (:exit (cli "mr" "reply" ref thread "--text-file" path "--approved" "yes")))))
            (is (true? (:after (as-json (cli "mr" "resolve" ref thread "--item" item "--json")))))
            (is (true? (:no-op (as-json (cli "mr" "resolve" ref thread "--json")))))
            (is (false? (:after (as-json (cli "mr" "resolve" ref thread "--unresolve" "--item" item "--json")))))
            (is (= 4 (count (writes))))
            ;; An accepted write stays in the audit even if verification fails.
            (swap! state assoc :mismatch? true)
            (let [failed (cli "mr" "note" ref "--text" " Note\n" "--approved" "yes")]
              (is (= 4 (:exit failed)))
              (is (str/includes? (:err failed) "read-back did not show")))
            (let [entries (map #(json/parse-string % true) (str/split-lines (slurp (str audit))))]
              (is (= ["note" "reply" "resolve" "resolve" "note"] (map #(get-in % [:change :op]) entries)))
              (is (= ["grant" "approval" "grant" "grant" "approval"] (map :basis entries)))
              (is (every? #(re-matches #"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ" (:time %)) entries))
              (is (every? #(= "mr-comment" (:gate %)) entries))
              (is (not (str/includes? (slurp (str audit)) "Reply"))))
            (testing "a write without an item records the session; a draft does not"
              (swap! state dissoc :mismatch?)
              (let [as-new #(apply run-approved "--root" root "--by" "claude-1" %&)]
                (is (zero? (:exit (as-new "mr" "draft" "note" ref "--text" "Note"))))
                (is (nil? (session/read-session "claude-1")))
                (let [r (as-new "mr" "note" ref "--text" " Note\n" "--approved" "yes")]
                  (is (zero? (:exit r)) (:err r)))
                (is (some #(= ["claude-1" "claude" "live"] ((juxt :id :agent :state) %))
                          (as-json (as-new "session" "list" "--json"))))))))))))

(defn- gitlab-resolutions
  "Serve several threads and optionally reject one update."
  [state {:keys [method uri query] :as request}]
  (cond
    (str/ends-with? uri "/discussions")
    [200 (mapv (fn [[id resolved]]
                 {:id id :notes [{:id 1 :body (str "Check " id "\nMore detail")
                                  :position {:new_path "export.clj" :new_line 7}
                                  :resolvable true :resolved resolved}]})
               (:threads @state))]
    (= :put method)
    (let [id (last (str/split uri #"/"))]
      (swap! state update :sent conj id)
      (if (= id (:fail @state))
        [400 {}]
        (do (swap! state assoc-in [:threads id] (= "true" (get (tu/query-params query) "resolved")))
            [200 {:id id}])))
    :else (gitlab-writes state request)))

(deftest resolve-several-threads
  (tu/with-isolated-config
    (let [state (atom {:threads {"a" false "b" true "c" false "d" false} :sent []})]
      (tu/with-fake-server [srv (partial gitlab-resolutions state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
              ref "group/project!12"
              draft (cli "draft" "resolve" ref "a,b" "c" "a")
              out (:out draft)
              write #(apply cli "resolve" ref (concat %& ["--draft-hash" (tu/draft-hash out) "--approved" "yes"]))]
          (is (zero? (:exit draft)) (:err draft))
          (is (= 1 (count (re-seq #"Draft hash:" out))))
          (doseq [id ["a" "b" "c"]]
            (is (str/includes? out (str "export.clj:7  Check " id))))
          (is (not (str/includes? out "More detail")))
          (is (str/includes? out "skip (already resolved)"))
          (is (= 1 (:exit (cli "draft" "resolve" ref))))
          (is (str/includes? (:err (write "a" "unknown")) "thread unknown not found"))
          (is (= 3 (:exit (write "a" "c"))))
          (is (= 3 (:exit (write "a" "b" "c" "--unresolve"))))
          (is (empty? (:sent @state)))
          (is (str/includes? (:out (write "a" "b" "c")) "b skipped, already resolved"))
          (is (:no-op (as-json (cli "resolve" ref "a,b,c" "--json"))))
          (is (= ["a" "c"] (:sent @state)))
          (let [result (as-json (cli "resolve" ref "a,b,c,d" "--unresolve" "--approved" "yes" "--json"))]
            (is (= ["a" "b" "c"] (:changed result)))
            (is (= ["d"] (:skipped result))))
          (swap! state assoc :fail "b" :sent [])
          (let [{:keys [exit err]} (cli "resolve" ref "a,b,c" "--approved" "yes")]
            (is (pos? exit))
            (is (str/includes? err "thread b failed"))
            (is (str/includes? err "Changed: a"))
            (is (str/includes? err "Not changed: b, c"))
            (is (= ["a" "b"] (:sent @state)))))))))

(deftest gitlab-reply-to-general-comment
  (tu/with-isolated-config
    (tu/with-fake-server [srv (partial gitlab-writes (atom {:resolved true}))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
            cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
            ref "group/project!12"
            args ["reply" ref "plain" "--text" "Welcome"]
            draft (apply cli "draft" args)]
        (is (zero? (:exit draft)) (:err draft))
        (is (str/includes? (:out draft) "Thread: plain"))
        (is (= 1 (:exit (apply cli args))))
        (is (empty? (filter remote-write? @(:requests srv))))
        (let [result (apply cli (into args ["--approved" "post reply"]))]
          (is (zero? (:exit result)) (:err result))
          (is (= "group/project!12 plain reply 58" (:out result))))
        (is (= ["/api/v4/projects/group%2Fproject/merge_requests/12/discussions/plain/notes"]
               (mapv :uri (filter remote-write? @(:requests srv)))))
        (let [open (as-json (cli "threads" ref "--unresolved" "--json"))]
          (is (= ["plain"] (mapv :id open)))
          (is (= ["Thanks" "Welcome"] (mapv :text (:notes (first open))))))))))

(deftest gitlab-general-threads
  (tu/with-isolated-config
    (let [state (atom {:supported true :resolved true})
          ref "group/project!12"]
      (tu/with-fake-server [srv (partial gitlab-reviews state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
              unresolved #(as-json (cli "threads" ref "--unresolved" "--json"))]
          (doseq [args [["note" ref "--file" "a.clj" "--line" "1"]
                        ["review" ref "--comment" "--comments-file" "batch.json"]]]
            (let [result (apply cli "draft" (concat args ["--thread" "--text" "Update"]))]
              (is (= 1 (:exit result)))
              (is (str/includes? (:err result) "--thread cannot be combined"))))
          (doseq [[args supported] [[["note" ref] true]
                                    [["review" ref "--request-changes"] true]
                                    [["review" ref "--request-changes"] false]]]
            (swap! state assoc :supported supported :requested false)
            (let [args (into args ["--thread" "--text" "Please update\n"])
                  writes-before (count (filter remote-write? @(:requests srv)))
                  draft (apply cli "draft" args)]
              (is (= 0 (:exit draft)) (:err draft))
              (is (str/includes? (:out draft) "resolvable general thread"))
              (is (= 1 (:exit (apply cli args))))
              (is (= writes-before (count (filter remote-write? @(:requests srv)))))
              (let [result (apply cli (into args ["--approved" "post thread"]))]
                (is (= 0 (:exit result)) (:err result))
                (is (str/includes? (:out result) "thread general"))
                (is (= (not supported) (str/includes? (:out result) "request changes unavailable")))
                (is (= (and supported (= "review" (first args))) (boolean (:requested @state)))))
              (let [active (unresolved)]
                (is (= ["general"] (mapv :id active)))
                (is (= "Please update" (-> active first :notes first :text))))
              (let [result (cli "resolve" ref "general" "--approved" "resolve thread")]
                (is (= 0 (:exit result)) (:err result)))
              (is (empty? (unresolved)))))
          (swap! state assoc :nonresolvable? true)
          (let [result (cli "note" ref "--thread" "--text" "Not resolvable" "--approved" "post thread")]
            (is (= 4 (:exit result)))
            (is (str/includes? (:err result) "read-back did not show"))))))))

(deftest github-refuses-general-threads
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv (partial github-reviews state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (str (:url srv) "/api/v3")}}})
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)]
          (doseq [args [["note" "owner/repo/pull/12"]
                        ["review" "owner/repo/pull/12" "--request-changes"]]
                  invocation [(cons "draft" args) (into args ["--approved" "post thread"])]]
            (let [result (apply cli (concat invocation ["--thread" "--text" "Please update"]))]
              (is (= 1 (:exit result)))
              (is (str/includes? (:err result) "GitHub general comments cannot be resolved"))))
          (is (empty? @(:requests srv))))))))

(def ^:private mr-users {21 "alice" 22 "bob" 23 "carol" 24 "dana"})

(defn- gitlab-fields
  "Model GitLab's description and user fields as stored by the server."
  [body]
  (reduce (fn [body [ids people]]
            (if-let [values (get body ids)]
              (assoc body people (mapv (fn [id] {:id id :username (mr-users id)}) values))
              body))
          (cond-> body (:description body) (update :description str/trimr))
          [[:assignee_ids :assignees] [:reviewer_ids :reviewers]]))

(defn- field-server
  "Model project metadata, branch-filtered open MRs, and editable fields on both hosts."
  [adapter state {:keys [uri method query json]}]
  (let [gitlab? (= adapter :gitlab)
        project (if gitlab? "/api/v4/projects/group%2Fproject" "/api/v3/repos/owner/repo")
        list-path (str project (if gitlab? "/merge_requests" "/pulls"))
        detail-path (str list-path "/12")]
    (cond
      (= [uri method] ["/api/v4/users" :get])
      (let [query (str/lower-case query)
            matches (into [] (keep (fn [[id username]]
                                     (when (= (str "username=" username) query)
                                       {:id id :username username}))) mr-users)]
        [200 (cond-> matches
               (= "username=duplicate" query)
               (conj {:id 31 :username "duplicate"} {:id 32 :username "Duplicate"}))])

      (= [uri method] ["/api/v3/users/some-org" :get])
      [200 {:id 31 :login "some-org" :type "Organization"}]

      (and (str/starts-with? uri "/api/v3/users/") (= method :get))
      (let [name (str/lower-case (last (str/split uri #"/")))]
        (if-let [id (some (fn [[id username]] (when (= name username) id)) mr-users)]
          [200 {:id id :login name :type "User"}]
          [404 {}]))

      (= [uri method] [project :get])
      [200 {:id 6 :default_branch "main"}]

      (= [uri method] [list-path :get])
      (do (is (str/includes? query "state=open"))
          (is (str/includes? query (if gitlab? "source_branch=export" "head=owner%3Aexport")))
          (is (str/includes? query (if gitlab? "target_branch=main" "base=main")))
          [200 (if-let [mr @state] [mr] [])])

      (= [uri method] [list-path :post])
      (let [mr (if gitlab?
                 (merge {:iid 12 :source_project_id 6 :target_project_id 6 :state "opened"
                         :web_url "https://example.com/group/project/-/merge_requests/12"
                         :draft (str/starts-with? (:title json) "Draft: ")} (gitlab-fields json))
                 {:number 12 :node_id "PR_12" :state "open" :title (:title json) :body (:body json)
                  :html_url "https://example.com/owner/repo/pull/12" :draft (:draft json)
                  :head {:ref (:head json)} :base {:ref (:base json) :repo {:full_name "owner/repo"}}})]
        (reset! state mr)
        [201 mr])

      (= [uri method] [detail-path :get])
      (if-let [mr @state] [200 mr] [404 {}])

      (= [uri method] [detail-path (if gitlab? :put :patch)])
      [200 (swap! state merge
                  (cond-> (if gitlab? (gitlab-fields json) json)
                    (and gitlab? (:ignore-reviewers @state)) (dissoc :reviewers)
                    (and gitlab? (:title json))
                    (assoc :draft (str/starts-with? (:title json) "Draft: "))))]

      (= [uri method] [(str project "/issues/12") :patch])
      (if (:reject-assignees @state)
        [422 {}]
        [200 (swap! state assoc :assignees (mapv #(hash-map :login %) (:assignees json)))])

      (and (= uri (str detail-path "/requested_reviewers")) (#{:post :delete} method))
      (if (or (:reject-reviewers @state) (and (= method :delete) (:reject-reviewer-removal @state)))
        [422 {}]
        (do
          (when-not (:ignore-reviewers @state)
            (swap! state update :requested_reviewers
                   (fn [users]
                     (if (= method :post)
                       (vec (distinct (into users (map #(hash-map :login %)) (:reviewers json))))
                       (filterv #(not (contains? (set (:reviewers json)) (:login %))) users)))))
          [200 @state]))

      (= [uri method] ["/api/graphql" :post])
      (let [mutation (if (str/includes? (:query json) "ConvertPullRequestToDraftInput!")
                       :convertPullRequestToDraft :markPullRequestReadyForReview)]
        (is (= {:input {:pullRequestId "PR_12"}} (:variables json)))
        (if (:reject-draft-change @state)
          [200 {:errors [{:message "Draft status change rejected"}]}]
          (do (swap! state assoc :draft (= mutation :convertPullRequestToDraft))
              [200 {:data {mutation {:pullRequest {:id "PR_12"}}}}])))

      :else [404 {}])))

(deftest mr-open-reports-creation-when-read-back-fails
  (tu/with-isolated-config
    (doseq [with-item? [true false]]
      (let [state (atom nil)
            handler (fn [{:keys [uri method] :as req}]
                      (if (and (= method :get) (str/ends-with? uri "/merge_requests/12"))
                        (if with-item? [200 (assoc @state :title "Wrong title")] [502 {}])
                        (field-server :gitlab state req)))]
        (tu/with-fake-server [srv handler]
          (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
                cli #(apply run-approved "--root" root "--by" "alice" %&)
                item (when with-item? (tu/add! root "Update export"))
                _ (when item (is (zero? (:exit (cli "claim" item)))))
                result (apply cli "mr" "open" "--repo" "group/project" "--source" "export"
                              "--title" "Export" "--approved" "yes" (when item ["--item" item]))
                error (:err result)]
            (is (= 4 (:exit result)))
            (is (str/includes? error
                               "opened group/project!12 https://example.com/group/project/-/merge_requests/12"))
            (is (str/includes? error "verification failed"))
            (is (str/includes? error (if item (str "linked it to " item) "no item was linked")))
            (when item
              (is (str/includes? (:out (cli "show" item)) "**Related:** group/project!12")))
            (is (= 1 (count (filter remote-write? @(:requests srv)))))))))))

(deftest mr-open-keeps-earlier-mrs-of-an-older-item
  (doseq [[adapter repo ref earlier]
          [[:gitlab "group/project" "group/project!12" "group/project!3"]
           [:github "owner/repo" "owner/repo/pull/12" "owner/repo/pull/3"]]]
    (tu/with-isolated-config
      (tu/with-fake-server [srv (partial field-server adapter (atom nil))]
        (let [cfg (case adapter
                    :gitlab {:base-url (:url srv)}
                    :github {:base-url (str (:url srv) "/api/v3") :token-env "PATH"})
              root (tu/make-ws {:config {:git-host (assoc cfg :adapter adapter)
                                         :gates {:grantable [:open-mr]}}})
              item (tu/add! root "Older export")
              path (str (fs/path root "open" (str item ".md")))
              cli #(apply run-approved "--root" root "--by" "alice" %&)]
          ;; Before `Produced MRs` existed, `mr open` recorded its MR only in Related.
          (spit path (str/replace (slurp path) "**Related:** -" (str "**Related:** " earlier)))
          (is (zero? (:exit (cli "claim" item))))
          (is (zero? (:exit (cli "grant" item "open-mr" "--note" "approved"))))
          (let [r (cli "mr" "open" "--repo" repo "--source" "export" "--title" "Export"
                       "--text" "Description" "--draft" "--item" item)]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:err r) (str "already mentions " earlier))))
          (is (= {:related [earlier ref] :produced-mrs nil}
                 (select-keys (json/parse-string (:out (cli "show" item "--json")) true)
                              [:related :produced-mrs]))))))))

(deftest mr-open-preserves-legacy-mentions-outside-related
  (tu/with-isolated-config
    (doseq [[title fields] [["Finish group/project!3" []]
                            ["Finish export" ["--field" "Review=group/project!3"]]]]
      (tu/with-fake-server [srv (partial field-server :gitlab (atom nil))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              id (apply tu/add! root title fields)
              cli #(apply run-approved "--root" root "--by" "alice" %&)]
          (is (zero? (:exit (cli "claim" id))))
          (let [r (cli "mr" "open" "--repo" "group/project" "--source" "export" "--title" "Export"
                       "--item" id "--approved" "Open it")
                it (as-json (cli "show" id "--json"))]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:err r) "already mentions group/project!3"))
            (is (= ["group/project!12"] (:related it)))
            (is (nil? (:produced-mrs it)))))))))

(deftest mr-open-checks-github-issue-numbers-for-earlier-prs
  (tu/with-isolated-config
    (doseq [[response expected] [[[200 {:number 3 :pull_request {}}] nil]
                                 [[403 {}] nil]
                                 [[200 {:number 3}] ["owner/repo/pull/12"]]]]
      (let [state (atom nil)]
        (tu/with-fake-server
          [srv (fn [req]
                 (if (= "/api/v3/repos/owner/repo/issues/3" (:uri req))
                   response
                   (field-server :github state req)))]
          (let [cfg {:adapter :github :base-url (str (:url srv) "/api/v3") :token-env "PATH"}
                root (tu/make-ws {:config {:git-host cfg :tickets (assoc cfg :repo "owner/repo")}})
                id (tu/add! root "Follow up #3")
                cli #(apply run-approved "--root" root "--by" "alice" %&)]
            (is (zero? (:exit (cli "claim" id))))
            (let [r (cli "mr" "open" "--repo" "owner/repo" "--source" "export" "--title" "Export"
                         "--item" id "--approved" "Open it")]
              (is (zero? (:exit r)) (:err r))
              (is (= (nil? expected) (str/includes? (:err r) "already mentions #3")))
              (is (= expected (:produced-mrs (as-json (cli "show" id "--json"))))))))))))

(deftest mr-open-rechecks-the-original-claim
  (tu/with-isolated-config
    (doseq [release-after [:get :post]]
      (tu/with-fake-server [srv (partial field-server :gitlab (atom nil))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}
                                         :gates {:grantable [:open-mr]}}})
              id (tu/add! root "Export")
              cli #(apply run-approved "--root" root "--by" "alice" %&)
              claim! (fn []
                       (is (zero? (:exit (cli "claim" id))))
                       (is (zero? (:exit (cli "grant" id "open-mr" "--note" "approved")))))
              request http/request!]
          (claim!)
          ;; Reclaim as the same owner with identical grants, either after the duplicate
          ;; lookup or after GitLab accepts the MR but before the local item rewrite.
          (with-redefs [http/request!
                        (fn [c opts]
                          (let [response (request c opts)]
                            (when (and (str/ends-with? (:path opts) "/merge_requests")
                                       (= release-after (:method opts :get)))
                              (is (zero? (:exit (cli "release" id))))
                              (claim!))
                            response))]
            (let [r (cli "mr" "open" "--repo" "group/project" "--source" "export"
                         "--title" "Export" "--item" id)
                  posts (filter remote-write? @(:requests srv))
                  it (as-json (cli "show" id "--json"))]
              (is (empty? (:related it)))
              (is (nil? (:produced-mrs it)))
              (is (str/includes? (:err r) "no longer held by this claim") r)
              (if (= :get release-after)
                (do (is (= 3 (:exit r))) (is (empty? posts)))
                (do (is (= 1 (:exit r)))
                    (is (= 1 (count posts)))
                    (is (str/includes? (:err r) "opened group/project!12"))
                    (is (str/includes? (slurp (str (fs/path root "writes.log"))) "group/project!12")))))))))))

(deftest mr-open-uses-the-related-field-under-the-write-lock
  (tu/with-isolated-config
    (doseq [[flag expected] [["--mr" nil] ["--produced-mr" ["group/project!3" "group/project!12"]]]]
      (tu/with-fake-server [srv (partial field-server :gitlab (atom nil))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              id (tu/add! root "Export")
              cli #(apply run-approved "--root" root "--by" "alice" %&)
              rewrite! files/rewrite!]
          (is (zero? (:exit (cli "claim" id))))
          ;; Another link wins the write lock while the remote MR is being opened.
          (let [r (with-redefs [files/rewrite!
                                (fn [ws id opts]
                                  (with-redefs [files/rewrite! rewrite!]
                                    (is (zero? (:exit (cli "link" id flag "group/project!3" "-q"))))
                                    (rewrite! ws id opts)))]
                    (cli "mr" "open" "--repo" "group/project" "--source" "export" "--title" "Export"
                         "--item" id "--approved" "Open it"))
                it (json/parse-string (:out (cli "show" id "--json")) true)]
            (is (zero? (:exit r)) (:err r))
            (is (= (nil? expected) (str/includes? (:err r) "already mentions group/project!3")))
            (is (= ["group/project!3" "group/project!12"] (:related it)))
            (is (= expected (:produced-mrs it)))))))))

(deftest mr-open-and-edit
  (doseq [[adapter repo ref]
          [[:gitlab "project" "group/project!12"] [:github "owner/repo" "owner/repo/pull/12"]]]
    (tu/with-isolated-config
      (let [state (atom nil)]
        (tu/with-fake-server [srv (partial field-server adapter state)]
          (let [cfg (case adapter
                      :gitlab {:base-url (:url srv) :project-aliases {"project" "group/project"}}
                      :github {:base-url (str (:url srv) "/api/v3") :token-env "PATH"})
                root (tu/make-ws {:config {:git-host (assoc cfg :adapter adapter)
                                           :gates {:grantable [:open-mr]}}})
                item (tu/add! root "Update export")
                audit (fs/path root "writes.log")
                cli #(apply run-approved "--root" root "--by" "alice" %&)
                mr #(apply cli "mr" %&)
                open-args ["--repo" repo "--source" "export" "--title" "Export"
                           "--text" "\nOriginal description\n" "--draft" "--item" item]
                writes #(filter remote-write? @(:requests srv))]
            (is (zero? (:exit (cli "claim" item))))
            (let [refused (apply mr "open" open-args)]
              (is (= 1 (:exit refused)))
              (is (str/includes? (:err refused) "missing or forbidden gates: open-mr")))
            (is (empty? (writes)))
            (is (zero? (:exit (cli "grant" item "open-mr" "--note" "approved for export"))))
            (when (= adapter :github)
              (let [fork-args (assoc open-args 3 "me:export")
                    requests-before (count @(:requests srv))]
                (doseq [command [["draft" "open"] ["open"]]]
                  (let [result (apply mr (into command fork-args))]
                    (is (= 1 (:exit result)))
                    (is (str/includes? (:err result) "does not support owner:branch sources"))))
                (is (= requests-before (count @(:requests srv))))
                (is (not (fs/exists? audit)))))
            (let [draft (as-json (apply mr "draft" "open" "--json" open-args))]
              (is (= "main" (get-in draft [:changes 0 :target])))
              (is (= "grant" (get-in draft [:gates 0 :basis]))))
            (is (empty? (writes)))
            (is (not (fs/exists? audit)))
            (let [opened (as-json (apply mr "open" "--json" open-args))]
              (is (= ref (:ref opened)))
              (is (str/starts-with? (:url opened) "https://example.com/"))
              (is (str/includes? (slurp (:path opened)) (str "**Related:** " ref)))
              (is (str/includes? (slurp (:path opened)) (str "**Produced MRs:** " ref))))
            (let [duplicate (apply mr "draft" "open" open-args)]
              (is (= 1 (:exit duplicate)))
              (is (str/includes? (:err duplicate) ref)))
            (is (= 1 (count (writes))))
            (when (= adapter :gitlab)
              ;; GitLab runs quick actions in MR descriptions too, outside the open-mr gate.
              (let [result (mr "edit" ref "--text" "Done.\n/approve" "--item" item)]
                (is (= 1 (:exit result)))
                (is (str/includes? (:err result) "quick action")))
              (is (= 1 (count (writes)))))
            (let [draft (as-json (mr "draft" "edit" ref "--title" "Export" "--text" "" "--ready" "--json"))]
              (is (= {:text "" :draft false} (get-in draft [:changes 0 :fields]))))
            (is (= 1 (:exit (mr "edit" ref "--draft" "--ready" "--item" item))))
            (let [text-file (fs/path root "description.txt")]
              (spit (str text-file) "New description\n")
              (is (zero? (:exit (mr "edit" ref "--title" "Export" "--text-file" text-file
                                    "--ready" "--item" item)))))
            (is (= (if (= adapter :gitlab) {:title "Export" :description "New description\n"}
                       {:body "New description\n"})
                   (:json (second (writes)))))
            (is (false? (:draft @state)))
            (is (zero? (:exit (mr "edit" ref "--draft" "--item" item))))
            (is (true? (:draft @state)))
            (let [n (count (writes))]
              (is (true? (:no-op (as-json (mr "edit" ref "--draft" "--title" "Export"
                                              "--text" "New description\n" "--json")))))
              (is (= n (count (writes)))))
            (let [log (slurp (str audit))
                  entries (map #(json/parse-string % true) (str/split-lines log))]
              (is (= ["open" "edit" "edit"] (map #(get-in % [:change :op]) entries)))
              (is (every? #(= "open-mr" (:gate %)) entries))
              (is (not (str/includes? log "New description"))))
            (when (= adapter :github)
              (swap! state assoc :reject-draft-change true)
              (let [n (count (writes))
                    partial (mr "edit" ref "--title" "Edited title" "--ready" "--item" item
                                "--assignee" "alice" "--reviewer" "bob")]
                (is (= 1 (:exit partial)))
                (is (str/includes? (:err partial) "fields updated, but draft status change failed"))
                (is (str/includes? (:err partial) "skipped assignees and reviewers"))
                (is (= [:patch :post] (mapv :method (drop n (writes)))))
                (is (= "Edited title" (:title @state)))
                (is (true? (:draft @state)))
                (is (= ["title"] (-> (slurp (str audit)) str/split-lines last
                                     (json/parse-string true) (get-in [:change :fields])))))
              (swap! state dissoc :reject-draft-change)
              (let [n (count (writes))]
                (is (zero? (:exit (mr "edit" ref "--title" "Edited title" "--ready" "--item" item))))
                (is (= [:post] (mapv :method (drop n (writes)))))))))))))

(deftest mr-assignees-and-reviewers
  (doseq [[adapter repo ref]
          [[:gitlab "group/project" "group/project!12"] [:github "owner/repo" "owner/repo/pull/12"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [state (atom nil)
              handler (fn [request]
                        (let [response (field-server adapter state request)]
                          ;; The edit succeeds, but only the first reviewer survives the next GET.
                          (when (and (= adapter :gitlab) (= :put (:method request)) (:single-reviewer @state))
                            (swap! state update :reviewers #(vec (take 1 %))))
                          (when (and (= adapter :github) (= :post (:method request))
                                     (= "/api/v3/repos/owner/repo/pulls" (:uri request)))
                            (swap! state assoc :requested_teams [{:slug "qa"}]
                                   :reject-reviewers (= "Reject reviewers" (get-in request [:json :title]))))
                          response))]
          (tu/with-fake-server [srv handler]
            (let [cfg {:adapter adapter :base-url (str (:url srv) (when (= adapter :github) "/api/v3"))}
                  root (tu/make-ws {:config {:git-host cfg}})
                  audit (fs/path root "writes.log")
                  mr #(apply run-approved "--root" root "--by" "alice" "mr" %&)
                  open-args ["--repo" repo "--source" "export" "--title" "Export"
                             "--assignee" "alice, Bob" "--assignee" "alice,carol" "--reviewer" "dana"]
                  writes #(vec (filter remote-write? @(:requests srv)))]
              (doseq [verb [["draft" "open"] ["open"]]]
                (let [r (apply mr (concat verb open-args ["--reviewer" "missing"]))]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) "user: missing"))))
              (when (= adapter :gitlab)
                (doseq [verb [["draft" "open"] ["open" "--approved" "Open with those users"]]]
                  (let [r (apply mr (concat verb open-args ["--reviewer" "duplicate"]))]
                    (is (= 1 (:exit r)))
                    (is (str/includes? (:err r) "ambiguous gitlab user: duplicate")))))
              (let [draft (apply mr "draft" "open" open-args)]
                (is (= 0 (:exit draft)))
                (is (str/includes? (:out draft) "Assignees: alice, bob, carol"))
                (is (str/includes? (:out draft) "Reviewers: dana")))
              (is (= 1 (:exit (apply mr "open" open-args))))
              (when (= adapter :github)
                (doseq [flag ["--assignee" "--reviewer"]]
                  (let [r (apply mr "open" "--approved" "Open with those users"
                                 (into open-args [flag "some-org"]))]
                    (is (= 1 (:exit r)))
                    (is (str/includes? (:err r) "unknown github user: some-org")))))
              (is (empty? (writes)))
              (is (not (fs/exists? audit)))
              (let [r (apply mr "open" "--approved" "Open with those users" open-args)]
                (is (= 0 (:exit r)) (pr-str r)))
              (is (= (if (= adapter :gitlab)
                       [{:assignee_ids [21 22 23] :reviewer_ids [24]}]
                       [{} {:assignees ["alice" "bob" "carol"]} {:reviewers ["dana"]}])
                     (mapv #(select-keys (:json %) [:assignee_ids :reviewer_ids :assignees :reviewers])
                           (writes))))
              (let [n (count (writes))
                    draft (as-json (mr "draft" "edit" ref "--reviewer" "carol,bob" "--reviewer" "dana" "--json"))]
                (is (= {:reviewers ["carol" "bob" "dana"]} (get-in draft [:changes 0 :fields])))
                (is (= 1 (:exit (mr "edit" ref "--title" "Changed" "--assignee" "missing" "--approved" "Edit"))))
                (when (= adapter :gitlab)
                  (doseq [verb [["draft" "edit"] ["edit" "--approved" "Edit users"]]]
                    (let [r (apply mr (concat verb [ref "--title" "Changed" "--assignee" "Duplicate"]))]
                      (is (= 1 (:exit r)))
                      (is (str/includes? (:err r) "ambiguous gitlab user: Duplicate")))))
                (is (true? (:no-op (as-json (mr "edit" ref "--assignee" "Carol,bob,alice" "--json")))))
                (is (= n (count (writes)))))
              (let [n (count (writes))]
                (is (= 0 (:exit (mr "edit" ref "--assignee" "carol" "--reviewer" "bob" "--approved" "Edit users"))))
                (is (= (if (= adapter :gitlab)
                         [[:put {:assignee_ids [23] :reviewer_ids [22]}]]
                         [[:patch {:assignees ["carol"]}] [:post {:reviewers ["bob"]}]
                          [:delete {:reviewers ["dana"]}]])
                       (mapv (juxt :method :json) (drop n (writes))))))
              (when (= adapter :github)
                (is (= [{:slug "qa"}] (:requested_teams @state)))
                (let [log (slurp (str audit))]
                  (swap! state assoc :reject-assignees true :reject-reviewers true)
                  (doseq [flag ["--assignee" "--reviewer"]]
                    (let [r (mr "edit" ref flag "dana" "--approved" "Edit users")]
                      (is (= 1 (:exit r)))
                      (is (str/includes? (:err r) "422"))))
                  (is (= log (slurp (str audit))))
                  (swap! state dissoc :reject-assignees))
                (let [r (mr "edit" ref "--assignee" "alice" "--reviewer" "dana" "--approved" "Edit users")]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) (str ref ": setting reviewers failed"))))
                (let [entry (-> (slurp (str audit)) str/split-lines last (json/parse-string true))]
                  (is (true? (get-in entry [:change :partial])))
                  (is (= ["assignees"] (get-in entry [:change :fields]))))
                (swap! state dissoc :reject-reviewers)
                (let [n (count (writes))]
                  (is (= 0 (:exit (mr "edit" ref "--assignee" "alice" "--reviewer" "dana" "--approved" "Retry users"))))
                  (is (= [:post :delete] (mapv :method (drop n (writes))))))
                (swap! state assoc :reject-reviewer-removal true)
                (let [r (mr "edit" ref "--reviewer" "bob" "--approved" "Replace reviewer")
                      entry (-> (slurp (str audit)) str/split-lines last (json/parse-string true))]
                  (is (= 1 (:exit r)))
                  (is (= #{"bob" "dana"} (set (map :login (:requested_reviewers @state)))))
                  (is (true? (get-in entry [:change :partial]))))
                (swap! state dissoc :reject-reviewer-removal))
              (when (= adapter :gitlab)
                (swap! state assoc :single-reviewer true)
                (let [r (mr "edit" ref "--reviewer" "bob,carol" "--approved" "Edit reviewers")]
                  (is (= 4 (:exit r)))
                  (is (str/includes? (:err r) "read-back did not show carol in the GitLab reviewer list"))
                  (is (str/includes? (:err r) "GitLab Community Edition"))))
              (swap! state assoc :ignore-reviewers true)
              (let [r (mr "edit" ref "--reviewer" "alice" "--approved" "Edit reviewer")]
                (is (= 4 (:exit r)))
                (is (str/includes? (:err r) "read-back did not show")))
              (when (= adapter :github)
                (reset! state nil)
                (let [r (apply mr "open" "--approved" "Open with users" (assoc open-args 5 "Reject reviewers"))]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) (str ref " opened, but setting reviewers failed"))))
                (swap! state dissoc :reject-reviewers)
                (let [n (count (writes))]
                  (is (= 0 (:exit (mr "edit" ref "--reviewer" "dana" "--approved" "Finish setting reviewers"))))
                  (is (= [:post] (mapv :method (drop n (writes))))))))))))))

(defn- check-draft-hash
  "A write with --approved needs the hash of its own draft: without one, or with the hash of the
  draft for other-args, it is refused and sends nothing. args and other-args start with the verb."
  [root srv args other-args]
  (let [cli #(apply run-cli "--root" root "--by" "alice" "mr" %&)
        hash-of #(let [{:keys [exit out err]} (apply cli "draft" %)]
                   (is (zero? exit) err)
                   (tu/draft-hash out))
        write #(apply cli (concat args ["--approved" "yes"] %&))
        writes #(count (filter remote-write? @(:requests srv)))
        sent (writes)
        hash (hash-of args)
        other (hash-of other-args)]
    (testing (first args)
      (is (some? hash))
      (is (not= hash other))
      (let [missing (write)
            stale (write "--draft-hash" other)]
        (is (= [1 3] (map :exit [missing stale])))
        (is (str/includes? (:err missing) "--approved needs --draft-hash"))
        (is (str/includes? (:err stale) "Run the draft again and show it to the user"))
        (is (not-any? #(str/includes? (:err %) hash) [missing stale])))
      (is (= sent (writes)))
      (is (= 0 (:exit (write "--draft-hash" hash))))
      (is (< sent (writes))))))

(deftest gitlab-request-changes-without-comments
  (tu/with-isolated-config
    (let [state (atom {:supported true})
          args ["review" "group/project!12" "--request-changes"]]
      (tu/with-fake-server [srv (partial gitlab-reviews state)]
        (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
              cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
              draft (apply cli "draft" args)
              write #(apply cli (concat args ["--approved" "request changes"]))
              writes #(filter remote-write? @(:requests srv))]
          (is (str/includes? (:out draft) "No comment will be posted."))
          (is (str/includes? (:out draft) "mr-comment: not granted"))
          (is (= 1 (:exit (apply cli args))))
          (is (= 1 (:exit (apply cli "draft" (conj args "--thread")))))
          (is (empty? (writes)))
          (check-draft-hash root srv args (into args ["--text" "Please revise"]))
          (is (:requested @state))
          (is (= ["/api/graphql"] (map :uri (writes))))
          (doseq [status ["REVIEWED" :unavailable]]
            (swap! state assoc :reviewer-fallback status)
            (is (= 4 (:exit (write)))))
          (swap! state assoc :supported false)
          (doseq [result [(apply cli "draft" args) (write)]]
            (is (= 1 (:exit result)))
            (is (str/includes? (:err result) "unavailable on this GitLab")))
          (is (= 3 (count (writes)))))))))

(deftest github-request-changes-requires-text
  (tu/with-isolated-config
    (tu/with-fake-server [srv (partial github-reviews (atom {}))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (str (:url srv) "/api/v3")}}})
            cli #(apply run-approved "--root" root "--by" "alice" "mr" %&)
            args ["review" "owner/repo/pull/12" "--request-changes"]]
        (doseq [result [(apply cli "draft" args) (apply cli (into args ["--approved" "request changes"]))]]
          (is (= 1 (:exit result)))
          (is (str/includes? (:err result) "GitHub requires overall review text")))
        (is (not-any? remote-write? @(:requests srv)))))))

(deftest mr-writes-need-the-hash-of-the-approved-draft
  (doseq [[adapter ref thread writes-handler reviews-handler]
          [[:gitlab "group/project!12" "thread/1" gitlab-writes gitlab-reviews]
           [:github "owner/repo/pull/12" "PRRT_a" github-writes github-reviews]]]
    (testing (name adapter)
      (let [with-server (fn [handler f]
                          (tu/with-isolated-config
                            (tu/with-fake-server [srv handler]
                              (f (tu/make-ws {:config {:user {:by "alice"}
                                                       :git-host {:adapter adapter :token-env "PATH"
                                                                  :base-url (str (:url srv)
                                                                                 (when (= :github adapter) "/api/v3"))}}})
                                 srv))))]
        (with-server (partial writes-handler (atom {:resolved false}))
          (fn [root srv]
            (check-draft-hash root srv ["note" ref "--text" "Note"] ["note" ref "--text" "Other"])
            (check-draft-hash root srv ["reply" ref thread "--text" "Reply"] ["note" ref "--text" "Reply"])
            (check-draft-hash root srv ["resolve" ref thread] ["note" ref "--text" "Note"])))
        (with-server (partial reviews-handler (atom {:resolved false :supported true}))
          (fn [root srv]
            (check-draft-hash root srv ["review" ref "--comment" "--text" "Fine"]
                              ["review" ref "--request-changes" "--text" "Fine"])
            (testing "approve has --sha and no hash"
              (let [cli #(apply run-cli "--root" root "--by" "alice" "mr" %&)
                    draft (cli "draft" "approve" ref)]
                (is (zero? (:exit draft)))
                (is (not (str/includes? (:out draft) "Draft hash")))
                (is (not (contains? (as-json (cli "draft" "approve" ref "--json")) :draft-hash)))
                (is (str/includes? (:err (cli "approve" ref "--sha" merge-head "--draft-hash" "000000000000"))
                                   "unknown flag: --draft-hash"))
                (is (= 0 (:exit (cli "approve" ref "--sha" merge-head))))))))
        (let [state (atom nil)
              repo (if (= :gitlab adapter) "group/project" "owner/repo")
              open-args ["open" "--repo" repo "--source" "export" "--title" "Export"]]
          (with-server (partial field-server adapter state)
            (fn [root srv]
              (check-draft-hash root srv open-args (conj open-args "--draft"))
              (check-draft-hash root srv ["edit" ref "--title" "New" "--text" "New"]
                                ["edit" ref "--title" "New"])
              (testing "the old value of a changed field counts, of another field it does not"
                (let [hash #(tu/draft-hash (:out (run-cli "--root" root "--by" "alice" "mr" "draft" "edit"
                                                          ref "--title" "Newer")))
                      before (hash)]
                  (swap! state assoc :body "Changed" :description "Changed")
                  (is (= before (hash)))
                  (swap! state assoc :title "Renamed")
                  (is (not= before (hash))))))))
        (let [state (atom {:checks "success" :approvals true})]
          (with-server (partial merge-server adapter state)
            (fn [root srv]
              (testing "approvals are not part of the change, a new head is"
                (let [hash #(tu/draft-hash (:out (run-cli "--root" root "--by" "alice" "mr" "draft" "merge" ref)))
                      before (hash)]
                  (swap! state assoc :required 1)
                  (is (= before (hash)))
                  (swap! state assoc :head sha256-head)
                  (is (not= before (hash)))
                  (swap! state dissoc :required :head)))
              (check-draft-hash root srv ["merge" ref "--sha" merge-head]
                                ["merge" ref "--sha" merge-head "--squash"]))))))))

(defn- check-stale
  "The hash of a draft no longer covers the same command after change!: the write exits 3 and
  sends nothing. draft-root and write-root are the same workspace, or two with another config."
  [srv draft-root write-root args change!]
  (let [cli #(apply run-cli "--root" %1 "--by" "alice" "mr" %&)
        draft (apply cli draft-root "draft" args)
        _ (change!)
        sent (count (filter remote-write? @(:requests srv)))
        stale (apply cli write-root (concat args ["--approved" "yes" "--draft-hash" (tu/draft-hash (:out draft))]))]
    (is (zero? (:exit draft)) (:err draft))
    (is (= 3 (:exit stale)) (pr-str stale))
    (is (str/includes? (:err stale) "the change differs from the draft"))
    (is (= sent (count (filter remote-write? @(:requests srv)))))))

(deftest mr-draft-hash-covers-the-resolved-project
  (tu/with-isolated-config
    (tu/with-fake-server [srv (fn [{:keys [uri]}]
                                (if-let [[_ project] (re-matches #"/api/v4/projects/(.+)/merge_requests/12" uri)]
                                  [200 {:title "Example" :web_url (str "https://example.com/" project)}]
                                  [404 {}]))]
      (let [ws #(tu/make-ws {:config {:git-host {:adapter :gitlab :token-env "PATH" :base-url (:url srv)
                                                 :project-aliases {"widget" %}}}})
            one (ws "group/one")
            two (ws "group/two")
            hash #(tu/draft-hash (:out (run-cli "--root" one "--by" "alice" "mr" "draft" "note" % "--text" "Note")))]
        (is (some? (hash "widget!12")))
        (is (= (hash "widget!12") (hash "group/one!12")) "two spellings of one merge request")
        (check-stale srv one two ["note" "widget!12" "--text" "Note"] (fn []))))))

(deftest merge-draft-hash-covers-the-target-branch
  (doseq [[adapter ref api] [[:gitlab "group/project!12" ""] [:github "owner/repo/pull/12" "/api/v3"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [state (atom {:checks "success" :approvals true})]
          (tu/with-fake-server [srv (partial merge-server adapter state)]
            (let [root (tu/make-ws {:config {:git-host {:adapter adapter :token-env "PATH"
                                                        :base-url (str (:url srv) api)}}})]
              (check-stale srv root root ["merge" ref "--sha" merge-head]
                           #(swap! state assoc :target "release")))))))))

(deftest gitlab-edit-draft-hash-covers-account-ids
  (doseq [[flag field] [["--assignee" :assignees] ["--reviewer" :reviewers]]
          change [{:dana 9} {:carol 9}]]
    (testing (str flag " " change)
      (tu/with-isolated-config
        (let [ids (atom {:carol 1 :dana 2})
              handler (fn [{:keys [uri]}]
                        [200 (if (= uri "/api/v4/users")
                               [{:id (:dana @ids) :username "dana"}]
                               {:title "Example" :web_url "https://example.com/group/project/-/merge_requests/12"
                                field [{:id (:carol @ids) :username "carol"}]})])]
          (tu/with-fake-server [srv handler]
            (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :token-env "PATH" :base-url (:url srv)}}})]
              (check-stale srv root root ["edit" "group/project!12" flag "dana"]
                           #(swap! ids merge change)))))))))

(deftest gitlab-line-comment-draft-hash-covers-the-diff
  (doseq [change [{:base "other-base"} {:old-path "older.clj"}]]
    (testing (pr-str change)
      (tu/with-isolated-config
        (let [state (atom {:pending [] :published []})]
          (tu/with-fake-server [srv (partial gitlab-inline-server state)]
            (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :token-env "PATH" :base-url (:url srv)}}})]
              (check-stale srv root root ["note" "group/project!12" "--file" "new.clj" "--line" "21"
                                          "--text" "Check" "--sha" merge-head]
                           #(swap! state merge change)))))))))

(defn- wait-server
  "Serve one merge request whose checks follow `rounds`: each detail read takes the next
  round and the last one stays. A round is {:checks :state :pipeline-sha :status}."
  [adapter rounds {:keys [uri json]}]
  (let [gitlab-path "/api/v4/projects/group%2Fproject/merge_requests/12"
        detail? (or (= uri gitlab-path) (and (= :github adapter) (= uri "/api/graphql")))
        {:keys [checks state pipeline-sha status]}
        (if detail?
          (ffirst (swap-vals! rounds #(if (next %) (vec (rest %)) %)))
          (first @rounds))]
    (cond
      status [status {}]

      (= uri gitlab-path)
      [200 {:title "Wait export" :web_url "https://example.com/group/project/-/merge_requests/12"
            :state (or state "opened") :sha merge-head
            :head_pipeline (when checks {:status checks :sha (or pipeline-sha merge-head)})}]

      (= uri (str gitlab-path "/approvals"))
      [200 {:approvals_required 0 :approved_by []}]

      (and (= :github adapter) (= uri "/api/graphql") (str/includes? (:query json) "statusCheckRollup"))
      [200 {:data {:repository
                   {:pullRequest {:title "Wait export" :url "https://example.com/owner/repo/pull/12"
                                  :state (str/upper-case (or state "open")) :isDraft false
                                  :headRefOid merge-head
                                  :statusCheckRollup (when checks {:state (str/upper-case checks)})
                                  :latestOpinionatedReviews {:nodes []}}}}}]

      :else [404 {}])))

(deftest mr-wait-for-checks
  (doseq [[adapter ref host-url] [[:gitlab "group/project!12" ""]
                                  [:github "owner/repo/pull/12" "/api/v3"]]]
    (tu/with-isolated-config
      (let [rounds (atom [])
            clock (atom 0)
            sleeps (atom [])]
        (tu/with-fake-server [srv (partial wait-server adapter rounds)]
          (let [root (tu/make-ws {:config {:git-host {:adapter adapter :token-env "PATH"
                                                      :base-url (str (:url srv) host-url)}}})
                wait (fn [rs & flags]
                       (reset! rounds (vec rs))
                       (reset! clock 0)
                       (reset! sleeps [])
                       (binding [mr-read/*clock* (fn [] @clock)
                                 mr-read/*sleep!* (fn [ms] (swap! sleeps conj ms) (swap! clock + ms))]
                         (apply run-cli "--root" root "mr" "wait" ref flags)))]
            (testing "no checks yet, then running, then success"
              (let [r (wait [{} {:checks "running"} {:checks "success"}])]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/starts-with? (:out r) "Checks: success"))
                (is (= [30000 30000] @sleeps))
                (is (str/includes? (:err r) "none reported yet"))
                (is (str/includes? (:err r) "running"))))
            (testing "a failed check exits 1"
              (let [r (wait [{:checks "running"} {:checks (if (= :github adapter) "failure" "failed")}]
                            "--interval" "10")]
                (is (= 1 (:exit r)) (pr-str r))
                (is (= [10000] @sleeps))))
            (testing "the timeout exits 2 and never sleeps past it"
              (let [r (wait [{}] "--timeout" "45")]
                (is (= 2 (:exit r)) (pr-str r))
                (is (= [30000 15000] @sleeps))
                (is (str/includes? (:out r) "still waiting after 45s"))))
            (testing "a closed merge request with pending checks exits 1"
              (let [r (wait [{:state "closed"}])]
                (is (= 1 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "is closed and has no final checks"))))
            (testing "HTTP 429 stops the wait"
              (let [r (wait [{:status 429}])]
                (is (= 1 (:exit r)) (pr-str r))
                (is (str/includes? (:err r) "rate-limits"))
                (is (empty? @sleeps))))
            (when (= :gitlab adapter)
              (doseq [status ["success" "failed" "running"]]
                (let [rs [{:checks status :pipeline-sha "previous-head"}]
                      r (wait rs "--timeout" "1")
                      j (wait rs "--timeout" "1" "--json")]
                  (is (= 2 (:exit r) (:exit j)))
                  (is (str/includes? (:err r) "group/project!12: none yet"))
                  (is (str/includes? (:out r) "Checks: none yet"))
                  (is (= "none yet" (:checks (json/parse-string (:out j) true))))))
              (testing "a passed pipeline of an older head is pending"
                (let [r (wait [{:checks "success" :pipeline-sha "previous-head"} {:checks "success"}])]
                  (is (= 0 (:exit r)) (pr-str r))
                  (is (= [30000] @sleeps)))))
            (testing "a short interval and -q are refused before any request"
              (let [before (count @(:requests srv))]
                (is (str/includes? (:err (wait [] "--interval" "5")) "at least 10s"))
                (is (= 1 (:exit (wait [] "-q"))))
                (is (= before (count @(:requests srv))))))))))))

(deftest validate-usernames-offline
  (testing "GitHub username syntax"
    (doseq [good ["a" "alice" "alice-1" "alice_corp" "A9"]]
      (is (true? (mr-write/valid-username? :github good)) good))
    (doseq [bad ["" " " "@alice" "org/team" "alice bob" "-alice" "alice-"
                 "alice--bob" "alice.bob" (apply str (repeat 40 "a"))]]
      (is (false? (mr-write/valid-username? :github bad)) (pr-str bad))))
  (testing "GitLab username syntax"
    (doseq [good ["a" "alice" "alice.smith" "_bot" "alice-1" "alice--bob"]]
      (is (true? (mr-write/valid-username? :gitlab good)) good))
    (doseq [bad ["" " " "@alice" "group/user" "alice bob" "-alice" ".alice"
                 "alice." "alice..bob"]]
      (is (false? (mr-write/valid-username? :gitlab bad)) (pr-str bad))))
  (testing "validate-usernames! trims, deduplicates, and fails offline with exit 1"
    (is (= ["alice" "bob"] (mr-write/validate-usernames! :github :reviewer [" alice " "bob" "alice"])))
    (let [ex (try (mr-write/validate-usernames! :github :reviewer ["@alice"])
                  nil
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (= 1 (u/exit-code ex)))
      (is (str/includes? (ex-message ex) "--reviewer"))
      (is (str/includes? (ex-message ex) "@alice")))))

(deftest composable-mr-open-pipeline
  (doseq [[kind repo ref] [[:gitlab "project" "group/project!12"]
                           [:github "owner/repo" "owner/repo/pull/12"]]]
    (testing (name kind)
      (tu/with-isolated-config
        (let [state (atom nil)
              head-sha (atom merge-head)
              drop-reviewer? (atom false)
              gitlab? (= kind :gitlab)
              handler (fn [{:keys [method uri] :as req}]
                        (let [[status body headers] (field-server kind state req)
                              body (cond-> body
                                     (and (= status 201) gitlab?)
                                     (assoc :sha @head-sha)
                                     (and (= status 201) (not gitlab?))
                                     (assoc-in [:head :sha] @head-sha)
                                     (and (= status 200) (= method :get)
                                          (str/ends-with? uri "/12") gitlab?
                                          (:use-diff-refs-sha @state))
                                     (-> (dissoc :sha) (assoc :diff_refs {:head_sha @head-sha}))
                                     (and (= status 200) (= method :get)
                                          (str/ends-with? uri "/12") gitlab?
                                          (not (:use-diff-refs-sha @state)))
                                     (assoc :sha @head-sha)
                                     (and (= status 200) (= method :get)
                                          (str/ends-with? uri "/12") (not gitlab?))
                                     (assoc-in [:head :sha] @head-sha))]
                          (when (and (= status 201) gitlab? @drop-reviewer?)
                            (swap! state update :reviewers #(vec (take 1 %))))
                          (if headers [status body headers] [status body])))]
          (tu/with-fake-server [srv handler]
            (let [hcfg (if gitlab?
                         {:adapter :gitlab :base-url (:url srv)
                          :project-aliases {"project" "group/project"}}
                         {:adapter :github :base-url (str (:url srv) "/api/v3")
                          :token-env "PATH"})
                  root (tu/make-ws {:config {:git-host hcfg :gates {:grantable [:open-mr]}}})
                  id (tu/add! root "Export pipeline")
                  _ (is (zero? (:exit (run-cli "--root" root "--by" "alice" "claim" id))))
                  ws (config/load-workspace root {} nil)
                  it (files/get-item! ws id)
                  host (githost/adapter hcfg)
                  plan (mr-write/plan-open host {:repo repo
                                                 :source "export"
                                                 :target "main"
                                                 :title "Export"
                                                 :text "Line one\nLine two"
                                                 :draft true
                                                 :assignees ["alice" "Bob"]
                                                 :reviewers ["carol" "dana"]
                                                 :sha merge-head})
                  gate-calls (atom 0)
                  check-gates (fn [w current]
                                (swap! gate-calls inc)
                                (is (= id (:id current)))
                                (is (some #{:open-mr} (get-in w [:config :gates :grantable])))
                                [{:gate :open-mr :granted true :basis :approval :forbidden false}])
                  checks (check-gates ws it)
                  env {:ws ws :hcfg hcfg :host host :check-gates check-gates}]
              (is (= :open (:op plan)))
              (is (= (if gitlab? "group/project" "owner/repo") (:repo plan)))
              (is (= "main" (:target plan)))
              (is (= merge-head (:sha plan)))
              (is (= {:title "Export" :text "Line one\nLine two" :draft true
                      :assignees ["alice" "bob"] :reviewers ["carol" "dana"]}
                     (:fields plan)))
              (reset! gate-calls 0)
              (let [{actual-ref :ref :keys [url receipt verified-plan]}
                    (mr-write/create-mr! env "alice" it "agent run --grant open-mr" checks plan)]
                (is (= ref actual-ref))
                (is (str/starts-with? url "https://example.com/"))
                (is (= plan verified-plan))
                ;; Initial recheck + at least one http/*before-write* recheck.
                (is (>= @gate-calls 2))
                ;; create-mr! must not link the item yet, but must record the audit entry.
                (is (= "-" (:related (files/get-item! ws id))))
                (let [entries (writes/read-audit-since ws 0)]
                  (is (= 1 (count entries)))
                  (is (= ref (:ref (first entries))))
                  (is (= merge-head (get-in (first entries) [:change :sha])))
                  (is (= "approval" (:basis (first entries)))))
                ;; link-mr! runs the optional :check callback under the item write lock.
                (let [rejected (try
                                 (mr-write/link-mr! ws it ref
                                                    {:check (fn [_] (u/fail! u/exit-manual "digest mismatch"))
                                                     :known-issues (mr-write/known-github-issues ws it)})
                                 nil
                                 (catch clojure.lang.ExceptionInfo e e))]
                  (is (= 4 (u/exit-code rejected)))
                  (is (str/includes? (ex-message rejected) "digest mismatch"))
                  (is (= "-" (:related (files/get-item! ws id)))))
                (let [checked (atom nil)
                      linked (mr-write/link-mr! ws it ref
                                                {:check #(reset! checked (:id %))
                                                 :known-issues (mr-write/known-github-issues ws it)})]
                  (is (= id @checked))
                  (is (fs/exists? (:path linked)))
                  (is (= ref (:related (files/get-item! ws id)))))
                ;; verify-mr! succeeds when SHA and all fields match.
                (is (true? (mr-write/verify-mr! host plan receipt)))
                ;; GitLab :mr-fields falls back to :diff_refs :head_sha when :sha is absent.
                (when gitlab?
                  (swap! state assoc :use-diff-refs-sha true)
                  (is (= merge-head (:sha ((:mr-fields host) ref))))
                  (is (true? (mr-write/verify-mr! host plan receipt)))
                  (swap! state dissoc :use-diff-refs-sha))
                ;; verify-mr! fails with exit 4 when head SHA mismatches.
                (reset! head-sha "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef")
                (let [bad-sha (try (mr-write/verify-mr! host plan receipt)
                                   nil
                                   (catch clojure.lang.ExceptionInfo e e))]
                  (is (= 4 (u/exit-code bad-sha)))
                  (is (str/includes? (ex-message bad-sha) "read-back did not show")))
                (reset! head-sha merge-head)
                ;; GitLab reviewer read-back check applies on :open too (not only :edit).
                (when gitlab?
                  (swap! state update :reviewers #(vec (take 1 %)))
                  (let [missing-rev (try (mr-write/verify-mr! host plan receipt)
                                         nil
                                         (catch clojure.lang.ExceptionInfo e e))]
                    (is (= 4 (u/exit-code missing-rev)))
                    (is (str/includes? (ex-message missing-rev)
                                       "read-back did not show dana in the GitLab reviewer list"))
                    (is (str/includes? (ex-message missing-rev) "GitLab Community Edition")))
                  ;; Also verify CLI `mr open` reports the GitLab CE reviewer message on open.
                  (reset! state nil)
                  (reset! drop-reviewer? true)
                  (let [r (run-approved "--root" root "--by" "alice" "mr" "open"
                                        "--repo" repo "--source" "export" "--title" "Export"
                                        "--reviewer" "carol,dana" "--approved" "Open with reviewers")]
                    (is (= 4 (:exit r)))
                    (is (str/includes? (:err r) "read-back did not show dana in the GitLab reviewer list"))
                    (is (str/includes? (:err r) "GitLab Community Edition"))))))))))))

(deftest reconcile-open-candidates
  (doseq [kind [:gitlab :github]]
    (testing (name kind)
      (tu/with-isolated-config
        (let [gitlab? (= kind :gitlab)
              candidates (atom [])
              mk-mr (fn [num {:keys [state source target sha title text draft assignees reviewers
                                     source-project-id target-project-id head-repo use-diff-refs-sha]
                              :or {state :opened source "export" target "main" sha merge-head
                                   title "Export" text "Description\n" draft false
                                   assignees ["alice"] reviewers ["bob" "carol"]
                                   source-project-id 6 target-project-id 6
                                   head-repo "Owner/Repo"}}]
                      (if gitlab?
                        (cond-> {:iid num
                                 :state (name state)
                                 :title (str (when draft "Draft: ") title)
                                 :description (str/trimr text)
                                 :draft draft
                                 :source_branch source
                                 :target_branch target
                                 :source_project_id source-project-id
                                 :target_project_id target-project-id
                                 :web_url (str "https://example.com/group/project/-/merge_requests/" num)
                                 :assignees (mapv #(hash-map :id 1 :username %) assignees)
                                 :reviewers (mapv #(hash-map :id 2 :username %) reviewers)}
                          use-diff-refs-sha (assoc :diff_refs {:head_sha sha})
                          (not use-diff-refs-sha) (assoc :sha sha))
                        {:number num
                         :state (if (= state :opened) "open" "closed")
                         :merged_at (when (= state :merged) date)
                         :title title
                         :body (str/replace text "\n" "\r\n")
                         :draft draft
                         :html_url (str "https://example.com/owner/repo/pull/" num)
                         :head (cond-> {:ref source :sha sha}
                                 (some? head-repo) (assoc :repo {:full_name head-repo}))
                         :base {:ref target :repo {:full_name "owner/repo"}}
                         :assignees (mapv #(hash-map :login %) assignees)
                         :requested_reviewers (mapv #(hash-map :login %) reviewers)}))
              handler (fn [{:keys [method uri query]}]
                        (if (not= :get method)
                          [405 {}]
                          (let [params (tu/query-params query)
                                page (parse-long (get params "page" "1"))]
                            (cond
                              (= uri "/api/v4/projects/group%2Fproject")
                              [200 {:id 6 :default_branch "main"}]

                              (or (= uri "/api/v4/projects/group%2Fproject/merge_requests")
                                  (= uri "/api/v3/repos/owner/repo/pulls"))
                              (do
                                (is (= "all" (get params "state")))
                                (if gitlab?
                                  (do (is (= "all" (get params "scope")))
                                      (is (= "export" (get params "source_branch")))
                                      (is (= "main" (get params "target_branch"))))
                                  (do (is (= "owner:export" (get params "head")))
                                      (is (= "main" (get params "base")))))
                                (let [rows @candidates]
                                  (if (> (count rows) 1)
                                    (if (= 1 page)
                                      [200 [(first rows)]
                                       (if gitlab?
                                         {"X-Next-Page" "2"}
                                         {"Link" "<https://example.com/next?page=2>; rel=\"next\""})]
                                      [200 (vec (rest rows))])
                                    [200 rows])))

                              :else [404 {}]))))]
          (tu/with-fake-server [srv handler]
            (let [hcfg (if gitlab?
                         {:adapter :gitlab :base-url (:url srv)
                          :project-aliases {"project" "group/project"}}
                         {:adapter :github :base-url (str (:url srv) "/api/v3")
                          :token-env "PATH"})
                  host (githost/adapter hcfg)
                  repo (if gitlab? "project" "owner/repo")
                  ref-of #(if gitlab? (str "group/project!" %) (str "owner/repo/pull/" %))
                  planned {:repo repo :source "export" :target "main" :sha merge-head
                           :fields {:title "Export" :text "Description\n" :draft false
                                    :assignees ["Alice"] :reviewers ["CAROL" "bob"]}}]
              (testing "0 candidates"
                (reset! candidates [])
                (is (= {:status :none :candidates []}
                       (mr-write/reconcile-open! host planned))))
              (testing "1 exact open match (case/order-insensitive people, normalized text)"
                (reset! candidates [(mk-mr 12 (when gitlab? {:use-diff-refs-sha true}))])
                (let [res (mr-write/reconcile-open! host planned)]
                  (is (= :match (:status res)))
                  (is (= (ref-of 12) (:ref res)))
                  (is (str/starts-with? (:url res) "https://example.com/"))
                  (is (= merge-head (get-in res [:mr :sha])))))
              (testing "1 draft match strips GitLab Draft: prefix and matches :draft true"
                (reset! candidates [(mk-mr 12 {:draft true})])
                (let [res (mr-write/reconcile-open! host (assoc-in planned [:fields :draft] true))]
                  (is (= :match (:status res)))
                  (is (= "Export" (get-in res [:mr :title])))
                  (is (true? (get-in res [:mr :draft])))))
              (testing "1 closed or merged match"
                (doseq [st [:closed :merged]]
                  (reset! candidates [(mk-mr 12 {:state st})])
                  (let [res (mr-write/reconcile-open! host planned)]
                    (is (= :conflict (:status res)))
                    (is (= :not-open (:reason res)))
                    (is (str/includes? (:details res) (name st)))
                    (is (= 1 (count (:candidates res)))))))
              (testing "1 open match with head SHA mismatch"
                (reset! candidates [(mk-mr 12 {:sha "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"})])
                (let [res (mr-write/reconcile-open! host planned)]
                  (is (= :conflict (:status res)))
                  (is (= :sha-mismatch (:reason res)))
                  (is (str/includes? (:details res) "head SHA"))))
              (testing "1 open match with partial/mismatched fields"
                (doseq [[label overrides expected-substr]
                        [["missing reviewer" {:reviewers ["bob"]} "reviewers"]
                         ["missing assignee" {:assignees []} "assignees"]
                         ["wrong draft flag" {:draft true} "draft"]
                         ["wrong title" {:title "Other title"} "title"]
                         ["wrong description" {:text "Different body"} "description"]]]
                  (testing label
                    (reset! candidates [(mk-mr 12 overrides)])
                    (let [res (mr-write/reconcile-open! host planned)]
                      (is (= :conflict (:status res)))
                      (is (= :fields-mismatch (:reason res)))
                      (is (str/includes? (:details res) expected-substr) (:details res))))))
              (testing ">1 candidates across pages names all refs"
                (reset! candidates [(mk-mr 11 {:state :closed}) (mk-mr 12 {:state :opened})])
                (let [res (mr-write/reconcile-open! host planned)]
                  (is (= :conflict (:status res)))
                  (is (= :multiple-matches (:reason res)))
                  (is (= 2 (count (:candidates res))))
                  (is (str/includes? (:details res) (ref-of 11)))
                  (is (str/includes? (:details res) (ref-of 12)))))
              (if gitlab?
                (testing "GitLab ignores cross-project MRs (source_project_id != target_project_id)"
                  (reset! candidates [(mk-mr 99 {:source-project-id 99 :target-project-id 6})])
                  (is (= {:status :none :candidates []}
                         (mr-write/reconcile-open! host planned)))
                  (reset! candidates [(mk-mr 99 {:source-project-id 99 :target-project-id 6})
                                      (mk-mr 12 {})])
                  (let [res (mr-write/reconcile-open! host planned)]
                    (is (= :match (:status res)))
                    (is (= "group/project!12" (:ref res)))))
                (testing "GitHub ignores fork PRs but surfaces PRs with nil head.repo"
                  (reset! candidates [(mk-mr 99 {:head-repo "forker/repo"})])
                  (is (= {:status :none :candidates []}
                         (mr-write/reconcile-open! host planned)))
                  (reset! candidates [(mk-mr 15 {:head-repo nil :state :closed})])
                  (let [res (mr-write/reconcile-open! host planned)]
                    (is (= :conflict (:status res)))
                    (is (= :not-open (:reason res)))
                    (is (= ["owner/repo/pull/15"] (mapv :ref (:candidates res)))))))
              (is (every? #(= :get (:method %)) @(:requests srv))
                  "reconcile-open! must remain strictly read-only"))))))))

(deftest create-mr-check-gates-and-error-classification
  (doseq [[kind repo ref] [[:gitlab "group/project" "group/project!12"]
                           [:github "owner/repo" "owner/repo/pull/12"]]]
    (testing (name kind)
      (tu/with-isolated-config
        (let [gitlab? (= kind :gitlab)
              post-mode (atom :422)
              handler (fn [{:keys [method uri] :as req}]
                        (cond
                          (and (= :post method)
                               (or (str/ends-with? uri "/merge_requests")
                                   (str/ends-with? uri "/pulls")))
                          (case @post-mode
                            :422 [422 {:message "Validation failed"}]
                            :503 [503 {:message "Service unavailable"}]
                            :timeout (do (try (Thread/sleep 400) (catch InterruptedException _))
                                         [201 {}]))
                          :else (field-server kind (atom nil) req)))]
          (tu/with-fake-server [srv handler]
            (let [hcfg (if gitlab?
                         {:adapter :gitlab :base-url (:url srv)}
                         {:adapter :github :base-url (str (:url srv) "/api/v3") :token-env "PATH"})
                  root (tu/make-ws {:config {:git-host hcfg :gates {:grantable [:open-mr]}}})
                  id (tu/add! root "Error classification")
                  _ (is (zero? (:exit (run-cli "--root" root "--by" "alice" "claim" id))))
                  ws (config/load-workspace root {} nil)
                  it (files/get-item! ws id)
                  host (githost/adapter hcfg)
                  plan (mr-write/plan-open host {:repo repo :source "export" :target "main"
                                                 :title "Export" :sha merge-head})
                  ok-checks [{:gate :open-mr :granted true :basis :approval :forbidden false}]]
              (testing "custom :check-gates refusal on http/*before-write* sets :http/refused? and writes no audit"
                (let [calls (atom 0)
                      check-gates (fn [_ _]
                                    ;; First call (pre-flight) passes; second call (inside http/*before-write*)
                                    ;; revokes authorization before the POST is sent.
                                    (if (= 1 (swap! calls inc))
                                      ok-checks
                                      [{:gate :open-mr :granted false :basis nil :forbidden true}]))
                      env {:ws ws :hcfg hcfg :host host :check-gates check-gates}
                      posts-before (count (filter remote-write? @(:requests srv)))
                      ex (try (mr-write/create-mr! env "alice" it "agent run" ok-checks plan)
                              nil
                              (catch clojure.lang.ExceptionInfo e e))]
                  (is (some? ex))
                  (is (= 3 (u/exit-code ex)))
                  (is (true? (:http/refused? (ex-data ex))))
                  (is (not (:http/outcome-unknown? (ex-data ex))))
                  (is (= posts-before (count (filter remote-write? @(:requests srv)))))
                  (is (empty? (writes/read-audit-since ws 0)))))
              (let [env {:ws ws :hcfg hcfg :host host :check-gates (constantly ok-checks)}]
                (testing "confirmed 4xx rejection leaves :http/outcome-unknown? false/absent and writes no audit"
                  (reset! post-mode :422)
                  (let [ex (try (mr-write/create-mr! env "alice" it "agent run" ok-checks plan)
                                nil
                                (catch clojure.lang.ExceptionInfo e e))]
                    (is (= 422 (http/status-of ex)))
                    (is (not (:http/outcome-unknown? (ex-data ex))))
                    (is (empty? (writes/read-audit-since ws 0)))))
                (testing "503 on POST sets :http/outcome-unknown? true and appends :unconfirmed audit entry"
                  (reset! post-mode :503)
                  (let [ex (try (mr-write/create-mr! env "alice" it "agent run" ok-checks plan)
                                nil
                                (catch clojure.lang.ExceptionInfo e e))
                        entries (writes/read-audit-since ws 0)]
                    (is (= 503 (http/status-of ex)))
                    (is (true? (:http/outcome-unknown? (ex-data ex))))
                    (is (= 1 (count entries)))
                    (is (true? (get-in (first entries) [:change :unconfirmed])))))
                (testing "timeout on POST sets :http/outcome-unknown? true and appends :unconfirmed audit entry"
                  (reset! post-mode :timeout)
                  (let [orig-request http/request!
                        ex (with-redefs [http/request!
                                         (fn [c opts]
                                           (orig-request c (if (= :post (:method opts))
                                                             (assoc opts :timeout-ms 80)
                                                             opts)))]
                             (try (mr-write/create-mr! env "alice" it "agent run" ok-checks plan)
                                  nil
                                  (catch clojure.lang.ExceptionInfo e e)))
                        entries (writes/read-audit-since ws 0)]
                    (is (= :unreachable (http/status-of ex)))
                    (is (true? (:http/timeout? (ex-data ex))))
                    (is (true? (:http/outcome-unknown? (ex-data ex))))
                    (is (= 2 (count entries)))
                    (is (true? (get-in (second entries) [:change :unconfirmed])))))
                (testing "audit-adopted-open! appends once when only unconfirmed entries exist, then is idempotent"
                  (is (true? (mr-write/audit-adopted-open! ws "alice" it "agent run" ok-checks plan ref)))
                  (is (false? (mr-write/audit-adopted-open! ws "alice" it "agent run" ok-checks plan ref)))
                  (let [entries (writes/read-audit-since ws 0)
                        adopted (last entries)]
                    (is (= 3 (count entries)))
                    (is (= ref (:ref adopted)))
                    (is (= "open" (get-in adopted [:change :op])))
                    (is (true? (get-in adopted [:change :adopted])))
                    (is (not (get-in adopted [:change :unconfirmed])))))
                (testing "post-create writes.log failure in create-mr! marks :http/outcome-unknown? true (exit 4)"
                  (let [ok-server (fn [req]
                                    (if (and (= :post (:method req))
                                             (or (= "/api/v4/projects/group%2Fproject/merge_requests" (:uri req))
                                                 (= "/api/v3/repos/owner/repo/pulls" (:uri req))))
                                      (if gitlab?
                                        [201 {:iid 99 :web_url "https://example.com/group/project/-/merge_requests/99"
                                              :references {:full "group/project!99"}}]
                                        [201 {:number 99 :html_url "https://example.com/owner/repo/pull/99"}])
                                      (field-server kind (atom nil) req)))]
                    (tu/with-fake-server [srv2 ok-server]
                      (let [hcfg2 (if gitlab?
                                    {:adapter :gitlab :base-url (:url srv2)}
                                    {:adapter :github :base-url (str (:url srv2) "/api/v3") :token-env "PATH"})
                            host2 (githost/adapter hcfg2)
                            env2 {:ws ws :hcfg hcfg2 :host host2 :check-gates (constantly ok-checks)}
                            ex (with-redefs [writes/append-audit! (fn [& _] (throw (ex-info "disk full" {})))]
                                 (try (mr-write/create-mr! env2 "alice" it "agent run" ok-checks plan)
                                      nil
                                      (catch clojure.lang.ExceptionInfo e e)))]
                        (is (some? ex))
                        (is (= u/exit-manual (u/exit-code ex)))
                        (is (true? (:http/outcome-unknown? (ex-data ex))))
                        (is (some? (:ref (ex-data ex))))))))))))))))

(deftest writes-and-host-state-fail-closed-regressions
  (testing "writes/read-audit-since fails with exit 4 on concatenated JSON objects on one line"
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            ws (config/load-workspace root {} nil)]
        (spit (str (fs/path root "writes.log")) "{\"a\":1}{\"b\":2}\n")
        (let [ex (try (writes/read-audit-since ws 0)
                      nil
                      (catch clojure.lang.ExceptionInfo e e))]
          (is (some? ex))
          (is (= u/exit-manual (u/exit-code ex)))
          (is (str/includes? (ex-message ex) "expected JSON object (found 2)"))))))

  (testing "writes/apply-checked! refuses when custom check-gates returns fewer entries than planned"
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            id (tu/add! root "Short check-gates")
            _ (is (zero? (:exit (run-cli "--root" root "--by" "alice" "claim" id))))
            ws (config/load-workspace root {} nil)
            it (files/get-item! ws id)
            planned [{:gate :open-mr :granted true :basis :approval :forbidden false}]
            called? (atom false)
            ex (try (writes/apply-checked! ws it planned (fn [_ _] [])
                                           #(reset! called? true) (fn []))
                    nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= u/exit-conflict (u/exit-code ex)))
        (is (false? @called?)))))

  (testing "find-open-candidates maps unknown host states to :unknown instead of :opened"
    (doseq [[kind path body]
            [[:gitlab "/api/v4/projects/group%2Fproject/merge_requests"
              [{:iid 7 :state "unexpected_state" :source_branch "feat" :target_branch "main"
                :sha merge-head :title "T" :description "" :draft false
                :web_url "https://example.com/group/project/-/merge_requests/7"
                :source_project_id 12 :target_project_id 12
                :references {:full "group/project!7"}}]]
             [:github "/api/v3/repos/owner/repo/pulls"
              [{:number 7 :state "unexpected_state" :merged_at nil
                :html_url "https://example.com/owner/repo/pull/7"
                :title "T" :body "" :draft false
                :head {:ref "feat" :sha merge-head :repo {:full_name "owner/repo"}}
                :base {:ref "main" :repo {:full_name "owner/repo"}}
                :assignees [] :requested_reviewers []}]]]]
      (let [handler (fn [req]
                      (cond
                        (= "/api/v4/projects/group%2Fproject" (:uri req))
                        [200 {:id 12 :path_with_namespace "group/project"}]
                        (= path (:uri req)) [200 body]
                        :else [404 {}]))]
        (tu/with-fake-server [srv handler]
          (let [hcfg (if (= :gitlab kind)
                       {:adapter :gitlab :base-url (:url srv)}
                       {:adapter :github :base-url (str (:url srv) "/api/v3") :token-env "PATH"})
                host (githost/adapter hcfg)
                repo (if (= :gitlab kind) "group/project" "owner/repo")
                cands ((:find-open-candidates host) repo "feat" "main")
                rec (mr-write/reconcile-open! host {:repo repo :source "feat" :target "main" :sha merge-head})]
            (is (= [:unknown] (mapv :state cands)) (str kind))
            (is (= :conflict (:status rec)) (str kind))))))))
