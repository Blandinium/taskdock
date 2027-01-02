(ns taskdock.adapters-test
  "Ticket and git-host adapters against fake servers (localhost) and recorded fixtures:
  mapping, paging, auth headers, 429 handling, and that no secret reaches an error message."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as client]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [org.httpkit.server :as server]
            [taskdock.githost.core :as githost]
            [taskdock.http :as http]
            [taskdock.tickets.core :as tickets]
            [taskdock.tickets.jira :as jira]
            [taskdock.test-util :as tu]))

(defn- token-file
  "A temp file holding token."
  [token]
  (let [f (str (fs/path (tu/temp-dir) "token"))]
    (spit f (str token "\n"))
    f))

(defn- err-text
  "The message of what f throws, or nil."
  [f]
  (try (f) nil (catch Exception e (ex-message e))))

;; ------------------------------------------------------------- connections

(deftest alternate-address
  ;; Exercise the real resolver and both transports where localhost is dual stack.
  ;; Binding only the second address makes the first connection fail in either order.
  (let [[first-ip second-ip] (distinct (seq (java.net.InetAddress/getAllByName "localhost")))]
    (when (and second-ip (not= (class first-ip) (class second-ip)))
      (let [calls (atom 0)
            srv (server/run-server (fn [_] (swap! calls inc) {:status 200 :body "ok"})
                                   {:ip (.getHostAddress second-ip) :port 0 :legacy-return-value? false})]
        (try
          (let [c (http/client {:base (str "http://localhost:" (server/server-port srv))})]
            (is (= "ok" (http/json! c {:method :post :path "/write" :body {:text "test"}})))
            (is (= 1 @calls)))
          (finally (server/server-stop! srv)))))))

(deftest fallback-preserves-request
  ;; Simulate the first failure even on IPv4-only machines. The alternate
  ;; connection goes to a real listener, with the original host and query.
  (tu/with-fake-server [srv (constantly [201 {:ok true} {"X-Next-Page" "2"}])]
    (let [base (str/replace (:url srv) "127.0.0.1" "localhost")
          c (http/client {:base base :headers {"X-Test" "header"}})
          request client/request
          attempts (atom 0)]
      (with-redefs [http/other-addresses (constantly [(java.net.InetAddress/getByName "127.0.0.1")])
                    client/request (fn [opts]
                                     (if (= 1 (swap! attempts inc))
                                       (throw (java.net.ConnectException. "refused"))
                                       (request opts)))]
        (let [r (http/request! c {:method :post :path "/write" :query {:q "a b&c"} :body {:text "ok"}})
              [sent] @(:requests srv)]
          (is (= 2 @attempts))
          (is (= 1 (count @(:requests srv))))
          (is (= [:post "/write" {:text "ok"}] ((juxt :method :uri :json) sent)))
          (is (= {"q" "a b&c"} (tu/query-params (:query sent))))
          (is (= (.getAuthority (java.net.URI/create base)) (get-in sent [:headers "host"])))
          (is (= "header" (get-in sent [:headers "x-test"])))
          (is (= {:ok true} (:body r)))
          (is (= "2" (get-in r [:headers "x-next-page"])))
          (is (not (contains? r :request))))))))

(deftest all-addresses-unreachable
  (let [c (http/client {:name "git" :secrets ["private"]})
        url "https://example.com/log?signature=hidden"]
    (doseq [log? [false true]]
      (let [attempts (atom 0)]
        (with-redefs [http/other-addresses (constantly [:second :third])
                      client/request (fn [_]
                                       (swap! attempts inc)
                                       (throw (java.net.ConnectException. "private")))]
          (let [e (try (http/request! c {:url url :raw-log? log?})
                       (catch Exception e e))]
            (is (= 3 @attempts))
            (is (= :unreachable (http/status-of e)))
            (is (= (if log? "git: cannot reach job log" "git: cannot reach https://example.com/log: ***")
                   (ex-message e)))))))))

(deftest never-replay-a-delivered-write
  (doseq [failure [(java.net.http.HttpTimeoutException. "read timeout")
                   (java.net.SocketException. "connection reset")
                   (java.io.IOException. "No route to host")]]
    (let [calls (atom 0)]
      (with-redefs [http/other-addresses (constantly [:other])
                    client/request (fn [_] (swap! calls inc) (throw failure))]
        (is (err-text #(http/request! (http/client {:base "https://example.com"}) {:method :post})))
        (is (= 1 @calls)))))
  (testing "a redirect may follow an accepted write"
    (tu/with-fake-server [srv (constantly [307 "" {"Location" "/other?signed=1"}])]
      (let [c (http/client {:base (:url srv)})]
        (let [err (err-text #(http/request! c {:method :post :path "/write"}))]
          (is (str/includes? err "HTTP 307"))
          (is (str/includes? err "moved to /other; update the ref"))
          (is (not (str/includes? err "signed"))))
        (is (= ["/write"] (map :uri @(:requests srv))))))))

;; ------------------------------------------------------------- Jira

(deftest jira-cloud-search-pages-and-maps
  (tu/with-fake-server [srv (fn [r]
                              (case (:uri r)
                                "/rest/api/3/search/jql"
                                [200 (tu/fixture (if (get-in r [:json :nextPageToken]) "jira/search-page2.json" "jira/search-page1.json"))]
                                "/rest/api/3/myself" [200 (tu/fixture "jira/myself.json")]
                                [404 {:errorMessages ["no"]}]))]
    (let [a (tickets/adapter {:adapter :jira :base-url (:url srv) :email "alice@example.com"
                              :token-file (token-file "jira-tok-123")})
          ts ((:search a) "project = PROJ ORDER BY Rank" {})]
      (is (= ["PROJ-9" "PROJ-10"] (map :id ts)) "query order, both pages")
      (is (= {:id "PROJ-9" :title "Fix login timeout" :status "In Progress" :status-category :in-progress
              :assignee "Alice Example" :version "9.0" :project "PROJ" :updated "2026-12-05T10:15:00.000+0100"
              :url (str (:url srv) "/browse/PROJ-9")
              :last-note {:author "Alice Example" :at "2026-12-04T14:30:00.000+0100"}}
             (first ts)))
      (is (= :done (:status-category (second ts))))
      (is (nil? (:version (second ts))))
      (is (= "5b10a2844c20165700ede21g" ((:whoami a))))
      (let [reqs @(:requests srv)
            auth (get-in (first reqs) [:headers "authorization"])]
        (is (= (http/basic-auth "alice@example.com" "jira-tok-123") auth) "Cloud: Basic email:token")
        (is (= "page-2-token" (get-in (second reqs) [:json :nextPageToken])))
        (is (some #{"project"} (get-in (first reqs) [:json :fields])))
        (is (= "project = PROJ ORDER BY Rank" (get-in (first reqs) [:json :jql])))))))

(deftest jira-datacenter-uses-v2-startat-and-bearer
  (tu/with-fake-server [srv (fn [r]
                              (let [start (get-in r [:json :startAt])]
                                [200 {:startAt start :total 2 :maxResults 1
                                      :issues [(-> (tu/fixture "jira/search-page1.json") :issues first
                                                   (assoc :key (if (zero? start) "PROJ-1" "PROJ-2")))]}]))]
    (let [a (tickets/adapter {:adapter :jira :base-url (:url srv) :deployment :datacenter
                              :token-file (token-file "dc-pat")})
          ts ((:search a) "project = PROJ" {})]
      (is (= ["PROJ-1" "PROJ-2"] (map :id ts)))
      (is (every? #(= "/rest/api/2/search" (:uri %)) @(:requests srv)))
      (is (= "Bearer dc-pat" (get-in (first @(:requests srv)) [:headers "authorization"]))))))

(deftest jira-quotes-keys-in-jql
  ;; `IN` is a JQL keyword: a bare `key in (IN-1)` or `project = IN` is HTTP 400.
  (is (= "\"IN\"" (jira/jql-str "IN")))
  (is (= "\"a\\\"b\\\\c\"" (jira/jql-str "a\"b\\c")))
  (tu/with-fake-server [srv (fn [_] [200 {:issues [] :isLast true}])]
    (let [a (tickets/adapter {:adapter :jira :base-url (:url srv) :email "a@example.com" :token-file (token-file "t")})]
      ((:get-tickets a) ["IN-1" "IN-2"])
      (is (= "key in (\"IN-1\",\"IN-2\")" (get-in (first @(:requests srv)) [:json :jql]))))))

(deftest jira-get-tickets-falls-back-when-a-key-is-unknown
  ;; JQL `key in (...)` fails as a whole (400) when one key does not exist.
  (tu/with-fake-server [srv (fn [r]
                              (cond
                                (= "/rest/api/3/search/jql" (:uri r)) [400 {:errorMessages ["An issue with key 'PROJ-404' does not exist"]}]
                                (= "/rest/api/3/issue/PROJ-9" (:uri r)) [200 (-> (tu/fixture "jira/search-page1.json") :issues first)]
                                :else [404 {:errorMessages ["Issue does not exist"]}]))]
    (let [a (tickets/adapter {:adapter :jira :base-url (:url srv) :email "a@example.com" :token-file (token-file "t")})
          ts ((:get-tickets a) ["PROJ-9" "proj-404"])]
      (is (= "In Progress" (:status (first ts))))
      (is (= {:id "PROJ-404" :missing true} (second ts))))))

(deftest retry-after-is-honoured
  (let [n (atom 0)]
    (tu/with-fake-server [srv (fn [_] (if (= 1 (swap! n inc))
                                        [429 {:message "slow down"} {"Retry-After" "1"}]
                                        [200 {:accountId "x"}]))]
      (let [a (tickets/adapter {:adapter :jira :base-url (:url srv) :email "a@example.com" :token-file (token-file "t")})
            t0 (System/currentTimeMillis)]
        (is (= "x" ((:whoami a))))
        (is (= 2 @n))
        (is (>= (- (System/currentTimeMillis) t0) 900) "waited for Retry-After")))))

(deftest secrets-never-in-errors
  (let [tok "s3cr3t-token-value" email "alice@example.com"]
    (testing "401"
      (tu/with-fake-server [srv (fn [r] [401 (str "bad credentials for " email " / " tok " / "
                                                  (get-in r [:headers "authorization"]))])]
        (doseq [cfg [{:adapter :jira :base-url (:url srv) :email email :token-file (token-file tok)}
                     {:adapter :redmine :base-url (:url srv) :token-file (token-file tok)}
                     {:adapter :github :base-url (:url srv) :token-file (token-file tok)}
                     {:adapter :gitlab :base-url (:url srv) :token-file (token-file tok)}]]
          (let [msg (err-text #((:whoami (tickets/adapter cfg))))]
            (is (str/includes? msg "HTTP 401") msg)
            (is (not (str/includes? msg tok)) msg)
            (when (= :jira (:adapter cfg)) (is (not (str/includes? msg email)) msg))
            (is (not (str/includes? msg (subs (http/basic-auth email tok) 6))) msg)))))
    (testing "connection refused"
      (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
            msg (err-text #((:whoami (tickets/adapter {:adapter :jira :base-url (str "http://127.0.0.1:" port)
                                                       :email email :token-file (token-file tok)}))))]
        (is (str/includes? msg "cannot reach") msg)
        (is (not (str/includes? msg tok)))
        (is (not (str/includes? msg email)))))))

(deftest token-from-env-and-missing-file
  (is (str/includes? (err-text #(http/read-secret {:token-file "/nonexistent/taskdock/token"})) "cannot read token file"))
  (is (str/includes? (err-text #(http/read-secret {:token-env "TASKDOCK_NO_SUCH_VAR_X"})) "is not set")))

(deftest token-from-command
  (is (= "tok-123" (http/read-secret {:token-cmd ["echo" "tok-123"]})))
  (is (= "tok-123" (http/read-secret {:token-cmd ["printf" "  tok-123  \nsecond\n"]})))
  (testing "a file or an env var comes first"
    (is (str/includes? (err-text #(http/read-secret {:token-file "/nonexistent/taskdock/token"
                                                     :token-cmd ["echo" "x"]}))
                       "cannot read token file")))
  (testing "failures never show the output"
    (let [msg (err-text #(http/read-secret {:token-cmd ["sh" "-c" "echo secret-out; exit 3"]}))]
      (is (str/includes? msg ":token-cmd exited 3") msg)
      (is (not (str/includes? msg "secret-out")) msg))
    (is (str/includes? (err-text #(http/read-secret {:token-cmd ["true"]})) "printed no token"))
    (is (str/includes? (err-text #(http/read-secret {:token-cmd ["/nonexistent/taskdock-cmd"]}))
                       ":token-cmd failed"))))

;; ------------------------------------------------------------- Redmine

(deftest redmine-maps-closed-and-in-progress
  (tu/with-fake-server [srv (fn [r]
                              (case (:uri r)
                                "/issue_statuses.json" [200 {:issue_statuses [{:id 1 :name "New" :is_closed false}
                                                                              {:id 2 :name "In Progress" :is_closed false}
                                                                              {:id 5 :name "Closed" :is_closed true}]}]
                                "/issues.json" (let [q (tu/query-params (:query r))]
                                                 (if (= "0" (q "offset"))
                                                   [200 {:issues [{:id 12 :subject "A" :status {:id 2 :name "In Progress"}
                                                                   :project {:id 1 :name "Project A"}
                                                                   :fixed_version {:name "9.0"} :updated_on "2026-12-01T10:00:00Z"}]
                                                         :total_count 2 :offset 0 :limit 1}]
                                                   [200 {:issues [{:id 13 :subject "B" :status {:id 5 :name "Closed"}}]
                                                         :total_count 2 :offset 1 :limit 1}]))
                                "/users/current.json" [200 {:user {:id 7 :login "alice"}}]
                                [404 {:errors ["not found"]}]))]
    (let [a (tickets/adapter {:adapter :redmine :base-url (:url srv) :token-file (token-file "rm-key")})
          ts ((:search a) {"project_id" "proj"} {})]
      (is (= ["#12" "#13"] (map :id ts)))
      (is (= [:in-progress :done] (map :status-category ts)))
      (is (= "9.0" (:version (first ts))))
      (is (= "Project A" (:project (first ts))))
      (is (= (str (:url srv) "/issues/12") (:url (first ts))))
      (is (= 7 ((:whoami a))))
      (is (= "rm-key" (get-in (first @(:requests srv)) [:headers "x-redmine-api-key"]))))))

;; ------------------------------------------------------------- GitHub

(deftest github-issue-or-pull-request
  (tu/with-fake-server [srv (fn [r]
                              (case (:uri r)
                                "/repos/acme/app/issues/5" [200 {:number 5 :title "Bug" :state "open" :comments 2
                                                                 :repository_url "https://api.github.com/repos/acme/app"
                                                                 :html_url "https://github.com/acme/app/issues/5"
                                                                 :milestone {:title "9.1"}}]
                                "/repos/acme/app/issues/5/comments" [200 [{:user {:login "bob"} :created_at "2026-12-02T10:00:00Z"}]]
                                "/repos/acme/app/issues/6" [200 {:number 6 :title "PR" :state "open" :comments 0
                                                                 :repository_url "https://api.github.com/repos/acme/app"
                                                                 :pull_request {:url "x"}}]
                                "/repos/acme/app/pulls/6" [200 {:number 6 :title "PR" :state "closed" :merged_at "2026-12-03T10:00:00Z"
                                                                :base {:repo {:full_name "acme/app"}} :html_url "u" :draft false}]
                                [404 {:message "Not Found"}]))]
    (let [cfg {:adapter :github :base-url (:url srv) :repo "acme/app" :token-file (token-file "gh-tok")}
          a (tickets/adapter cfg)
          [i5 i6 i7] ((:get-tickets a) ["#5" "acme/app#6" "acme/app#7"])]
      (is (= "acme/app#5" (:id i5)))
      (is (= "acme/app" (:project i5)))
      (is (= {:author "bob" :at "2026-12-02T10:00:00Z"} (:last-note i5)))
      (is (= "page 2 of size 1" (let [q (tu/query-params (:query (some #(when (str/ends-with? (:uri %) "/comments") %) @(:requests srv))))]
                                  (str "page " (q "page") " of size " (q "per_page")))))
      (is (:pull-request i6))
      (is (:missing i7))
      (let [host (githost/adapter cfg)
            m ((:mr-info host) "acme/app/pull/6")]
        (is (= :merged (:state m)))
        (is (githost/valid-ref? cfg (:ref m)))
        (is (not (githost/valid-ref? cfg "acme/app#6")))
        (doseq [ref ["acme/app#6" "acme/app/pull/6" "https://github.com/acme/app/pull/6"]]
          (is (= (:ref m) ((:ref-key host) ref))))
        (is (= "acme/app/pull/6" (:ref m))))
      (is (= "Bearer gh-tok" (get-in (first @(:requests srv)) [:headers "authorization"]))))))

(deftest github-issue-writes
  (let [path "/repos/alice/app/issues"
        issue-path (str path "/5")
        url "https://example.com/alice/app/issues/5"
        issue (atom nil)
        comment (atom nil)]
    (tu/with-fake-server
      [srv (fn [{:keys [method uri json]}]
             (cond
               (= [method uri] [:post path])
               [201 (reset! issue (merge json {:number 5 :html_url url :state "open"
                                               :labels (mapv #(hash-map :name %) (:labels json))
                                               :assignees [{:login "bob"} {:login "alice"}]}))]
               (= [method uri] [:get issue-path]) [200 @issue]
               (= [method uri] [:patch issue-path])
               [200 (swap! issue merge (cond-> json
                                         (contains? json :labels)
                                         (update :labels #(mapv (fn [label] {:name label}) %))
                                         (contains? json :assignees)
                                         (update :assignees #(mapv (fn [user] {:login user}) %))))]
               (= [method uri] [:post (str issue-path "/comments")])
               [201 (reset! comment (assoc json :id 42 :html_url (str url "#issuecomment-42")))]
               (= [method uri] [:get (str path "/comments/42")]) [200 @comment]
               (= [method uri] [:get "/user"]) [200 {:login "alice"}]
               (= [method uri] [:get "/repos/alice/app/assignees/alice"]) [204 ""]
               :else [404 {:message "Not Found"}]))]
      (tu/with-isolated-config
        (let [root (tu/make-ws {:config {:tickets {:adapter :github :base-url (:url srv)
                                                   :repo "alice/other" :create {:project "alice/app"}
                                                   :statuses {"wip" "in progress"}
                                                   :status-labels ["in progress" "blocked"]}}})
              run! (fn [op & args]
                     (apply tu/run-approved "ticket" op "--root" root "--by" "github-test"
                            "--approved" "Write to the fake server" args))
              ok! (fn [op & args]
                    (let [{:keys [exit out err]} (apply run! op args)]
                      (is (zero? exit) err)
                      out))
              writes #(filterv (fn [r] (#{:post :patch} (:method r))) @(:requests srv))
              create ["--title" "Example" "--text" "Original body" "--label" "bug" "--label" "blocked"]
              status! #(ok! "status" "alice/app#5" %)
              assign! #(ok! "assign" "alice/app#5" %)]
          (is (= 1 (:exit (apply run! "create" (concat create ["--type" "Task"])))))
          (is (empty? @(:requests srv)))
          (is (str/includes? (apply ok! "create" create) url))
          (is (= {:title "Example" :body "Original body" :labels ["bug" "blocked"]}
                 (:json (last (writes)))))
          (is (str/includes? (ok! "note" "alice/app#5" "--text" "Hello") "#issuecomment-42"))
          (assign! "me")
          (is (= {:assignees ["alice"]} (:json (last (writes)))))
          (let [before (writes)]
            (is (str/includes? (assign! "ALICE") "Already at"))
            (is (= before (writes))))
          (assign! "none")
          (is (= {:assignees []} (:json (last (writes)))))
          (status! "wip")
          (is (= {:labels ["bug" "in progress"]} (:json (last (writes)))))
          (let [before (writes)]
            (is (str/includes? (status! "IN PROGRESS") "Already at"))
            (is (= before (writes))))
          (status! "closed")
          (is (= {:state "closed" :state_reason "completed" :labels ["bug"]} (:json (last (writes)))))
          (status! "open")
          (is (= {:state "open"} (:json (last (writes)))))
          (status! "not planned")
          (is (= {:state "closed" :state_reason "not_planned"} (:json (last (writes)))))
          (let [before (writes)]
            (is (str/includes? (status! "not planned") "Already at"))
            (is (= before (writes)))))))))

;; ------------------------------------------------------------- GitLab

(deftest gitlab-links-behind-a-tls-proxy
  (let [cfg {:adapter :gitlab :base-url "https://gitlab.example.com:8443/gitlab/"}
        h (githost/adapter cfg)
        t (tickets/adapter cfg)
        reported "http://gitlab.example.com/gitlab/group/app/-/"
        public (str (:base-url cfg) "group/app/-/")
        mr {:iid 12 :project_id 2 :state "opened" :user_notes_count 0
            :title "Fix" :sha "head" :web_url (str reported "merge_requests/12")
            :head_pipeline {:id 3 :sha "head" :web_url (str reported "pipelines/3")}}
        issue {:iid 1 :web_url (str reported "issues/1")}
        external "http://gitlab.example.com.ci.example.com/build/7"
        same-host "http://gitlab.example.com:8080/job/8"
        checks (atom true)]
    ;; Stub the transport so the configured URL can use HTTPS without a local TLS server.
    (with-redefs [http/request!
                  (fn [_ {:keys [path]}]
                    {:body (case path
                             "/merge_requests" [mr]
                             "/projects/group%2Fapp/merge_requests/12" mr
                             "/projects/group%2Fapp/merge_requests/12/approvals" {}
                             "/projects/group%2Fapp/pipelines/3/jobs"
                             (when @checks [{:id 4 :web_url (str reported "jobs/4?file=a%2Fb#L5")}])
                             "/projects/group%2Fapp/repository/commits/head/statuses"
                             (when @checks [{:id 7 :target_url external} {:id 8 :target_url same-host}])
                             "/issues" [issue]
                             "/projects/group%2Fapp/issues/1" issue
                             "/projects/group%2Fapp/issues/1/notes" []
                             "/projects/group%2Fapp/issues/1/links"
                             [{:iid 2 :web_url "http://gitlab.example.com/gitlab/group/other/-/issues/2"}
                              {:web_url external}])})]
      (let [ref "group/app!12"
            url (str public "merge_requests/12")]
        (is (= url (:url ((:mr-show h) ref))))
        (is (= url (:url (first ((:my-open-mrs h))))))
        (is (= url (:url ((:apply-write h) {:op :edit :ref ref :fields {:title "Fix"}}))))
        (is (= [(str public "jobs/4?file=a%2Fb#L5") external same-host] (mapv :url ((:mr-checks h) ref))))
        (reset! checks false)
        (is (= [(str public "pipelines/3")] (mapv :url ((:mr-checks h) ref)))))
      (let [ref "group/app#1"
            url (str public "issues/1")
            shown ((:show t) ref)]
        (is (= url (:url shown)))
        (is (= ["group/other#2" external] (mapv :ref (:related shown))))
        (is (= url (:url (first ((:mine t) {})))))
        (is (= url (:url ((:verify-write t) {:op :create} {:ref ref}))))))))

(deftest gitlab-pages-and-mr-refs
  (tu/with-fake-server [srv (fn [r]
                              (let [q (tu/query-params (:query r))]
                                (cond
                                  (= "/api/v4/projects/grp%2Fapp/issues" (:uri r))
                                  (if (= "1" (q "page"))
                                    [200 [{:iid 1 :title "one" :state "opened" :references {:full "grp/app#1"}}] {"X-Next-Page" "2"}]
                                    [200 [{:iid 2 :title "two" :state "closed" :references {:full "grp/app#2"}}] {"X-Next-Page" ""}])
                                  (= "/api/v4/projects/grp%2Fserver/merge_requests/12" (:uri r))
                                  [200 {:iid 12 :state "merged" :merged_at "2026-12-05T09:00:00Z" :title "Fix" :draft false
                                        :references {:full "grp/server!12"} :web_url "u"}]
                                  (= "/api/v4/projects" (:uri r)) [200 []]
                                  :else [404 {:message "404 Not found"}])))]
    (let [cfg {:adapter :gitlab :base-url (:url srv) :token-file (token-file "gl-tok")
               :project-aliases {"server" "grp/server"}}
          a (tickets/adapter cfg)
          h (githost/adapter cfg)]
      (let [ts ((:search a) {"project_id" "grp/app"} {})]
        (is (= ["grp/app#1" "grp/app#2"] (map :id ts)))
        (is (= ["grp/app" "grp/app"] (map :project ts))))
      (is (= "gl-tok" (get-in (first @(:requests srv)) [:headers "private-token"])))
      (is (= :merged (:state ((:mr-info h) "server!12"))))
      (is (= "grp/server!12" ((:ref-key h) (str (:url srv) "/grp/server/-/merge_requests/12"))))
      (is (= "grp/server!12" ((:ref-key h) "server!12")))
      (is (str/includes? (:error ((:mr-info h) "nope!3")) "unknown project nope")))))

(deftest gitlab-project-search
  (tu/with-fake-server
    [srv (fn [{:keys [method uri query]}]
           (let [{:strs [search page]} (tu/query-params query)]
             (case [method uri]
               [:get "/api/v4/projects"]
               (case page
                 "1" [200 [{:name search :path_with_namespace "group/widget-docs"}
                           {:path_with_namespace "group/sub/widget"}] {"X-Next-Page" "2"}]
                 "2" [200 [{:path_with_namespace "group/sub/widget"}
                           {:path_with_namespace "group-other/widget"}
                           {:path_with_namespace "group/new"}]])
               [:get "/api/v4/groups/group/projects"] [200 [{:path_with_namespace "group/sub/widget"}]]
               [:get "/api/v4/projects/group%2Fsub%2Fwidget/merge_requests/12"] [200 {:iid 12}]
               [:get "/api/v4/projects/group%2Fnew/merge_requests/12"] [200 {:iid 12}]
               [404 {}])))]
    (let [cfg {:adapter :gitlab :base-url (:url srv)}
          host (githost/adapter cfg)
          lookup (:mr-info host)
          full "group/sub/widget!12"
          url (str (:url srv) "/group/sub/widget/-/merge_requests/12")
          alias (githost/adapter (assoc cfg :project-aliases {"widget" "group/new"}))]
      (is (nil? ((:ref-key host) "widget!12")))
      (is (empty? @(:requests srv)))
      (is (= full (:ref (lookup full)) (:ref (lookup url))))
      (is (= "group/new!12" (:ref ((:mr-info alias) "widget!12"))))
      (is (not-any? #(= "/api/v4/projects" (:uri %)) @(:requests srv)))
      (is (str/includes? (:error (lookup "widget!12")) "group-other/widget, group/sub/widget"))
      (is (= ["widget" "widget"]
             (mapv #(get (tu/query-params (:query %)) "search") (drop 3 @(:requests srv)))))
      (is (str/includes? (:error (lookup "docs!12")) "unknown project docs"))
      (is (= "group/new!12" (:ref (lookup "new!12"))))
      (is (= full (:ref ((:mr-info (githost/adapter (assoc cfg :project-namespace "group"))) "widget!12"))))
      (is (nil? ((:ref-key host) "new!12")) "live discovery never changes offline keys")
      (is (every? #(= :get (:method %)) @(:requests srv))))))

(deftest gitlab-project-search-scope
  (tu/with-fake-server
    [srv (fn [{:keys [uri query]}]
           (let [{:strs [page include_subgroups]} (tu/query-params query)]
             (case uri
               ;; Endless matches, as on gitlab.com. Page 1 already has one with the right slug.
               "/api/v4/projects" [200 [{:path_with_namespace "other/widget"}]
                                   {"X-Next-Page" (str (inc (parse-long page)))}]
               "/api/v4/groups/group%2Fsub/projects"
               [200 (if (= "true" include_subgroups) [{:path_with_namespace "group/sub/deep/widget"}] [])]
               "/api/v4/users/alice/projects" [200 [{:path_with_namespace "alice/widget"}]]
               "/api/v4/groups/broken/projects" [500 {}]
               ("/api/v4/projects/group%2Fsub%2Fdeep%2Fwidget/merge_requests/12"
                "/api/v4/projects/alice%2Fwidget/merge_requests/12") [200 {:iid 12}]
               [404 {}])))]
    (let [lookup (fn [namespace]
                   (reset! (:requests srv) [])
                   ((:mr-info (githost/adapter {:adapter :gitlab :base-url (:url srv)
                                                :project-namespace namespace}))
                    "widget!12"))
          searched-all? #(some (fn [r] (= "/api/v4/projects" (:uri r))) @(:requests srv))]
      (is (= "group/sub/deep/widget!12" (:ref (lookup "group/sub"))))
      (is (not (searched-all?)))
      (is (= "alice/widget!12" (:ref (lookup "alice"))) "a user namespace")
      (is (not (searched-all?)))
      (is (str/includes? (:error (lookup "missing")) "unknown project widget"))
      (is (not (searched-all?)))
      (is (str/includes? (err-text #(lookup "broken")) "HTTP 500"))
      (let [{:keys [error]} (lookup nil)]
        (is (str/includes? error "too many GitLab projects match widget"))
        (is (str/includes? error ":project-namespace"))
        (is (= 5 (count @(:requests srv))))))))

(deftest query-text-forms
  (is (= {"assigned_to_id" "me" "status_id" "2"}
         (tickets/query-map " {\"assigned_to_id\":\"me\",\"status_id\":\"2\"} ")))
  (is (= {"query_id" 12} (tickets/query-map "{\"query_id\":12}")))
  (is (= {:state "opened"} (tickets/query-map "{:state \"opened\"}")))
  (is (= {"search" "a=b" "labels" ""} (tickets/query-map "search=a=b&labels=")))
  (is (= {"project_id" "p" "status_id" "open"} (tickets/query-map "project_id=p&status_id=open")))
  (is (= {"query_id" 12} (tickets/query-map "{\"query_id\" 12}")))
  (testing "a trailing or doubled & adds no filter"
    (is (= {"a" "b"} (tickets/query-map "a=b&")))
    (is (= {"a" "b" "c" "d"} (tickets/query-map "&a=b&&c=d")))))

(deftest query-percent-encoding
  (let [err (java.io.StringWriter.)]
    (binding [*err* err]
      (is (= {"created_on" ">=2026-01-31" "search" "50%"}
             (tickets/query-map "created_on=>=2026-01-31&search=50%")))
      (is (= {"search" "%20"} (tickets/query-map "{\"search\":\"%20\"}")))
      (is (empty? (str err)))
      (is (= {"status_id" "*" "created_on" "%3E%3d2026-01-31"}
             (tickets/query-map "status_id=*&created_on=%3E%3d2026-01-31")))
      (is (re-find #"--query.*unencoded.*created_on=>=2026-01-31" (str err)))
      (is (= {"search" "C++%20at 50%"} (tickets/query-map "search=C++%20at 50%")))
      (is (str/includes? (str err) "search=C++ at 50%")))))

(deftest query-values-must-be-single
  (doseq [q ["{\"labels\":[\"bug\",\"ui\"]}" "{:labels [\"bug\" \"ui\"]}" {:labels ["bug" "ui"]}
             "{\"not\":{\"labels\":\"bug\"}}"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"(labels|not) must be a single value"
                          (tickets/query-map q)) (str q)))
  (is (= {"labels" "bug,ui"} (tickets/query-map "{\"labels\":\"bug,ui\"}"))))

(deftest invalid-query-text
  (doseq [q ["{" "{\"state\":}" "{:state}" "{} extra" "{} {}" "[]" "broken" "state=open&bad" "=open" "" "&"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"--query.*JSON object.*EDN map.*key=value.*status_id=open&project_id=proj-a"
                          (tickets/query-map q)) q)))

(deftest redmine-recorded-fixtures
  ;; Responses recorded from a real Redmine by `bb it redmine --record`.
  (tu/with-fake-server [srv (fn [r]
                              (let [f (str "redmine/get-" (str/replace (subs (:uri r) 1) #"[^A-Za-z0-9]+" "-") ".json")
                                    there? #(fs/exists? (fs/path tu/repo-root "test" "resources" "fixtures" %))
                                    ids (get (tu/query-params (:query r)) "issue_id")]
                                (cond
                                  ;; A batch read by issue_id: built from the recorded single reads.
                                  ids (let [is (keep #(let [g (str "redmine/get-issues-" % "-json.json")]
                                                        (when (there? g) (:issue (tu/fixture g))))
                                                     (str/split ids #","))]
                                        [200 {:issues is :total_count (count is) :offset 0 :limit 100}])
                                  (there? f) [200 (tu/fixture f)]
                                  :else [404 {:errors ["Not found"]}])))]
    (let [a (tickets/adapter {:adapter :redmine :base-url (:url srv) :token-file (token-file "k")})
          [t1 t2 t9] ((:get-tickets a) ["#1" "#2" "#9"])]
      (is (= {:id "#1" :title "Login fails" :status "In Progress" :status-category :in-progress
              :version "9.0"}
             (select-keys t1 [:id :title :status :status-category :version])))
      (testing "the last note is the last journal with text, not the last change"
        (is (= "found it" (some #(when (= (:author (:last-note t1)) (get-in % [:user :name])) (:notes %))
                                (:journals (:issue (tu/fixture "redmine/get-issues-1-json.json")))))))
      (is (= :done (:status-category t2)))
      (is (:missing t9))
      (is (= 1 ((:whoami a)))))))

(deftest gitlab-recorded-fixtures
  ;; Responses recorded from a real GitLab CE by `bb it gitlab --record`. The fake serves the
  ;; recorded file for a path, whatever the query.
  (tu/with-fake-server [srv (fn [r]
                              (let [uri (str/replace (:uri r) "/projects/2/" "/projects/grp%2Fserver/")
                                    f (str "gitlab/get-" (str/replace (subs uri 1) #"[^A-Za-z0-9]+" "-") ".json")]
                                (if (fs/exists? (fs/path tu/repo-root "test" "resources" "fixtures" f))
                                  [200 (tu/fixture f) {"X-Next-Page" ""}]
                                  [404 {:message "404 Not found"}])))]
    (let [cfg {:adapter :gitlab :base-url (:url srv) :token-file (token-file "t") :project "grp/app"
               :project-aliases {"server" "grp/server"}}
          a (tickets/adapter cfg)
          h (githost/adapter cfg)
          [t1 t2] ((:get-tickets a) ["#1" "grp/app#2"])
          notes (tu/fixture "gitlab/get-api-v4-projects-grp-2Fapp-issues-1-notes.json")]
      (is (= {:id "grp/app#1" :title "Login fails" :status "opened" :status-category :todo :version "9.0"}
             (select-keys t1 [:id :title :status :status-category :version])))
      (testing "notes include system notes; the last note is the newest by a person"
        (is (some :system notes))
        (is (= "found it" (:body (first notes))))
        (is (= (get-in (first notes) [:author :username]) (:author (:last-note t1)))))
      (is (= :done (:status-category t2)))
      (is (= [:opened :opened :closed :merged] (map #(:state ((:mr-info h) (str "server!" %))) [1 2 3 4])))
      (is (:draft ((:mr-info h) "server!2")))
      (is (= #{"grp/server!1" "grp/server!2"} (set (map :ref ((:my-open-mrs h))))))
      (is (= "root" ((:whoami a)))))))
