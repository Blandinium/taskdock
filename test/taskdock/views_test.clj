(ns taskdock.views-test
  "refs, tickets, mrs, link checks, MR states in status, the lookup cache and -q, agent spawn:
  through the CLI, against fake Jira, GitLab and GitHub servers on localhost."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.githost.core :as githost]
            [taskdock.lookups :as lookups]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]))

(defn- issue
  "A Jira issue in the search response shape."
  [k summary status-cat status version]
  {:key k :fields {:summary summary
                   :status {:name status :statusCategory {:key status-cat}}
                   :fixVersions (if version [{:name version}] [])
                   :comment {:comments [{:author {:displayName "Bob Example"} :created "2026-12-04T10:00:00.000+0100"}]}}})

(def jira-issues
  {"PROJ-1" (issue "PROJ-1" "Login fails" "indeterminate" "In Progress" "9.0")
   "PROJ-2" (issue "PROJ-2" "Old bug" "done" "Done" "9.0")
   "PROJ-3" (issue "PROJ-3" "Export slow" "new" "To Do" "9.10")
   "PROJ-4" (issue "PROJ-4" "Docs" "new" "To Do" "9.9")
   "PROJ-5" (issue "PROJ-5" "No version yet" "new" "To Do" nil)})

(def mrs
  {"grp/server!12" {:iid 12 :state "merged" :merged_at "2026-12-05T09:00:00Z" :title "Fix login" :references {:full "grp/server!12"}}
   "grp/server!13" {:iid 13 :project_id 43 :state "opened" :user_notes_count 0 :head_pipeline nil
                    :draft true :title "Speed up" :references {:full "grp/server!13"}}
   "grp/server!14" {:iid 14 :state "closed" :title "Deploy" :references {:full "grp/server!14"}}})

(defn- handler
  "A fake Jira (search by `key in (...)` or by any other JQL) and a fake GitLab on one port."
  [r]
  (let [uri (:uri r)]
    (cond
      (= "/rest/api/3/search/jql" uri)
      (let [jql (get-in r [:json :jql])
            ks (if-let [[_ in] (re-find #"key in \(([^)]*)\)" jql)] (map #(str/replace % "\"" "") (str/split in #","))
                       (sort (keys jira-issues)))]
        [200 {:issues (vec (keep jira-issues ks)) :isLast true}])

      (str/starts-with? uri "/api/v4/projects/")
      (let [[_ p n] (re-find #"/api/v4/projects/(.+)/merge_requests/(\d+)" uri)
            p (java.net.URLDecoder/decode p "UTF-8")]
        (if-let [m (get mrs (str p "!" n))] [200 m] [404 {:message "404 Not found"}]))

      (= "/api/v4/merge_requests" uri) [200 [(get mrs "grp/server!13")] {"X-Next-Page" ""}]
      :else [404 {:message "no route"}])))

(defn- ws-with [url]
  (tu/make-ws {:config {:tickets {:adapter :jira :base-url url :email "alice@example.com"
                                  :token-env "PATH"   ; any set env var: the fake ignores auth
                                  :query "project = PROJ ORDER BY Rank"}
                        :git-host {:adapter :gitlab :base-url url :token-env "PATH"
                                   :project-aliases {"server" "grp/server"}}}}))

(deftest refs-tickets-mrs-status
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            a (add! root "Fix login" "--ticket" "PROJ-1" "--mr" "server!12")
            _b (add! root "Old work" "--ticket" "PROJ-2")
            c (add! root "Speed up" "--mr" "server!13")]
        (testing "refs"
          (let [r (run-cli "refs" "--root" root a)]
            (is (zero? (:exit r)) (:err r))
            (is (re-find #"PROJ-1\s+ticket\s+In Progress\s+Login fails" (:out r)) (:out r))
            (is (re-find #"server!12\s+mr\s+MERGED 2026-12-05" (:out r)) (:out r)))
          (let [d (json/parse-string (:out (run-cli "refs" "--root" root a "--json")) true)]
            (is (= ["PROJ-1"] (map :ref (:tickets d))))
            (is (= "merged" (:state (first (:mrs d)))))))
        (testing "tickets: by version, numeric order, items that cover them, done candidates"
          (let [r (run-cli "tickets" "--root" root)
                out (:out r)]
            (is (zero? (:exit r)) (:err r))
            (is (< (str/index-of out "## 9.0: 1 open") (str/index-of out "## 9.9: 1 open")
                   (str/index-of out "## 9.10: 1 open") (str/index-of out "## No version: 1 open"))
                out)
            (is (re-find #"\| PROJ-1 \| In Progress \| 2026-12-04 Bob Example \| T1 \| Login fails \|" out) out)
            (is (str/includes? out "## Items whose tickets are all done or closed: 1"))
            (is (re-find #"\| T2 \| PROJ-2 \| Old work \|" out)))
          (let [out (:out (run-cli "tickets" "--root" root "--versions" "9.9,9.1"))]
            (is (str/includes? out "## 9.1: 0 open"))
            (is (str/includes? out "Not shown: 9.0 2, 9.10 1, no version 1") out))
          (testing "--versions is repeatable and takes comma lists"
            (let [out (:out (run-cli "tickets" "--root" root "--versions" "9.9" "--versions" "9.1,9.9"))]
              (is (< (str/index-of out "## 9.9: 1 open") (str/index-of out "## 9.1: 0 open")) out)
              (is (str/includes? out "Not shown: 9.0 2, 9.10 1, no version 1") out))))
        (testing "mrs"
          (let [out (:out (run-cli "mrs" "--root" root))]
            (is (re-find #"grp/server!13\s+draft\s+T3\s+Speed up" out) out)
            (is (not (str/includes? out "T1")) out)))
        (testing "status: MR states of blocked items, UNBLOCKED? when all merged"
          (run-cli "block" "--root" root a "--reason" "waits on review of server!12" "--by" "alice")
          (run-cli "block" "--root" root c "--reason" "waits on server!13" "--by" "alice")
          (let [out (:out (run-cli "status" "--root" root))]
            (is (re-find #"MRs: server!12 MERGED 2026-12-05\s+<-- UNBLOCKED\?" out) out)
            (is (str/includes? out "MRs: server!13 opened (draft)") out)
            (is (= 1 (count (re-seq #"UNBLOCKED" out))))))
        (testing "-q uses the cache only: no request reaches the server"
          (let [before (count @(:requests srv))
                r (run-cli "refs" "--root" root a "-q")]
            (is (zero? (:exit r)))
            (is (str/includes? (:out r) "MERGED"))
            (is (= before (count @(:requests srv))))
            (is (re-find #"T4.*not cached|not cached" (:out (run-cli "refs" "--root" root (add! root "new" "--ticket" "PROJ-4" "-q") "-q"))))
            (is (= before (count @(:requests srv))))))
        (testing "a fresh cache is used without -q too"
          (let [before (count @(:requests srv))]
            (run-cli "refs" "--root" root a)
            (is (= before (count @(:requests srv))))))))))

(deftest mrs-with-only-merged-or-closed-refs
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            _ (add! root "Add export page" "--mr" "server!12")
            active (add! root "Fix login" "--mr" "server!12")
            blocked (add! root "Check deployment" "--mr" "server!14")
            mixed (add! root "Follow up" "--mr" "server!12,server!13")]
        (is (zero? (:exit (run-cli "claim" active "--start" "--root" root "--by" "alice"))))
        (is (zero? (:exit (run-cli "block" blocked "--reason" "Waiting for review" "--root" root "--by" "alice"))))
        (is (zero? (:exit (run-cli "claim" mixed "--start" "--root" root "--by" "bob"))))
        (let [out (:out (run-cli "mrs" "--root" root))
              data (json/parse-string (:out (run-cli "mrs" "--root" root "-q" "--json")) true)]
          (is (str/includes? out "ITEMS WITH ALL MRS MERGED OR CLOSED (2)") out)
          (is (not (str/includes? out "Add export page")) out)
          (is (re-find #"T2\s+in-progress\s+Fix login\s+server!12 MERGED 2026-12-05" out) out)
          (is (re-find #"T3\s+blocked\s+Check deployment\s+server!14 closed" out) out)
          (is (= [[active "in-progress"] [blocked "blocked"]]
                 (mapv (juxt :id :state) (:all-closed data)))))))))

(deftest done-with-shared-mr
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            cli #(apply run-cli "--root" root %&)
            show #(json/parse-string (:out (cli "show" % "--json")) true)
            a (add! root "First" "--mr" "grp/server!13")
            b (add! root "Second" "--produced-mr" "server!12,server!13")
            c (add! root "Third")
            close #(apply cli "done" "--by" "alice" "--produced-mr" "server!13" %&)
            run #(close "--items" "T1-T2,t01" "--items" "2,3" "--result" %)]
        (is (zero? (:exit (cli "claim" c "--by" "bob"))))
        (is (= 3 (:exit (run "Ready"))))
        (is (zero? (:exit (cli "block" c "--by" "bob" "--reason" "Waiting"))))
        (doseq [bad ["T3-T2" "T99" "OPS1" "T1-OPS1" "bad"]]
          (is (pos? (:exit (close a bad "--result" "Ready")))))
        (doseq [bad ["-" "bad" "server!99" "server!12,server!13"]]
          (is (= 1 (:exit (cli "done" a b "--produced-mr" bad "--result" "Ready")))))
        (is (= "open" (:state (show a))))
        (let [transition files/transition!
              partial (with-redefs [files/transition!
                                    (fn [ws id opts]
                                      (if (= b id) (throw (ex-info "interrupted" {}))
                                          (transition ws id opts)))]
                        (run "Ready"))]
          (is (= 1 (:exit partial)))
          (is (= (:path (show a)) (:out partial)))
          (is (str/includes? (:err partial) b)))
        (let [before (slurp (:path (show a)))]
          (is (= 3 (:exit (run "Different"))))
          (is (= "open" (:state (show b))))
          (is (= "blocked" (:state (show c))))
          (let [r (binding [*in* (java.io.StringReader. "Ready\n")]
                    (close "T1,T2" "T2-T3" "--result-file" "-"))]
            (is (zero? (:exit r)) (:err r))
            (is (= (mapv (comp :path show) [b c]) (str/split-lines (:out r)))))
          (is (= [0 ""] ((juxt :exit :out) (run "Ready"))))
          (is (= before (slurp (:path (show a))))))
        (doseq [[id refs] [[a ["grp/server!13"]] [b ["server!12" "server!13"]] [c ["server!13"]]]
                :let [it (show id)]]
          (is (= refs (:related it) (:produced-mrs it)))
          (is (= "done" (:state it)))
          (is (str/ends-with? (:result it) ": Ready")))
        (is (every? #(= :get (:method %)) @(:requests srv)))))))

(deftest done-checks-merge-policy
  (tu/with-isolated-config
    (tu/with-fake-server [srv (fn [req]
                                (let [[status body] (handler req)]
                                  [status (assoc body :web_url "https://git.example.com/grp/server/-/merge_requests/12")]))]
      (let [root (tu/make-ws {:config {:done-at :mr-merged
                                       :git-host {:adapter :gitlab :base-url (:url srv) :token-env "PATH"}}})
            foreign "https://other.example.com/grp/server/-/merge_requests/12"
            id (add! root "Wait for merge" "--mr" foreign)
            close #(run-cli "done" "--root" root id "--result" "Ready" "--produced-mr" %)]
        (is (= 1 (:exit (close foreign))))
        (is (= 3 (:exit (close "grp/server!13"))))
        (is (zero? (:exit (close "grp/server!12"))))
        (let [it (json/parse-string (:out (run-cli "show" "--root" root id "--json")) true)]
          (is (= ["grp/server!12"] (:produced-mrs it)))
          (is (= [foreign "grp/server!12"] (:related it))))))))

(deftest mrs-use-produced-refs-for-completion
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            cli #(apply run-cli "--root" root %&)
            data #(json/parse-string (:out (apply cli "--json" %&)) true)
            active (add! root "Export" "--mr" "server!13,server!12")
            blocked (add! root "Wait for server!13" "--produced-mr" "server!14")
            pending (add! root "Pending" "--mr" "server!12" "--produced-mr" "server!13")
            prerequisite (add! root "Planning" "--mr" "server!12" "--produced-mr" "-")]
        (is (zero? (:exit (cli "claim" active "--start" "--by" "alice"))))
        (doseq [id [blocked pending prerequisite]]
          (is (zero? (:exit (cli "block" id "--reason" "Waiting" "--by" "alice")))))
        (is (= [] (:produced-mrs (data "show" prerequisite))))
        (is (= 1 (:exit (cli "link" active "--produced-mr" "server!99"))))
        (is (nil? (:produced-mrs (data "show" active))))
        (is (= ["server!12"] (:produced-mrs (data "link" active "--produced-mr" "server!12"))))
        (is (= ["server!12" "server!14"]
               (:produced-mrs (data "link" active "--produced-mr" "server!12,server!14"
                                    "--produced-mr" "server!14"))))
        (is (= ["server!13" "server!12" "server!14"] (:related (data "show" active))))
        (let [result (data "mrs")
              summary (:all-closed result)]
          (is (= [active blocked] (mapv :id summary)))
          (is (= [["server!12" "server!14"] ["server!14"]]
                 (mapv #(mapv :ref (:mrs %)) summary)))
          (is (= #{active blocked pending} (set (get-in result [:mrs 0 :items])))))))))

(deftest tickets-and-mrs-over-workspaces
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [cfg (fn [url] {:tickets {:adapter :jira :base-url url :email "alice@example.com" :token-env "PATH"
                                     :query "project = PROJ ORDER BY Rank"}
                           :git-host {:adapter :gitlab :base-url url :token-env "PATH"
                                      :project-aliases {"server" "grp/server"}}})
            me (tu/make-ws {:name "me" :config (cfg (:url srv))})
            infra (tu/make-ws {:prefix "OPS" :name "infra" :config (cfg (:url srv))})
            _bare (tu/make-ws {:prefix "B" :name "bare"})
            _ (add! me "Fix login" "--ticket" "PROJ-1")
            _ (add! infra "Login infra" "--ticket" "PROJ-1" "--mr" "server!13")
            _ (add! infra "Old work" "--ticket" "PROJ-2")]
        (testing "tickets: one block for both, the items of both workspaces"
          (let [r (run-cli "tickets" "--all-workspaces" "--root" me)
                out (:out r)]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? out (str "== me, infra (jira " (:url srv) ")")) out)
            (is (= 1 (count (re-seq #"== " out))) "workspaces without a ticket system are left out")
            (is (re-find #"\| PROJ-1 \| In Progress \| [^|]+ \| T1, OPS1 \|" out) out)
            (is (re-find #"\| OPS2 \| PROJ-2 \| Old work \|" out) out))
          (let [d (json/parse-string (:out (run-cli "tickets" "--all-workspaces" "--root" me "--json")) true)]
            (is (= [["me" "infra"]] (map :workspaces d)))))
        (testing "without the flag: this workspace's items only"
          (is (re-find #"\| PROJ-1 \| In Progress \| [^|]+ \| T1 \|" (:out (run-cli "tickets" "--root" me)))))
        (testing "mrs: one block per git host"
          (let [out (:out (run-cli "mrs" "--all-workspaces" "--root" me))]
            (is (str/includes? out (str "== me, infra (gitlab " (:url srv) ")")) out)
            (is (re-find #"grp/server!13\s+draft\s+OPS1\s+Speed up" out) out)))))))

(deftest tickets-offline-without-cache-exits-2
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))]
        (is (= 2 (:exit (run-cli "tickets" "--root" root "-q"))))
        (is (empty? @(:requests srv)))))))

(deftest github-issue-confirmed-as-pr
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri]}]
             (case uri
               "/repos/owner/repo/issues/6"
               [200 {:number 6 :title "Review" :state "open" :comments 0
                     :repository_url "https://api.github.com/repos/owner/repo"
                     :pull_request {:url "https://example.com/owner/repo/pull/6"}}]
               "/repos/owner/repo/pulls/6"
               [200 {:number 6 :title "Review" :state "open" :base {:repo {:full_name "owner/repo"}}}]
               [404 {:message "no route"}]))]
      (let [cfg {:adapter :github :base-url (:url srv)}
            root (tu/make-ws {:config {:tickets cfg :git-host cfg}})]
        (doseq [title ["Review owner/repo#6" "Review owner/repo#6 and owner/repo/pull/6"]]
          (let [id (add! root title)
                result (run-cli "--root" root "refs" id "--json")
                data (json/parse-string (:out result) true)]
            (is (empty? (:tickets data)))
            (is (= [["owner/repo/pull/6" "owner/repo/pull/6" "opened"]]
                   (mapv (juxt :ref :key :state) (:mrs data))))))))))

(deftest tickets-with-only-a-closed-issue
  (tu/with-isolated-config
    (let [issue {:number 1 :title "Fixed bug" :state "closed"
                 :repository_url "https://api.github.com/repos/owner/repo"}]
      (tu/with-fake-server
        [srv (fn [{:keys [uri]}]
               (case uri
                 "/search/issues" [200 {:items [issue] :total_count 1}]
                 [404 {:message "no route"}]))]
        (let [root (tu/make-ws {:config {:tickets {:adapter :github :base-url (:url srv)}}})
              r (run-cli "tickets" "--root" root "--query" "repo:owner/repo is:issue")
              out (:out r)]
          (is (zero? (:exit r)) (:err r))
          (is (str/includes? out "## No version: 0 open") out)
          (is (str/includes? out "| owner/repo#1 | closed | - | - | Fixed bug |") out))))))

(deftest tickets-group-by-project-lines
  (tu/with-isolated-config
    (let [issues (mapv (fn [id project]
                         (cond-> {:id id :subject (str "Ticket " id)
                                  :status {:name "New" :is_closed false}}
                           project (assoc :project {:name project})))
                       (range 1 6) ["proj-a" "proj-b" "proj-c" "proj-d" nil])]
      (tu/with-fake-server
        [srv (fn [{:keys [uri]}]
               (case uri
                 "/issues.json" [200 {:issues issues :total_count (count issues)}]
                 "/issue_statuses.json" [200 {:issue_statuses []}]
                 [404 {:errors ["not found"]}]))]
        (let [cfg {:adapter :redmine :base-url (:url srv)
                   :group-by :project :project-lines {"proj-a" "1.0" "proj-b" "2.0" "proj-c" "1.0"}}
              root (tu/make-ws {:config {:tickets cfg}})
              r (run-cli "tickets" "--root" root "--versions" "1.0,2.0")
              out (:out r)]
          (is (zero? (:exit r)) (:err r))
          (is (str/includes? out "## 1.0: 2 open") out)
          (is (str/includes? out "## 2.0: 1 open") out)
          (is (str/includes? out "Not shown: proj-d 1, no project 1") out)
          (let [before (count @(:requests srv))
                cached (run-cli "tickets" "--root" root "-q" "--json")
                data (json/parse-string (:out cached) true)]
            (is (zero? (:exit cached)) (:err cached))
            (is (= ["1.0" "2.0" "proj-d" ""] (mapv :version (:versions data))))
            (is (= ["proj-a" "proj-c"] (mapv :project (get-in data [:versions 0 :tickets]))))
            (is (= before (count @(:requests srv))))))))))

(deftest gitlab-review-list
  (tu/with-isolated-config
    (let [review-mr {:iid 7 :project_id 42 :state "opened" :title "Review docs" :user_notes_count 0
                     :references {:full "grp/lib!7"}}]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query] :as r}]
               (case uri
                 "/api/v4/user" [200 {:id 45 :username "alice"}]
                 "/api/v4/merge_requests"
                 (case (select-keys (tu/query-params query) ["scope" "state" "reviewer_id" "page"])
                   {"scope" "all" "state" "opened" "reviewer_id" "45" "page" "1"}
                   [200 [review-mr] {"X-Next-Page" "2"}]
                   {"scope" "all" "state" "opened" "reviewer_id" "45" "page" "2"}
                   [200 [(assoc (get mrs "grp/server!13") :project_id 43)]]
                   {"scope" "created_by_me" "state" "opened" "page" "1"} [200 []]
                   [400 {:message "wrong list filters"}])
                 "/api/v4/projects/42/merge_requests/7/reviewers"
                 [200 [{:user {:id 45} :state "unreviewed"}]]
                 "/api/v4/projects/43/merge_requests/13/reviewers"
                 [200 [{:user {:id 46} :state "unreviewed"} {:user {:id 45} :state "approved"}]]
                 (handler r)))]
        (let [root (ws-with (:url srv))
              item (add! root "Track review" "--mr" "server!13" "--produced-mr" "-")
              active (add! root "Fix login" "--produced-mr" "server!12")]
          (is (zero? (:exit (run-cli "claim" active "--start" "--root" root "--by" "alice"))))
          (is (str/includes? (:out (run-cli "mrs" "--root" root)) "OPEN MERGE REQUESTS (0)"))
          (is (= 2 (:exit (run-cli "mrs" "--reviewing" "--root" root "-q"))))
          (let [r (run-cli "mrs" "--reviewing" "--root" root)]
            (is (zero? (:exit r)) (:err r))
            (is (not (str/includes? (:out r) "MERGED OR CLOSED")) (:out r))
            (is (not (str/includes? (:out r) "Fix login")) (:out r))
            (is (re-find #"grp/lib!7\s+opened\s+requested\s+-\s+Review docs" (:out r)))
            (is (re-find #"grp/server!13\s+draft\s+approved\s+T1\s+Speed up" (:out r))))
          (let [before (count @(:requests srv))
                hidden (run-cli "mrs" "--reviewing" "--hide-approved" "--root" root "-q")
                invalid (run-cli "mrs" "--hide-approved" "--root" root)
                r (run-cli "mrs" "--reviewing" "--root" root "-q" "--json")
                data (json/parse-string (:out r) true)]
            (is (= 1 (:exit invalid)))
            (is (str/includes? (:err invalid) "--hide-approved only with --reviewing"))
            (is (str/includes? (:out hidden) "OPEN MERGE REQUESTS FOR REVIEW (1)"))
            (is (str/includes? (:out hidden) "grp/lib!7"))
            (is (not (str/includes? (:out hidden) "grp/server!13")))
            (is (zero? (:exit r)) (:err r))
            (is (= [] (:all-closed data)))
            (is (= [["grp/lib!7" "requested" []] ["grp/server!13" "approved" [item]]]
                   (mapv (juxt :ref :review-state :items) (:mrs data))))
            (is (= before (count @(:requests srv))))))))))

(deftest gitlab-authored-mrs
  (tu/with-isolated-config
    (let [mine {:author {:id 45} :created_at "2026-12-01T10:00:00Z"}
          old {:author {:id 46} :created_at "2026-12-01T11:00:00+02:00"}
          new-note (assoc old :created_at "2026-12-01T11:00:00Z")
          event (assoc new-note :system true)
          thread (fn [& notes] {:notes (mapv #(assoc % :resolvable true :resolved false) notes)})
          discussions {1 [(thread old mine event) {:notes [old]} {:notes [event]}
                          {:notes [(assoc new-note :resolvable true :resolved true)]}]
                       2 [(thread old) (thread mine new-note (assoc mine :system true)) {:notes [mine]}]
                       3 [{:notes [new-note]} {:notes [mine]} {:notes [event]}]
                       4 [{:notes [old]}]}
          hit (fn [n]
                {:iid n :project_id 42 :state "opened" :title "Update docs" :author {:id 45}
                 :references {:full (str "grp/server!" n)}
                 :reviewers (when (#{1 5 6} n) [{:id 46 :username "bob"} {:id 47 :username "carol"}])
                 :user_notes_count (if (discussions n) 4 0)})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query]}]
               (if (= "/api/v4/merge_requests" uri)
                 (if (= {"scope" "created_by_me" "state" "opened"}
                        (select-keys (tu/query-params query) ["scope" "state"]))
                   [200 (mapv hit (range 1 9))]
                   [400 {}])
                 (let [[_ number endpoint] (re-matches #"/api/v4/projects/42/merge_requests/(\d+)(?:/(\w+))?" uri)
                       n (some-> number parse-long)]
                   (case endpoint
                     nil [200 {:has_conflicts (= n 7) :sha "head"
                               :head_pipeline {:sha (if (= n 1) "older" "head")
                                               :status (if (#{1 8} n) "failed" "running")}}]
                     "reviewers" (if (= n 6)
                                   [403 {}]
                                   [200 [{:user {:id 46} :state (if (= n 5) "requested_changes" "unreviewed")}
                                         {:user {:id 47} :state "approved"}]])
                     "approvals" [200 {:approved_by [{:user {:id 46}}]}]
                     "discussions" [200 (discussions n)]
                     [404 {}]))))]
        (let [root (ws-with (:url srv))
              item (add! root "Track docs" "--mr" "server!2" "-q")
              r (run-cli "mrs" "--root" root)
              out (:out r)
              cached (run-cli "mrs" "--root" root "--json" "-q")
              rows (:mrs (json/parse-string (:out cached) true))]
          (is (zero? (:exit r)) (:err r))
          (is (re-find #"NEEDS YOU \(6\)\n  grp/server!2\s+opened\s+T1\s+Update docs\s+2 open threads" out) out)
          (is (re-find #"changes requested\s+bob \(requested-changes\), carol \(approved\)" out))
          (is (re-find #"WAITS ON THE REVIEWERS \(2\)\n  grp/server!1.*awaiting review.*\n  grp/server!6.*bob \(approved\), carol \(unknown\)" out))
          (is (= [item] (:items (second rows))))
          (is (re-find #"grp/server!1\s+opened.*no checks yet" out))
          (is (= [[false {}] [true {:open-threads 2}] [true {:general-comments 1}]
                  [true {:general-comments 1}] [true {:changes-requested true}] [false {}]
                  [true {:conflicts true}] [true {:failed-checks true}]]
                 (mapv (juxt :needs-you :review-reasons) rows)))
          ;; List, details, assigned reviewers, one approval fallback and only nonempty discussions.
          (is (= (+ 1 8 3 1 4) (count @(:requests srv)))))))))

(deftest github-authored-mrs
  (tu/with-isolated-config
    (let [mine {:author {:login "alice"} :createdAt "2026-12-01T10:00:00Z"}
          other {:author {:login "bob"} :createdAt "2026-12-01T11:00:00Z"}
          summary {:author {:login "bob"} :submittedAt (:createdAt other) :state "COMMENTED" :body "Review details"}
          thread {:id "thread" :isResolved false :comments {:nodes [mine other]}}
          pr (fn [n]
               {:state (if (= n 6) "MERGED" "OPEN") :author {:login "alice"} :title "Update docs"
                :mergeable (if (= n 1) "CONFLICTING" "MERGEABLE")
                :statusCheckRollup {:state (if (= n 1) "FAILURE" "PENDING")}
                :reviewRequests {:nodes (case n
                                          1 [{:requestedReviewer {:login "carol"}}]
                                          7 [{:requestedReviewer {:login "bob"}}]
                                          [])}
                :latestOpinionatedReviews {:nodes (case n
                                                    (1 7) [{:author {:login "bob"} :state "CHANGES_REQUESTED"}]
                                                    2 [{:author {:login "bob"} :state "APPROVED"}]
                                                    [])}
                :reviews {:nodes (case n
                                   2 [(assoc summary :state "APPROVED" :body "") (dissoc summary :submittedAt)]
                                   3 [summary]
                                   7 [(assoc summary :body "")]
                                   [])}
                :comments (case n
                            2 {:nodes [mine (assoc other :createdAt (:createdAt mine))]}
                            4 {:nodes [mine] :pageInfo {:hasNextPage true :endCursor "more"}}
                            {:nodes []})
                :reviewThreads {:nodes (case n
                                         1 [thread]
                                         2 [(assoc thread :isResolved true)
                                            (assoc-in thread [:comments :pageInfo] {:hasNextPage true :endCursor "reply"})]
                                         5 [(assoc-in thread [:comments :nodes] [other (assoc mine :state "PENDING")])]
                                         [])}})
          result #(vector 200 {:data {:repository {:pullRequest %}}})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query json]}]
               (case uri
                 "/search/issues"
                 (if (= "is:pr is:open author:@me" (get (tu/query-params query) "q"))
                   [200 {:items (for [n [1 2 3 4 5 6 7 1]]
                                  {:number n :repository_url "https://api.example.com/repos/org/app"})}]
                   [400 {}])
                 "/graphql"
                 (let [{:keys [number after]} (:variables json)]
                   (case after
                     "reply" [200 {:data {:node {:comments {:nodes [mine]}}}}]
                     "more" (result {:comments {:nodes [other]}})
                     (if (every? #(str/includes? (:query json) %)
                                 ["reviewThreads" "reviewRequests" "comments" "submittedAt" "body"
                                  "latestOpinionatedReviews" "mergeable" "statusCheckRollup"])
                       (result (pr number))
                       [400 {}])))
                 [404 {}]))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})
              r (run-cli "mrs" "--root" root "--json")
              rows (:mrs (json/parse-string (:out r) true))
              out (:out (run-cli "mrs" "--root" root "-q"))]
          (is (zero? (:exit r)) (:err r))
          (is (= [[true {:changes-requested true :open-threads 1 :conflicts true :failed-checks true}]
                  [false {}] [true {:general-comments 1}] [true {:general-comments 1}] [true {:open-threads 1}]
                  [true {:changes-requested true}]]
                 (mapv (juxt :needs-you :review-reasons) rows)))
          (is (= [{:username "bob" :state "requested-changes"}] (:reviewers (last rows)))
              "requesting another review does not dismiss an outstanding request for changes")
          (is (= [{:username "bob" :state "requested-changes"} {:username "carol" :state "unreviewed"}]
                 (:reviewers (first rows))))
          (is (re-find #"changes requested, 1 open thread, merge conflict, failed checks" out))
          (is (re-find #"WAITS ON THE REVIEWERS \(1\)\n  org/app/pull/2.*all approved.*bob \(approved\)" out))
          (is (not (str/includes? (:out r) "Review details")))
          ;; One search, one query per distinct PR, two continuations, no calls for -q.
          (is (= 10 (count @(:requests srv)))))))))

(deftest discovered-gitlab-mentions
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [r]
             (if (= "/api/v4/projects" (:uri r))
               [200 [{:path_with_namespace "grp/server"}]]
               (handler r)))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)}}})
            id (add! root "Track server!13")
            both (add! root "Track server!13 and grp/server!13")
            rows #(let [r (apply run-cli "mrs" "--json" "--root" root %&)]
                    (is (zero? (:exit r)) r)
                    (:mrs (json/parse-string (:out r) true)))]
        (is (= [[id both]] (mapv :items (rows))))
        (let [requests @(:requests srv)]
          (is (= [[id both]] (mapv :items (rows "-q"))))
          (is (= requests @(:requests srv))))))))

(deftest unreadable-mr-keeps-the-list
  (tu/with-isolated-config
    (let [status (atom 403)]
      (tu/with-fake-server
        [srv (fn [{:keys [uri]}]
               (let [[_ number endpoint] (re-matches #"/api/v4/projects/42/merge_requests/(\d+)(?:/(\w+))?" uri)]
                 (cond
                   (= "/api/v4/user" uri) [200 {:id 45}]
                   (= "/api/v4/merge_requests" uri)
                   [200 (for [n [1 2]]
                          {:iid n :project_id 42 :state "opened" :title "Update docs" :author {:id 45}
                           :references {:full (str "grp/server!" n)} :user_notes_count (dec n)
                           :head_pipeline nil})]
                   (= ["2" "discussions"] [number endpoint]) [@status {}]
                   (= "reviewers" endpoint) [200 [{:user {:id 45} :state "unreviewed"}]]
                   (= "approvals" endpoint) [200 {:approved_by []}]
                   :else [404 {}])))]
        (let [root (ws-with (:url srv))]
          (add! root "Track docs" "--mr" "server!2" "-q")
          (doseq [flags [[] ["--reviewing"]]
                  :let [mrs #(apply run-cli "mrs" "--root" root (concat flags %&))]]
            (reset! status 403)
            (let [r (mrs)
                  rows (:mrs (json/parse-string (:out (mrs "--json")) true))]
              (is (zero? (:exit r)) (:err r))
              (is (re-find #"grp/server!1\s+opened" (:out r)))
              (is (re-find #"UNREADABLE \(1\)\n  grp/server!2\s+T1\s+Update docs\s+\S.*403" (:out r)) (:out r))
              (is (= [false true] (mapv #(contains? % :error) rows))))
            (is (= 2 (:exit (mrs "-q"))) "a partial list is not cached")
            (testing "an error that concerns every MR fails the command"
              (reset! status 401)
              (is (not (zero? (:exit (mrs))))))))))))

(deftest github-graphql-rate-limit
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri]}]
             (case uri
               "/user" [200 {:id 45 :login "alice"}]
               "/search/issues" [200 {:items [{:number 1 :title "Update docs"
                                               :repository_url "https://api.example.com/repos/org/app"}]}]
               "/graphql" [200 {:errors [{:type "RATE_LIMITED"}]}]
               [404 {}]))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})]
        (doseq [flags [[] ["--reviewing"]]]
          (reset! (:requests srv) [])
          (let [r (apply run-cli "mrs" "--root" root flags)]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "rate limit"))
            (is (= 1 (count (filter #(= "/graphql" (:uri %)) @(:requests srv)))))
            (is (= 2 (:exit (apply run-cli "mrs" "--root" root "-q" flags))))))))))

(deftest github-checks-without-rights
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri json]}]
             (case uri
               "/search/issues"
               [200 {:items (for [n (range 12 0 -1)]
                              {:number n :title "Update docs" :repository_url "https://api.example.com/repos/org/app"})}]
               "/graphql"
               (if (or (= 3 (get-in json [:variables :number]))
                       (str/includes? (:query json) "statusCheckRollup"))
                 [200 {:errors [{:type "FORBIDDEN"}]}]
                 [200 {:data {:repository {:pullRequest {:state "OPEN" :author {:login "alice"} :title "Update docs"
                                                         :mergeable "MERGEABLE"}}}}])
               [404 {}]))]
      (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})
            r (run-cli "mrs" "--root" root)
            rows (:mrs (json/parse-string (:out (run-cli "mrs" "--root" root "--json")) true))]
        (is (zero? (:exit r)) (:err r))
        (is (re-find #"org/app/pull/1 .*no reviewers, checks unknown" (:out r)) (:out r))
        (is (re-find #"UNREADABLE \(1\)\n  org/app/pull/3 .*GraphQL query failed" (:out r)) (:out r))
        (is (= (map #(str "org/app/pull/" %) (range 12 0 -1)) (map :ref rows)) "in the order of the search")
        (is (= #{"unknown" nil} (set (map :checks rows))))))))

(deftest github-unreadable-reviewers
  (let [team {:slug "qa" :organization {:login "org"}}]
    (doseq [[refused hidden reviewers text]
            [[["... on Team"] 1 [] "awaiting review.*1 unreadable reviewer"]
             ;; Only the checks are out of reach, so the team keeps its name.
             [["statusCheckRollup"] nil ["org/qa"] "awaiting review, checks unknown.*org/qa \\(unreviewed\\)"]
             [["... on Team" "statusCheckRollup"] 1 [] "awaiting review, checks unknown.*1 unreadable reviewer"]]]
      (tu/with-isolated-config
        (tu/with-fake-server
          [srv (fn [{:keys [uri json]}]
                 (case uri
                   "/search/issues" [200 {:items [{:number 1 :title "Update docs"
                                                   :repository_url "https://api.example.com/repos/org/app"}]}]
                   "/graphql"
                   (if (some #(str/includes? (:query json) %) refused)
                     [200 {:errors [{:type "FORBIDDEN"}]}]
                     [200 {:data {:repository
                                  {:pullRequest
                                   (cond-> {:state "OPEN" :author {:login "alice"} :title "Update docs"
                                            :mergeable "MERGEABLE"
                                            :reviewRequests
                                            {:nodes [{:requestedReviewer
                                                      (if (str/includes? (:query json) "... on Team") team {})}]}}
                                     (str/includes? (:query json) "statusCheckRollup")
                                     (assoc :statusCheckRollup {:state "SUCCESS"}))}}}])
                   [404 {}]))]
          (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})
                r (run-cli "mrs" "--root" root)
                [row] (:mrs (json/parse-string (:out (run-cli "mrs" "--root" root "-q" "--json")) true))]
            (is (zero? (:exit r)) (:err r))
            (is (re-find (re-pattern text) (:out r)) (:out r))
            (is (= [hidden reviewers] [(:hidden-reviewers row) (map :username (:reviewers row))]))))))))

(deftest github-http-rate-limit
  (doseq [[body headers] [[{} {"Retry-After" "60"}]
                          [{} {"X-RateLimit-Remaining" "0"}]
                          [{:message "You have exceeded a secondary rate limit."} {}]]]
    (tu/with-isolated-config
      (tu/with-fake-server
        [srv (fn [{:keys [uri]}]
               (case uri
                 "/user" [200 {:id 45 :login "alice"}]
                 "/search/issues" [200 {:items [{:number 1 :title "Update docs"
                                                 :repository_url "https://api.example.com/repos/org/app"}]}]
                 "/graphql" [403 body headers]
                 [404 {}]))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})]
          (doseq [flags [[] ["--reviewing"]]
                  :let [r (apply run-cli "mrs" "--root" root flags)]]
            (is (= 1 (:exit r)) r)
            (is (str/includes? (:err r) "rate limit reached"))
            (is (not (str/includes? (:err r) "lacks rights")))))))))

(deftest forget-discovered-mr
  (tu/with-isolated-config
    (let [state (atom "opened")]
      (tu/with-fake-server
        [srv (fn [{:keys [uri]}]
               (case uri
                 "/api/v4/projects" [200 [{:path_with_namespace "grp/widget"}]]
                 "/api/v4/projects/grp%2Fwidget/merge_requests/12"
                 [200 {:iid 12 :state @state :title "Fix login" :references {:full "grp/widget!12"}}]
                 "/api/v4/projects/grp%2Fwidget/merge_requests/13"
                 [200 {:iid 13 :state @state :title "Speed up" :references {:full "grp/widget!13"}}]
                 [404 {}]))]
        (let [hcfg {:adapter :gitlab :base-url (:url srv)}
              root (tu/make-ws {:config {:git-host hcfg}})
              id (add! root "Track widget!12 and widget!13")
              states #(let [r (run-cli "refs" "--root" root id "--json")]
                        (is (zero? (:exit r)) r)
                        (map :state (:mrs (json/parse-string (:out r) true))))]
          (is (= ["opened" "opened"] (states)))
          (reset! state "merged")
          (is (= ["opened" "opened"] (states)) "still cached")
          ;; A write names the MR by its full ref.
          (lookups/forget-mr! {:ws {:root root} :host (githost/adapter hcfg)} "grp/widget!12")
          (is (= ["merged" "opened"] (states))))))))

(deftest gitlab-review-activity
  (tu/with-isolated-config
    (let [before "2026-12-01T09:00:00Z"
          at "2026-12-01T10:00:00Z"
          after "2026-12-01T11:00:00Z"
          mine {:author {:id 45} :created_at at :resolvable true :resolved false}
          reply {:author {:id 46} :created_at after :resolvable true :resolved false}
          resolved (assoc mine :resolved true :resolved_by {:id 46} :resolved_at after)
          discussions {1 [{:notes [(assoc reply :created_at before) mine reply (assoc reply :system true)]}
                          {:notes [reply reply]}]
                       2 [{:notes [resolved (assoc resolved :author {:id 46})]}
                          {:notes [(assoc resolved :resolved_by {:id 45})]}
                          {:notes [(assoc resolved :author {:id 46}) resolved]}]
                       3 [{:notes [(assoc mine :created_at before) reply]}
                          {:notes [(assoc resolved :resolved_at at)]}
                          {:notes [(assoc mine :created_at after)]}]
                       4 [{:notes [(assoc mine :system true) reply]}]
                       5 [{:notes [mine (assoc reply :system true)]}
                          {:notes [(assoc mine :created_at after :system true)]}]}]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query]}]
               (case uri
                 "/api/v4/user" [200 {:id 45}]
                 "/api/v4/merge_requests"
                 [200 (for [n (range 1 41)]
                        {:iid n :project_id 42 :state "opened" :title "Review docs"
                         :user_notes_count (if (contains? discussions n) 3 0)
                         :references {:full (str "grp/lib!" n)}})]
                 (let [[_ number endpoint] (re-matches #"/api/v4/projects/42/merge_requests/(\d+)/(\w+)" uri)
                       n (some-> number parse-long)]
                   (case endpoint
                     "reviewers" (if (= n 6)
                                   [403 {}]
                                   [200 [{:user {:id 45} :state (case n
                                                                  (2 7) "requested_changes"
                                                                  (1 3) "reviewed"
                                                                  8 "unapproved"
                                                                  "unreviewed")}]])
                     "approvals" [200 {:user_has_approved true}]
                     "discussions" [200 (discussions n)]
                     "commits" (cond
                                 (not= n 1) [200 [{:committed_date at}]]
                                 (= "1" (get (tu/query-params query) "page"))
                                 [200 [{:committed_date "2026-12-01T11:00:00+02:00"}
                                       {:committed_date after}] {"X-Next-Page" "2"}]
                                 :else [200 [{:committed_date "2026-12-01T09:30:00-02:00"}]])
                     [404 {}]))))]
        (let [root (ws-with (:url srv))
              r (run-cli "mrs" "--reviewing" "--root" root)
              calls (count @(:requests srv))
              cached (run-cli "mrs" "--reviewing" "--root" root "--json" "-q")
              rows (:mrs (json/parse-string (:out cached) true))]
          (is (zero? (:exit r)) (:err r))
          (is (re-find #"grp/lib!1\s+opened\s+re-check: 2 new commits, 1 reply\s+-\s+Review docs" (:out r)))
          (is (str/includes? (:out r) "changes-requested (re-check: 1 resolved thread)"))
          (is (re-find #"grp/lib!7\s+opened\s+changes-requested\s+-" (:out r)))
          (is (str/includes? (:out r) "waiting on author"))
          (is (= 40 (count rows)))
          (is (= [["re-check" {:new-commits 2 :replies 1}]
                  ["changes-requested" {:resolved-threads 1}]
                  ["waiting-on-author" nil]
                  ["requested" nil]
                  ["waiting-on-author" nil]
                  ["approved" nil]
                  ["changes-requested" nil]
                  ["waiting-on-author" nil]]
                 (mapv (juxt :review-state :review-reasons) (take 8 rows))))
          ;; User and list, reviewers, one approval fallback, five discussions, four commit lists and one extra page.
          (is (= (+ 2 40 1 5 4 1) calls (count @(:requests srv)))))))))

(deftest github-review-list
  (tu/with-isolated-config
    (let [hit (fn [n] {:number n :repository_url "https://api.example.com/repos/org/app"})
          at "2026-12-01T10:00:00Z"
          after "2026-12-01T11:00:00Z"
          review (fn [sha] {:author {:login "alice"} :state "COMMENTED" :commit {:oid sha}
                            :submittedAt at})
          mine {:author {:login "alice"} :publishedAt at}
          reply {:author {:login "bob"} :createdAt after}
          thread {:id "thread" :isResolved false :comments {:nodes [mine reply]}}
          resolved (assoc thread :isResolved true :resolvedBy {:login "bob"})
          pr (fn [n]
               {:state (if (= n 4) "CLOSED" "OPEN") :headRefOid "head" :title "Review changes"
                :reviewRequests {:nodes (when (#{1 2 4 7 11 12 13} n) [{:requestedReviewer {:login "alice"}}])}
                :reviews {:nodes (case n
                                   1 [{:author {:login "alice"} :state "PENDING"}]
                                   2 [(assoc (review "old") :state "CHANGES_REQUESTED")
                                      (assoc (review "head") :state "APPROVED" :author {:login "bob"})]
                                   6 [(assoc (review "old") :state "APPROVED") (review "old")]
                                   7 []
                                   11 [(assoc (review "old") :state "APPROVED")]
                                   13 [(assoc (review "head") :state "CHANGES_REQUESTED")]
                                   (8 9) [(review "old")]
                                   10 [(assoc (review "old") :state "APPROVED")
                                       (assoc (review "head") :state "CHANGES_REQUESTED" :submittedAt after)
                                       (assoc (review "head") :submittedAt after)]
                                   [(review "head")])}
                :comments {:nodes (when (#{7 9} n) [{:author {:login "alice"} :createdAt (if (= n 9) after at)}])}
                :reviewThreads {:nodes (case n
                                         1 [(assoc-in thread [:comments :nodes] [(assoc mine :state "PENDING")])]
                                         3 [(assoc resolved :resolvedBy {:login "alice"})]
                                         5 [(assoc-in thread [:comments :pageInfo] {:hasNextPage true :endCursor "more"})
                                            resolved]
                                         (6 9) [thread]
                                         [])}
                :commits {:nodes [{:commit {:committedDate (if (#{2 6 7 11} n) after at)}}]}})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query json]}]
               (cond
                 (= "/user" uri) [200 {:id 45 :login "alice"}]
                 (= "/search/issues" uri)
                 (case (get (tu/query-params query) "q")
                   "is:pr is:open user-review-requested:@me" [200 {:items (mapv hit [1 2 4 7 11 12 13])}]
                   "is:pr is:open reviewed-by:alice" [200 {:items (mapv hit [2 3 5 6 8 9 10])}]
                   [400 {:message "wrong search"}])
                 (= "/repos/org/app/pulls/2" uri)
                 [200 {:number 2 :state "open" :base {:repo {:full_name "org/app"}}}]
                 (= "/graphql" uri)
                 (let [{:keys [number id after]} (:variables json)]
                   (cond
                     (and (= id "thread") (= after "more")) [200 {:data {:node {:comments {:nodes [reply]}}}}]
                     (and number (every? #(str/includes? (:query json) %)
                                         ["resolvedBy" "publishedAt" "committedDate" "submittedAt"]))
                     [200 {:data {:repository {:pullRequest (pr number)}}}]
                     :else [400 {}]))
                 :else [404 {}]))]
        (let [root (tu/make-ws {:config {:git-host {:adapter :github :base-url (:url srv) :token-env "PATH"}}})
              item (add! root "Track review" "--mr" "org/app/pull/2")
              r (run-cli "mrs" "--reviewing" "--root" root "--json")
              rows (:mrs (json/parse-string (:out r) true))
              out (:out (run-cli "mrs" "--reviewing" "--root" root "-q"))
              hidden (run-cli "mrs" "--reviewing" "--hide-approved" "--root" root "-q" "--json")]
          (is (zero? (:exit r)) (:err r))
          (is (re-find #"org/app/pull/6\s+opened\s+approved\s+-" out))
          (is (str/includes? out "changes-requested (re-check: review requested again, 1 new commit)"))
          (is (re-find #"org/app/pull/10\s+opened\s+changes-requested\s+-" out))
          (is (= (remove #(= "org/app/pull/6" (:ref %)) rows)
                 (:mrs (json/parse-string (:out hidden) true))))
          (is (= [["org/app/pull/1" "requested" nil []]
                  ["org/app/pull/2" "changes-requested" {:new-commits 1 :review-requested true} [item]]
                  ["org/app/pull/7" "re-check" {:new-commits 1} []]
                  ;; Requested again, after an approval and after a comment.
                  ["org/app/pull/11" "re-check" {:new-commits 1} []]
                  ["org/app/pull/12" "requested" nil []]
                  ;; Nothing new except the request itself, after asking for changes.
                  ["org/app/pull/13" "changes-requested" {:review-requested true} []]
                  ["org/app/pull/3" "waiting-on-author" nil []]
                  ["org/app/pull/5" "re-check" {:replies 2 :resolved-threads 1} []]
                  ["org/app/pull/6" "approved" nil []]
                  ["org/app/pull/8" "re-check" {:head-changed true} []]
                  ["org/app/pull/9" "waiting-on-author" nil []]
                  ["org/app/pull/10" "changes-requested" nil []]]
                 (mapv (juxt :ref :review-state :review-reasons :items) rows)))
          (is (= 14 (count (filter #(= "/graphql" (:uri %)) @(:requests srv))))))))))

(deftest link-checks-refs-exist
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            a (add! root "x")]
        (is (zero? (:exit (run-cli "link" "--root" root a "--ticket" "PROJ-1" "--mr" "server!12"))))
        (let [r (run-cli "link" "--root" root a "--ticket" "PROJ-77")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "PROJ-77: no such ticket")))
        (let [r (run-cli "link" "--root" root a "--mr" "server!99")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "server!99: no such merge request")))
        (testing "-q skips the check"
          (is (zero? (:exit (run-cli "link" "--root" root a "--ticket" "PROJ-77" "-q")))))))))

(defn- related-runner
  "For cmd :add or :link, a fn of flag args that writes Related through that command and
  returns {:r result :id id}: add makes a new item; link adds to a new empty item."
  [root pf cmd]
  (fn [& args]
    (case cmd
      :add (let [r (apply run-cli "add" "--root" root "--title" "y" "--prompt-file" pf args)]
             {:r r :id (when (zero? (:exit r)) (str/replace (str (fs/file-name (str/trim (:out r)))) #"\.md$" ""))})
      :link (let [id (add! root "target")]
              {:r (apply run-cli "link" "--root" root id args) :id id}))))

(defn- related-of
  "The Related entries of item id, as show --json gives them: a list."
  [root id]
  (:related (json/parse-string (:out (run-cli "show" "--root" root id "--json")) true)))

(defn- related-line [root id]
  (some #(when (str/starts-with? % "- **Related:**") %)
        (str/split-lines (:out (run-cli "show" "--root" root id)))))

(deftest add-and-link-accept-bare-ticket-refs
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri query]}]
             (case uri
               "/issues.json" (if (= "42" (get (tu/query-params query) "issue_id"))
                                [200 {:issues [{:id 42}]}]
                                [200 {:issues []}])
               "/issues/42.json" [200 {:issue {:id 42}}]
               "/issue_statuses.json" [200 {:issue_statuses []}]
               [404 nil]))]
      (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)}}})
            added (add! root "Track ticket" "--ticket" "42,#42")
            target (add! root "Link ticket")
            r (run-cli "link" "--root" root target "--ticket" "42")]
        (is (= ["#42"] (related-of root added)))
        (is (zero? (:exit r)) (:err r))
        (is (= ["#42"] (related-of root target)))))))

(deftest add-and-link-check-related
  (doseq [cmd [:add :link]]
    (tu/with-isolated-config
      (tu/with-fake-server [srv handler]
        (let [root (ws-with (:url srv))
              other (tu/make-ws {:prefix "OPS" :name "ops"})
              _ (add! other "in another workspace")
              a (add! root "x")
              pf (str (fs/path (fs/parent root) "prompt.txt"))
              _ (spit pf "Prompt")
              run (related-runner root pf cmd)
              ok (fn [& args]
                   (let [{:keys [r id]} (apply run args)]
                     (is (zero? (:exit r)) (str cmd " " args " " (:err r)))
                     (is (= "" (:err r)) (str cmd " " args))
                     (related-of root id)))
              fails (fn [msg & args]
                      (let [{:keys [r]} (apply run args)]
                        (is (= 1 (:exit r)) (str cmd " " args))
                        (is (str/includes? (:err r) msg) (str cmd " " (:err r)))))
              requests #(count @(:requests srv))]
          (testing (str cmd ": --related is text, kept whole, with no check")
            (is (= ["see thread, from Ann"] (ok "--related" "see thread, from Ann")))
            (is (= ["T99"] (ok "--related" "T99")) "id-shaped text with a known prefix")
            (is (= ["OPS9"] (ok "--related" "OPS9")))
            (let [before (requests)]
              (is (= ["PROJ-77"] (ok "--related" "PROJ-77")) "ticket-shaped text, without -q")
              (is (= before (requests)) "no server call")))
          (testing (str cmd ": --ticket and --mr are checked")
            (fails "not a ticket ref: not a ref" "--ticket" "not a ref")
            (fails "not a ticket ref: 42; use PROJ-123" "--ticket" "42")
            (fails "not a merge request ref: not a ref" "--mr" "not a ref")
            (fails "PROJ-77: no such ticket" "--ticket" "PROJ-77")
            (fails "server!99: no such merge request" "--mr" "server!99")
            (let [before (requests)]
              (is (= ["PROJ-77"] (ok "--ticket" "PROJ-77" "-q")))
              (is (= before (requests)) "-q makes no server call")))
          (testing (str cmd ": --related-item must name an item")
            (is (= [a] (ok "--related-item" a)))
            (is (= ["T1"] (ok "--related-item" "t001")) "a raw id is made canonical")
            (is (= ["OPS1"] (ok "--related-item" "ops1")) "an item of a registered workspace")
            (fails "no such item: T99" "--related-item" "T99")
            (fails "no such item: OPS9" "--related-item" "OPS9")
            (fails "no such item: what" "--related-item" "what"))
          (testing (str cmd ": one order, no duplicates")
            (is (= ["PROJ-1" "server!12" "T1" "a, b"]
                   (ok "--related" "a, b" "--related-item" "T1" "--mr" "server!12" "--ticket" "PROJ-1"
                       "--ticket" "PROJ-1" "--related-item" "t1" "--related" "a, b"))))
          (testing (str cmd ": --ticket, --mr and --related-item take comma lists; --related does not")
            (is (= ["PROJ-1" "server!12" "T1" "OPS1" "x, y"]
                   (ok "--ticket" "PROJ-1, PROJ-1" "--mr" "server!12," "--related-item" "t1,ops1"
                       "--related" "x, y")))
            (fails "no such item: T99" "--related-item" "T1,T99"))
          (testing (str cmd ": --related text with a comma is quoted, so it splits back whole")
            (let [{:keys [r id]} (run "--related" "a, b" "--related" "c")]
              (is (zero? (:exit r)) (:err r))
              (is (= "- **Related:** \"a, b\", c" (related-line root id)))
              (is (= ["a, b" "c"] (related-of root id)))))
          (testing (str cmd ": --related text cannot hold a double quote")
            (fails "--related text cannot hold a double quote: say \"hi\"" "--related" "say \"hi\""))
          (when (= cmd :add)
            (testing "a refused add uses up no id"
              (let [n (count (fs/list-dir (fs/path root "open")))]
                (fails "no such item: T99" "--ticket" "PROJ-1" "--related-item" "T99")
                (fails "PROJ-77: no such ticket" "--ticket" "PROJ-77" "--related-item" "T1")
                (is (= n (count (fs/list-dir (fs/path root "open")))))
                (is (str/ends-with? (str/trim (:out (:r (run)))) (str "T" (inc n) ".md"))))))
          (when (= cmd :link)
            (testing "link compares whole entries: it skips a present one with a message, not part of one"
              (let [id (add! root "z" "--ticket" "PROJ-1" "--related" "see thread, from Ann")
                    r (run-cli "link" "--root" root id "--ticket" "PROJ-1" "--related" "see thread, from Ann"
                               "--related" "from Ann" "--related-item" "T1")]
                (is (zero? (:exit r)) (:err r))
                (is (= ["PROJ-1: already in Related" "see thread, from Ann: already in Related"]
                       (str/split-lines (:err r)))
                    "one message per skipped entry; from Ann is new")
                (is (= ["PROJ-1" "see thread, from Ann" "T1" "from Ann"] (related-of root id)))))
            (testing "link refuses an item that names itself"
              (let [r (run-cli "link" "--root" root a "--related-item" (str/lower-case a))]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) (str "--related-item " a ": no item can name itself")) (:err r)))
              (let [r (run-cli "link" "--root" root a "--related-item" (str "OPS1," a))]
                (is (= 1 (:exit r)) "also in a comma list")))
            (let [r (run-cli "link" "--root" root a)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "--related-item ID or --related TEXT") (:err r)))))))))

(deftest add-and-link-keep-refs-they-cannot-check
  (doseq [cmd [:add :link]]
    (tu/with-isolated-config
      (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
            root (ws-with (str "http://127.0.0.1:" port))
            pf (str (fs/path (fs/parent root) "prompt.txt"))
            _ (spit pf "Prompt")
            {:keys [r id]} ((related-runner root pf cmd) "--ticket" "PROJ-1")]
        (is (zero? (:exit r)) (str cmd " " (:err r)))
        (is (str/includes? (:err r) "could not check PROJ-1") (str cmd))
        (is (= ["PROJ-1"] (related-of root id)) (str cmd))))))

(deftest spawn-prints-commands
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:agents {:claude {:cmd ["claude" "--model" "opus"]}}}})]
      ;; TASKDOCK_SPAWN is read from the environment; run as a process to set it.
      (let [r (tu/result (tu/spawn (merge (tu/env) {"TASKDOCK_SPAWN" "print"})
                                   "agent" "spawn" "-n" "2" "claude" "--root" root "--skip" "T3-T5"))]
        (is (zero? (:exit r)) (:err r))
        (is (= 2 (count (re-seq #"claude --model opus 'Read " (:out r)))) (:out r))
        (is (str/includes? (:out r) "--skip T3-T5"))
        (is (str/includes? (:out r) (str "TASKDOCK_ROOT=" root))))
      (is (= 1 (:exit (run-cli "agent" "spawn" "-n" "0" "claude" "--root" root))))
      (is (= 1 (:exit (run-cli "agent" "spawn" "-n" "1" "nosuch" "--root" root)))))))
