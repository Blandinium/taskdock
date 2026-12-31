(ns taskdock.ticket-read-test
  "Ticket reads through the CLI against fake servers for each ticket adapter."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu :refer [run-cli]]))

(defn- workspace [srv config]
  (tu/make-ws {:config {:tickets (assoc config :base-url (:url srv))}}))

(deftest find-combines-terms-before-limiting
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [query]}]
             (let [q (get (tu/query-params query) "q")
                   ids (if (str/includes? q "\"retry\"") [3 1] [3 2])]
               [200 {:items (for [n ids]
                              {:number n :repository_url "https://example.com/repos/org/app"
                               :state "closed" :title "Export\nfailed" :body "retry on timeout"
                               :html_url (str "https://example.com/org/app/issues/" n)})}]))]
      (let [root (workspace srv {:adapter :github :repo "org/app"})
            search #(apply run-cli "ticket" "find" "--root" root "retry" "timeout" "retry" "--limit" "1" %&)
            {:keys [exit out err]} (search)
            data (search "--json")]
        (is (zero? exit) err)
        (is (= ["Matching tickets in project \"org/app\":"
                "org/app#3  closed  org/app  Export failed  https://example.com/org/app/issues/3  matched: \"retry\", \"timeout\""
                "2 more"] (str/split-lines out)))
        (is (= {:tickets [{:id "org/app#3" :status "closed" :project "org/app" :title "Export\nfailed"
                           :url "https://example.com/org/app/issues/3" :terms ["retry" "timeout"]}]
                :project "org/app" :more 2}
               (json/parse-string (:out data) true)))
        (is (= (map #(str "is:issue in:title,body repo:org/app " (pr-str %))
                    ["retry" "timeout" "retry" "timeout"])
               (map #(get (tu/query-params (:query %)) "q") @(:requests srv))))
        (is (every? #(= [:get "/search/issues"] ((juxt :method :uri) %)) @(:requests srv)))))))

(deftest find-github-refuses-incomplete-searches
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [query]}]
             (let [{:strs [q page]} (tu/query-params query)]
               (if (and (str/includes? q "many") (= "1" page))
                 [200 {:total_count 101 :items (mapv #(hash-map :number %) (range 1 101))}]
                 [200 {:incomplete_results true :items []}])))]
      (let [root (workspace srv {:adapter :github :repo "org/app"})]
        (doseq [args [["empty"] ["many" "--limit" "100" "--json"]]]
          (let [r (apply run-cli "ticket" "find" "--root" root args)]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "incomplete"))
            (is (empty? (:out r)))))))))

(deftest find-github-reports-the-search-cap
  (tu/with-isolated-config
    (let [total (atom 1200)]
      (tu/with-fake-server
        [srv (fn [{:keys [query]}]
               (let [page (parse-long (get (tu/query-params query) "page"))
                     start (* 100 (dec page))]
                 [200 {:total_count @total :incomplete_results false
                       :items (for [n (range (inc start) (+ 101 start))]
                                {:number n :repository_url "https://example.com/repos/org/app"
                                 :title "Export" :state "open"})}]))]
        (let [root (workspace srv {:adapter :github :repo "org/app"})
              find! #(apply run-cli "ticket" "find" "--root" root "export" "--limit" %1 %&)
              result #(json/parse-string (:out (find! % "--json")) true)]
          (is (= {:project "org/app" :more 0 :truncated true} (dissoc (result 1000) :tickets)))
          (is (= 10 (count @(:requests srv))))
          (is (str/includes? (:out (find! 1000)) "Search truncated"))
          (is (str/ends-with? (:out (find! 20)) "at least 80 more"))
          (reset! total 1000)
          (is (= {:project "org/app" :more 0} (dissoc (result 1000) :tickets))))))))

(deftest find-gitlab-keeps-project-local-issue-numbers-distinct
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [query]}]
             (let [term (get (tu/query-params query) "search")]
               [200 (for [project (if (= term "retry") [7 9] [9])]
                      {:project_id project :iid 1 :title "Export" :state "opened"})]))]
      (let [root (workspace srv {:adapter :gitlab})
            find! #(-> (run-cli "ticket" "find" "--root" root "retry" "timeout" "--json" "--limit" %)
                       :out (json/parse-string true))]
        (is (= [["7" "#1" ["retry"]] ["9" "#1" ["retry" "timeout"]]]
               (mapv (juxt :project :id :terms) (:tickets (find! 2)))))
        (is (= 1 (:more (find! 1))))))))

(deftest find-redmine-pages-and-restores-search-order
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri query]}]
             (case uri
               "/search.json" [200 {:total_count 2
                                    :results [{:id (if (= "0" (get (tu/query-params query) "offset")) 9 4)}]}]
               "/issues.json" [200 {:issues (for [n [4 9]]
                                              {:id n :subject "Export" :project {:name "Demo"}
                                               :status {:name "Resolved"}})}]
               "/issue_statuses.json" [200 {:issue_statuses []}]))]
      (let [root (workspace srv {:adapter :redmine :create {:project "other"}})
            {:keys [exit out err]} (run-cli "ticket" "find" "retry" "--root" root "--project" "demo")
            [q _ issues] (map #(tu/query-params (:query %)) @(:requests srv))]
        (is (zero? exit) err)
        (is (= "Matching tickets in project \"demo\":" (first (str/split-lines out))))
        (is (= (map #(str "#" % "  Resolved  Demo  Export  " (:url srv) "/issues/" %) [9 4])
               (rest (str/split-lines out))))
        (is (= {"issues" "1" "q" "retry" "id" "demo"} (select-keys q ["issues" "q" "id" "open_issues"])))
        (is (= ["9,4" "*" "demo"] (mapv issues ["issue_id" "status_id" "project_id"])))))))

(defn- many-issues
  "A fake tracker with 1000 matches, 100 a page, for each API that ticket find pages through."
  [{:keys [uri query json]}]
  (let [q (tu/query-params query)
        page (fn [start f] (mapv f (range (inc start) (+ 101 start))))
        jira #(hash-map :key (str "PROJ-" %) :fields {:summary "Export"})]
    (case uri
      "/search/issues"
      [200 {:total_count 1000
            :items (page (* 100 (dec (parse-long (q "page"))))
                         #(hash-map :number % :repository_url "https://example.com/repos/org/app"
                                    :title "Export" :state "open"))}]
      "/rest/api/3/search/jql"
      (let [start (parse-long (:nextPageToken json "0"))]
        [200 (cond-> {:issues (page start jira)}
               (< start 900) (assoc :nextPageToken (str (+ 100 start))))])
      "/rest/api/2/search"
      [200 {:issues (page (:startAt json) jira) :total 1000}]
      "/api/v4/issues"
      (let [n (parse-long (q "page"))]
        [200 (page (* 100 (dec n)) #(hash-map :project_id 7 :iid % :title "Export" :state "opened"))
         {"X-Next-Page" (if (< n 10) (str (inc n)) "")}])
      "/search.json"
      [200 {:total_count 1000 :results (page (parse-long (q "offset")) #(hash-map :id %))}]
      ;; Drop the odd issues, as Redmine does with hits outside the project.
      "/issues.json"
      [200 {:issues (for [id (map parse-long (str/split (q "issue_id") #",")) :when (even? id)]
                      {:id id :subject "Export" :status {:name "New"}})}]
      "/issue_statuses.json" [200 {:issue_statuses []}])))

(deftest find-all-projects-ignores-configured-defaults
  (tu/with-isolated-config
    (doseq [config [{:adapter :jira :deployment :cloud :create {:project "PROJ"}}
                    {:adapter :github :repo "org/app"}
                    {:adapter :gitlab :project "org/app"}
                    {:adapter :redmine :create {:project "demo"}}]]
      (testing (str config)
        (tu/with-fake-server [srv many-issues]
          (let [root (workspace srv config)
                r (run-cli "ticket" "find" "export" "--root" root "--all-projects")
                [search fetch] @(:requests srv)
                q (tu/query-params (:query search))]
            (is (zero? (:exit r)) (:err r))
            (is (= "Matching tickets in all accessible projects:" (first (str/split-lines (:out r)))))
            (case (:adapter config)
              :jira (is (= "text ~ \"export\" ORDER BY updated DESC" (get-in search [:json :jql])))
              :github (is (= "is:issue in:title,body \"export\"" (q "q")))
              :gitlab (is (= ["/api/v4/issues" "all"] [(:uri search) (q "scope")]))
              :redmine (do (is (nil? (q "id")))
                           (is (nil? (get (tu/query-params (:query fetch)) "project_id")))))))))))

(deftest find-stops-paging-at-the-limit
  (tu/with-isolated-config
    (doseq [[config search-uri limit pages more]
            [[{:adapter :jira :deployment :cloud} "/rest/api/3/search/jql" 20 1 80]
             [{:adapter :jira :deployment :cloud} "/rest/api/3/search/jql" 100 2 100]
             [{:adapter :jira :deployment :datacenter} "/rest/api/2/search" 20 1 80]
             [{:adapter :jira :deployment :datacenter} "/rest/api/2/search" 100 2 100]
             [{:adapter :github} "/search/issues" 20 1 80]
             [{:adapter :github} "/search/issues" 100 2 100]
             [{:adapter :gitlab} "/api/v4/issues" 20 1 80]
             [{:adapter :gitlab} "/api/v4/issues" 100 2 100]
             [{:adapter :redmine} "/search.json" 20 1 30]
             [{:adapter :redmine} "/search.json" 60 2 40]]]
      (testing (str config " --limit " limit)
        (tu/with-fake-server [srv many-issues]
          (let [root (workspace srv config)
                find! #(apply run-cli "ticket" "find" "export" "--root" root "--limit" (str limit) %&)
                r (find! "--json")
                data (json/parse-string (:out r) true)]
            (is (zero? (:exit r)) (:err r))
            (is (= pages (count (filter #(= search-uri (:uri %)) @(:requests srv)))))
            (is (= {:project nil} (select-keys data [:project])))
            (is (= [limit more true] [(count (:tickets data)) (:more data) (:truncated data)]))
            (is (= (str "at least " more " more") (last (str/split-lines (:out (find!))))))))))))

(deftest find-jira-quotes-jql-and-reports-no-matches
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [200 {:issues []}])]
      (doseq [deployment [:cloud :datacenter]]
        (let [root (workspace srv {:adapter :jira :deployment deployment :create {:project "IN"}})
              r (run-cli "ticket" "find" "[Export] a\"b: NOT (v1.2" "--root" root "--state" "open")]
          (is (zero? (:exit r)) (:err r))
          (is (= (str "No matching tickets in project \"IN\". "
                      "Use --project to search another project or --all-projects to search all accessible projects.")
                 (str/trim (:out r))))
          (is (= "text ~ \"export a b not v1.2\" AND project = \"IN\" AND statusCategory != Done ORDER BY updated DESC"
                 (get-in (last @(:requests srv)) [:json :jql])))
          (is (str/includes? (:err (run-cli "ticket" "find" "(" "--root" root)) "punctuation only")))))))

(deftest find-gitlab-includes-other-authors-and-checks-flags-before-search
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [200 []])]
      (let [root (workspace srv {:adapter :gitlab :project "org/app"})
            search #(apply run-cli "ticket" "find" "--root" root %&)]
        (doseq [args [[] [" "] ["x" "--limit" "0"] ["x" "--state" "closed"] ["x" "--project" ""]
                      ["x" "--project" "42" "--all-projects"]]]
          (is (= 1 (:exit (apply search args)))))
        (is (= 2 (:exit (search "x" "-q"))))
        (is (empty? @(:requests srv)))
        (is (= {:project "42" :tickets [] :more 0}
               (json/parse-string (:out (search "a & b" "--project" "42" "--state" "open" "--json")) true)))
        (let [{:keys [method uri query]} (first @(:requests srv))]
          (is (= [:get "/api/v4/projects/42/issues"] [method uri]))
          (is (= ["all" "opened" "title,description" "a & b"]
                 (mapv (tu/query-params query) ["scope" "state" "in" "search"]))))
        (is (= "No matching tickets in all accessible projects."
               (str/trim (:out (search "x" "--all-projects")))))))))

(deftest redmine-statuses-use-the-server-flag-and-order
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [200 {:issue_statuses [{:id 8 :name "Work complete" :is_closed false}
                                              {:id 3 :name "Archived" :is_closed true}]}])]
      (let [root (tu/make-ws {:name "example" :config {:tickets {:adapter :redmine :base-url (:url srv)}}})
            {:keys [exit out err]} (run-cli "ticket" "statuses" "--workspace" "example")
            data (run-cli "ticket" "statuses" "--root" root "--json")]
        (is (zero? exit) err)
        (is (= ["8  Work complete  closed=false" "3  Archived       closed=true"]
               (str/split-lines out)))
        (is (zero? (:exit data)) (:err data))
        (is (= [{:id 8 :name "Work complete" :closed false}
                {:id 3 :name "Archived" :closed true}]
               (json/parse-string (:out data) true)))
        (is (= 2 (:exit (run-cli "ticket" "statuses" "--root" root "-q"))))
        (is (= 1 (:exit (run-cli "ticket" "statuses" "--root" root "extra"))))
        (is (= (repeat 2 [:get "/issue_statuses.json"])
               (map (juxt :method :uri) @(:requests srv))))))))

(deftest jira-statuses-use-the-category-key
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [200 [{:id "11" :name "Done" :statusCategory {:key "indeterminate"}}
                             {:id "12" :name "Archived" :statusCategory {:key "done"}}]])]
      (doseq [[deployment api] [[:datacenter "2"] [:cloud "3"]]]
        (let [root (workspace srv {:adapter :jira :deployment deployment})
              text (run-cli "ticket" "statuses" "--root" root)
              data (run-cli "ticket" "statuses" "--root" root "--json")]
          (is (zero? (:exit text)) (:err text))
          (is (str/includes? (:out text) "closed=false  category=indeterminate"))
          (is (zero? (:exit data)) (:err data))
          (is (= [{:id "11" :name "Done" :closed false :category "indeterminate"}
                  {:id "12" :name "Archived" :closed true :category "done"}]
                 (json/parse-string (:out data) true)))
          (is (= (repeat 2 [:get (str "/rest/api/" api "/status")])
                 (map (juxt :method :uri) @(:requests srv))))
          (reset! (:requests srv) []))))))

(deftest ticket-statuses-report-unsupported-trackers-and-server-errors
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (constantly [403 {:error "denied"}])]
      (doseq [adapter [:github :gitlab]]
        (let [r (run-cli "ticket" "statuses" "--root" (workspace srv {:adapter adapter}))]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "Redmine and Jira"))))
      (is (empty? @(:requests srv)))
      (let [r (run-cli "ticket" "statuses" "--root" (workspace srv {:adapter :redmine}))]
        (is (= 1 (:exit r)))
        (is (str/includes? (:err r) "403"))))))

(defn- show-json [root ref & flags]
  (let [{:keys [exit out err]} (apply run-cli "ticket" "show" "--root" root ref "--json" flags)]
    (is (zero? exit) err)
    (json/parse-string out true)))

(defn- detail-lines
  "The type, priority, labels and components lines of ticket show's text output, in order."
  [root ref]
  (let [{:keys [exit out err]} (run-cli "ticket" "show" "--root" root ref)]
    (is (zero? exit) err)
    (filterv #(re-find #"^(Type|Priority|Labels|Components):" %) (str/split-lines out))))

(deftest show-prints-type-priority-labels-and-components
  (tu/with-isolated-config
    (doseq [[config ref path full bare lines data empty-data]
            [[{:adapter :jira :deployment :cloud} "PROJ-1" "/rest/api/3/issue/PROJ-1"
              {:key "PROJ-1" :fields {:summary "A ticket" :issuetype {:name "Task"} :priority {:name "High"}
                                      :labels ["docs" "export"] :components [{:name "API"} {:name "UI"}]}}
              {:key "PROJ-1" :fields {:summary "A ticket" :priority nil :labels [] :components []}}
              ["Type: Task" "Priority: High" "Labels: docs, export" "Components: API, UI"]
              {:type "Task" :priority "High" :labels ["docs" "export"] :components ["API" "UI"]}
              {:type nil :priority nil :labels [] :components []}]
             [{:adapter :jira :deployment :datacenter} "PROJ-1" "/rest/api/2/issue/PROJ-1"
              {:key "PROJ-1" :fields {:summary "A ticket" :issuetype {:name "Bug"} :priority {:name "Low"}
                                      :labels ["docs"] :components [{:name "API"}]}}
              {:key "PROJ-1" :fields {:summary "A ticket"}}
              ["Type: Bug" "Priority: Low" "Labels: docs" "Components: API"]
              {:type "Bug" :priority "Low" :labels ["docs"] :components ["API"]}
              {:type nil :priority nil :labels [] :components []}]
             [{:adapter :redmine} "#1" "/issues/1.json"
              {:issue {:id 1 :subject "A ticket" :status {:name "New" :is_closed false}
                       :tracker {:id 2 :name "Feature"} :priority {:id 3 :name "Urgent"}}}
              {:issue {:id 1 :subject "A ticket" :status {:name "New" :is_closed false}}}
              ["Type: Feature" "Priority: Urgent"]
              {:type "Feature" :priority "Urgent"}
              {:type nil :priority nil}]
             [{:adapter :github :repo "org/app"} "#1" "/repos/org/app/issues/1"
              {:number 1 :title "A ticket" :state "open" :labels [{:name "bug"} {:name "docs"}]}
              {:number 1 :title "A ticket" :state "open" :labels []}
              ["Labels: bug, docs"] {:labels ["bug" "docs"]} {:labels []}]
             [{:adapter :gitlab :project "org/app"} "#1" "/api/v4/projects/org%2Fapp/issues/1"
              {:iid 1 :title "A ticket" :state "opened" :labels ["bug" "docs"]}
              {:iid 1 :title "A ticket" :state "opened" :labels []}
              ["Labels: bug, docs"] {:labels ["bug" "docs"]} {:labels []}]]
            [issue lines data] [[full lines data] [bare [] empty-data]]]
      (testing (str config " " data)
        (tu/with-fake-server
          [srv (fn [{:keys [uri]}]
                 (cond
                   (= path uri) [200 issue]
                   (str/ends-with? uri "/parent") [404 {:message "No parent"}]
                   (str/includes? uri "/rest/api/") [200 {:comments [] :total 0}]
                   :else [200 []]))]
          (let [root (workspace srv config)]
            (is (= lines (detail-lines root ref)))
            ;; An adapter without a field leaves its key out, so compare the keys too.
            (is (= data (select-keys (show-json root ref) [:type :priority :labels :components])))))))))

(deftest redmine-shows-full-ticket-and-journal-changes
  (tu/with-isolated-config
    (tu/with-fake-server
      [srv (fn [{:keys [uri]}]
             (case uri
               "/issues/12.json"
               [200 {:issue {:id 12 :subject "Export fails" :description "<p>Export\nagain</p>"
                             :status {:name "New" :is_closed false}
                             :assigned_to {:name "Alice"} :fixed_version {:name "2.0"}
                             :custom_fields [{:id 7 :name "Area" :value "Docs"}
                                             {:id 8 :name "Empty field" :value ""}
                                             {:id 9 :name "Empty choices" :value []}]
                             :attachments [{:filename "sample.txt"}]
                             :parent {:id 11} :children [{:id 13}]
                             :relations [{:issue_id 14 :issue_to_id 12 :relation_type "blocks"}]
                             :journals [{:id 1 :user {:name "Alice"} :notes "First note"}
                                        {:id 2 :user {:name "Bob"} :notes ""
                                         :details [{:property "cf" :name "7" :old_value "Export" :new_value "Docs"}
                                                   {:property "attr" :name "status_id" :old_value "1" :new_value "2"}]}
                                        {:id 3 :user {:name "Alice"} :notes "Last note"}]}}]
               [404 {:error "missing"}]))]
      (let [root (workspace srv {:adapter :redmine})
            all (show-json root "12")
            latest (show-json root "#12" "--notes" 2)
            {:keys [exit out err]} (run-cli "ticket" "show" "--root" root "#12" "--notes" 2)]
        (is (zero? exit) err)
        (is (= "journals,attachments,relations,children"
               (get (tu/query-params (:query (first @(:requests srv)))) "include")))
        (is (= "<p>Export\nagain</p>" (:description all)))
        (is (= ["Alice"] (:assignees all)))
        (is (= ["2.0"] (:versions all)))
        (is (= ["sample.txt"] (:attachments all)))
        (is (= [{:id 7 :name "Area" :value "Docs"}] (:custom-fields all)))
        (is (= ["#11" "#13" "#14"] (mapv :ref (:related all))))
        (is (= [1 2 3] (mapv :id (:notes all))))
        (is (= [2 3] (mapv :id (:notes latest))))
        (is (= "Area" (get-in latest [:notes 0 :changes 0 :field])))
        (is (str/includes? out "Area: \"Export\" → \"Docs\"\nstatus_id: \"1\" → \"2\""))
        (is (not (str/includes? out "Empty field")))
        (is (not (str/includes? out "First note")))
        (is (empty? (:notes (show-json root "12" "--notes" 0))))
        (testing "usage and offline mode make no requests"
          (reset! (:requests srv) [])
          (is (= 2 (:exit (run-cli "ticket" "show" "--root" root "12" "-q"))))
          (is (str/includes? (:err (run-cli "ticket" "show" "--root" root "12" "--notes=-1"))
                             "--notes must be a non-negative integer"))
          (is (= 1 (:exit (run-cli "ticket" "show" "--root" root "12" "--notes" "many"))))
          (is (empty? @(:requests srv))))
        (is (str/includes? (:err (run-cli "ticket" "show" "--root" root "99")) "404"))))))

(deftest jira-shows-every-comment-with-stored-text
  (let [adf {:type "doc" :version 1
             :content [{:type "paragraph" :content [{:type "text" :text "A Cloud document"}]}]}]
    (tu/with-isolated-config
      (doseq [[deployment api body] [[:cloud "3" adf] [:datacenter "2" "h2. A wiki heading"]]]
        (let [path (str "/rest/api/" api "/issue/PROJ-12")]
          (tu/with-fake-server
            [srv (fn [{:keys [uri query]}]
                   (cond
                     (= path uri)
                     [200 {:key "PROJ-12" :names {:customfield_10012 "Team" :customfield_10013 "Unset field"
                                                  :customfield_10014 "Empty choices" :customfield_10015 "Enabled"
                                                  :customfield_10016 "Count"
                                                  :customfield_10017 "Blank text"}
                           :fields {:summary "A ticket" :description body :customfield_10012 "Docs"
                                    :customfield_10013 nil :customfield_10014 []
                                    :customfield_10015 false :customfield_10016 0 :customfield_10017 " "
                                    :fixVersions [{:name "1.0"} {:name "2.0"}]
                                    :attachment [{:filename "sample.txt"}]
                                    :issuelinks [{:type {:inward "is blocked by"} :inwardIssue {:key "PROJ-13"}}]}}]
                     (= (str path "/comment") uri)
                     (let [offset (parse-long ((tu/query-params query) "startAt"))]
                       [200 {:startAt offset :maxResults 1 :total 2
                             :comments [{:id (str (inc offset)) :body body :author {:displayName "Alice"}}]}])
                     :else [404 {:message "no route"}]))]
            (let [root (workspace srv {:adapter :jira :deployment deployment})
                  ticket (show-json root "PROJ-12")
                  text (run-cli "ticket" "show" "--root" root "PROJ-12")]
              (is (= body (:description ticket)))
              (is (= ["1.0" "2.0"] (:versions ticket)))
              (is (= ["sample.txt"] (:attachments ticket)))
              (is (= [{:id "customfield_10012" :name "Team" :value "Docs"}
                      {:id "customfield_10015" :name "Enabled" :value false}
                      {:id "customfield_10016" :name "Count" :value 0}]
                     (:custom-fields ticket)))
              (is (not (str/includes? (:out text) "Unset field")))
              (is (not (str/includes? (:out text) "Empty choices")))
              (is (not (str/includes? (:out text) "Blank text")))
              (is (= [{:ref "PROJ-13" :type "is blocked by"}] (:related ticket)))
              (is (= ["1" "2"] (mapv :id (:notes ticket))))
              (is (= [body body] (mapv :text (:notes ticket))))
              (is (str/includes? (:out text) (if (map? body) "A Cloud document" body))))))))))

(deftest github-follows-comment-links-and-reads-related-issues
  (tu/with-isolated-config
    (let [path "/repos/owner/repo/issues/12"
          issue {:number 12 :repository_url "https://api.example.com/repos/owner/repo"
                 :title "A ticket" :body "Read **this**" :state "open"
                 :assignees [{:login "alice"} {:login "bob"}]
                 :sub_issues_summary {:total 1} :milestone {:title "2.0"}}]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query]}]
               (cond
                 (= path uri) [200 issue]
                 (= (str path "/parent") uri) [404 {:message "No parent"}]
                 (= (str path "/sub_issues") uri) [200 [(assoc issue :number 13)]]
                 (= (str path "/comments") uri)
                 (if (= "1" ((tu/query-params query) "page"))
                   [200 [{:id 1 :body "First" :user {:login "alice"}}]
                    {"Link" "<https://api.example.com/next>; rel=\"next\""}]
                   [200 [{:id 2 :body "Second" :user {:login "bob"}}]])
                 :else [404 {:message "no route"}]))]
        (let [root (workspace srv {:adapter :github :repo "owner/repo"})
              ticket (show-json root "#12")]
          (is (= "owner/repo#12" (:id ticket)))
          (is (= "Read **this**" (:description ticket)))
          (is (= ["alice" "bob"] (:assignees ticket)))
          (is (= ["2.0"] (:versions ticket)))
          (is (= [{:ref "owner/repo#13" :type "child"}] (:related ticket)))
          (is (= ["First" "Second"] (mapv :text (:notes ticket)))))))))

(deftest gitlab-pages-notes-and-marks-system-entries
  (tu/with-isolated-config
    (let [path "/api/v4/projects/group%2Frepo/issues/12"]
      (tu/with-fake-server
        [srv (fn [{:keys [uri query headers]}]
               (cond
                 (= path uri) [200 {:iid 12 :references {:full "group/repo#12"} :title "A ticket"
                                    :description "Check the output." :state "opened"
                                    :assignees [{:username "alice"}] :milestone {:title "2.0"}}]
                 (= (str path "/links") uri)
                 [200 [{:iid 13 :web_url (str "http://" (get headers "host") "/other/repo/-/issues/13")
                        :link_type "blocks"}]]
                 (= (str path "/notes") uri)
                 (if (= "1" ((tu/query-params query) "page"))
                   [200 [{:id 1 :body "changed milestone" :author {:username "alice"} :system true}]
                    {"X-Next-Page" "2"}]
                   [200 [{:id 2 :body "First comment" :author {:username "bob"}}]])
                 :else [404 {:message "no route"}]))]
        (let [root (workspace srv {:adapter :gitlab})
              ticket (show-json root "group/repo#12")
              text (run-cli "ticket" "show" "--root" root "group/repo#12")]
          (is (= [{:ref "other/repo#13" :type "blocks"}] (:related ticket)))
          (is (= [true false] (mapv :system (:notes ticket))))
          (is (= ["changed milestone" "First comment"] (mapv :text (:notes ticket))))
          (is (str/includes? (:out text) "[system]\nchanged milestone"))
          (is (every? #(= :get (:method %)) @(:requests srv))))))))
