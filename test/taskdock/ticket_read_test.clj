(ns taskdock.ticket-read-test
  "Ticket reads through the CLI against fake servers for each ticket adapter."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu :refer [run-cli]]))

(defn- workspace [srv config]
  (tu/make-ws {:config {:tickets (assoc config :base-url (:url srv))}}))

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
