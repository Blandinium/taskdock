(ns taskdock.jira-fields-test
  "Jira parent, priority, assignee, components, typed links and the duplicate check on create, and `ticket set`
  and `ticket link` on an existing ticket, against a fake Jira that keeps its issues in an atom.
  Also: the adapters that refuse these options, and the GitHub and Redmine parent."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu]))

(defn- td [root & args]
  (apply tu/run-approved (concat args ["--root" root "--by" "alice-1"])))

(defn- ticket
  "`ticket ARGS` (the write) when args hold the marker :write, else `ticket draft ARGS`. The
  marker is not passed on."
  [root & args]
  (if (some #{:write} args)
    (apply td root "ticket" (remove #{:write} args))
    (apply td root "ticket" "draft" args)))

(defn- claim [root ref & grants]
  (let [id (tu/add! root "Example item" "--related" ref)]
    (is (zero? (:exit (td root "claim" id))))
    (doseq [[gate note] grants]
      (is (zero? (:exit (td root "grant" id gate "--note" note)))))
    id))

(def ^:private epic-field "customfield_10008")

(defn- issues []
  {"IN-2" {:summary "Ops" :issuetype {:name "Epic"}}
   "IN-3" {:summary "CI" :issuetype {:name "Epic"}}
   "IN-5" {:summary "Existing task" :issuetype {:name "Task"} :parent {:key "IN-2"}
           :priority {:name "Medium"} :labels ["old"] :fixVersions [] :components [{:name "Legacy"}]
           :status {:name "To Do" :statusCategory {:key "new"}}}
   "IN-14" {:summary "The blocker" :issuetype {:name "Task"}}
   "IN-28" {:summary "The blocked one" :issuetype {:name "Task"}}})

(defn- add-link!
  "Store a link the way Jira does: POST /issueLink names the blocker inwardIssue, and each issue
  then shows the other one under the opposite key."
  [state {:keys [type inwardIssue outwardIssue]}]
  (let [in (:key inwardIssue) out (:key outwardIssue)]
    (swap! state #(-> %
                      (update-in [:issues in :issuelinks] (fnil conj []) {:type type :outwardIssue {:key out}})
                      (update-in [:issues out :issuelinks] (fnil conj []) {:type type :inwardIssue {:key in}})
                      (update :links (fnil conj []) [(:name type) in out])))))

(defn- put-issue! [state k {:keys [fields update]}]
  (when-not (:ignore-put @state)
    (swap! state update-in [:issues k]
           (fn [issue]
             (let [ops (fn [cur xs f] (reduce (fn [acc {:keys [add remove]}]
                                                (cond add (conj (vec acc) (f add))
                                                      remove (vec (clojure.core/remove #(= (f remove) %) acc))))
                                              (vec cur) xs))]
               (cond-> (merge issue fields)
                 (:labels update) (clojure.core/update :labels ops (:labels update) identity)
                 (:fixVersions update)
                 (clojure.core/update :fixVersions ops (:fixVersions update) #(select-keys % [:name]))
                 (:components update)
                 (clojure.core/update :components ops (:components update) #(select-keys % [:name]))))))))

(defn- handler
  "A fake Jira, Cloud (api 3) or Data Center (api 2) after the uri."
  [state {:keys [uri method json query]}]
  (let [[_ v path] (re-matches #"/rest/api/([23])(/.*)" uri)
        cloud (= "3" v)
        q (tu/query-params query)]
    (cond
      (= path "/issue/createmeta/IN/issuetypes")
      (let [types [{:id "10" :name "Task" :subtask false} {:id "11" :name "Sub-task" :subtask true}]]
        [200 (if cloud {:issueTypes types :isLast true} {:values types :isLast true})])

      (#{"/search/jql" "/search"} path)
      (let [[_ words] (re-find #"summary ~ \"\\\"(.*)\\\"\"" (:jql json))
            hits (for [[k f] (:issues @state)
                       :when (and (:status f) (str/includes? (str/lower-case (:summary f))
                                                             (str/lower-case (str/trim words))))]
                   {:key k :fields f})]
        [200 {:issues (vec hits) :total (count hits) :isLast true}])

      (and (= method :post) (= path "/issue"))
      (let [k (str "IN-" (:next (swap! state update :next inc)))
            f (:fields json)
            assignee (:assignee f)]
        (swap! state assoc-in [:issues k]
               (cond-> (select-keys f [:summary :priority :labels :components :parent (keyword epic-field)])
                 assignee (assoc :assignee (assoc assignee :displayName "Bob Lead"))))
        (swap! state assoc :created f)
        [201 {:key k}])

      (and (= method :post) (= path "/issueLink"))
      (do (add-link! state json) [201 ""])

      (and (= method :put) (re-matches #"/issue/IN-\d+" path))
      (do (put-issue! state (subs path 7) json)
          (swap! state update :puts (fnil conj []) json)
          [204 ""])

      (re-matches #"/issue/IN-\d+" path)
      (if-let [f (get-in @state [:issues (subs path 7)])]
        [200 {:key (subs path 7) :fields (assoc f :project {:key "IN"})}]
        [404 {:errorMessages ["Issue does not exist"]}])

      (= path "/priority/search")
      [200 {:values (mapv #(hash-map :name %) ["Highest" "High" "Medium" "Low" "Lowest"]) :isLast true}]

      (= path "/priority")
      [200 (mapv #(hash-map :name %) ["Highest" "High" "Medium" "Low" "Lowest"])]

      (= path "/project/IN/versions")
      [200 [{:name "1.0"} {:name "2.0"}]]

      (= path "/project/IN/components")
      [200 [{:id "1" :name "Backend" :assigneeType "PROJECT_DEFAULT"}
            {:id "2" :name "Integration" :assigneeType "COMPONENT_LEAD"}
            {:id "3" :name "Legacy"}]]

      ;; :project is [status body]; without it the account may not read the project.
      (= path "/project/IN")
      (:project @state [403 {:errorMessages ["No permission"]}])

      (= path "/issueLinkType")
      [200 {:issueLinkTypes [{:name "Blocks" :inward "is blocked by" :outward "blocks"}
                             {:name "Relates" :inward "relates to" :outward "relates to"}]}]

      (= path "/user/assignable/search")
      [200 (if (and (= "IN" (q "project")) (re-find #"(?i)bob" (str (q "query") (q "username"))))
             [{:accountId "acc-bob" :name "bob" :displayName "Bob Lead" :emailAddress "bob@example.com"}]
             [])]

      (= path "/field")
      [200 [{:id "summary" :schema {:type "string"}}
            {:id epic-field :schema {:custom "com.pyxis.greenhopper.jira:gh-epic-link"}}]]

      :else [404 {:message (str "not found: " uri)}])))

(defn- with-jira [deployment f]
  (tu/with-isolated-config
    (let [state (atom {:issues (issues) :next 99})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                   :deployment deployment
                                                   :create {:project "IN" :type "Task"}}}})]
          (f root state srv))))))

(defn- last-change
  "The change in the newest writes.log entry."
  [root]
  (-> (slurp (str (fs/path root "writes.log"))) str/split-lines last (json/parse-string true) :change))

(deftest create-with-parent-priority-assignee-and-links
  (with-jira :cloud
    (fn [root state _]
      (let [args ["create" "--title" "New CI job" "--text" "Body" "--parent" "IN-3"
                  "--priority" "high" "--assignee" "bob" "--link" "blocks:IN-28"
                  "--link" "blocked-by:IN-14" "--label" "ci,nightly"]]
        (testing "the draft shows each field and writes nothing"
          (let [{:keys [exit out]} (apply ticket root args)]
            (is (= 0 exit) out)
            (is (str/includes? out "Parent: IN-3 CI"))
            (is (str/includes? out "Priority: High"))
            (is (str/includes? out "Assignee: Bob Lead"))
            (is (str/includes? out "Links:\n- blocks IN-28 The blocked one\n- blocked-by IN-14 The blocker"))
            (is (str/includes? out "ticket-update: not granted"))
            (is (not (str/includes? out "same title")))
            (is (nil? (:created @state)))))
        (testing "apply creates the issue under the parent, with links in the right direction"
          (let [r (apply ticket root (concat args [:write "--approved" "Create it"]))
                created (:created @state)]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) "IN-100"))
            (is (= {:key "IN-3"} (:parent created)))
            (is (= {:name "High"} (:priority created)))
            (is (= {:accountId "acc-bob"} (:assignee created)))
            ;; POST /issueLink: the blocker is inwardIssue.
            (is (= [["Blocks" "IN-100" "IN-28"] ["Blocks" "IN-14" "IN-100"]] (:links @state)))
            (is (= [{:type {:name "Blocks"} :outwardIssue {:key "IN-28"}}
                    {:type {:name "Blocks"} :inwardIssue {:key "IN-14"}}]
                   (get-in @state [:issues "IN-100" :issuelinks])))
            (testing "and logs what was sent, with the names Jira uses"
              (is (= {:op "create" :title "New CI job" :project "IN" :type "Task" :priority "High"
                      :assignee "Bob Lead" :labels ["ci" "nightly"] :parent "IN-3"
                      :links [{:kind "blocks" :ref "IN-28"} {:kind "blocked-by" :ref "IN-14"}]}
                     (last-change root))))))))))

(deftest create-with-components
  (with-jira :cloud
    (fn [root state _]
      (let [args ["create" "--title" "Bug" "--text" "B" "--component" "backend,INTEGRATION"
                  "--component" "Backend"]]
        (testing "the draft shows the components as Jira names them, once each"
          (let [{:keys [exit out]} (apply ticket root args)]
            (is (= 0 exit) out)
            (is (str/includes? out "Components: Backend, Integration"))
            (is (nil? (:created @state)))))
        (testing "apply sends them and reads them back"
          (let [r (apply ticket root (concat args [:write "--approved" "Create it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (= [{:name "Backend"} {:name "Integration"}] (get-in @state [:created :components])))))
        (testing "an unknown name is refused with the known names"
          (let [r (ticket root "create" "--title" "T" "--text" "B" "--component" "Frontend")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "unknown component in IN: Frontend; components: Backend, Integration, Legacy")
                (:err r))))
        (testing "without the flag, no components"
          (is (not (str/includes? (:out (ticket root "create" "--title" "T" "--text" "B")) "Components:"))))))))

(deftest create-draft-shows-the-default-assignee
  (doseq [deployment [:cloud :datacenter]]
    (with-jira deployment
      (fn [root state srv]
        (let [lead {:assigneeType "PROJECT_LEAD"
                    :lead {:accountId "acc-alice" :name "alice" :displayName "Alice Example" :active true}}
              unknown "not set (the server applies its default)"
              named "not set (the project's default is its lead, Alice Example)"
              draft (fn [& extra]
                      (let [{:keys [exit out] :as r}
                            (apply ticket root "create" "--title" "T" "--text" "B" extra)]
                        (is (= 0 exit) (pr-str r))
                        (second (re-find #"(?m)^Assignee: (.*)$" out))))
              project-reads #(count (filter (fn [r] (str/ends-with? (:uri r) "/project/IN")) @(:requests srv)))]
          (testing "a refused or failed project read does not stop the draft"
            (is (= unknown (draft)))
            (is (= 1 (project-reads)))
            (doseq [status [401 404 500]]
              (swap! state assoc :project [status {:message "no"}])
              (is (= unknown (draft)) (str status))))
          (testing "the project's default"
            (doseq [[project line] [[lead named]
                                    [{:assigneeType "UNASSIGNED" :lead (:lead lead)}
                                     "not set (the project's default is unassigned)"]
                                    [(assoc-in lead [:lead :active] false) unknown]
                                    [(dissoc lead :lead) unknown]
                                    [(dissoc lead :assigneeType) unknown]]]
              (swap! state assoc :project [200 project])
              (is (= line (draft)))))
          (swap! state assoc :project [200 lead])
          (testing "a component names the lead only when it leaves the choice to the project"
            (is (= named (draft "--component" "backend")))
            (is (= unknown (draft "--component" "Integration")))
            (is (= unknown (draft "--component" "Backend,Integration")))
            (is (= unknown (draft "--component" "Legacy")) "no assigneeType"))
          (testing "none and a named user are shown as given, without the project read"
            (let [n (project-reads)]
              (is (= "none" (draft "--assignee" "none")))
              (is (= "Bob Lead" (draft "--assignee" "bob")))
              (is (= n (project-reads)))))
          (testing "the write sends an assignee only when one was given"
            (is (nil? (:created @state)))
            (doseq [[extra sent?] [[[] false] [["--assignee" "none"] true]]]
              (let [r (apply ticket root "create" "--title" "T" "--text" "B" :write
                             "--approved" "Create it" extra)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (= sent? (contains? (:created @state) :assignee)))
                (is (nil? (:assignee (:created @state))))
                (testing "the log tells an explicit none (null) from no assignee given"
                  (is (= (cond-> {:op "create" :title "T" :project "IN" :type "Task"}
                           sent? (assoc :assignee nil))
                         (last-change root))))))))))))

(deftest create-takes-default-components-from-config
  (tu/with-isolated-config
    (let [state (atom {:issues (issues) :next 99})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv) :deployment :cloud
                                                   :create {:project "IN" :type "Task"
                                                            :components ["Integration"]}}}})]
          (is (str/includes? (:out (ticket root "create" "--title" "T" "--text" "B"))
                             "Components: Integration"))
          (is (str/includes? (:out (ticket root "create" "--title" "T" "--text" "B" "--component" "Legacy"))
                             "Components: Legacy")))))))

(deftest create-checks-its-values
  (with-jira :cloud
    (fn [root state _]
      (doseq [[extra message] [[["--parent" "IN-404"] "Jira ticket not found: IN-404"]
                               [["--priority" "Urgent"] "unknown Jira priority: Urgent; valid priorities: Highest, High"]
                               [["--assignee" "nobody"] "no assignable Jira user matching \"nobody\" for project IN"]
                               [["--link" "blocks:IN-404"] "Jira ticket not found: IN-404"]
                               [["--link" "fixes:IN-5"] "TYPE one of blocks, blocked-by, relates"]
                               [["--link" "blocks"] "a link is TYPE:REF"]]]
        (let [r (apply ticket root "create" "--title" "T" "--text" "B" extra)]
          (is (= 1 (:exit r)) (pr-str extra))
          (is (str/includes? (:err r) message) (:err r))))
      (is (nil? (:created @state))))))

(deftest create-refuses-a-duplicate
  (with-jira :cloud
    (fn [root state _]
      (let [args ["create" "--title" "existing  TASK" "--text" "B"]]
        (testing "the draft names the open issue with the same title"
          (let [{:keys [exit out]} (apply ticket root args)]
            (is (= 0 exit))
            (is (str/includes? out "Open tickets with the same title (the write refuses unless --allow-duplicate):\n- IN-5 Existing task (To Do)"))))
        (testing "the write refuses, even with approval"
          (let [r (apply ticket root (concat args [:write "--approved" "Create it"]))]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "an open ticket has the same title: IN-5"))
            (is (nil? (:created @state)))))
        (testing "--allow-duplicate creates it"
          (let [r (apply ticket root (concat args ["--allow-duplicate" :write "--approved" "Create it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (some? (:created @state)))))
        (testing "a title that only contains another one is no duplicate"
          (let [{:keys [out]} (ticket root "create" "--title" "Existing task two" "--text" "B")]
            (is (not (str/includes? out "same title")))))))))

(deftest set-fields-of-an-existing-ticket
  (with-jira :cloud
    (fn [root state _]
      (let [id (claim root "IN-5" ["ticket-update" "Change IN-5"])]
        (doseq [[field value line _]
                [["parent" "IN-3" "Parent: IN-2 Ops -> IN-3 CI" #(get-in % [:parent :key])]
                 ["priority" "highest" "Priority: Medium -> Highest" #(get-in % [:priority :name])]
                 ["labels" "+ci,-old,+infra" "Labels: old -> ci, infra" :labels]
                 ["fix-versions" "+2.0" "Fix versions: none -> 2.0" #(mapv :name (:fixVersions %))]
                 ["component" "+backend,-Legacy" "Components: Legacy -> Backend" #(mapv :name (:components %))]]]
          (testing field
            (let [{:keys [exit out]} (ticket root "set" "IN-5" field value "--item" id)]
              (is (= 0 exit) out)
              (is (str/includes? out line))
              (is (str/includes? out "ticket-update: granted")))
            (let [r (ticket root "set" "IN-5" field value "--item" id :write)]
              (is (= 0 (:exit r)) (pr-str r))
              (is (str/includes? (:out r) (str "IN-5 " (name field)))))))
        (let [issue (get-in @state [:issues "IN-5"])]
          (is (= {:key "IN-3"} (:parent issue)))
          (is (= "Highest" (get-in issue [:priority :name])))
          (is (= ["ci" "infra"] (:labels issue)))
          (is (= [{:name "2.0"}] (:fixVersions issue)))
          (is (= [{:name "Backend"}] (:components issue))))
        (testing "labels send only the changes"
          (is (= {:update {:labels [{:add "ci"} {:add "infra"} {:remove "old"}]}}
                 (nth (:puts @state) 2))))
        (testing "the same value again is a no-op"
          (let [n (count (:puts @state))
                {:keys [exit out]} (ticket root "set" "IN-5" "priority" "Highest" "--item" id :write)]
            (is (= 0 exit))
            (is (str/includes? out "Nothing to do"))
            (is (= n (count (:puts @state))))))
        (testing "a first removal works after --"
          ;; Flags must come before --: td would append --root and --by after it.
          (let [r (tu/run-cli "ticket" "set" "IN-5" "labels" "--item" id
                              "--root" root "--by" "alice-1" "--" "-infra")]
            (is (= 0 (:exit r)) (pr-str r))
            (is (= ["ci"] (get-in @state [:issues "IN-5" :labels])))))
        (testing "bad values"
          (doseq [[args message] [[["fix-versions" "+9.9"] "unknown version in IN: 9.9; versions: 1.0, 2.0"]
                                  [["component" "+Frontend"] "unknown component in IN: Frontend; components: Backend, Integration, Legacy"]
                                  [["colour" "red"] "ticket set changes one of"]
                                  [["parent" "IN-404"] "Jira ticket not found: IN-404"]
                                  [["labels" "+"] "give names to add"]]]
            (let [r (apply ticket root "set" "IN-5" (concat args ["--item" id]))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) message) (:err r)))))
        (testing "a write the server ignores fails the read-back"
          (swap! state assoc :ignore-put true)
          (let [r (ticket root "set" "IN-5" "priority" "Low" "--item" id :write)]
            (is (= 4 (:exit r)) (pr-str r))
            (is (str/includes? (:err r) "read-back did not show the set write for IN-5"))))))))

(deftest link-an-existing-ticket
  (with-jira :cloud
    (fn [root state _]
      (let [id (claim root "IN-5" ["ticket-update" "Update IN-5"])
            args ["link" "IN-5" "blocked-by:IN-14" "--item" id]]
        (testing "a grant for the source alone does not cover the link"
          (let [{:keys [exit out]} (apply ticket root args)]
            (is (= 0 exit))
            (is (str/includes? out "IN-5 — Existing task\nLink: blocked-by IN-14 The blocker"))
            (is (str/includes? out "ticket-update: not granted")))
          (is (= 1 (:exit (apply ticket root (concat args [:write])))))
          (is (empty? (:links @state))))
        (testing "apply links in the right direction and reads it back"
          (let [r (apply ticket root (concat args [:write "--approved" "Link it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) "IN-5 links: blocked-by IN-14 The blocker"))
            (is (= [["Blocks" "IN-14" "IN-5"]] (:links @state)))))
        (testing "the same link again is a no-op"
          (let [{:keys [exit out]} (apply ticket root (concat args [:write "--approved" "Link it"]))]
            (is (= 0 exit))
            (is (str/includes? out "Nothing to do"))
            (is (= 1 (count (:links @state))))))))))

(deftest datacenter-parent-uses-the-epic-link
  (with-jira :datacenter
    (fn [root state _]
      (testing "a task under an epic uses the Epic Link field"
        (let [r (ticket root "create" "--title" "DC task" "--text" "B" "--parent" "IN-3"
                        :write "--approved" "Create it")]
          (is (= 0 (:exit r)) (pr-str r))
          (is (= "IN-3" (get-in @state [:created (keyword epic-field)])))
          (is (nil? (get-in @state [:created :parent])))))
      (testing "a sub-task uses parent"
        (let [r (ticket root "create" "--title" "DC sub" "--text" "B" "--type" "Sub-task"
                        "--parent" "IN-5" :write "--approved" "Create it")]
          (is (= 0 (:exit r)) (pr-str r))
          (is (= {:key "IN-5"} (get-in @state [:created :parent])))))
      (testing "a task under a task is refused"
        (let [r (ticket root "create" "--title" "DC bad" "--text" "B" "--parent" "IN-5")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "only for a sub-task or under an epic")))))))

(deftest other-adapters-refuse-jira-options
  (tu/with-isolated-config
    (doseq [[tickets flag] [[{:adapter :gitlab :base-url "http://127.0.0.1:1" :project "g/p"} ["--parent" "#1"]]
                            [{:adapter :github :repo "o/r"} ["--priority" "High"]]
                            [{:adapter :github :repo "o/r"} ["--link" "blocks:#2"]]
                            [{:adapter :redmine :base-url "http://127.0.0.1:1" :create {:project "p"}}
                             ["--assignee" "bob"]]
                            [{:adapter :github :repo "o/r"} ["--component" "Backend"]]
                            [{:adapter :gitlab :base-url "http://127.0.0.1:1" :project "g/p"} ["--component" "Backend"]]
                            [{:adapter :redmine :base-url "http://127.0.0.1:1" :create {:project "p"}}
                             ["--component" "Backend"]]]]
      (let [root (tu/make-ws {:config {:tickets tickets}})
            r (apply ticket root "create" "--title" "T" "--text" "B" flag)]
        (is (= 1 (:exit r)) (pr-str [tickets flag]))
        (is (str/includes? (:err r) (str (first flag) " is unavailable for this ticket system")))))
    (let [root (tu/make-ws {:config {:tickets {:adapter :github :repo "o/r"
                                               :create {:components ["Backend"]}}}})
          r (ticket root "create" "--title" "T" "--text" "B")]
      (is (= 1 (:exit r)))
      (is (str/includes? (:err r) ":tickets :create :components in the config is unavailable for this ticket system")
          (:err r)))
    (let [root (tu/make-ws {:config {:tickets {:adapter :github :repo "o/r"}}})]
      (doseq [[field value] [["priority" "High"] ["component" "+Backend"]]]
        (let [r (ticket root "set" "o/r#1" field value)]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "ticket set is not available for this ticket system")))))))

(defn- github-handler [state {:keys [uri method json]}]
  (cond
    (and (= method :get) (= uri "/repos/o/r/issues/1"))
    [200 {:number 1 :id 1001 :title "Parent issue"}]

    (and (= method :post) (= uri "/repos/o/r/issues"))
    (do (swap! state assoc :created json)
        [201 {:number 7 :id 1007 :html_url "https://github.com/o/r/issues/7"}])

    (and (= method :post) (= uri "/repos/o/r/issues/1/sub_issues"))
    (do (swap! state update :subs (fnil conj []) (:sub_issue_id json)) [201 {}])

    (= uri "/repos/o/r/issues/1/sub_issues")
    [200 (mapv #(hash-map :id %) (:subs @state))]

    (= uri "/repos/o/r/issues/7")
    [200 (assoc (:created @state) :number 7 :id 1007 :html_url "https://github.com/o/r/issues/7")]

    :else [404 {:message "Not Found"}]))

(deftest github-parent-makes-a-sub-issue
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv #(github-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :github :repo "o/r" :base-url (:url srv)}}})
              args ["create" "--title" "Child" "--text" "Body" "--parent" "#1"]]
          (is (str/includes? (:out (apply ticket root args)) "Parent: o/r#1 Parent issue"))
          (let [r (apply ticket root (concat args [:write "--approved" "Create it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (= [1007] (:subs @state))))
          (let [r (ticket root "create" "--title" "Child" "--text" "Body" "--parent" "#404")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "GitHub issue not found: #404"))))))))

(defn- redmine-handler [state {:keys [uri method json]}]
  (cond
    (= uri "/projects/p.json")
    [200 {:project {:id 3 :identifier "p" :trackers [{:id 1 :name "Task"}]}}]

    (and (= method :get) (= uri "/issues/12.json"))
    [200 {:issue {:id 12 :subject "Parent task"}}]

    (and (= method :post) (= uri "/issues.json"))
    (do (swap! state assoc :created (:issue json)) [201 {:issue {:id 40}}])

    (= uri "/issues/40.json")
    [200 {:issue {:id 40 :parent {:id (get-in @state [:created :parent_issue_id])}}}]

    :else [404 {}]))

(deftest redmine-parent-sets-the-parent-issue
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv #(redmine-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "p" :type "Task"}}}})
              args ["create" "--title" "Child" "--text" "Body" "--parent" "#12"]]
          (is (str/includes? (:out (apply ticket root args)) "Parent: #12 Parent task"))
          (let [r (apply ticket root (concat args [:write "--approved" "Create it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (= 12 (get-in @state [:created :parent_issue_id])))))))))
