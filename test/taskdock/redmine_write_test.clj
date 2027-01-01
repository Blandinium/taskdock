(ns taskdock.redmine-write-test
  "Exercise Redmine ticket writes through the CLI against a stateful fake server."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.config :as config]
            [taskdock.http :as http]
            [taskdock.test-util :as tu]
            [taskdock.tickets.core :as tickets]))

(def ^:private custom-fields
  [{:id 11 :name "Release channel" :multiple false :is_required false
    :trackers [{:id 4 :name "Bug"}]
    :possible_values [{:value "stable" :label "Stable"} {:value "preview" :label "Preview"}]}
   {:id 12 :name "Build notes" :multiple false :is_required false :trackers [{:id 6 :name "Feature"}]}
   {:id 13 :name "Platforms" :multiple true :is_required false
    :trackers [{:id 4 :name "Bug"} {:id 6 :name "Feature"}]}])

(defn- handler [state {:keys [uri method json query]}]
  (let [statuses [{:id 1 :name "New"} {:id 2 :name "In Progress"}
                  {:id 5 :name "Closed" :is_closed true}]
        trackers [{:id 4 :name "Bug"} {:id 6 :name "Feature"}]
        priorities [{:id 3 :name "Normal"} {:id 4 :name "High"}]
        versions [{:id 8 :name "Release 2"}]
        by-id (fn [choices id] (some #(when (= id (:id %)) %) choices))
        users {1 {:id 1 :name "Alice Example" :login "alice"}
               2 {:id 2 :name "Bob Example" :login "bob"}
               3 {:id 3 :name "Bob Exampleton" :login "bobby"}}]
    (cond
      (= uri "/enumerations/issue_priorities.json") [200 {:issue_priorities priorities}]
      (= uri "/projects/7/versions.json") [200 {:versions versions}]
      (= uri "/issues/41.json") [200 {:issue {:id 41 :subject "Other issue"}}]
      (and (= uri "/issues.json") (= method :get))
      (if (= "7" (get (tu/query-params query) "project_id"))
        [200 {:issues [{:id 41 :subject "Other issue"}]}]
        [400 nil])

      (and (= uri "/projects/7.json") (:project-forbidden? @state))
      [403 nil]

      (#{"/projects/proj.json" "/projects/7.json" "/projects/other.json"} uri)
      [200 {:project (cond-> {:id 7 :identifier "proj" :trackers trackers}
                       (= uri "/projects/other.json")
                       (assoc :id 8 :identifier "other")

                       (str/includes? (get (tu/query-params query) "include" "") "issue_custom_fields")
                       (assoc :issue_custom_fields
                              (if (:no-project-fields? @state)
                                []
                                (mapv #(select-keys % [:id :name]) custom-fields))))}]

      (= uri "/custom_fields.json")
      (if (:non-admin? @state)
        [403 nil]
        [200 {:custom_fields (mapv #(merge % (get-in @state [:field-definitions (:id %)]))
                                   custom-fields)}])

      (and (#{:post :put} method) (:validation-errors @state))
      [422 {:errors (:validation-errors @state)}]

      (and (= uri "/issues.json") (= method :post))
      (do (swap! state assoc :created (:issue json)) [201 {:issue {:id 43}}])

      (= uri "/issues/43.json")
      (let [{:keys [tracker_id] :as created} (:created @state)
            saved (into {} (map (juxt :id :value)) (:custom_fields created))]
        [200 {:issue (assoc created :id 43
                            :priority (when-not (:ignore-fields? @state)
                                        (by-id priorities (:priority_id created)))
                            :custom_fields
                            (vec (for [{:keys [id name trackers]} custom-fields
                                       :when (some #(= tracker_id (:id %)) trackers)]
                                   {:id id :name name
                                    :value (when-not (or (:ignore-fields? @state)
                                                         (contains? (:ignored-create-field-ids @state) id))
                                             (saved id))})))}])

      (= uri "/issue_statuses.json")
      [200 {:issue_statuses statuses}]

      (= uri "/users/current.json")
      [200 {:user {:id 1 :login "alice" :firstname "Alice" :lastname "Example"}}]

      (re-matches #"/users/[123]\.json" uri)
      [200 {:user (users (parse-long (re-find #"\d+" uri)))}]

      (= uri "/projects/7/memberships.json")
      (let [offset (parse-long ((tu/query-params query) "offset"))
            ids (case offset 0 [1] 2 [2 3] [])]
        [200 {:total_count 4
              :memberships (cond-> (mapv #(hash-map :user (dissoc (users %) :login)) ids)
                             (zero? offset) (conj {:group {:id 10 :name "Example"}}))}])

      (= uri "/issues/42.json")
      (if (= method :put)
        (let [{:keys [notes status_id assigned_to_id] :as fields} (:issue json)]
          (swap! state assoc :last-put fields)
          (when (and notes (not (:ignore-note? @state)))
            (swap! state update :journals conj {:id 101 :notes notes}))
          (when (or (= 2 status_id)
                    ;; This transition requires the field in the same request.
                    (and (= 5 status_id) (some #(= {:id 11 :value "stable"} %) (:custom_fields fields))))
            (swap! state assoc :status-id status_id))
          (when-not (:ignore-fields? @state)
            (swap! state merge (select-keys fields [:priority_id :fixed_version_id :parent_issue_id]))
            (doseq [{:keys [id value]} (:custom_fields fields)]
              (swap! state assoc-in [:field-values id] value)))
          (when (contains? fields :assigned_to_id)
            (swap! state assoc :assignee-id assigned_to_id))
          (when (or (contains? fields :subject) (contains? fields :description))
            (swap! state update :edits (fnil conj []) (select-keys fields [:subject :description]))
            ;; Redmine stores the description with CRLF line breaks.
            (swap! state merge (cond-> (select-keys fields [:subject])
                                 (contains? fields :description)
                                 (assoc :description (str/replace (:description fields) "\n" "\r\n")))))
          [204 nil])
        [200 {:issue {:id 42 :project {:id 7} :subject (:subject @state "Example issue")
                      :priority (by-id priorities (:priority_id @state 3))
                      :fixed_version (by-id versions (:fixed_version_id @state))
                      :parent (when-let [id (:parent_issue_id @state)] {:id id})
                      :tracker (some #(when (= (:tracker-id @state 4) (:id %)) %) trackers)
                      :description (:description @state)
                      :status (some #(when (= (:status-id @state) (:id %)) %) statuses)
                      :custom_fields (mapv (fn [{:keys [id] :as field}]
                                             (assoc (select-keys field [:id :name :multiple])
                                                    :value (get-in @state [:field-values id])))
                                           (filter #(some (fn [t] (= (:tracker-id @state 4) (:id t)))
                                                          (:trackers %))
                                                   (into custom-fields (:extra-fields @state))))
                      :assigned_to (some-> (users (:assignee-id @state)) (dissoc :login))
                      :journals (when (= "journals" ((tu/query-params query) "include"))
                                  (:journals @state))}}])

      :else [404 {:error "not found"}])))

(defn- run-ticket
  "Run `ticket WORDS... ARGS... OPTIONS...`; words is [\"draft\" op] for a draft, [op] for a write."
  [root words args & options]
  (apply tu/run-approved (concat ["ticket"] words ["--by" "redmine-test" "--root" root] args options)))

(deftest redmine-attachments
  (tu/with-isolated-config
    (let [state (atom {})
          serve (fn [{:keys [uri query] :as r}]
                  (cond
                    (= uri "/uploads.json") [201 {:upload {:token "temporary"}}]
                    (= "attachments" (get (tu/query-params query) "include"))
                    [200 {:issue {:attachments [{:id 7 :filename "result.log" :filesize 3}]}}]
                    :else (handler state r)))]
      (tu/with-fake-server [srv serve]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              log (str (fs/path root "result.log"))]
          (spit log "a\u0000b")
          (doseq [[op args key] [["create" ["--title" "Example"] :created] ["note" ["#42"] :last-put]]]
            (let [r (run-ticket root [op] args "--text" "Details" "--attach" log "--approved" "Post")]
              (is (= 0 (:exit r)) (pr-str r))
              (is (= [{:token "temporary" :filename "result.log"}] (:uploads (key @state))))))
          (let [uploads (filter #(= "/uploads.json" (:uri %)) @(:requests srv))]
            (is (= 2 (count uploads)))
            (doseq [{:keys [method body query headers]} uploads]
              (is (= :post method))
              (is (= "result.log" ((tu/query-params query) "filename")))
              (is (= "application/octet-stream" (headers "content-type")))
              (is (= "a\u0000b" body))))
          (swap! state assoc :validation-errors ["invalid temporary"])
          (let [r (run-ticket root ["note"] ["#42"] "--text" "More" "--attach" log "--approved" "Post")
                audit (slurp (str (fs/path root "writes.log")))]
            (is (= 4 (:exit r)))
            (is (not (str/includes? (:err r) "temporary")))
            (is (not (str/includes? audit "temporary")))
            (is (true? (get-in (json/parse-string (last (str/split-lines audit)) true)
                               [:change :unconfirmed])))))))))

(deftest redmine-built-in-fields
  (tu/with-isolated-config
    (let [state (atom {:extra-fields [{:id 14 :name "Priority" :trackers [{:id 4}]}]})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              write! #(run-ticket root [%1] %2 "--approved" "Write test issues")
              create ["--title" "Example" "--text" "Details" "--priority" "high"]
              changes [[["42" "priority" "high"] {:priority_id 4} "Priority: Normal -> High"]
                       [["42" "fix-versions" "release 2"] {:fixed_version_id 8} "Release 2"]
                       [["42" "parent" "41"] {:parent_issue_id 41} "#41"]]]
          (testing "drafts resolve names and show the current and proposed values"
            (doseq [[args _ text] changes]
              (is (str/includes? (:out (run-ticket root ["draft" "set"] args)) text)))
            (is (str/includes? (:out (run-ticket root ["draft" "create"] create)) "Priority: High"))
            (doseq [[field value text] [["priority" "Unknown" "Normal, High"]
                                        ["fix-versions" "Unknown" "Release 2"]
                                        ["fix-versions" "A,B" "one target version"]
                                        ["parent" "Other" "Other issue"]
                                        ["parent" "42" "own parent"]
                                        ["parent" "99" "not found"]]]
              (let [r (write! "set" ["42" field value])]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) text))))
            (is (nil? (:last-put @state)))
            (is (nil? (:created @state))))
          (testing "a successful HTTP response alone cannot confirm a change"
            (swap! state assoc :ignore-fields? true)
            (doseq [[args] changes]
              (is (= 4 (:exit (write! "set" args)))))
            (is (= 4 (:exit (write! "create" create))))
            (swap! state dissoc :ignore-fields?))
          (testing "send only the requested ID and skip unchanged values"
            (doseq [[args fields] changes]
              (is (= 0 (:exit (write! "set" args))))
              (is (= fields (:last-put @state)))
              (is (str/includes? (:out (write! "set" args)) "Nothing to do")))
            (is (str/includes? (:out (write! "set" ["42" "parent" "Other issue"])) "Nothing to do"))
            (is (= 0 (:exit (write! "create" create))))
            (is (= 4 (:priority_id (:created @state))))
            (is (= {:op "create" :title "Example" :project "proj" :type "Bug" :priority "High"}
                   (-> (slurp (str (fs/path root "writes.log"))) str/split-lines last
                       (json/parse-string true) :change))))
          (testing "a custom field can share a name and a PUT with a built-in"
            (is (= 0 (:exit (write! "set" ["42" "14" "custom"]))))
            (is (= "custom" (get-in @state [:field-values 14])))
            (is (= 0 (:exit (write! "set" ["42" "Priority" "High" "--field" "14=other"]))))
            (is (= {:priority_id 4 :custom_fields [{:id 14 :value "other"}]}
                   (:last-put @state)))))))))

(defn- relation-handler [state {:keys [uri method json query] :as request}]
  (cond
    (and (= method :post) (re-matches #"/issues/4[23]/relations\.json" uri))
    (let [source (parse-long (re-find #"\d+" uri))
          {:keys [issue_to_id relation_type] :as relation} (:relation json)]
      (swap! state update :posts conj relation)
      (cond
        (or (:reject? @state) (= issue_to_id (:reject-target @state))) [422 nil]
        (= issue_to_id (:unclear-target @state)) [504 nil]
        (:ignore? @state) [201 {}]
        :else
        (do
          ;; Redmine stores the blocker first.
          (swap! state update :relations conj
                 (if (= "blocked" relation_type)
                   {:issue_id issue_to_id :issue_to_id source :relation_type "blocks"}
                   (assoc relation :issue_id source)))
          [201 {}])))

    :else
    (let [[status body] (handler state request)]
      [status (cond-> body
                (and (:issue body) (= "relations" (get (tu/query-params query) "include")))
                (assoc-in [:issue :relations] (:relations @state)))])))

(deftest redmine-create-checks-link-permission-before-posting
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}
                                         :gates {:forbidden [:ticket-update]}}})
              create ["--title" "New issue" "--text" "Details"]
              linked (conj create "--link" "blocks:42")
              draft (run-ticket root ["draft" "create"] linked)
              write (run-ticket root ["create"] linked "--approved" "Create it")]
          (is (str/includes? (:out draft) "ticket-update: forbidden"))
          (is (= 1 (:exit write)))
          (is (str/includes? (:err write) "ticket-update"))
          (is (empty? (filter #{:post} (map :method @(:requests srv)))))
          (is (zero? (:exit (run-ticket root ["create"] create "--approved" "Create it")))))))))

(deftest redmine-create-grant-does-not-cover-links
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}
                                         :gates {:grantable [:ticket-create]}}})
              id (tu/add! root "Export")
              run #(apply tu/run-cli "--root" root "--by" "redmine-test" %&)
              create ["--title" "New issue" "--text" "Details" "--item" id "--link" "blocks:42"]]
          (is (zero? (:exit (run "claim" id))))
          (is (zero? (:exit (run "grant" id "ticket-create" "--note" "Create it"))))
          (is (= 1 (:exit (run-ticket root ["create"] create))))
          (is (nil? (:created @state)))
          (is (zero? (:exit (run-ticket root ["create"] create "--approved" "Add the link"))))
          (let [entry (json/parse-string (slurp (str (fs/path root "writes.log"))) true)]
            (is (= ["grant" "approval" "Add the link"] (mapv entry [:basis :link-basis :approval])))
            (is (= [{:kind "blocks" :ref "#42"}] (get-in entry [:change :links])))))))))

(deftest redmine-create-grants-must-cover-every-link
  (tu/with-isolated-config
    (let [state (atom {:posts []})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}
                                         :gates {:grantable [:ticket-create :ticket-update]}}})
              id (tu/add! root "Follow up #42")
              run #(apply tu/run-cli "--root" root "--by" "redmine-test" %&)
              create ["--title" "New issue" "--text" "Details" "--item" id
                      "--link" "blocks:42,relates:41"]]
          (is (zero? (:exit (run "claim" id))))
          (is (zero? (:exit (run "grant" id "ticket-create,ticket-update" "--note" "Create and link"))))
          (let [draft (run-ticket root ["draft" "create"] create)
                write (run-ticket root ["create"] create)]
            (is (str/includes? (:out draft) "ticket-create: granted"))
            (is (str/includes? (:out draft) "ticket-update: not granted"))
            (is (= 1 (:exit write)))
            (is (str/includes? (:err write) "ticket-update"))
            (is (not-any? #{:post} (map :method @(:requests srv)))))
          (is (zero? (:exit (run "link" id "--ticket" "41" "-q"))))
          (is (zero? (:exit (run-ticket root ["create"] create))))
          (is (= [42 41] (mapv :issue_to_id (:posts @state)))))))))

(deftest recheck-claim-before-ticket-writes
  (tu/with-isolated-config
    (doseq [when-released [:planning :reclaimed :created]]
      (let [state (atom {:posts []})]
        (tu/with-fake-server [srv #(relation-handler state %)]
          (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                     :create {:project "proj" :type "Bug"}}
                                           :gates {:grantable [:ticket-create :ticket-update]}}})
                id (tu/add! root "Follow up #42")
                run #(apply tu/run-cli "--root" root "--by" "redmine-test" %&)
                claim! (fn []
                         (is (zero? (:exit (run "claim" id))))
                         (is (zero? (:exit (run "grant" id "ticket-create,ticket-update" "--note" "Create and link")))))
                request http/json!
                release-after (if (= :created when-released) "/issues.json" "/issues/42.json")]
            (claim!)
            ;; End the claim as the selected request returns. A reclaim has
            ;; the same owner and grants, but a different claim UUID.
            (with-redefs [http/json! (fn [c opts]
                                       (let [response (request c opts)]
                                         (when (= release-after (:path opts))
                                           (is (zero? (:exit (run "release" id))))
                                           (when (= :reclaimed when-released) (claim!)))
                                         response))]
              (let [r (run-ticket root ["create"] ["--title" "New issue" "--text" "Details"
                                                   "--item" id "--link" "blocks:42"])
                    posts (filter #(= :post (:method %)) @(:requests srv))]
                (if (= :created when-released)
                  (do
                    (is (= 4 (:exit r)))
                    (is (str/includes? (:err r) "#43 was created"))
                    (is (= ["/issues.json"] (mapv :uri posts)))
                    (is (not (str/includes? (:out (run "show" id)) "#43")))
                    (is (true? (get-in (json/parse-string (slurp (str (fs/path root "writes.log"))) true)
                                       [:change :partial]))))
                  (do
                    (is (= 3 (:exit r)))
                    (is (empty? posts))
                    (is (not (fs/exists? (fs/path root "writes.log"))))))))))))))

(deftest redmine-link-audit-only-records-accepted-posts
  (tu/with-isolated-config
    (let [state (atom {:reject-target 41 :posts []})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              audit (fs/path root "writes.log")
              write! #(run-ticket root [%1] %2 "--approved" "Write test issues")]
          (is (= 4 (:exit (write! "link" ["42" "blocks:41"]))))
          (is (not (fs/exists? audit)))
          (let [r (write! "create" ["--title" "Example" "--text" "Details"
                                    "--link" "blocks:42,relates:41,blocked-by:42"])
                entries (map #(json/parse-string % true) (str/split-lines (slurp (str audit))))]
            (is (= 4 (:exit r)))
            (is (str/includes? (:err r) "#43 was created, but"))
            (is (= [41 42 41] (mapv :issue_to_id (:posts @state))))
            (is (= ["#43"] (mapv :ref entries)))
            (is (= {:op "create" :title "Example" :project "proj" :type "Bug" :partial true
                    :links [{:kind "blocks" :ref "#42"}]}
                   (:change (last entries)))))
          (is (= 4 (:exit (write! "create" ["--title" "Another" "--text" "Details" "--link" "blocks:41"]))))
          (let [entry (json/parse-string (last (str/split-lines (slurp (str audit)))) true)]
            (is (= {:op "create" :title "Another" :project "proj" :type "Bug" :partial true} (:change entry)))))))))

(deftest redmine-link-audit-records-unconfirmed-posts
  (tu/with-isolated-config
    (let [state (atom {:unclear-target 41 :posts []})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              write! #(run-ticket root [%1] %2 "--approved" "Write test issues")
              entry #(json/parse-string (last (str/split-lines (slurp (str (fs/path root "writes.log"))))) true)
              r (write! "link" ["42" "blocks:41"])]
          (is (= 4 (:exit r)))
          (is (str/includes? (:err r) "The link may exist"))
          (is (= {:op "link" :partial true :unconfirmed-links [{:kind "blocks" :ref "#41"}]}
                 (:change (entry))))
          (is (= 4 (:exit (write! "create" ["--title" "Example" "--text" "Details"
                                            "--link" "blocks:42,relates:41"]))))
          (is (= {:op "create" :title "Example" :project "proj" :type "Bug" :partial true
                  :links [{:kind "blocks" :ref "#42"}]
                  :unconfirmed-links [{:kind "relates" :ref "#41"}]}
                 (:change (entry)))))))))

(deftest failed-links-are-unconfirmed-unless-refused
  (doseq [[unconfirmed? e] [[true (ex-info "timeout" {:taskdock/exit 1 :http/status :unreachable})]
                            [true (ex-info "bad gateway" {:taskdock/exit 1 :http/status 502})]
                            [true (ex-info "unreadable answer" {})]
                            [false (ex-info "rejected" {:taskdock/exit 1 :http/status 422})]
                            [false (ex-info "claim ended before the write" {:taskdock/exit 3})]]]
    (let [link {:kind "blocks" :ref "#41"}
          receipt (tickets/post-links! "#42" [link] (fn [_] (throw e)))]
      (is (= (when unconfirmed? [link]) (:unconfirmed-links receipt)) (ex-message e))
      (is (empty? (:accepted-links receipt)))
      (is (str/includes? (:link-error receipt) (ex-message e))))))

(deftest redmine-failed-create-link-can-be-retried
  (tu/with-isolated-config
    (let [state (atom {:reject? true :posts [] :relations []})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}
                                         :gates {:grantable [:ticket-create :ticket-update]}}})
              id (tu/add! root "Follow up #42")
              run #(apply tu/run-cli "--root" root "--by" "redmine-test" %&)]
          (is (zero? (:exit (run "claim" id))))
          (is (zero? (:exit (run "grant" id "ticket-create,ticket-update" "--note" "Create and link"))))
          (let [r (run-ticket root ["create"] ["--title" "New issue" "--text" "Details" "--item" id
                                               "--link" "blocks:42"])]
            (is (= 4 (:exit r)))
            (is (str/includes? (:err r) "#43 was created, but a link failed")))
          (is (re-find #"(?m)^.*Related.*#43" (:out (run "show" id))))
          (swap! state assoc :reject? false)
          (testing "the item's grant covers the created ticket"
            (let [r (run-ticket root ["link"] ["43" "blocks:42" "--item" id])]
              (is (zero? (:exit r)) (:err r)))))))))

(deftest redmine-links
  (tu/with-isolated-config
    (let [state (atom {:posts [] :relations [{:issue_id 41 :issue_to_id 42 :relation_type "relates"}]})]
      (tu/with-fake-server [srv #(relation-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              write! #(run-ticket root [%1] %2 "--approved" "Write test issues")
              link ["42" "blocked-by:41"]
              create ["--title" "New issue" "--text" "Details" "--link" "blocks:42,relates:41"
                      "--link" "blocks:#42,blocks:042,relates:#041"]]
          (testing "drafts check targets and show gates without posting"
            (let [draft (run-ticket root ["draft" "link"] link)
                  new (run-ticket root ["draft" "create"] create)]
              (is (str/includes? (:out draft) "blocked-by #41 Other issue"))
              (is (str/includes? (:out draft) "ticket-update"))
              (is (str/includes? (:out new) "ticket-create"))
              (is (str/includes? (:out new) "blocks #42 Example issue")))
            (is (= 1 (:exit (run-ticket root ["link"] link))))
            (is (= 1 (:exit (write! "create" (conj create "--link" "blocks:99")))))
            (is (nil? (:created @state)))
            (is (empty? (:posts @state))))
          (testing "read back reversed blocks and skip existing links in either relates direction"
            (is (= 0 (:exit (write! "link" link))))
            (doseq [args [link ["42" "relates:41"]]]
              (is (str/includes? (:out (write! "link" args)) "Nothing to do")))
            (is (= [{:issue_to_id 41 :relation_type "blocked"}] (:posts @state)))
            (swap! state assoc :ignore? true)
            (is (= 4 (:exit (write! "link" ["42" "blocks:41"]))))
            (swap! state assoc :ignore? false :posts []))
          (testing "create sends each distinct relation once"
            (let [r (write! "create" create)]
              (is (= 0 (:exit r)) (:err r))
              (is (= [{:issue_to_id 42 :relation_type "blocks"}
                      {:issue_to_id 41 :relation_type "relates"}] (:posts @state)))))
          (testing "failed posts and missing read-back both name the created issue"
            (doseq [failure [:ignore? :reject?]]
              (swap! state assoc :relations [] failure true)
              (let [r (write! "create" create)]
                (is (= 4 (:exit r)))
                (is (str/includes? (:err r) "#43 was created, but")))
              (swap! state dissoc failure))))))))

(deftest redmine-writes
  (tu/with-isolated-config
    (let [state (atom {:status-id 1 :journals [{:id 100 :notes "First\n\n*Second*"}]})
          text "First\n\n*Second*"
          approval ["--approved" "write to the test project"]]
      (tu/with-fake-server [srv #(handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}
                                                   :statuses {"wip" "In Progress"}
                                                   :users {"reviewer" "bob"}}}})
              draft (fn [op & args] (run-ticket root ["draft" op] args))
              apply! (fn [op & args] (apply run-ticket root [op] args approval))
              write-count #(count (filter (comp #{:post :put} :method) @(:requests srv)))]
          (testing "create validates the project's trackers and keeps the description verbatim"
            (let [args ["--title" "Example issue" "--text" text]]
              (let [r (apply draft "create" args)]
                (is (= 0 (:exit r)) (:err r))
                (is (not (str/includes? (:out r) "Labels")))
                (is (not (str/includes? (:out r) "Warning:"))))
              (let [no-default (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                               :create {:project "proj"}}}})]
                (doseq [[opts message] [[[] "Redmine tracker is required"]
                                        [["--type" "Task"] "unknown Redmine tracker: Task"]]]
                  (let [r (run-ticket no-default ["draft" "create"] (concat args opts))]
                    (is (= 1 (:exit r)))
                    (is (str/includes? (:err r) (str message ": give --type NAME; valid trackers: Bug, Feature"))
                        (:err r)))))
              (is (= 1 (:exit (apply draft "create" "--project" "missing" args))))
              (is (zero? (write-count)))
              (is (= 0 (:exit (apply apply! "create" "--type" "bug" args))))
              (is (= {:project_id 7 :tracker_id 4 :subject "Example issue" :description text}
                     (:created @state)))))
          (testing "a project with no fields needs no field definitions lookup"
            (swap! state assoc :no-project-fields? true)
            (let [n (count @(:requests srv))
                  r (draft "create" "--title" "Example issue" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (not (str/includes? (:out r) "Warning:")))
              (is (not-any? #(= "/custom_fields.json" (:uri %)) (drop n @(:requests srv)))))
            (swap! state dissoc :no-project-fields?))
          (testing "note requires a new journal even if an earlier note has the same text"
            (let [r (draft "note" "42" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "#42 — Example issue")))
            (swap! state assoc :ignore-note? true)
            (is (= 4 (:exit (apply! "note" "#42" "--text" text))))
            (swap! state dissoc :ignore-note?)
            (let [r (apply! "note" "42" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "/issues/42#change-101"))
              (is (= text (-> @state :journals last :notes)))))
          (testing "status aliases, no-ops, and silently ignored changes"
            (is (= 0 (:exit (apply! "status" "42" "WIP"))))
            (let [before (write-count)]
              (is (= 0 (:exit (apply! "status" "#42" "in progress" "--note" "no change"))))
              (is (= before (write-count))))
            (let [r (apply! "status" "#42" "Closed")]
              (is (= 4 (:exit r)))
              (is (str/includes? (:err r) "read-back did not show the status write"))))
          (testing "whole names and logins take precedence over partial matches"
            (is (= 0 (:exit (apply! "assign" "#42" "BOB EXAMPLE"))))
            (is (= 2 (:assignee-id @state)))
            (let [before (write-count)]
              (is (= 0 (:exit (apply! "assign" "#42" "reviewer"))))
              (is (= before (write-count))))
            (is (= 0 (:exit (apply! "assign" "#42" "BY"))))
            (is (= 3 (:assignee-id @state)))
            (doseq [target ["example" "missing"]]
              (let [r (draft "assign" "#42" target)]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) "Bob Example (bob)"))
                (is (str/includes? (:err r) "Bob Exampleton (bobby)")))))
          (testing "assign me, unassign, and already unassigned"
            (is (= 0 (:exit (apply! "assign" "#42" "me"))))
            (is (= 1 (:assignee-id @state)))
            (is (= 0 (:exit (apply! "assign" "#42" "none"))))
            (is (nil? (:assignee-id @state)))
            (let [before (write-count)]
              (is (= 0 (:exit (apply! "assign" "#42" "none"))))
              (is (= before (write-count)))))
          (testing "edit: the draft shows old and new, apply sends only what changes"
            (swap! state assoc :description "Old\r\ntext")
            (let [r (draft "edit" "#42" "--title" "New title" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Title: Example issue -> New title"))
              (is (str/includes? (:out r) "Current description:\nOld\ntext"))
              (is (str/includes? (:out r) (str "New description:\n" text)))
              (is (nil? (:edits @state))))
            (let [r (apply! "edit" "#42" "--title" "New title" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "#42 edited: "))
              (is (= [{:subject "New title" :description text}] (:edits @state)))))
          (testing "edit: the same text again is a no-op, though Redmine stored CRLF"
            (let [r (apply! "edit" "#42" "--title" "New title" "--text" text)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Nothing to do"))
              (is (= 1 (count (:edits @state))))))
          (testing "edit: a title alone leaves the description"
            (is (= 0 (:exit (apply! "edit" "#42" "--title" "Third"))))
            (is (= {:subject "Third"} (last (:edits @state))))))))))

(deftest redmine-custom-field-writes
  (tu/with-isolated-config
    (let [state (atom {:status-id 1 :field-values {11 "preview"}})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)
                                                   :create {:project "proj" :type "Bug"}}}})
              draft (fn [op & args] (run-ticket root ["draft" op] args))
              apply! (fn [op & args]
                       (run-ticket root [op] args "--approved" "write to the test project"))
              puts #(filterv (comp #{:put} :method) @(:requests srv))]
          (testing "create accepts repeated fields and preserves commas and equals signs"
            (let [args ["--title" "Example" "--text" "Description"
                        "--field" "release channel=preview"
                        "--field" "Platforms=a,b=c"
                        "--field" "Platforms=linux" "--field" "13=macos"]
                  r (apply draft "create" args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Platforms (13): [\"a,b=c\" \"linux\" \"macos\"]"))
              (is (nil? (:created @state)))
              (is (= 0 (:exit (apply apply! "create" args))))
              (is (= [{:id 11 :value "preview"} {:id 13 :value ["a,b=c" "linux" "macos"]}]
                     (:custom_fields (:created @state))))))
          (testing "drafts validate field names and list choices without writing"
            (let [unknown (draft "set" "#42" "missing" "value")
                  invalid (draft "status" "#42" "Closed" "--field" "11=typo")]
              (is (= 1 (:exit unknown)))
              (is (str/includes? (:err unknown) "Platforms (13)"))
              (is (= 1 (:exit invalid)))
              (is (str/includes? (:err invalid) "valid values: preview, stable"))
              (is (= 1 (:exit (draft "status" "#42" "Closed" "--field" "11"))))
              (is (empty? (puts)))))
          (testing "a project field on a different tracker cannot pass draft or write checks"
            (swap! state assoc :tracker-id 6 :non-admin? true)
            (let [args ["#42" "Closed" "--field" "Release channel=stable"]]
              (is (= 1 (:exit (apply draft "status" args))))
              (is (= 1 (:exit (apply apply! "status" args))))
              (is (= 1 (:exit (apply! "set" "#42" "11" "stable"))))
              (is (empty? (puts)))
              (is (= 1 (:status-id @state))))
            ;; An empty field listed on the issue is still available.
            (is (= 0 (:exit (draft "set" "#42" "Build notes" "ready"))))
            (swap! state dissoc :tracker-id))
          (testing "create rejects a field excluded by the tracker, or warns if scope is unknown"
            (let [args ["--title" "Feature" "--text" "Description" "--type" "Feature"
                        "--field" "11=stable"]
                  created (:created @state)
                  r (apply draft "create" args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "tracker Feature uses these fields: Release channel"))
              (swap! state dissoc :non-admin?)
              (is (= 1 (:exit (apply draft "create" args))))
              (is (= 1 (:exit (apply apply! "create" args))))
              (is (= created (:created @state)))))
          (testing "a non-admin can draft and send a status and required field in one PUT"
            (swap! state assoc :non-admin? true)
            (let [args ["#42" "Closed" "--field" "11=stable"]
                  r (apply draft "status" args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Status: New -> Closed"))
              (is (str/includes? (:out r) "Release channel (11): \"preview\" -> \"stable\""))
              (is (= 0 (:exit (apply apply! "status" args))))
              (is (= [{:issue {:status_id 5 :custom_fields [{:id 11 :value "stable"}]}}]
                     (mapv :json (puts))))
              (is (= 0 (:exit (apply apply! "status" args))))
              (is (= 1 (count (puts))))))
          (testing "an unchanged status can still update fields, and set can skip a no-op"
            (is (= 0 (:exit (apply! "status" "#42" "Closed" "--field" "11=preview"))))
            (is (= {:issue {:custom_fields [{:id 11 :value "preview"}]}} (:json (last (puts)))))
            (is (= 0 (:exit (apply! "set" "#42" "Release Channel" "stable"))))
            (is (= 0 (:exit (apply! "set" "#42" "11" "stable"))))
            (is (= 3 (count (puts)))))
          (testing "read-back rejects an ignored field even when the status changed"
            (swap! state assoc :ignore-fields? true)
            (let [r (apply! "status" "#42" "In Progress" "--field" "11=preview")]
              (is (= 2 (:status-id @state)))
              (is (= 4 (:exit r)))
              (is (str/includes? (:err r) "read-back did not show the status write")))
            (is (= 4 (:exit (apply! "set" "#42" "11" ""))))
            (is (= 4 (:exit (apply! "create" "--title" "Ignored field" "--text" "Description"
                                    "--field" "11=stable"))))))))))

(deftest redmine-required-custom-fields
  (tu/with-isolated-config
    (let [required {:is_required true}
          state (atom {:status-id 1 :field-definitions {11 required 12 required 13 required}})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [cfg {:adapter :redmine :base-url (:url srv) :create {:project "proj" :type "Bug"}}
              root (tu/make-ws {:config {:tickets cfg}})
              with-defaults (tu/make-ws {:config {:tickets
                                                  (assoc-in cfg [:create :fields]
                                                            {"proj" {"Release channel" "stable"
                                                                     "Build notes" "ready"
                                                                     "Platforms" ["linux" "macos"]
                                                                     :trackers {"Bug" {"11" "preview"}}}})}})
              create-args ["--title" "Example issue" "--text" "Description"]
              draft #(run-ticket %1 ["draft" %2] %3)
              apply! #(run-ticket %1 [%2] %3 "--approved" "write to the test project")
              writes #(filterv (comp #{:post :put} :method) @(:requests srv))]
          (testing "create warns about missing fields and lets Redmine enforce the workflow"
            (let [r (draft root "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Blank custom fields marked required: Platforms, Release channel"))
              (is (str/includes? (:out r) "To set them, add --field 'Platforms=VALUE' --field 'Release channel=VALUE'."))
              (is (not (str/includes? (:out r) "Build notes"))))
            (is (empty? (writes)))
            (is (= 0 (:exit (apply! root "create" create-args))))
            (swap! state assoc :validation-errors ["Release channel cannot be blank"])
            (let [r (apply! root "create" create-args)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "HTTP 422"))
              (is (str/includes? (:err r) "--field 'Release channel=VALUE'")))
            (swap! state dissoc :validation-errors))
          (testing "the server's own create default also satisfies a required field"
            (swap! state assoc-in [:field-definitions 11 :default_value] "stable")
            (let [r (draft root "create" (into create-args ["--field" "Platforms=linux"]))]
              (is (= 0 (:exit r)) (:err r))
              (is (not (str/includes? (:out r) "Blank custom fields marked required"))))
            (swap! state update-in [:field-definitions 11] dissoc :default_value))
          (testing "tracker defaults override project defaults by field ID and stay in the payload"
            (let [r (draft with-defaults "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Release channel (11): \"preview\" (workspace default)"))
              (is (str/includes? (:out r) "Platforms (13): [\"linux\" \"macos\"] (workspace default)"))
              (is (not (str/includes? (:out r) "Build notes"))))
            (is (= 0 (:exit (apply! with-defaults "create" create-args))))
            (is (= {11 "preview" 13 ["linux" "macos"]}
                   (into {} (map (juxt :id :value)) (:custom_fields (:created @state)))))
            (let [r (draft with-defaults "create" (into create-args ["--field" "11="]))]
              (is (str/includes? (:out r) "Blank custom fields marked required: Release channel"))))
          (testing "non-admins can send defaults even when the tracker scope is unknown"
            (swap! state assoc :non-admin? true)
            (let [r (draft root "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "required last time: Release channel")))
            (let [r (draft with-defaults "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Build notes (12): \"ready\" (workspace default)"))
              (is (not (str/includes? (:out r) "Warning:"))))
            (let [r (apply! with-defaults "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "#43 "))
              (is (not (str/includes? (:out r) "Warning:")))
              (is (= {11 "preview" 12 "ready" 13 ["linux" "macos"]}
                     (into {} (map (juxt :id :value)) (:custom_fields (:created @state))))))
            (let [r (apply! with-defaults "create" (into create-args ["--field" "Build notes=explicit"]))]
              (is (= 4 (:exit r)) "an explicitly requested field must still be saved"))
            (swap! state assoc :ignored-create-field-ids #{11})
            (let [r (apply! with-defaults "create" create-args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "#43 "))
              (is (str/includes? (:out r) "Redmine did not save workspace defaults for: Release channel.")))
            (swap! state dissoc :ignored-create-field-ids)
            (swap! state dissoc :non-admin?))
          (testing "plain status drafts do not warn or look up a project or definitions"
            (swap! state assoc :field-values {13 ["existing"]} :project-forbidden? true)
            (let [request-count (count @(:requests srv))
                  r (draft with-defaults "status" ["#42" "In Progress"])]
              (is (= 0 (:exit r)) (:err r))
              (is (not (str/includes? (:out r) "Warning:")))
              (is (not-any? #{"/projects/7.json" "/custom_fields.json"}
                            (map :uri (drop request-count @(:requests srv))))))
            (is (= 0 (:exit (apply! with-defaults "status" ["#42" "In Progress"]))))
            (is (= {:issue {:status_id 2}} (:json (last (writes)))))
            (let [n (count (writes))
                  r (run-ticket with-defaults ["status"] ["#42" "In Progress"])]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Nothing to do"))
              (is (= n (count (writes))))))
          (testing "status with explicit fields warns only when definitions are available"
            (let [args ["#42" "New" "--field" "Platforms=linux"]
                  r (draft root "status" args)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "Blank custom fields marked required: Release channel"))
              (is (not (str/includes? (:out r) "To set them")))
              (swap! state assoc :non-admin? true)
              (let [r (draft root "status" args)]
                (is (= 0 (:exit r)) (:err r))
                (is (not (str/includes? (:out r) "Warning:"))))
              (swap! state dissoc :non-admin?)))
          (testing "set warns about blank required fields and sends only requested changes"
            (let [r (draft with-defaults "set" ["#42" "Platforms" "new"])]
              (is (str/includes? (:out r) "Blank custom fields marked required: Release channel")))
            (is (= 0 (:exit (apply! with-defaults "set" ["#42" "Platforms" "new"]))))
            (is (= {:issue {:custom_fields [{:id 13 :value ["new"]}]}} (:json (last (writes)))))
            (let [n (count (writes))]
              (is (= 0 (:exit (run-ticket with-defaults ["set"] ["#42" "Platforms" "new"]))))
              (is (= n (count (writes)))))
            (let [r (apply! root "set" ["#42" "Platforms" "new" "--field" "11=stable"])]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "#42 Platforms: [\"new\"]\n#42 Release channel: stable")))
            (is (= {11 "stable" 13 ["new"]} (:field-values @state))))
          (testing "server-only rules still produce retry flags after a 422"
            (swap! state assoc :non-admin? true
                   :validation-errors ["Release channel cannot be blank" "Platforms can't be blank"
                                       "Subject cannot be blank"])
            (let [r (apply! root "create" create-args)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "HTTP 422"))
              (is (str/includes? (:err r) "--field 'Release channel=VALUE' --field 'Platforms=VALUE'"))
              (is (not (str/includes? (:err r) "--field 'Subject=VALUE'"))))
            (let [r (apply! root "status" ["#42" "New"])]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "HTTP 422"))
              (is (str/includes? (:err r) "--field 'Release channel=VALUE'")))))))))

(deftest redmine-create-remembers-blank-fields
  (tu/with-isolated-config
    (let [state (atom {:non-admin? true :status-id 1})]
      (tu/with-fake-server [srv #(handler state %)]
        (let [cfg {:adapter :redmine :base-url (:url srv) :create {:project "proj" :type "Bug"}}
              root (tu/make-ws {:config {:tickets cfg}})
              args ["--title" "Example issue" "--text" "Description"]
              draft (fn [& opts] (run-ticket root ["draft" "create"] (into args opts)))
              cache (fs/path (config/state-dir) "redmine-required")]
          (testing "without definitions a draft explains how Redmine reports missing fields"
            (let [r (draft)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "HTTP 422"))
              (is (not (fs/exists? cache)))))
          (testing "only blank custom fields from a failed create become hints"
            (swap! state assoc :validation-errors ["Release channel cannot be blank"
                                                   "Platforms can't be blank." "Subject cannot be blank"
                                                   "Build notes is invalid"])
            (let [r (run-ticket root ["create"] args "--approved" "write to the test project")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "--field 'Release channel=VALUE' --field 'Platforms=VALUE'")))
            (is (= [#{11 13}] (map config/read-edn-file (fs/glob cache "*.edn"))))
            (let [r (draft)]
              (is (= 0 (:exit r)) (:err r))
              (is (str/includes? (:out r) "required last time: Platforms, Release channel"))
              (is (str/includes? (:out r) "--field 'Platforms=VALUE' --field 'Release channel=VALUE'"))
              (is (not (str/includes? (:out r) "Subject")))
              (is (not (str/includes? (:out r) "Build notes"))))
            (is (= 1 (count (filter #(= :post (:method %)) @(:requests srv))))))
          (testing "a different tracker or project has its own requirements"
            (doseq [opts [["--type" "Feature"] ["--project" "other"]]]
              (let [r (apply draft opts)]
                (is (= 0 (:exit r)) (:err r))
                (is (not (str/includes? (:out r) "required last time"))))))
          (testing "JSON includes only fields still blank after explicit values and clears"
            (let [r (draft "--field" "13=linux" "--field" "Release channel=" "--json")]
              (is (= ["Release channel"]
                     (get-in (json/parse-string (:out r) true) [:changes 0 :missing-fields])))))
          (testing "live requirements take precedence and workflow-only hints still apply"
            (swap! state assoc :non-admin? false :field-definitions {13 {:is_required true}})
            (let [r (draft)]
              (is (str/includes? (:out r) "marked required: Platforms."))
              (is (str/includes? (:out r) "required last time: Release channel.")))
            (swap! state assoc-in [:field-definitions 11 :default_value] "stable")
            (is (not (str/includes? (:out (draft)) "required last time"))))
          (testing "a successful create retires only hints for fields accepted blank"
            (swap! state dissoc :validation-errors :field-definitions)
            (let [r (run-ticket root ["create"] args "--field" "13=linux"
                                "--approved" "write to the test project")]
              (is (= 0 (:exit r)) (:err r)))
            (is (str/includes? (:out (draft)) "required last time: Platforms."))))))))

(deftest redmine-note-never-retries-503-with-retry-after
  (tu/with-isolated-config
    (let [state (atom {:puts 0 :journals [] :mode :503})]
      (tu/with-fake-server
        [srv (fn [{:keys [uri method json] :as req}]
               (if (and (= uri "/issues/42.json") (= method :put))
                 (let [n (:puts (swap! state update :puts inc))
                       notes (get-in json [:issue :notes])]
                   (case (:mode @state)
                     :503 (do
                            ;; Server applied the note, then returned 503 with Retry-After.
                            (swap! state update :journals conj {:id (+ 100 n) :notes notes})
                            (if (= 1 n)
                              [503 {:error "busy"} {"Retry-After" "0"}]
                              [204 nil]))
                     :429 (if (= 1 n)
                            [429 {:error "rate limit"} {"Retry-After" "0"}]
                            (do
                              (swap! state update :journals conj {:id (+ 100 n) :notes notes})
                              [204 nil]))))
                 (handler state req)))]
        (let [root (tu/make-ws {:config {:tickets {:adapter :redmine :base-url (:url srv)}}})]
          (testing "503 with Retry-After does not retry Redmine note PUT"
            (let [r (run-ticket root ["note"] ["#42" "--text" "First note"] "--approved" "Post note")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "HTTP 503"))
              (is (= 1 (:puts @state)))
              (is (= 1 (count (:journals @state))))))
          (testing "429 with Retry-After still retries Redmine note PUT"
            (swap! state assoc :puts 0 :journals [] :mode :429)
            (let [r (run-ticket root ["note"] ["#42" "--text" "Second note"] "--approved" "Post note")]
              (is (= 0 (:exit r)) (:err r))
              (is (= 2 (:puts @state)))
              (is (= 1 (count (:journals @state)))))))))))
