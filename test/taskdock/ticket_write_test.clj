(ns taskdock.ticket-write-test
  "Exercise the ticket write CLI using plans and receipts from a stub adapter."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.config :as config]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu]
            [taskdock.tickets.core :as tickets]
            [taskdock.tickets.adf :as adf]
            [taskdock.tickets.jira :as jira]
            [taskdock.util :as u]))

(def ^:private cfg
  {:tickets {:adapter :github :repo "alice/project" :create {:labels ["default"]}}})

(def ^:private ref-url "https://example.com/alice/project/issues/42")

(defn- stub [events {:keys [mismatch? fail-note?]}]
  {:ref-key #(str/lower-case (if (str/starts-with? % "#") (str "alice/project" %) %))
   :plan-write (fn [{:keys [op target] :as req}]
                 (swap! events conj [:plan op])
                 (cond-> (assoc req :adapter-data :private)
                   (not= op :create) (assoc :title "Example ticket")
                   (= op :status) (assoc :before "Open" :after target :noop? (= target "Open"))
                   (= op :assign) (assoc :before "alice" :after target :noop? (= target "alice"))))
   :apply-write (fn [{:keys [op ref] :as plan}]
                  (swap! events conj [:apply op plan])
                  (when (and (= op :note) fail-note?)
                    (throw (ex-info "server refused the comment" {})))
                  {:ref (or ref "alice/project#42") :comment-id 1})
   :verify-write (fn [{:keys [op after]} {:keys [ref]}]
                   (swap! events conj [:verify op])
                   (when-not mismatch?
                     (cond-> {:ref ref :url ref-url}
                       (= op :note) (assoc :url (str ref-url "#comment-1"))
                       (= op :status) (assoc :status after)
                       (= op :assign) (assoc :assignee after))))})

(defn- td [root & args]
  (apply tu/run-approved (concat args ["--root" root "--by" "alice-1"])))

(defn- ticket
  "Run `ticket OP ARGS` (the write) when args hold the marker :write, and `ticket draft OP ARGS`
  otherwise: the same arguments make a draft or a write. The marker is not passed on."
  [root & args]
  (if (some #{:write} args)
    (apply td root "ticket" (remove #{:write} args))
    (apply td root "ticket" "draft" args)))

(defn- claim [root ref & grants]
  ;; -q: these tests count requests and serve only the refs they write to, so add makes no
  ;; existence check here (add-checks-related in views_test covers it).
  (let [id (tu/add! root "Example item" "--related" ref "-q")]
    (is (zero? (:exit (td root "claim" id))))
    (doseq [[gate note] grants]
      (is (zero? (:exit (td root "grant" id gate "--note" note)))))
    id))

(defn- audit [root]
  (let [path (fs/path root "writes.log")]
    (when (fs/exists? path)
      (mapv #(json/parse-string % true) (str/split-lines (slurp (str path)))))))

(defn- writes [events]
  (filter #(= :apply (first %)) @events))

(deftest help-and-drafts
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])]
      (with-redefs [tickets/adapter (constantly (stub events {}))]
        (doseq [op ["create" "note" "edit" "status" "assign"]]
          (let [{:keys [exit out]} (td root "ticket" op "-h")]
            (is (= 0 exit))
            (is (str/includes? out (str "Usage: taskdock ticket " op)))
            (is (str/includes? out "--approved")))
          (let [{:keys [exit out]} (td root "ticket" "draft" op "-h")]
            (is (= 0 exit))
            (is (str/includes? out (str "Usage: taskdock ticket draft " op)))
            (is (not (str/includes? out "--apply")))
            (is (not (str/includes? out "--approved")))))
        (testing "--apply is gone: an unknown flag on the write and the draft; nothing planned"
          (doseq [args [["ticket" "note" "#42" "--text" "hello" "--apply"]
                        ["ticket" "draft" "note" "#42" "--text" "hello" "--apply"]]]
            (let [{:keys [exit err]} (apply td root args)]
              (is (= 1 exit))
              (is (str/includes? err "unknown flag: --apply"))))
          (is (empty? @events)))
        (testing "a write without a grant or --approved refuses and writes nothing"
          (let [{:keys [exit err]} (td root "ticket" "note" "#42" "--text" "hello")]
            (is (= 1 exit))
            (is (str/includes? err "missing or forbidden gates: ticket-note")))
          (is (empty? (writes events))))
        (testing "a draft takes no --approved"
          (doseq [flag ["--approved=yes"]]
            (let [{:keys [exit err]} (td root "ticket" "draft" "note" "#42" "--text" "hello" flag)]
              (is (= 1 exit))
              (is (str/includes? err "unknown flag")))))
        (let [result (binding [*in* (java.io.StringReader. "First line\nSecond line\n")]
                       (ticket root "note" "#42" "--text-file" "-" "--json"))
              draft (json/parse-string (:out result) true)]
          (is (= 0 (:exit result)))
          (is (= "First line\nSecond line\n" (get-in draft [:changes 0 :text])))
          (is (= "Example ticket" (get-in draft [:changes 0 :title])))
          (is (= [{:gate "ticket-note" :granted false :basis nil :forbidden false}]
                 (:gates draft)))
          (is (nil? (get-in draft [:changes 0 :adapter-data]))))
        (let [{:keys [exit out]} (ticket root "create" "--title" "Example"
                                         "--text" "Description" "--mention" "#1" "--mention" "#2,#3"
                                         "--label" "alice" "--label" "task, bug")]
          (is (= 0 exit))
          (is (str/includes? out "Project: alice/project"))
          (is (str/includes? out "Labels: alice, task, bug") "--label takes comma lists")
          (is (str/includes? out "Description\n\nRelated: #1, #2, #3") "--mention takes comma lists"))
        (is (= 1 (:exit (ticket root "create" "--title" "Example" "--text" "D" "--related" "#1")))
            "create takes --mention, not --related")
        (is (= 1 (:exit (ticket root "note" "#42" "--text" "hello" "--text-file" "-"))))
        (is (empty? (writes events)))
        (is (nil? (audit root)))))))

(deftest writes-record-the-session
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config (assoc cfg :user {:by "alice"})})
          events (atom [])
          by "claude-0b9d2f4e-1111-4222-8333-444455556666"
          cli #(apply tu/run-approved "--root" root "--by" %&)
          create ["create" "--title" "Example" "--text" "Description"]
          sessions #(json/parse-string (:out (cli by "session" "list" "--json")) true)]
      (with-redefs [tickets/adapter (constantly (stub events {}))]
        (testing "a draft records nothing"
          (is (zero? (:exit (apply cli by "ticket" "draft" create))))
          (is (empty? (session/all-sessions))))
        (testing "a write without an item shows the session under its agent"
          (is (zero? (:exit (apply cli by "ticket" (conj create "--approved" "yes")))))
          (is (= [[by "claude" "live"]] (map (juxt :id :agent :state) (sessions)))))
        (testing "a write after session end reopens the session; a draft does not"
          (is (str/includes? (:out (cli by "session" "end")) (str "session " by " ended")))
          (is (zero? (:exit (apply cli by "ticket" "draft" create))))
          (is (empty? (sessions)))
          (is (zero? (:exit (cli by "ticket" "note" "#42" "--text" "hello" "--approved" "yes"))))
          (is (= [by] (map :id (sessions)))))
        (testing "the human is never recorded"
          (is (zero? (:exit (cli "alice" "ticket" "note" "#42" "--text" "hello" "--approved" "yes"))))
          (is (nil? (session/read-session "alice"))))))))

(deftest bare-ticket-refs
  (tu/with-isolated-config
    (testing "the workspace default repo or project scopes the number"
      (doseq [config [{:adapter :github :repo "alice/project"}
                      {:adapter :gitlab :project "team/project"}]]
        (let [root (tu/make-ws {:config {:tickets config}})
              events (atom [])
              item (claim root "#42" ["ticket-note" "Post the comment"])]
          (with-redefs [tickets/adapter (constantly (stub events {}))]
            (let [r (ticket root "note" "42" "--text" "hello" "--item" item :write)]
              (is (= 0 (:exit r)) (:err r))
              (is (= "#42" (:ref (first (audit root))))))))))
    (testing "without a default target, errors give forms for the configured adapter"
      (doseq [[config forms] [[{:adapter :github} "owner/repo#123"]
                              [{:adapter :gitlab} "group/project#123"]
                              [{:adapter :jira} "PROJ-123"]
                              [{:adapter :none} "#123 or PROJ-123"]
                              [{:adapter :redmine :ref-regex "#[1-9]\\d{3}"} "#[1-9]"]]]
        (let [root (tu/make-ws {:config {:tickets config}})]
          (doseq [mode [[] [:write]]]
            (let [{:keys [exit err]} (apply ticket root "note" "42" "--text" "hello" mode)]
              (is (= 1 exit))
              (is (str/includes? err "not a ticket ref: 42; use "))
              (is (str/includes? err forms)))))))))

(deftest mentions-in-another-project
  (tu/with-isolated-config
    (doseq [[adapter project-key] [[:github :repo] [:gitlab :project]]]
      (let [root (tu/make-ws {:config {:tickets {:adapter adapter project-key "alice/project"}}})]
        (with-redefs [tickets/adapter (constantly (stub (atom []) {}))]
          (doseq [[project related] [["alice/project" "#42, #43, bob/tools#44"]
                                     ["bob/other" "alice/project#42, alice/project#43, bob/tools#44"]]]
            (let [{:keys [exit out err]} (ticket root "create" "--project" project "--title" "Example"
                                                 "--text" "Description" "--mention" "42,#43,bob/tools#44")]
              (is (zero? exit) err)
              (is (str/includes? out (str "\nRelated: " related "\n"))))))))))

(deftest approval-and-grants
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])
          id (claim root "#42" ["ticket-update" "Yes (update)"] ["ticket-note" "Post the comment"])
          other (claim root "#41" ["ticket-update" "Update #41"])
          open (tu/add! root "Open item")]
      (with-redefs [tickets/adapter (constantly (stub events {}))]
        (testing "apply needs both gates before either write"
          (let [partial (claim root "#42" ["ticket-update" "Update only"])
                r (ticket root "status" "#42" "Closed" "--note" "Ready"
                          "--item" partial :write)]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "ticket-note"))
            (is (not (str/includes? (:err r) "ticket-update")))))
        (testing "the item has to exist, be held by the session, and name the ref for a grant"
          (doseq [item ["T999" open other]]
            (is (= 1 (:exit (ticket root "assign" "#42" "bob" "--item" item :write)))))
          (is (= 1 (:exit (tu/run-cli "ticket" "assign" "#42" "bob"
                                      "--root" root "--by" "bob-1" "--item" id))))
          (is (empty? (writes events)))
          (is (nil? (audit root))))
        (testing "equivalent refs and separate grant entries cover both writes"
          (let [r (ticket root "status" "alice/project#42" "Closed" "--note" "Ready\nDetails"
                          "--item" id :write)]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) "status: Closed"))
            (is (str/includes? (:out r) "#comment-1")))
          (is (= [:status :note] (mapv second (writes events))))
          (is (= ["grant" "grant"] (mapv :basis (audit root))))
          (is (= ["ticket-update" "ticket-note"] (mapv :gate (audit root))))
          (is (= "Ready" (get-in (second (audit root)) [:change :first-line])))
          (is (= [id id] (mapv :item (audit root)))))
        (testing "fresh approval can cover a ref absent from the item's grants"
          (let [r (ticket root "assign" "#42" "bob" "--item" other
                          "--approved" "Yes, assign #42 to bob" :write)]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) "assignee: bob")))
          (let [entry (last (audit root))]
            (is (re-matches #"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ" (:time entry)))
            (is (= "alice-1" (:by entry)))
            (is (= "#42" (:ref entry)))
            (is (= "approval" (:basis entry)))
            (is (= "Yes, assign #42 to bob" (:approval entry)))
            (is (= {:op "assign" :before "alice" :after "bob"} (:change entry)))))))))

(deftest audit-time-is-utc-and-old-entries-stay
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          log (fs/path root "writes.log")
          old "{\"time\":\"2026-12-22T12:18:53.383648240\",\"by\":\"alice-1\"}\n"
          zone (java.util.TimeZone/getDefault)]
      (spit (str log) old)
      (try
        (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "GMT+05:30"))
        (with-redefs [tickets/adapter (constantly (stub (atom []) {}))]
          (binding [u/*now* (java.time.LocalDateTime/of 2030 1 6 2 0 0 123456789)]
            (is (zero? (:exit (ticket root "assign" "#42" "bob" "--approved" "Assign it" :write))))))
        (finally (java.util.TimeZone/setDefault zone)))
      (is (= "2030-01-05T20:30:00Z" (:time (last (audit root)))))
      (is (= 2 (count (audit root))))
      (is (str/starts-with? (slurp (str log)) old)))))

(deftest ticket-grant-removed-during-planning
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])
          id (claim root "#42" ["ticket-update" "Update #42"])
          adapter (stub events {})
          ws (config/load-workspace root {} {})
          plan (fn [req]
                 (files/rewrite! ws id {:update #(item/remove-field % "Granted")})
                 ((:plan-write adapter) req))]
      (with-redefs [tickets/adapter (constantly (assoc adapter :plan-write plan))]
        (let [r (ticket root "assign" "#42" "bob" "--item" id :write)]
          (is (= 3 (:exit r)))
          (is (str/includes? (:err r) "authorization changed"))
          (is (empty? (writes events)))
          (is (nil? (audit root))))))))

(defn- forbid-ticket-write! [root gate]
  (let [path (fs/path root "config.edn")]
    (spit (str path) (pr-str (assoc-in (config/read-edn-file path) [:gates :forbidden] [gate])))))

(deftest ticket-gate-forbidden-during-planning
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])
          id (claim root "#42" ["ticket-update" "Update #42"])
          adapter (stub events {})
          plan (fn [req]
                 (forbid-ticket-write! root :ticket-update)
                 ((:plan-write adapter) req))]
      (with-redefs [tickets/adapter (constantly (assoc adapter :plan-write plan))]
        (let [r (ticket root "assign" "#42" "bob" "--item" id :write)]
          (is (= 3 (:exit r)) r)
          (is (str/includes? (:err r) "authorization changed"))
          (is (empty? (writes events)))
          (is (nil? (audit root))))))))

(deftest ticket-gate-forbidden-before-retry-without-item
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (tu/with-fake-server
        [srv (fn [{:keys [method]}]
               (if (= :get method)
                 [200 {:title "Example"}]
                 (do (forbid-ticket-write! root :ticket-note)
                     [429 {} {"Retry-After" "0"}])))]
        (let [path (fs/path root "config.edn")]
          (spit (str path) (pr-str (assoc-in cfg [:tickets :base-url] (:url srv)))))
        (let [r (ticket root "note" "#42" "--text" "Ready" "--approved" "Post it" :write)]
          (is (= 3 (:exit r)) r)
          (is (str/includes? (:err r) "authorization changed"))
          (is (= [:get :post] (mapv :method @(:requests srv))))
          (is (nil? (audit root))))))))

(deftest ticket-write-with-an-unknown-outcome-is-audited
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          state (atom {:id 42 :subject "Example" :description "Before" :status {:id 1 :name "New"}
                       :project {:id 7} :tracker {:id 4}})]
      (tu/with-fake-server
        [srv (fn [{:keys [method uri json]}]
               (cond
                 (= :put method) (do (swap! state merge (:issue json))
                                     (forbid-ticket-write! root :ticket-update)
                                     [503 {} {"Retry-After" "0"}])
                 (= "/issues/42.json" uri) [200 {:issue @state}]
                 :else [404 {}]))]
        (spit (str (fs/path root "config.edn"))
              (pr-str {:tickets {:adapter :redmine :base-url (:url srv)}}))
        (let [r (ticket root "edit" "#42" "--title" "After" "--approved" "Rename it" :write)]
          (is (= 4 (:exit r)) r)
          (is (str/includes? (:err r) "may have taken effect"))
          (is (= "After" (:subject @state)))
          (is (= 1 (count (filter #(= :put (:method %)) @(:requests srv)))))
          (is (= [["#42" "approval" "Rename it" {:op "edit" :before "Example" :after "After" :unconfirmed true}]]
                 (map (juxt :ref :basis :approval :change) (audit root)))))))))

(deftest ticket-grant-added-to-an-approved-write
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])
          id (claim root "#42")
          adapter (stub events {})
          apply-write (fn [plan]
                        (is (zero? (:exit (td root "grant" id "ticket-update" "--note" "Update #42"))))
                        ;; What http/request! does before it sends a write.
                        (http/*before-write*)
                        ((:apply-write adapter) plan))]
      (with-redefs [tickets/adapter (constantly (assoc adapter :apply-write apply-write))]
        (let [r (ticket root "assign" "#42" "bob" "--item" id "--approved" "Assign it" :write)]
          (is (zero? (:exit r)) (:err r))
          (is (= 1 (count (writes events))))
          (is (= ["approval" "Assign it"] ((juxt :basis :approval) (last (audit root))))))))))

(deftest create-gate-and-link
  (tu/with-isolated-config
    (doseq [grantable? [false true]]
      (let [root (tu/make-ws {:config (cond-> cfg grantable?
                                              (assoc :gates {:grantable [:ticket-create]}))})
            events (atom [])
            id (claim root "#1")
            grant (td root "grant" id "ticket-create" "--note" "Create it")
            args ["create" "--title" "Example" "--text" "Description" "--item" id :write]]
        (is (= (if grantable? 0 1) (:exit grant)))
        (with-redefs [tickets/adapter (constantly (stub events {}))]
          (when-not grantable?
            (let [r (apply ticket root args)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "ticket-create"))
              (is (empty? (writes events)))))
          (let [r (apply ticket root (cond-> args (not grantable?)
                                             (into ["--approved" "Yes, create Example"])))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) ref-url))
            (is (str/includes? (:out (td root "show" id)) "Related:** #1, alice/project#42"))
            (is (= ["default"] (get-in (first (writes events)) [2 :labels])))
            (is (= {:op "create" :title "Example" :project "alice/project" :labels ["default"]}
                   (:change (first (audit root)))))))))))

(deftest follow-up-ticket-for-done-item
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          events (atom [])
          id (claim root "#1")
          args ["create" "--title" "Follow-up" "--text" "Description"]
          with-item (into args ["--item" id])]
      (is (zero? (:exit (td root "start" id))))
      (let [{:keys [exit out]} (td root "done" id "--result" "Check complete")
            done-path (str/trim out)]
        (is (zero? exit))
        (with-redefs [tickets/adapter
                      (constantly (assoc (stub events {})
                                         :get-tickets (partial mapv #(hash-map :ref %))))]
          (let [{:keys [exit err]} (apply ticket root with-item)]
            (is (= 1 exit))
            (is (str/includes? err (str id " is done. Rerun without --item.")))
            (is (str/includes? err (str "taskdock link " id " --ticket REF")))
            (is (empty? @events)))
          (let [{:keys [exit out err]} (apply ticket root args)]
            (is (zero? exit) err)
            (is (str/includes? out "ticket-create: not granted")))
          (is (= 1 (:exit (apply ticket root (conj args :write)))))
          (is (empty? (writes events)))
          (let [created (apply ticket root (into args [:write "--approved" "Yes, create Follow-up"]))]
            (is (zero? (:exit created)) (:err created)))
          (let [{:keys [exit out err]} (td root "link" id "--ticket" "alice/project#42")]
            (is (zero? exit) err)
            (is (= done-path (str/trim out)))
            (is (str/includes? (slurp done-path) "Related:** #1, alice/project#42"))))))))

(deftest forbidden-no-op-and-failures
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          forbidden (tu/make-ws {:config (assoc cfg :gates {:forbidden [:ticket-note]})})
          events (atom [])]
      (with-redefs [tickets/adapter (constantly (stub events {}))]
        (let [r (ticket forbidden "note" "#42" "--text" "Hello" "--approved" "Post it" :write)]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "forbidden gates: ticket-note")))
        (let [r (ticket root "status" "#42" "Open" "--note" "No change" :write)]
          (is (= 0 (:exit r)))
          (is (str/includes? (:out r) "Nothing to do")))
        (is (empty? (writes events)))
        (is (nil? (audit root))))
      (with-redefs [tickets/adapter (constantly (stub events {:mismatch? true}))]
        (let [r (ticket root "status" "#42" "Closed" :write "--approved" "Close #42")]
          (is (= 4 (:exit r)))
          (is (str/includes? (:err r) "read-back did not show"))))
      (with-redefs [tickets/adapter (constantly (stub events {:fail-note? true}))]
        (let [r (ticket root "assign" "#42" "bob" "--note" "Ready"
                        :write "--approved" "Assign bob and post the comment")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "change was made"))
          (is (str/includes? (:err r) "comment failed"))))
      (is (= ["status" "assign"] (mapv #(get-in % [:change :op]) (audit root)))))))

(deftest jira-plain-text-adf
  (is (= {:type "doc" :version 1
          :content [{:type "paragraph" :content [{:type "text" :text "First"}
                                                 {:type "hardBreak"}
                                                 {:type "text" :text "Second"}]}
                    {:type "paragraph" :content [{:type "text" :text "**Plain**"}]}]}
         (jira/text->adf "First\nSecond\n\n**Plain**")))
  (is (= [{:type "paragraph"}]
         (:content (jira/text->adf ""))))
  (is (= (jira/text->adf "a\nb\n\nc") (jira/text->adf "a\r\nb\r\n\r\nc"))))

(defn- jira-write?
  "true for a request that changes Jira. A search is a POST too, but only reads."
  [{:keys [method uri]}]
  (and (#{:post :put :delete} method)
       (not (#{"/rest/api/3/search/jql" "/rest/api/2/search"} uri))))

(defn- jira-handler [state r]
  (let [{:keys [uri method json]} r]
    (cond
      (re-matches #"/rest/api/[23]/issue/createmeta/(PROJ|ALT)/issuetypes" uri)
      (let [start ((tu/query-params (:query r)) "startAt")
            types (case start
                    "0" [{:id "1" :name "Task"}]
                    "1" [{:id "2" :name "Bug"}]
                    [])]
        [200 (if (str/starts-with? uri "/rest/api/3/")
               {:issueTypes types :startAt (parse-long start) :maxResults 1 :total 2}
               {:values types :startAt (parse-long start) :maxResults 1 :isLast (not= "0" start)})])

      (and (= method :post) (str/ends-with? uri "/issue"))
      (do (swap! state assoc :issue json) [201 {:key "PROJ-99"}])

      ;; The duplicate check before a create: no open issue has the same summary.
      (#{"/rest/api/3/search/jql" "/rest/api/2/search"} uri)
      [200 {:issues [] :total 0 :isLast true}]

      (and (= method :post) (str/ends-with? uri "/comment"))
      (do (swap! state assoc :comment (:body json)) [201 {:id "123"}])

      (str/ends-with? uri "/comment/123")
      [200 {:id "123"
            :body (if (str/starts-with? uri "/rest/api/3/")
                    ;; The saved document has the same text but different text node boundaries.
                    {:type "doc" :version 1
                     :content [{:type "paragraph"
                                :content [{:type "text" :text "Hello"}
                                          {:type "hardBreak"}
                                          {:type "text" :text "world"}]}
                               {:type "paragraph"}
                               {:type "paragraph"
                                :content [{:type "text" :text "All "}
                                          {:type "text" :text "done"}]}]}
                    (:comment @state))}]

      (re-find #"/issue/PROJ-\d+$" uri)
      [200 {:key (last (str/split uri #"/")) :fields {:summary "Example"}}]

      :else [404 {:message "not found"}])))

(deftest jira-create-and-note
  (doseq [deployment [:cloud :datacenter]]
    (tu/with-isolated-config
      (let [state (atom {})]
        (tu/with-fake-server [srv #(jira-handler state %)]
          (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                     :deployment deployment
                                                     :create {:project "PROJ" :type "Task"
                                                              :labels ["default"]}}}})
                id (claim root "PROJ-1" ["ticket-note" "Post comment"])
                create ["create" "--title" "Example" "--text" "First\nSecond"
                        "--mention" "PROJ-12" "--mention" "PROJ-15" "--item" id]]
            (testing "draft and approval do not post"
              (is (= 0 (:exit (apply ticket root create))))
              (is (= 1 (:exit (apply ticket root (concat create [:write])))))
              (is (empty? (filter jira-write? @(:requests srv)))))
            (testing "create uses defaults, appends mentioned refs, and links the item"
              (let [r (apply ticket root (concat create [:write "--approved" "Create it"]))]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "/browse/PROJ-99"))
                (is (str/includes? (:out (td root "show" id)) "PROJ-99"))
                (is (= {:project {:key "PROJ"} :issuetype {:id "1"}
                        :summary "Example" :labels ["default"]
                        :description (if (= deployment :cloud)
                                       (jira/text->adf "First\nSecond\n\nRelated: PROJ-12, PROJ-15")
                                       "First\nSecond\n\nRelated: PROJ-12, PROJ-15")}
                       (:fields (:issue @state))))))
            (testing "flags override config"
              (let [r (ticket root "create" "--title" "Override" "--text" "Body"
                              "--project" "ALT" "--type" "Bug" "--label" "one" "--label" "two"
                              :write "--approved" "Create override")]
                (is (= 0 (:exit r)) (pr-str r))
                (is (= {:key "ALT"} (get-in @state [:issue :fields :project])))
                (is (= {:id "2"} (get-in @state [:issue :fields :issuetype])))
                (is (= ["one" "two"] (get-in @state [:issue :fields :labels])))))
            (testing "comment draft and verified write"
              (let [text "Hello\r\nworld\r\n\r\n\r\n\r\nAll done"
                    args ["note" "PROJ-1" "--text" text "--item" id]
                    n (count @(:requests srv))]
                (is (= 0 (:exit (apply ticket root args))))
                (is (not-any? #(= :post (:method %)) (drop n @(:requests srv))))
                (let [r (apply ticket root (concat args [:write "--json"]))]
                  (is (= 0 (:exit r)) (pr-str r))
                  (is (= "123" (:comment-id (json/parse-string (:out r) true))))
                  (is (str/includes? (:out r) "#comment-123"))
                  (is (= (if (= deployment :cloud) (jira/text->adf text) text)
                         (:comment @state))))))))))))

(deftest jira-attachments
  (tu/with-isolated-config
    (let [state (atom {})
          change-file (atom nil)
          upload? #(str/ends-with? (:uri %) "/attachments")
          handler (fn [r]
                    ;; Jira receives the comment before the attachment request.
                    (when (and @change-file (= :post (:method r)) (str/ends-with? (:uri r) "/comment"))
                      (spit @change-file "new"))
                    (if (upload? r)
                      (if (:reject @state)
                        [403 "echoed file contents"]
                        [200 [{:filename "a,b.log" :size 3} {:filename "test.sh" :size 2}]])
                      (jira-handler state r)))]
      (tu/with-fake-server [srv handler]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                   :deployment :datacenter
                                                   :create {:project "PROJ" :type "Task"}}}})
              log (str (fs/path root "a,b.log"))
              script (str (fs/path root "test.sh"))
              args ["--text" "Details" "--attach" log "--attach" script]
              note (into ["note" "PROJ-1"] args)
              create (into ["create" "--title" "Example"] args)]
          (spit log "abc")
          (spit script "xy")
          (let [draft (json/parse-string (:out (apply ticket root (conj note "--json"))) true)
                attachments (get-in draft [:changes 0 :attachments])
                digest "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"]
            (is (= {:name "a,b.log" :size 3 :sha256 digest} (first attachments)))
            (is (= "test.sh" (:name (second attachments))))
            (is (str/includes? (:out (apply ticket root create)) (str "a,b.log (3 bytes, SHA-256 " digest ")")))
            (is (= 1 (:exit (apply ticket root (conj note :write)))))
            (spit log "xyz")
            (is (= 3 (:exit (apply ticket root (into note [:write "--approved" "Post" "--draft-hash"
                                                           (:draft-hash draft)])))))
            (is (not-any? upload? @(:requests srv)))
            (reset! change-file log)
            (doseq [cmd [note create]]
              (spit log "abc")
              (let [r (apply ticket root (into cmd [:write "--approved" "Post"]))]
                (is (= 0 (:exit r)) (pr-str r))
                (is (= attachments (get-in (last (audit root)) [:change :attachments])))))
            (let [uploads (filter upload? @(:requests srv))]
              (is (= ["/rest/api/2/issue/PROJ-1/attachments" "/rest/api/2/issue/PROJ-99/attachments"]
                     (map :uri uploads)))
              (doseq [{:keys [body headers]} uploads]
                (is (= "no-check" (headers "x-atlassian-token")))
                (is (str/starts-with? (headers "content-type") "multipart/form-data; boundary="))
                (is (str/includes? body "name=\"file\"; filename=\"a,b.log\""))
                (is (str/includes? body "\r\n\r\nabc\r\n"))
                (is (str/includes? body "\r\n\r\nxy\r\n"))))
            (with-redefs [http/multipart! (fn [& _] (throw (ex-info "timeout" {:http/outcome-unknown? true})))]
              (doseq [cmd [note create]]
                (let [r (apply ticket root (into cmd [:write "--approved" "Post"]))
                      entry (last (audit root))]
                  (is (= 4 (:exit r)) r)
                  (is (some? (:ref entry)))
                  (is (true? (get-in entry [:change :partial])))
                  (is (true? (get-in entry [:change :unconfirmed]))))))
            (swap! state assoc :reject true)
            (let [r (apply ticket root (into create [:write "--approved" "Post"]))]
              (is (= 4 (:exit r)))
              (is (str/includes? (:err r) "PROJ-99 was created"))
              (is (not (str/includes? (:err r) "echoed")))
              (is (nil? (get-in (last (audit root)) [:change :unconfirmed])))
              (is (true? (get-in (last (audit root)) [:change :partial]))))))))))

(deftest github-refuses-attachments
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})]
      (doseq [cmd [["note" "#42"] ["create" "--title" "Example"]]]
        (let [r (apply ticket root (into cmd ["--text" "Details" "--attach" "missing"]))]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "--attach is unavailable for GitHub")))))))

(deftest jira-create-validates-project-and-type
  (tu/with-isolated-config
    (let [state (atom {})]
      (tu/with-fake-server [srv #(jira-handler state %)]
        (let [base {:adapter :jira :base-url (:url srv) :deployment :cloud}
              root (tu/make-ws {:config {:tickets (assoc-in base [:create :project] "PROJ")}})
              no-project (tu/make-ws {:config {:tickets base}})
              args ["create" "--title" "Example" "--text" "Body"]]
          (doseq [[extra message] [[[] "pass --type or set :tickets :create :type in the config"]
                                   [["--type" "Invalid"] "unknown Jira issue type: Invalid"]]]
            (let [r (apply ticket root (concat args extra))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) message))
              (is (str/includes? (:err r) "Task, Bug"))))
          (is (= 1 (:exit (apply ticket no-project args))))
          (is (empty? (filter jira-write? @(:requests srv))))
          (let [r (apply ticket root (concat args ["--type" "Task" :write "--approved" "Create it"]))]
            (is (= 0 (:exit r)) (pr-str r))
            (is (not (contains? (get-in @state [:issue :fields]) :labels)))))))))

(deftest jira-create-types-are-paged
  (doseq [[deployment api-version] [[:cloud 3] [:datacenter 2]]]
    (tu/with-fake-server [srv #(jira-handler (atom {}) %)]
      (let [a (jira/adapter {:base-url (:url srv) :deployment deployment})
            plan ((:plan-write a) {:op :create :project "PROJ" :type "Bug"})
            requests (filter #(str/includes? (:uri %) "/createmeta/") @(:requests srv))]
        (is (= "2" (:jira-type-id plan)))
        (is (= (repeat 2 (str "/rest/api/" api-version "/issue/createmeta/PROJ/issuetypes"))
               (map :uri requests)))
        (is (= ["0" "1"] (mapv #((tu/query-params (:query %)) "startAt") requests)))))))

(deftest jira-write-retries-and-scrubs-errors
  (let [token "fake-secret-token" email "alice@example.com"
        token-path (str (fs/path (tu/temp-dir) "token"))]
    (spit token-path token)
    (testing "429 retries, 503 never retries a POST"
      (doseq [status [429 503]]
        (let [attempts (atom 0)]
          (tu/with-fake-server [srv (fn [_]
                                      (if (= 1 (swap! attempts inc))
                                        [status {:message "retry"} {"Retry-After" "1"}]
                                        [201 {:id "123"}]))]
            (let [a (jira/adapter {:base-url (:url srv) :deployment :cloud
                                   :email email :token-file token-path})
                  t0 (System/currentTimeMillis)
                  result (try ((:apply-write a) {:op :note :ref "PROJ-1" :text "Hi"})
                              (catch Exception e e))]
              (if (= status 429)
                (do (is (= "123" (:comment-id result)))
                    (is (= 2 @attempts))
                    (is (>= (- (System/currentTimeMillis) t0) 900)))
                (do (is (= 503 (http/status-of result)))
                    (is (= 1 @attempts)))))))))
    (testing "write errors do not expose credentials"
      (tu/with-fake-server [srv (fn [r] [401 (str token " " email " "
                                                  (get-in r [:headers "authorization"]))])]
        (let [a (jira/adapter {:base-url (:url srv) :deployment :cloud
                               :email email :token-file token-path})
              msg (try ((:apply-write a) {:op :note :ref "PROJ-1" :text "Hi"})
                       (catch Exception e (ex-message e)))]
          (is (str/includes? msg "HTTP 401"))
          (is (not (str/includes? msg token)))
          (is (not (str/includes? msg email)))
          (is (not (str/includes? msg (subs (http/basic-auth email token) 6))))))
      (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
            a (jira/adapter {:base-url (str "http://127.0.0.1:" port) :deployment :cloud
                             :email email :token-file token-path})
            msg (try ((:apply-write a) {:op :note :ref "PROJ-1" :text "Hi"})
                     (catch Exception e (ex-message e)))]
        (is (str/includes? msg "cannot reach"))
        (is (not (str/includes? msg token)))
        (is (not (str/includes? msg email)))))))

(defn- assignable-match?
  "Whether fake user u answers an assignable search with params, roughly as Jira does:
  accountId= matches exactly; query= (Cloud) matches a prefix of a displayName word or of
  the email; username= (Data Center) also matches a prefix of the name."
  [params u]
  (let [prefix? (fn [q v] (and v (str/starts-with? (str/lower-case v) (str/lower-case q))))
        words #(str/split (str (:displayName %)) #"\s+")]
    (if-let [id (get params "accountId")]
      (= id (:accountId u))
      (let [q (or (get params "query") (get params "username"))]
        (or (some #(prefix? q %) (words u))
            (prefix? q (:displayName u))
            (prefix? q (:emailAddress u))
            (and (get params "username") (prefix? q (:name u))))))))

(defn- jira-issue
  "The fake's one issue, PROJ-1, as Jira returns it."
  [state]
  {:key "PROJ-1"
   :fields (cond-> {:project {:key "PROJ"}
                    :summary "Example"
                    :status {:name (:status state)}}
             (:assignee state) (assoc :assignee (:assignee state)))})

(defn- jira-workflow-handler
  "Fake Jira Cloud/DC handler supporting issue read, transitions, project statuses, assignable search, assignee, and comments."
  [state r]
  (let [{:keys [uri method json query]} r
        params (tu/query-params query)]
    (swap! state update :calls (fnil conj []) {:method method :uri uri :params params :json json})
    (cond
      (re-matches #"/rest/api/[23]/myself" uri)
      [200 (:myself @state)]

      (re-matches #"/rest/api/[23]/issue/PROJ-1/transitions" uri)
      (if (= method :get)
        [200 {:transitions (:transitions @state)}]
        (let [tid (get-in json [:transition :id])
              tr (some #(when (= tid (:id %)) %) (:transitions @state))]
          (swap! state assoc :last-transition json)
          (when tr
            (swap! state assoc :status (get-in tr [:to :name])))
          [204 ""]))

      (re-matches #"/rest/api/[23]/project/PROJ/statuses" uri)
      [200 (:project-statuses @state)]

      (re-matches #"/rest/api/[23]/user/assignable/search" uri)
      [200 (filterv #(assignable-match? params %) (:assignable @state))]

      (re-matches #"/rest/api/[23]/issue/PROJ-1/assignee" uri)
      (do
        (swap! state assoc :last-assignee json)
        (let [id (or (:accountId json) (:name json))
              matched (when id
                        (some #(when (= id (or (:accountId %) (:name %))) %)
                              (:all-users @state)))]
          (swap! state assoc :assignee matched))
        [204 ""])

      (re-matches #"/rest/api/[23]/issue/PROJ-1/comment" uri)
      (if (:fail-comment? @state)
        [500 {:errorMessages ["comment service down"]}]
        (do
          (swap! state assoc :comment (:body json))
          [201 {:id "123"}]))

      (re-matches #"/rest/api/[23]/issue/PROJ-1/comment/123" uri)
      [200 {:id "123"
            :body (if (str/starts-with? uri "/rest/api/3/")
                    (jira/text->adf (or (:comment-plain @state) "Ready"))
                    (:comment @state))}]

      (re-matches #"/rest/api/[23]/issue/PROJ-1" uri)
      [200 (jira-issue @state)]

      ;; The `key in (...)` search that `refs` makes; the fake knows only PROJ-1.
      (re-matches #"/rest/api/(3/search/jql|2/search)" uri)
      [200 {:issues [(jira-issue @state)] :total 1 :isLast true}]

      :else [404 {:message "not found"}])))

(deftest jira-status-transitions
  (doseq [deployment [:cloud :datacenter]]
    (tu/with-isolated-config
      (let [state (atom {:status "To Do"
                         :transitions [{:id "21" :name "Start Progress"
                                        :to {:id "3" :name "In Progress"}
                                        :fields {}}
                                       {:id "31" :name "Resolve"
                                        :to {:id "5" :name "Done"}
                                        :fields {:resolution {:required true
                                                              :name "Resolution"
                                                              :allowedValues [{:name "Done"} {:name "Fixed"}]}}}
                                       {:id "41" :name "Block"
                                        :to {:id "6" :name "Blocked"}
                                        :fields {:customfield_10010 {:required true :name "Blocker Reason"}}}]
                         :project-statuses [{:name "Task"
                                             :statuses [{:name "To Do"} {:name "In Progress"}
                                                        {:name "Done"} {:name "Blocked"} {:name "Closed"}]}]})]
        (tu/with-fake-server [srv #(jira-workflow-handler state %)]
          (let [cfg {:tickets {:adapter :jira :base-url (:url srv) :deployment deployment
                               :statuses {"wip" "In Progress" "done" "Done"}
                               :resolutions {"done" "Done"}}}
                root (tu/make-ws {:config cfg})
                id (claim root "PROJ-1" ["ticket-update" "Update status"])]
            (testing "draft sends no POST and transition succeeds via alias without /project/*/statuses"
              (let [d (ticket root "status" "PROJ-1" "wip" "--item" id)]
                (is (= 0 (:exit d)))
                (is (str/includes? (:out d) "To Do -> In Progress"))
                (is (empty? (filter #(= :post (:method %)) (:calls @state)))))
              (let [r (ticket root "status" "PROJ-1" "wip" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "PROJ-1 status: In Progress"))
                (is (= "In Progress" (:status @state)))
                (is (= {:transition {:id "21"}} (:last-transition @state)))
                (is (not-any? #(str/ends-with? (:uri %) "/project/PROJ/statuses") (:calls @state)))))

            (testing "already in that status writes nothing and exits 0"
              (let [before-calls (count (:calls @state))
                    r (ticket root "status" "PROJ-1" "in progress" "--item" id :write)]
                (is (= 0 (:exit r)))
                (is (str/includes? (:out r) "Already at In Progress"))
                (is (= 1 (- (count (:calls @state)) before-calls)))))

            (testing "missing transition for a real project status exits 4 and lists reachable statuses"
              (let [r (ticket root "status" "PROJ-1" "Closed" "--item" id)]
                (is (= 4 (:exit r)))
                (is (str/includes? (:err r) "In Progress, Done, Blocked"))))

            (testing "unknown status name exits 1 and lists reachable statuses"
              (let [r (ticket root "status" "PROJ-1" "Imaginary" "--item" id)]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) "unknown Jira status: Imaginary"))
                (is (str/includes? (:err r) "In Progress, Done, Blocked"))))

            (testing "transition requiring another field exits 4 with make the change by hand"
              (let [r (ticket root "status" "PROJ-1" "Blocked" "--item" id)]
                (is (= 4 (:exit r)))
                (is (str/includes? (:err r) "Blocker Reason"))
                (is (str/includes? (:err r) "make the change by hand"))))

            (testing "transition needing resolution uses :resolutions case-insensitively"
              (let [r (ticket root "status" "PROJ-1" "done" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (= {:transition {:id "31"} :fields {:resolution {:name "Done"}}}
                       (:last-transition @state)))))

            (testing "transition needing resolution without :resolutions entry exits 4 naming key and allowed values"
              (swap! state assoc :status "To Do")
              (let [no-res-root (tu/make-ws {:config (update cfg :tickets dissoc :resolutions)})
                    r (ticket no-res-root "status" "PROJ-1" "Done")]
                (is (= 4 (:exit r)))
                (is (str/includes? (:err r) ":tickets :resolutions"))
                (is (str/includes? (:err r) "\"Done\""))
                (is (str/includes? (:err r) "Done, Fixed"))
                (is (str/includes? (:err r) "make the change by hand"))))))))))

(deftest applied-write-clears-lookup-cache
  (tu/with-isolated-config
    (let [state (atom {:status "To Do"
                       :transitions [{:id "21" :name "Start Progress"
                                      :to {:id "3" :name "In Progress"} :fields {}}]})]
      (tu/with-fake-server [srv #(jira-workflow-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                   :deployment :cloud}
                                         :cache {:max-age "1h"}}})
              id (claim root "PROJ-1" ["ticket-update" "Update status"])
              refs #(:out (td root "refs" id))]
          (is (re-find #"PROJ-1\s+ticket\s+To Do" (refs)) "refs fills the cache")
          (is (zero? (:exit (ticket root "status" "PROJ-1" "In Progress" "--item" id :write))))
          (testing "refs shows the written status at once, although the cache is still fresh"
            (is (re-find #"PROJ-1\s+ticket\s+In Progress" (refs)))))))))

(deftest jira-assign-cloud-and-datacenter
  (doseq [deployment [:cloud :datacenter]]
    (tu/with-isolated-config
      (let [alice (if (= deployment :cloud)
                    {:accountId "acc-alice" :displayName "Alice" :emailAddress "alice@example.com"}
                    {:name "alice" :displayName "Alice" :emailAddress "alice@example.com"})
            alice-smith (if (= deployment :cloud)
                          {:accountId "acc-asmith" :displayName "Alice Smith" :emailAddress "asmith@example.com"}
                          {:name "asmith" :displayName "Alice Smith" :emailAddress "asmith@example.com"})
            bob (if (= deployment :cloud)
                  {:accountId "acc-bob" :displayName "Bob Example" :emailAddress "bob@example.com"}
                  {:name "bob.smith" :displayName "Bob Example" :emailAddress "bob@example.com"})
            carol-hidden (if (= deployment :cloud)
                           {:accountId "acc-carol" :displayName "Carol Hidden"}
                           {:name "carol" :displayName "Carol Hidden"})
            state (atom {:status "In Progress"
                         :myself alice
                         :all-users [alice alice-smith bob carol-hidden]
                         :assignable [alice alice-smith bob carol-hidden]})]
        (tu/with-fake-server [srv #(jira-workflow-handler state %)]
          (let [alias-val (if (= deployment :cloud) "acc-bob" "bob.smith")
                root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                     :deployment deployment
                                                     :users {"bob" alias-val}}}})
                id (claim root "PROJ-1" ["ticket-update" "Assign ticket"])]
            (testing "none when already unassigned writes nothing"
              (let [r (ticket root "assign" "PROJ-1" "none" "--item" id :write)]
                (is (= 0 (:exit r)))
                (is (str/includes? (:out r) "Already at none"))
                (is (empty? (filter #(= :put (:method %)) (:calls @state))))))

            (testing "me assigns via /myself with deployment-specific body"
              (let [r (ticket root "assign" "PROJ-1" "me" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "PROJ-1 assignee: Alice"))
                (is (= (if (= deployment :cloud) {:accountId "acc-alice"} {:name "alice"})
                       (:last-assignee @state))))
              (let [noop (ticket root "assign" "PROJ-1" "me" "--item" id :write)]
                (is (= 0 (:exit noop)))
                (is (str/includes? (:out noop) "Already at Alice"))))

            (testing "alias: username= on DC; on Cloud an accountId alias falls back to accountId="
              (let [n (count (:calls @state))
                    r (ticket root "assign" "PROJ-1" "bob" "--item" id :write)
                    searches (filterv #(str/ends-with? (:uri %) "/user/assignable/search")
                                      (drop n (:calls @state)))]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "PROJ-1 assignee: Bob Example"))
                (is (= (if (= deployment :cloud)
                         [{"issueKey" "PROJ-1" "query" alias-val}
                          {"issueKey" "PROJ-1" "accountId" alias-val}]
                         [{"issueKey" "PROJ-1" "username" alias-val}])
                       (mapv :params searches)))
                (is (= (if (= deployment :cloud) {:accountId "acc-bob"} {:name "bob.smith"})
                       (:last-assignee @state)))))

            (testing "already assigned to that user: says so, no PUT, exit 0"
              (let [n (count (:calls @state))
                    r (ticket root "assign" "PROJ-1" "bob" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "Already at Bob Example"))
                (is (empty? (filter #(= :put (:method %)) (drop n (:calls @state)))))))

            (testing "Cloud alias that holds an email is found by query= alone"
              (when (= deployment :cloud)
                (let [root2 (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                            :deployment :cloud
                                                            :users {"carol" "Carol.Hidden@example.com"}}}})
                      _ (swap! state update :assignable conj
                               {:accountId "acc-carol3" :displayName "Carol H"
                                :emailAddress "carol.hidden@example.com"})
                      id2 (claim root2 "PROJ-1" ["ticket-update" "Assign ticket"])
                      n (count (:calls @state))
                      r (ticket root2 "assign" "PROJ-1" "carol" "--item" id2)
                      searches (filterv #(str/ends-with? (:uri %) "/user/assignable/search")
                                        (drop n (:calls @state)))]
                  (is (= 0 (:exit r)) (pr-str r))
                  (is (str/includes? (:out r) "Carol H"))
                  (is (= [{"issueKey" "PROJ-1" "query" "Carol.Hidden@example.com"}]
                         (mapv :params searches)))
                  (swap! state update :assignable pop))))

            (testing "unique name prefers whole name over part"
              (let [r (ticket root "assign" "PROJ-1" "Alice" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (= (if (= deployment :cloud) {:accountId "acc-alice"} {:name "alice"})
                       (:last-assignee @state)))))

            (testing "none unassigns with nil accountId on Cloud or nil name on DC"
              (let [r (ticket root "assign" "PROJ-1" "none" "--item" id :write)]
                (is (= 0 (:exit r)) (pr-str r))
                (is (str/includes? (:out r) "PROJ-1 assignee: none"))
                (is (= (if (= deployment :cloud) {:accountId nil} {:name nil})
                       (:last-assignee @state)))))

            (testing "no match exits 1"
              (swap! state assoc :assignable [])
              (let [r (ticket root "assign" "PROJ-1" "Zed" "--item" id)]
                (is (= 1 (:exit r)))
                (is (str/includes? (:err r) "no assignable Jira user"))))

            (testing "several matches exits 1 with up to ten candidates and deployment logins"
              (let [many (mapv (fn [i]
                                 (if (= deployment :cloud)
                                   {:accountId (str "acc-" i) :displayName (str "User " i)
                                    :emailAddress (when (pos? i) (str "u" i "@example.com"))}
                                   {:name (str "user" i) :displayName (str "User " i)}))
                               (range 12))]
                (swap! state assoc :assignable many)
                (let [r (ticket root "assign" "PROJ-1" "User" "--item" id)]
                  (is (= 1 (:exit r)))
                  (is (str/includes? (:err r) "12 total"))
                  (is (not (str/includes? (:err r) "User 10")))
                  (if (= deployment :cloud)
                    (do (is (str/includes? (:err r) "User 0 (acc-0)"))
                        (is (str/includes? (:err r) "User 1 (u1@example.com)")))
                    (is (str/includes? (:err r) "User 0 (user0)"))))))

            (testing "Cloud user without email displays accountId in candidates and assigns by accountId"
              (when (= deployment :cloud)
                (swap! state assoc :assignable [carol-hidden
                                                {:accountId "acc-carol2" :displayName "Carol Two"}])
                (let [ambig (ticket root "assign" "PROJ-1" "Carol" "--item" id)]
                  (is (= 1 (:exit ambig)))
                  (is (str/includes? (:err ambig) "Carol Hidden (acc-carol)"))
                  (is (str/includes? (:err ambig) "Carol Two (acc-carol2)")))
                (swap! state assoc :assignable [carol-hidden])
                (let [ok (ticket root "assign" "PROJ-1" "Carol Hidden" "--item" id :write)]
                  (is (= 0 (:exit ok)) (pr-str ok))
                  (is (= {:accountId "acc-carol"} (:last-assignee @state))))))))))))

(deftest jira-status-and-assign-with-note
  (tu/with-isolated-config
    (let [alice {:accountId "acc-alice" :displayName "Alice" :emailAddress "alice@example.com"}
          state (atom {:status "To Do"
                       :myself alice
                       :all-users [alice]
                       :transitions [{:id "21" :name "Start" :to {:id "3" :name "In Progress"} :fields {}}]
                       :comment-plain "Starting work"})]
      (tu/with-fake-server [srv #(jira-workflow-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                   :deployment :cloud}}})
              id (claim root "PROJ-1" ["ticket-update" "Update"] ["ticket-note" "Comment"])]
          (testing "status --note applies transition first then comment"
            (let [r (ticket root "status" "PROJ-1" "In Progress" "--note" "Starting work"
                            "--item" id :write)]
              (is (= 0 (:exit r)) (pr-str r))
              (is (str/includes? (:out r) "PROJ-1 status: In Progress"))
              (is (str/includes? (:out r) "#comment-123"))
              (is (= [:post :post] (mapv :method (filter #(#{:post :put} (:method %)) (:calls @state)))))))
          (testing "assign --note makes the change and reports failure if comment fails"
            (swap! state assoc :fail-comment? true)
            (let [r (ticket root "assign" "PROJ-1" "me" "--note" "Taking this"
                            "--item" id :write)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "change was made"))
              (is (str/includes? (:err r) "comment failed"))
              (is (= ["status" "note" "assign"] (mapv #(get-in % [:change :op]) (audit root)))))))))))

(defn- gitlab-write-handler [state {:keys [uri method json query]}]
  (let [issues "/api/v4/projects/alice%2Fproject/issues"
        issue (str issues "/42")
        notes (str issue "/notes")
        users {1 {:id 1 :username "alice"} 2 {:id 2 :username "bob"}}]
    (cond
      (and (= method :post) (= uri issues))
      [201 (swap! state merge (select-keys json [:title :description])
                  {:labels (str/split (:labels json) #",")})]

      (and (= method :get) (= uri issue)) [200 @state]

      (and (= method :post) (= uri notes))
      [201 (:note (swap! state assoc :note (assoc json :id 12)))]

      (and (= method :get) (= uri (str notes "/12"))) [200 (:note @state)]

      (and (= method :get) (= uri "/api/v4/user")) [200 (users 1)]

      (and (= method :get) (= uri "/api/v4/users"))
      (let [{:strs [username search]} (tu/query-params query)]
        [200 (filterv #(if username
                         (= (:username %) username)
                         (str/includes? (:username %) search))
                      (vals users))])

      (and (= method :put) (= uri issue))
      [200 (swap! state
                  (fn [current]
                    (cond-> current
                      (:title json) (assoc :title (:title json))
                      ;; Stored with CRLF, as a description saved from a browser form can be.
                      (:description json) (assoc :description
                                                 (str/replace (:description json) "\n" "\r\n"))
                      (:state_event json) (assoc :state (if (= "close" (:state_event json))
                                                          "closed" "opened"))
                      (:remove_labels json) (update :labels #(filterv (complement
                                                                       (set (str/split (:remove_labels json) #","))) %))
                      (:add_labels json) (update :labels conj (:add_labels json))
                      (:assignee_ids json) (assoc :assignees (mapv users (:assignee_ids json))))))]

      :else [404 {:message "not found"}])))

(deftest gitlab-attachments
  (tu/with-isolated-config
    (let [state (atom {:iid 42 :web_url "https://example.com/alice/project/-/issues/42"})
          markdown "[log](/uploads/123/result.log)"
          handler (fn [r]
                    (if (= "/api/v4/projects/alice%2Fproject/uploads" (:uri r))
                      [201 {:markdown markdown}]
                      (gitlab-write-handler state r)))]
      (tu/with-fake-server [srv handler]
        (let [root (tu/make-ws {:config {:tickets {:adapter :gitlab :base-url (:url srv)
                                                   :project "alice/default"
                                                   :create {:project "alice/project" :labels ["test"]}}}})
              log (str (fs/path root "result.log"))
              args ["--text" "Details" "--attach" log :write "--approved" "Post"]]
          (is (= 1 (:exit (apply ticket root "note" "alice/project#42" args))))
          (spit log "details")
          (doseq [cmd [["create" "--title" "Example"] ["note" "alice/project#42"]]]
            (let [r (apply ticket root (into cmd args))]
              (is (= 0 (:exit r)) (pr-str r))))
          (is (= (str "Details\n\n" markdown) (:description @state) (get-in @state [:note :body]))))))))

(deftest gitlab-ticket-writes
  (tu/with-isolated-config
    (let [state (atom {:iid 42 :web_url "https://example.com/alice/project/-/issues/42"
                       :state "opened" :assignees []})]
      (tu/with-fake-server [srv #(gitlab-write-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :gitlab :base-url (:url srv)
                                                   :project "alice/default"
                                                   :create {:project "alice/project" :labels ["taskdock"]}
                                                   :users {"reviewer" "bob"}
                                                   :statuses {"wip" "In Progress"}
                                                   :status-labels ["In Progress" "Blocked"]}}})
              ref "alice/project#42"
              create ["create" "--title" "Example" "--text" "Example description"]
              run! (fn [& args]
                     (let [r (apply ticket root (concat args [:write "--approved" "Test write"]))]
                       (is (= 0 (:exit r)) (pr-str r))
                       (:out r)))
              write-count #(count (filter (comp #{:post :put} :method) @(:requests srv)))]
          (is (= 1 (:exit (apply ticket root (concat create ["--type" "Task"])))))
          (is (empty? @(:requests srv)))
          (testing "quick actions are rejected in drafts and before any remote write"
            (let [text "Example text\n  /close"
                  requests [["create" "--title" "Example" "--text" text]
                            ["note" ref "--text" text]
                            ["edit" ref "--text" text]
                            ["status" ref "closed" "--note" text]]]
              (doseq [args requests
                      flags [[] [:write "--approved" "Test write"]]]
                (let [{:keys [exit err]} (apply ticket root (concat args flags))]
                  (is (= 1 exit))
                  (is (str/includes? err "quick action"))))
              (is (zero? (write-count)))))
          (is (str/includes? (apply run! create) ref))
          (is (= ["taskdock"] (:labels @state)))
          (is (= "Example description" (:description @state)))
          (is (str/includes? (run! "note" ref "--text" "Example note") "#note_12"))
          (is (= "Example note" (get-in @state [:note :body])))
          (run! "assign" ref "reviewer")
          (is (= ["bob"] (mapv :username (:assignees @state))))
          (let [before (write-count)]
            (is (str/includes? (run! "assign" ref "bob") "Nothing to do"))
            (is (str/includes? (run! "assign" ref "bo") "Nothing to do"))
            (is (= 1 (:exit (ticket root "assign" ref "missing" :write "--approved" "Test write"))))
            (is (= before (write-count))))
          (run! "assign" ref "me")
          (is (= ["alice"] (mapv :username (:assignees @state))))
          (run! "assign" ref "none")
          (is (empty? (:assignees @state)))
          (run! "status" ref "wip")
          (is (= ["taskdock" "In Progress"] (:labels @state)))
          (run! "status" ref "blocked")
          (is (= ["taskdock" "Blocked"] (:labels @state)))
          (let [before (write-count)]
            (is (str/includes? (run! "status" ref "BLOCKED") "Nothing to do"))
            (is (= before (write-count))))
          (run! "status" ref "closed")
          (is (= "closed" (:state @state)))
          (is (= ["taskdock"] (:labels @state)))
          (run! "status" ref "open")
          (is (= "opened" (:state @state)))
          (testing "edit"
            (let [edit ["edit" ref "--title" "New title" "--text" "## Goal\n\nSee #7."]
                  puts #(filterv (comp #{:put} :method) @(:requests srv))
                  before (count (puts))
                  draft (apply ticket root edit)]
              (is (= 0 (:exit draft)))
              (is (str/includes? (:out draft) "Title: Example -> New title"))
              (is (str/includes? (:out draft) "Current description:\nExample description"))
              (is (= before (count (puts))))
              (is (str/includes? (apply run! edit) (str ref " edited: ")))
              (is (= {:title "New title" :description "## Goal\n\nSee #7."}
                     (:json (last (puts)))))
              (is (str/includes? (apply run! edit) "Nothing to do"))
              (is (= (inc before) (count (puts))))
              (run! "edit" ref "--title" "Third")
              (is (= {:title "Third"} (:json (last (puts))))))))))))

(defn- jira-edit-handler
  "A Jira Cloud issue PROJ-1 whose summary and description can be read and replaced. The saved
  description has its text nodes split, as Jira may do."
  [state r]
  (let [{:keys [uri method json]} r
        split (fn split [node]
                (cond-> node
                  (seq (:content node))
                  (update :content #(vec (mapcat (fn [n]
                                                   (if (and (= "text" (:type n)) (> (count (:text n)) 1))
                                                     [(assoc n :text (subs (:text n) 0 1))
                                                      (assoc n :text (subs (:text n) 1))]
                                                     [(split n)]))
                                                 %)))))]
    (cond
      (and (= method :get) (= uri "/rest/api/3/issue/PROJ-1"))
      [200 {:key "PROJ-1" :fields (select-keys @state [:summary :description])}]

      (and (= method :put) (= uri "/rest/api/3/issue/PROJ-1"))
      (do (swap! state merge (cond-> (:fields json)
                               (get-in json [:fields :description])
                               (update :description split)))
          (swap! state update :puts (fnil conj []) (:fields json))
          [204 ""])

      (and (= method :post) (= uri "/rest/api/3/issue/PROJ-1/comment"))
      (do (swap! state assoc :comment (:body json)) [201 {:id "7"}])

      (= uri "/rest/api/3/issue/PROJ-1/comment/7")
      [200 {:id "7" :body (split (:comment @state))}]

      :else [404 {:message "not found"}])))

(deftest jira-edit-and-markdown
  (tu/with-isolated-config
    (let [state (atom {:summary "Old title"
                       :description (jira/text->adf "Old text")})]
      (tu/with-fake-server [srv #(jira-edit-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv)
                                                   :deployment :cloud :text-format :markdown}}})
              id (claim root "PROJ-1" ["ticket-update" "Edit PROJ-1"])
              md "## Goal\n\n- one `a`\n  - two\n\nSee **IN-23**."
              args ["edit" "PROJ-1" "--title" "New title" "--text" md "--item" id]]
          (testing "the draft shows the old and the new text and writes nothing"
            (let [{:keys [exit out]} (apply ticket root args)]
              (is (= 0 exit))
              (is (str/includes? out "Title: Old title -> New title"))
              (is (str/includes? out "Current description:\nOld text"))
              (is (str/includes? out (str "New description:\n" md)))
              (is (str/includes? out "ticket-update: granted"))
              (is (nil? (:puts @state)))))
          (testing "apply sends ADF, and the read-back accepts split text nodes"
            (let [r (apply ticket root (concat args [:write]))]
              (is (= 0 (:exit r)) (pr-str r))
              (is (str/includes? (:out r) "PROJ-1 edited: "))
              (is (= [{:summary "New title" :description (adf/markdown->adf md)}] (:puts @state)))
              (is (= {:op "edit" :before "Old title" :after "New title"
                      :description-first-line "## Goal"}
                     (:change (last (audit root)))))))
          (testing "the same text again is a no-op"
            (let [{:keys [exit out]} (apply ticket root (concat args [:write]))]
              (is (= 0 exit))
              (is (str/includes? out "Nothing to do"))
              (is (= 1 (count (:puts @state))))))
          (testing "a title alone leaves the description"
            (let [r (ticket root "edit" "PROJ-1" "--title" "Third" "--item" id :write)]
              (is (= 0 (:exit r)) (pr-str r))
              (is (= {:summary "Third"} (last (:puts @state))))))
          (testing "edit needs something to change"
            (is (= 1 (:exit (ticket root "edit" "PROJ-1" "--item" id)))))
          (testing "comments are Markdown too"
            (let [r (ticket root "note" "PROJ-1" "--text" "Done in **ci**." :write
                            "--approved" "Post it")]
              (is (= 0 (:exit r)) (pr-str r))
              (is (= (adf/markdown->adf "Done in **ci**.") (:comment @state))))))))))

(defn- github-edit-handler
  "A GitHub issue alice/project#42 whose title and body can be read and patched. The saved body
  has CRLF line breaks, as after an edit in GitHub's web UI."
  [state {:keys [uri method json]}]
  (let [path "/repos/alice/project/issues/42"
        issue #(assoc (select-keys @state [:title :body]) :number 42 :state "open"
                      :html_url "https://example.com/alice/project/issues/42")]
    (cond
      (and (= method :get) (= uri path)) [200 (issue)]
      (and (= method :patch) (= uri path))
      (do (swap! state update :patches (fnil conj []) json)
          (swap! state merge (cond-> (select-keys json [:title])
                               (contains? json :body)
                               (assoc :body (str/replace (:body json) "\n" "\r\n"))))
          [200 (issue)])
      :else [404 {:message "Not Found"}])))

(deftest github-edit
  (tu/with-isolated-config
    (let [state (atom {:title "Old title" :body "Old\r\ntext"})]
      (tu/with-fake-server [srv #(github-edit-handler state %)]
        (let [root (tu/make-ws {:config {:tickets {:adapter :github :base-url (:url srv)
                                                   :repo "alice/project"}}})
              id (claim root "#42" ["ticket-update" "Edit #42"])
              text "## Goal\n\nSee **#7**."
              args ["edit" "#42" "--title" "New title" "--text" text "--item" id]]
          (testing "the draft shows the old and the new text and writes nothing"
            (let [{:keys [exit out]} (apply ticket root args)]
              (is (= 0 exit))
              (is (str/includes? out "Title: Old title -> New title"))
              (is (str/includes? out "Current description:\nOld\ntext"))
              (is (str/includes? out (str "New description:\n" text)))
              (is (nil? (:patches @state)))))
          (testing "apply sends the text as it is"
            (let [r (apply ticket root (concat args [:write]))]
              (is (= 0 (:exit r)) (pr-str r))
              (is (str/includes? (:out r) "alice/project#42 edited: "))
              (is (= [{:title "New title" :body text}] (:patches @state)))))
          (testing "the same text again is a no-op, though GitHub stored CRLF"
            (let [{:keys [exit out]} (apply ticket root (concat args [:write]))]
              (is (= 0 exit))
              (is (str/includes? out "Nothing to do"))
              (is (= 1 (count (:patches @state))))))
          (testing "a title alone leaves the body"
            (let [r (ticket root "edit" "#42" "--title" "Third" "--item" id :write)]
              (is (= 0 (:exit r)) (pr-str r))
              (is (= {:title "Third"} (last (:patches @state)))))))))))

(deftest edit-needs-an-adapter-that-supports-it
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})]
      (with-redefs [tickets/adapter (constantly (stub (atom []) {}))]
        (let [{:keys [exit err]} (ticket root "edit" "#42" "--title" "X")]
          (is (= 1 exit))
          (is (str/includes? err "ticket edit is not available")))))))

(defn- check-stale
  "The hash of a draft no longer covers the same command after change!: the write exits 3 and
  sends nothing. draft-root and write-root are the same workspace, or two with another config."
  [srv draft-root write-root args change!]
  (let [cli #(apply tu/run-cli (concat ["--root" %1 "--by" "alice" "ticket"] %2))
        draft (cli draft-root (cons "draft" args))
        _ (change!)
        stale (cli write-root (concat args ["--approved" "yes" "--draft-hash" (tu/draft-hash (:out draft))]))]
    (is (zero? (:exit draft)) (:err draft))
    (is (= 3 (:exit stale)) (pr-str stale))
    (is (str/includes? (:err stale) "the change differs from the draft"))
    (is (not-any? (comp #{:post :put :patch} :method) @(:requests srv)))
    draft))

(deftest draft-hash-covers-the-resolved-project
  (doseq [[adapter setting path] [[:gitlab :project #"/api/v4/projects/alice%2F\w+/issues/42"]
                                  [:github :repo #"/repos/alice/\w+/issues/42"]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (tu/with-fake-server [srv (fn [{:keys [uri]}]
                                    (if (re-matches path uri) [200 {:title "Example" :state "open"}] [404 {}]))]
          (let [ws #(tu/make-ws {:config {:tickets {:adapter adapter :base-url (:url srv) setting %}}})
                one (ws "alice/one")
                hash #(tu/draft-hash (:out (ticket one "note" % "--text" "Note")))]
            (is (some? (hash "#42")))
            (is (= (hash "#42") (hash "alice/one#42")) "two spellings of one ticket")
            (check-stale srv one (ws "alice/two") ["note" "#42" "--text" "Note"] (fn []))))))))

(deftest draft-hash-covers-gitlab-account-ids
  (doseq [change [{:bob 9} {:alice 9}]]
    (testing (pr-str change)
      (tu/with-isolated-config
        (let [ids (atom {:alice 1 :bob 2})
              handler (fn [{:keys [uri]}]
                        [200 (if (= uri "/api/v4/users")
                               [{:id (:bob @ids) :username "bob"}]
                               {:title "Example" :state "opened"
                                :assignees [{:id (:alice @ids) :username "alice"}]})])]
          (tu/with-fake-server [srv handler]
            (let [root (tu/make-ws {:config {:tickets {:adapter :gitlab :base-url (:url srv)}}})]
              (check-stale srv root root ["assign" "alice/project#42" "bob"]
                           #(swap! ids merge change)))))))))

(deftest draft-hash-covers-the-jira-text-format
  (tu/with-isolated-config
    (tu/with-fake-server [srv #(jira-handler (atom {}) %)]
      (let [ws #(tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv) :deployment :cloud
                                                :text-format %}}})
            text "See [the plan](https://example.com/plan)"]
        (doseq [args [["create" "--project" "PROJ" "--type" "Task" "--title" "Example" "--text" text]
                      ["note" "PROJ-1" "--text" text]]]
          (testing (first args)
            (let [cli #(apply tu/run-cli (concat ["--root" %1 "--by" "alice" "ticket"] %2))
                  hash (tu/draft-hash (:out (cli (ws :plain) (cons "draft" args))))
                  stale (cli (ws :markdown) (concat args ["--approved" "yes" "--draft-hash" hash]))]
              (is (some? hash))
              (is (= 3 (:exit stale)) (pr-str stale))
              (is (str/includes? (:err stale) "the change differs from the draft"))
              (is (not-any? jira-write? @(:requests srv))))))))))

(deftest draft-hash-covers-every-label-a-status-change-removes
  (doseq [[adapter label] [[:gitlab identity] [:github #(hash-map :name %)]]]
    (testing (name adapter)
      (tu/with-isolated-config
        (let [open (if (= :gitlab adapter) "opened" "open")
              labels (atom ["Doing" "other"])]
          (tu/with-fake-server [srv (fn [_] [200 {:title "Example" :state open :labels (mapv label @labels)}])]
            (let [root (tu/make-ws {:config {:tickets {:adapter adapter :base-url (:url srv)
                                                       :status-labels ["Doing" "Blocked" "Review"]}}})
                  args ["status" "alice/project#42" "Review"]
                  hash #(tu/draft-hash (:out (apply ticket root args)))
                  before (hash)]
              (swap! labels conj "unrelated")
              (is (= before (hash)) "the write leaves other labels alone")
              (let [draft (check-stale srv root root args #(swap! labels conj "Blocked"))]
                (is (str/includes? (:out draft) "\nLabels: add Review; remove Doing\n")))
              (is (str/includes? (:out (apply ticket root args))
                                 "\nLabels: add Review; remove Blocked, Doing\n")))))))))

(deftest draft-hash-covers-what-jira-text-leaves-out
  (doseq [deployment [:cloud :datacenter]]
    (testing (name deployment)
      (tu/with-isolated-config
        (let [user (fn [id nm] {(if (= :cloud deployment) :accountId :name) id :displayName nm})
              transition (fn [id] {:id id :name "Finish" :to {:name "Done"} :fields {}})
              state (atom {:status "To Do" :transitions [(transition "21") (transition "31")]
                           :assignee (user "alice-1" "Alice Example") :assignable [(user "bob" "Bob Example")]})]
          (tu/with-fake-server [srv #(jira-workflow-handler state %)]
            (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv) :deployment deployment}}})]
              (testing "another account with the same display name"
                (doseq [target ["Bob Example" "none"]]
                  (check-stale srv root root ["assign" "PROJ-1" target]
                               #(swap! state update :assignee
                                       (fn [{:keys [displayName] :as u}]
                                         (user (str (or (:accountId u) (:name u)) "x") displayName))))))
              (testing "another transition to the same status"
                (check-stale srv root root ["status" "PROJ-1" "Done"]
                             #(swap! state update :transitions (comp vec rest))))))))))
  (testing "another file embedded in the description"
    (tu/with-isolated-config
      (let [doc (fn [id] {:type "doc" :version 1
                          :content [{:type "paragraph" :content [{:type "text" :text "See the picture"}]}
                                    {:type "mediaSingle"
                                     :content [{:type "media" :attrs {:type "file" :id id :collection ""}}]}]})
            state (atom {:summary "Example" :description (doc "file-1")})]
        (tu/with-fake-server [srv #(jira-edit-handler state %)]
          (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url (:url srv) :deployment :cloud}}})
                title-hash #(tu/draft-hash (:out (ticket root "edit" "PROJ-1" "--title" "New")))
                before (title-hash)]
            (check-stale srv root root ["edit" "PROJ-1" "--text" "New text"]
                         #(swap! state assoc :description (doc "file-2")))
            (is (= before (title-hash)) "a title change does not replace the description")))))))
