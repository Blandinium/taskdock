(ns taskdock.draft-hash-test
  "Ticket writes against the hash of the draft the user approved. The merge request side is in
  taskdock.mr-test, next to its fake servers."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu]
            [taskdock.tickets.core :as tickets]
            [taskdock.writes :as writes]))

(deftest hash-of-a-change
  (let [change {:op :edit :ref "#42" :before "a" :after "b"}
        many (into {} (map (fn [i] [(keyword (str "k" i)) i])) (range 40))
        hash #(writes/draft-hash "https://example.com" [%])]
    (is (re-matches #"[0-9a-f]{12}" (hash change)))
    (testing "the order in which a plan was built does not count"
      (is (= (hash change) (hash (into {} (reverse (seq change))))))
      (is (= (hash many) (hash (into (array-map) (shuffle (seq many)))))))
    (testing "a value, its key and the server do"
      (is (= 4 (count (distinct [(hash change) (hash (assoc change :after "c"))
                                 (hash {:op :edit :ref "#42" :after "a" :before "b"})
                                 (writes/draft-hash "https://other.example.com" [change])])))))))

(defn- adapter
  "A ticket system whose plans hold whatever live says on top of the request. applied collects
  the plans that were written."
  [live applied]
  {:ops #{:create :note :edit :status :assign :set :link}
   :create-opts #{:parent :links :priority :assignee :components}
   :ref-key identity
   :plan-write (fn [{:keys [op target] :as req}]
                 (merge req
                        (when-not (= :create op) {:title "Example ticket"})
                        (when (#{:status :assign} op) {:before "Open" :after target})
                        (when (= :edit op) {:before-title "Old" :after-title (:new-title req)
                                            :before-text "Old text" :after-text (:text req)})
                        (when-not (= :note op) @live)))
   :apply-write (fn [plan] (swap! applied conj plan) {:ref (or (:ref plan) "PROJ-9")})
   :verify-write (fn [_ {:keys [ref]}] {:ref ref :url (str "https://example.com/" ref)})})

(defn- with-tickets
  "Call (f run root live applied) with a claimed item T1 that names PROJ-1 and has a grant for
  ticket-update. run is the CLI without the draft that tu/run-approved makes."
  [f]
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:tickets {:adapter :jira :base-url "https://example.com" :project "PROJ"}}})
          live (atom {})
          applied (atom [])
          run #(apply tu/run-cli (concat %& ["--root" root "--by" "alice-1"]))]
      (with-redefs [tickets/adapter (constantly (adapter live applied))]
        (tu/add! root "Example item" "--related" "PROJ-1" "-q")
        (is (zero? (:exit (run "claim" "T1"))))
        (is (zero? (:exit (run "grant" "T1" "ticket-update" "--note" "Update it"))))
        (f run root live applied)))))

(deftest approved-write-needs-the-hash-of-its-draft
  (with-tickets
    (fn [run root _ applied]
      (let [file (str (fs/path root "note.md"))
            args ["note" "PROJ-1" "--text-file" file]
            _ (spit file "First version")
            hash (tu/draft-hash (:out (apply run "ticket" "draft" args)))
            write #(apply run "ticket" (concat args ["--approved" "Post it"] %&))]
        (is (some? hash))
        (is (= hash (:draft-hash (json/parse-string (:out (apply run "ticket" "draft" (conj args "--json"))) true))))
        (testing "without the hash"
          (let [{:keys [exit err]} (write)]
            (is (= 1 exit))
            (is (str/includes? err "--approved needs --draft-hash"))
            (is (not (str/includes? err hash)))))
        (testing "a missing gate is named first"
          (is (str/includes? (:err (apply run "ticket" (concat args ["--draft-hash" hash])))
                             "missing or forbidden gates: ticket-note")))
        (testing "the file changed after the yes"
          (spit file "Second version")
          (let [{:keys [exit err]} (write "--draft-hash" hash)
                new-hash (tu/draft-hash (:out (apply run "ticket" "draft" args)))]
            (is (= 3 exit))
            (is (str/includes? err "Run the draft again and show it to the user"))
            (is (not= hash new-hash))
            (is (not (str/includes? err new-hash)))))
        (is (empty? @applied))
        (is (not (fs/exists? (fs/path root "writes.log"))))
        (testing "the change of the draft"
          (spit file "First version")
          (is (zero? (:exit (write "--draft-hash" (str/upper-case hash)))))
          (is (= ["First version"] (map :text @applied))))))))

(deftest granted-write-checks-a-given-hash
  (with-tickets
    (fn [run _ live applied]
      (let [args ["status" "PROJ-1" "Closed" "--item" "T1"]
            hash (tu/draft-hash (:out (apply run "ticket" "draft" args)))]
        (is (= 3 (:exit (apply run "ticket" (concat args ["--draft-hash" "000000000000"])))))
        (testing "the ticket changed on the server"
          (reset! live {:before "Blocked"})
          (is (= 3 (:exit (apply run "ticket" (concat args ["--draft-hash" hash])))))
          (reset! live {}))
        (is (empty? @applied))
        (is (zero? (:exit (apply run "ticket" (concat args ["--draft-hash" hash])))))
        (testing "the grant is enough by itself"
          (is (zero? (:exit (apply run "ticket" args)))))
        (is (= 2 (count @applied)))
        (testing "one gate of two relies on the approval"
          (let [{:keys [exit err]} (apply run "ticket" (concat args ["--note" "Done" "--approved" "Yes"]))]
            (is (= 1 exit))
            (is (str/includes? err "--approved needs --draft-hash"))
            (is (= 2 (count @applied)))))))))

(deftest nothing-left-to-do
  (with-tickets
    (fn [run _ live applied]
      (let [args ["status" "PROJ-1" "Closed" "--note" "Done"]
            hash (tu/draft-hash (:out (apply run "ticket" "draft" args)))]
        (reset! live {:noop? true})
        (testing "someone else made the change: the approved comment is not dropped in silence"
          (is (= 3 (:exit (apply run "ticket" (concat args ["--approved" "Yes" "--draft-hash" hash]))))))
        (testing "without a hash it is a no-op as before, and its draft has none"
          (is (zero? (:exit (apply run "ticket" (concat args ["--approved" "Yes"])))))
          (let [{:keys [exit out]} (apply run "ticket" "draft" args)]
            (is (zero? exit))
            (is (nil? (tu/draft-hash out)))))
        (is (empty? @applied))))))

(deftest what-the-hash-covers
  (with-tickets
    (fn [run _ live _]
      (let [hash (fn [plan & args]
                   (reset! live plan)
                   (let [{:keys [exit out err]} (apply run "ticket" "draft" args)]
                     (is (zero? exit) err)
                     (tu/draft-hash out)))
            create ["create" "--title" "T" "--text" "B"]
            edit ["edit" "PROJ-1" "--title" "New" "--text" "New text"]
            assign ["assign" "PROJ-1" "bob"]
            set-field ["set" "PROJ-1" "priority" "High"]
            field {:id 7 :name "Channel" :before ["a" "b"] :value "c"}]
        (testing "every argument that changes the write"
          (doseq [[base others]
                  [[create [["--project" "OTHER"] ["--type" "Bug"]
                            ["--label" "x"] ["--component" "x"] ["--mention" "PROJ-2"] ["--parent" "PROJ-2"]
                            ["--priority" "High"] ["--link" "blocks:PROJ-2"] ["--link" "relates:PROJ-2"]]]
                   [["status" "PROJ-1" "Closed"] [["--note" "Done"] ["--note" "Other"]]]]]
            (let [base-hash (apply hash {} base)
                  hashes (map #(apply hash {} (concat base %)) others)]
              (is (apply distinct? base-hash hashes))))
          (is (distinct? (apply hash {} create) (hash {} "create" "--title" "Other" "--text" "B")
                         (hash {} "create" "--title" "T" "--text" "Other")))
          (is (distinct? (hash {} "note" "PROJ-1" "--text" "B") (hash {} "note" "PROJ-2" "--text" "B")
                         (hash {} "status" "PROJ-1" "B") (hash {} "assign" "PROJ-1" "B")
                         (hash {} "link" "PROJ-1" "blocks:PROJ-2") (hash {} "link" "PROJ-1" "blocked-by:PROJ-2"))))
        (testing "live values that the write replaces or resolves"
          (doseq [[args plans] [[edit [{:before-title "X"} {:before-text "X"}]]
                                [assign [{:before "carol"} {:before-id 1} {:jira-assignee-id "1"} {:assignee-id 2}]]
                                [["status" "PROJ-1" "Closed"]
                                 [{:jira-resolution "Done"} {:jira-transition-id "21"} {:status-id 5}
                                  {:label-changes {:add [] :remove ["Doing"]}}
                                  {:label-changes {:add [] :remove ["Blocked" "Doing"]}}]]
                                [set-field [{:before "Low"} {:after "Highest"} {:custom-fields [field]}
                                            {:custom-fields [(assoc field :before ["a"])]}
                                            {:custom-fields [(assoc field :value "d")]}]]
                                ;; An explicit nobody is not the same as the server's default.
                                [create [{:assignee-display nil}]]]]
            (is (apply distinct? (apply hash {} args) (map #(apply hash % args) plans)) (first args))))
        (testing "values that can change without changing the write"
          (doseq [[args plans] [[create [{:duplicates [{:id "PROJ-3" :title "T"}]} {:warnings ["Check it"]}
                                         {:assignee-default "the project's default is unassigned"}]]
                                [edit [{:title "Renamed"} {:warnings ["Check it"]} {:adapter-data (random-uuid)}]]
                                [assign [{:title "Renamed"}]]]
                  plan plans]
            (is (= (apply hash {} args) (apply hash plan args)) (pr-str plan)))
          (is (= (hash {:custom-fields [field]} "set" "PROJ-1" "priority" "High")
                 (hash {:custom-fields [(assoc field :before ["b" "a"] :name "Renamed")]}
                       "set" "PROJ-1" "priority" "High")))
          (is (= (apply hash {} assign) (apply hash {} (conj assign "--item" "T1")))
              "neither do the item and its grants"))
        (testing "an edit covers only the fields it changes"
          (let [title-only {:before-title "Old" :after-title "New"}
                edit-title (fn [plan]
                             (with-redefs [tickets/adapter
                                           (constantly (assoc (adapter live (atom []))
                                                              :plan-write #(merge % title-only plan)))]
                               (hash {} "edit" "PROJ-1" "--title" "New")))]
            (is (= (edit-title {:before-text "a"}) (edit-title {:before-text "b"})))))))))
