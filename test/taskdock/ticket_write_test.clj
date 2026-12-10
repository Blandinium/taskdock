(ns taskdock.ticket-write-test
  "Exercise the ticket write CLI using plans and receipts from a stub adapter."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu]
            [taskdock.tickets.core :as tickets]))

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
  (apply tu/run-cli (concat args ["--root" root "--by" "alice-1"])))

(defn- ticket [root & args]
  (apply td root "ticket" args))

(defn- claim [root ref & grants]
  (let [id (tu/add! root "Example item" "--related" ref)]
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
        (doseq [op ["create" "note" "status" "assign"]]
          (let [{:keys [exit out]} (ticket root op "-h")]
            (is (= 0 exit))
            (is (str/includes? out (str "Usage: taskdock ticket " op)))
            (is (str/includes? out "--approved"))))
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
                                         "--text" "Description" "--related" "#1" "--related" "#2"
                                         "--label" "alice" "--label" "task")]
          (is (= 0 exit))
          (is (str/includes? out "Project: alice/project"))
          (is (str/includes? out "Labels: alice, task"))
          (is (str/includes? out "Description\n\nRelated: #1, #2")))
        (is (= 1 (:exit (ticket root "note" "#42" "--text" "hello" "--text-file" "-"))))
        (is (empty? (writes events)))
        (is (nil? (audit root)))))))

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
                          "--item" partial "--apply")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "ticket-note"))
            (is (not (str/includes? (:err r) "ticket-update")))))
        (testing "the item has to exist, be held by the session, and name the ref for a grant"
          (doseq [item ["T999" open other]]
            (is (= 1 (:exit (ticket root "assign" "#42" "bob" "--item" item "--apply")))))
          (is (= 1 (:exit (tu/run-cli "ticket" "assign" "#42" "bob" "--apply"
                                      "--root" root "--by" "bob-1" "--item" id))))
          (is (empty? (writes events)))
          (is (nil? (audit root))))
        (testing "equivalent refs and separate grant entries cover both writes"
          (let [r (ticket root "status" "alice/project#42" "Closed" "--note" "Ready\nDetails"
                          "--item" id "--apply")]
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
                          "--approved" "Yes, assign #42 to bob" "--apply")]
            (is (= 0 (:exit r)) (pr-str r))
            (is (str/includes? (:out r) "assignee: bob")))
          (let [entry (last (audit root))]
            (is (string? (:time entry)))
            (is (= "alice-1" (:by entry)))
            (is (= "#42" (:ref entry)))
            (is (= "approval" (:basis entry)))
            (is (= "Yes, assign #42 to bob" (:approval entry)))
            (is (= {:op "assign" :before "alice" :after "bob"} (:change entry)))))))))

(deftest create-gate-and-link
  (tu/with-isolated-config
    (doseq [grantable? [false true]]
      (let [root (tu/make-ws {:config (cond-> cfg grantable?
                                      (assoc :gates {:grantable [:ticket-create]}))})
            events (atom [])
            id (claim root "#1")
            grant (td root "grant" id "ticket-create" "--note" "Create it")
            args ["create" "--title" "Example" "--text" "Description" "--item" id "--apply"]]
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
            (is (= {:op "create" :title "Example"} (:change (first (audit root)))))))))))

(deftest forbidden-no-op-and-failures
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config cfg})
          forbidden (tu/make-ws {:config (assoc cfg :gates {:forbidden [:ticket-note]})})
          events (atom [])]
      (with-redefs [tickets/adapter (constantly (stub events {}))]
        (let [r (ticket forbidden "note" "#42" "--text" "Hello" "--approved" "Post it" "--apply")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "forbidden gates: ticket-note")))
        (let [r (ticket root "status" "#42" "Open" "--note" "No change" "--apply")]
          (is (= 0 (:exit r)))
          (is (str/includes? (:out r) "Nothing to do")))
        (is (empty? (writes events)))
        (is (nil? (audit root))))
      (with-redefs [tickets/adapter (constantly (stub events {:mismatch? true}))]
        (let [r (ticket root "status" "#42" "Closed" "--apply" "--approved" "Close #42")]
          (is (= 4 (:exit r)))
          (is (str/includes? (:err r) "read-back did not show"))))
      (with-redefs [tickets/adapter (constantly (stub events {:fail-note? true}))]
        (let [r (ticket root "assign" "#42" "bob" "--note" "Ready"
                        "--apply" "--approved" "Assign bob and post the comment")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "change was made"))
          (is (str/includes? (:err r) "comment failed"))))
      (is (= ["status" "assign"] (mapv #(get-in % [:change :op]) (audit root)))))))
