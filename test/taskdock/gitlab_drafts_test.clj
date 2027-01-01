(ns taskdock.gitlab-drafts-test
  "Private inline drafts through the GitLab adapter. The fake has no public review endpoints."
  (:require [clojure.test :refer [deftest is testing]]
            [taskdock.githost.gitlab :as gitlab]
            [taskdock.http :as http]
            [taskdock.test-util :as tu]
            [taskdock.util :as u]))

(def ^:private mr-path "/api/v4/projects/group%2Fproject/merge_requests/12")
(def ^:private drafts-path (str mr-path "/draft_notes"))
(def ^:private head "0123456789abcdef0123456789abcdef01234567")
(def ^:private refs {:base_sha "base" :start_sha "start" :head_sha head})
(def ^:private reviewer {:id 7 :username "alice"})
(def ^:private mr {:sha head :diff_refs refs :state "opened" :reviewers [reviewer]})
(def ^:private comments [{:file "old.clj" :old-line 10 :text "Keep the fallback"}
                         {:file "new.clj" :line 20 :text "Check empty input"}])
(def ^:private evidence {:ref "group/project!12" :reviewer-id 7 :sha head :diff-refs refs})

(defn- serve
  "Return drafts newest first, one per page. Simulate races after saving a note but
  before the client reads it back, leaving the create response unchanged."
  [state {:keys [after-create respond]} {:keys [uri method query json]}]
  (condp = [method uri]
    [:get "/api/v4/user"] [200 (:viewer @state)]
    [:get mr-path] [200 (:mr @state)]
    [:get (str mr-path "/diffs")] [200 [{:old_path "old.clj" :new_path "new.clj"
                                         :diff "@@ -10,2 +20,2 @@\n-old\n+new\n context"}]]
    [:get drafts-path]
    (let [pending (reverse (:pending @state))]
      (cond
        (nil? (:pending @state)) [200 nil]
        (= "1" (get (tu/query-params query) "page"))
        [200 (vec (take 1 pending)) (when (next pending) {"X-Next-Page" "2"})]
        :else [200 (vec (rest pending))]))
    [:post drafts-path]
    (let [draft (assoc json :author_id 7 :id (+ 40 (count (:pending @state))))]
      (swap! state update :pending conj draft)
      (when after-create (swap! state after-create))
      (if respond (respond draft) [201 draft]))
    [405 {}]))

(defn- stage
  "Build a real line plan, then change live state independently of the pinned plan."
  [{:keys [before input] :as opts}]
  (let [state (atom {:mr mr :viewer reviewer :pending []})]
    (tu/with-fake-server [srv (partial serve state opts)]
      (let [adapter (gitlab/adapter {:base-url (:url srv) :project-aliases {"app" "group/project"}})
            plan (assoc ((:line-plan adapter) "app!12" head (or input comments))
                        :ref "app!12" :reviewer-id 7)
            _ (when before (swap! state before))
            result (try {:receipt ((:stage-inline-review! adapter) plan)}
                        (catch Exception e {:error e}))
            writes (remove #(= :get (:method %)) @(:requests srv))]
        ;; A rejected publish, public comment or cleanup would also violate privacy.
        (is (every? #(= [:post drafts-path] [(:method %) (:uri %)]) writes))
        (assoc result :pending (:pending @state) :posts (count writes))))))

(deftest private-inline-drafts
  (let [gates (atom 0)
        {:keys [receipt error pending posts]}
        (binding [http/*before-write* #(swap! gates inc)] (stage {}))
        position (assoc refs :position_type "text" :old_path "old.clj" :new_path "new.clj")]
    (is (nil? error))
    (is (= 2 posts @gates))
    (is (= (assoc evidence :draft-ids [40 41]) receipt))
    (is (= [(assoc position :old_line 10) (assoc position :new_line 20)]
           (mapv :position pending)))
    (is (= (mapv :text comments) (mapv :note pending)))))

(deftest refuse-before-staging
  (doseq [[reason opts]
          [["existing draft" {:before #(assoc % :pending [{:id 90}])}]
           ["missing draft list" {:before #(assoc % :pending nil)}]
           ["unknown account" {:before #(assoc % :viewer {})}]
           ["different assigned reviewer" {:before #(-> % (assoc :viewer {:id 8})
                                                        (assoc-in [:mr :reviewers] [{:id 8}]))}]
           ["reviewer removed" {:before #(assoc-in % [:mr :reviewers] [])}]
           ["closed" {:before #(assoc-in % [:mr :state] "closed")}]
           ["head changed" {:before #(assoc-in % [:mr :sha] "other")}]
           ["base changed" {:before #(assoc-in % [:mr :diff_refs :base_sha] "other")}]
           ["quick action" {:input (assoc-in comments [1 :text] "/close")}]]]
    (testing reason
      (let [{:keys [error posts pending]} (stage opts)]
        (is (u/exit-code error))
        (is (zero? posts))
        (when (= reason "existing draft") (is (= [{:id 90}] pending)))))))

(deftest concurrent-changes-stop-staging
  (doseq [[reason change]
          [["unrelated draft" #(update % :pending conj {:id 90})]
           ["edited draft" #(assoc-in % [:pending 0 :note] "changed")]
           ["changed author" #(assoc-in % [:pending 0 :author_id] 8)]
           ["account changed" #(assoc-in % [:viewer :id] 8)]
           ["reviewer removed" #(assoc-in % [:mr :reviewers] [])]
           ["target moved" #(assoc-in % [:mr :diff_refs :start_sha] "other")]]]
    (testing reason
      (let [{:keys [posts pending error]} (stage {:after-create change})]
        (is (= 1 posts))
        (is (= u/exit-manual (u/exit-code error)))
        (is (= (assoc evidence :draft-ids [40]) (:receipt (ex-data error))))
        (is (= (if (= reason "unrelated draft") [40 90] [40]) (mapv :id pending)))))))

(deftest revoked-gate-preserves-first-draft
  (let [calls (atom 0)
        {:keys [error pending posts]}
        (binding [http/*before-write* #(when (= 2 (swap! calls inc))
                                         (u/fail! u/exit-conflict "authorization changed"))]
          (stage {}))]
    (is (= 1 posts))
    (is (= [40] (mapv :id pending)))
    (is (= u/exit-manual (u/exit-code error)))
    (is (= (assoc evidence :draft-ids [40]) (:receipt (ex-data error))))))

(deftest preserve-partial-private-review
  (doseq [[reason opts ids expected-posts]
          [["last draft moved" {:after-create #(if (= 2 (count (:pending %)))
                                                 (assoc-in % [:pending 1 :position :new_line] 21) %)}
            [40 41] 2]
           ["server failed after saving" {:respond #(if (= 41 (:id %))
                                                      [503 {:message (:note %)}] [201 %])} [40] 2]
           ["missing ID" {:respond #(vector 201 (dissoc % :id))} [] 1]
           ["duplicate ID" {:respond #(vector 201 (assoc % :id 40))} [40] 2]
           ["wrong author in response" {:respond #(vector 201 (assoc % :author_id 8))} [40] 1]]]
    (testing reason
      (let [{:keys [posts pending error]} (stage opts)]
        (is (= expected-posts posts (count pending)))
        (is (= u/exit-manual (u/exit-code error)))
        (is (= (assoc evidence :draft-ids ids) (:receipt (ex-data error))))
        (is (not (re-find #"Check empty input|Keep the fallback" (str (ex-message error) (ex-data error)))))))))
