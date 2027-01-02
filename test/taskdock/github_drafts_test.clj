(ns taskdock.github-drafts-test
  "Private GitHub reviews against a local REST fake. Record every attempted write."
  (:require [clojure.test :refer [deftest is testing]]
            [taskdock.githost.github :as github]
            [taskdock.http :as http]
            [taskdock.test-util :as tu]
            [taskdock.util :as u]))

(def ^:private pr-path "/repos/owner/repo/pulls/12")
(def ^:private reviews (str pr-path "/reviews"))
(def ^:private review-path (str reviews "/42"))
(def ^:private head "0123456789abcdef0123456789abcdef01234567")
(def ^:private reviewer {:id 7 :login "alice"})
(def ^:private pending {:id 42 :user reviewer :state "PENDING" :commit_id head})
(def ^:private comments [{:file "old.clj" :old-line 10 :text "Keep the fallback"}
                         {:file "new.clj" :line 20 :text "Check empty input"}])
(def ^:private evidence {:ref "owner/repo/pull/12" :reviewer-id 7 :sha head})

(defn- pages [query rows]
  (if (and (next rows) (= "1" (get (tu/query-params query) "page")))
    [200 [(first rows)] {"Link" "<https://example.com/items?page=2>; rel=\"next\""}]
    [200 (if (next rows) (vec (rest rows)) rows)]))

(defn- serve
  "Create the pending review separately from its response to model a lost reply."
  [state {:keys [after-create respond reject]} {:keys [uri method query json]}]
  (condp = [method uri]
    [:get "/user"] [200 (:viewer @state)]
    [:get pr-path] [200 (:pr @state)]
    [:get (str pr-path "/files")] [200 [{:previous_filename "old.clj" :filename "new.clj"
                                         :patch "@@ -10,2 +20,2 @@\n-old\n+new\n context"}]]
    [:get reviews] (pages query (:reviews @state))
    [:post reviews]
    (if reject
      (reject state)
      (let [notes (mapv #(assoc %1 :id %2 :user reviewer :pull_request_review_id 42
                                :original_commit_id (:commit_id json) :original_line (:line %1))
                        (:comments json) (iterate inc 101))]
        (swap! state assoc :review pending :notes notes)
        (when after-create (swap! state after-create))
        (if respond (respond pending) [200 pending])))
    [:get review-path] [200 (:review @state)]
    [:get (str review-path "/comments")]
    (if (and (:fail-page @state) (= "2" (get (tu/query-params query) "page")))
      [404 {:message "Check empty input"}]
      (pages query (vec (reverse (:notes @state)))))
    [:get "/repos/owner/repo/pulls/comments/101"] [200 (:detail @state)]
    [405 {}]))

(defn- stage
  "Resolve real diff positions, then let the live state diverge from the plan."
  [{:keys [before input] :as opts}]
  (let [state (atom {:viewer reviewer :pr {:state "open" :head {:sha head}}
                     :reviews [(assoc pending :id 12 :state "COMMENTED")
                               (assoc pending :id 13 :user {:id 8})]})]
    (tu/with-fake-server [srv (partial serve state opts)]
      (let [adapter (github/adapter {:base-url (:url srv)})
            ref "owner/repo/pull/12"
            result (try
                     (let [plan ((:line-plan adapter) ref head (or input comments))]
                       (when before (swap! state before))
                       {:receipt ((:stage-inline-review! adapter) (assoc plan :ref ref :reviewer-id 7))})
                     (catch Exception e {:error e}))
            writes (remove #(= :get (:method %)) @(:requests srv))]
        ;; Even a failed attempt to publish, dismiss or clean up would be unsafe.
        (is (every? #(and (= [:post reviews] [(:method %) (:uri %)])
                          (= #{:commit_id :comments} (set (keys (:json %))))) writes))
        (assoc result :posts (mapv :json writes) :state @state)))))

(deftest private-inline-review
  (testing "first review on the pull request"
    (is (= (assoc evidence :review-id 42 :comment-ids [101 102])
           (:receipt (stage {:before #(assoc % :reviews [])})))))
  (let [gates (atom 0)
        {:keys [receipt error posts]}
        (binding [http/*before-write* #(swap! gates inc)]
          (stage {:input (conj comments (first comments))
                  ;; Review-scoped rows can lack coordinates. The individual comment has them.
                  :after-create #(-> % (assoc :detail (first (:notes %)))
                                     (update-in [:notes 0] assoc :line nil :original_line nil :side nil))}))
        left {:path "new.clj" :side "LEFT" :line 10 :body "Keep the fallback"}
        right {:path "new.clj" :side "RIGHT" :line 20 :body "Check empty input"}]
    (is (nil? error))
    (is (= 1 @gates))
    (is (= [{:commit_id head :comments [left right left]}] posts))
    (is (= (assoc evidence :review-id 42 :comment-ids [101 102 103]) receipt))))

(deftest refuse-before-staging
  (doseq [[reason change]
          [["pending on page two at another commit" #(assoc-in % [:reviews 1] (assoc pending :commit_id "old"))]
           ["unreadable list" #(assoc % :reviews nil)]
           ["unknown owner" #(assoc-in % [:reviews 1 :user] nil)]
           ["account changed" #(assoc-in % [:viewer :id] 8)]
           ["closed" #(assoc-in % [:pr :state] "closed")]
           ["stale head" #(assoc-in % [:pr :head :sha] "other")]]]
    (testing reason
      (let [{:keys [error posts state]} (stage {:before change})]
        (is (= u/exit-conflict (u/exit-code error)))
        (is (empty? posts))
        (is (nil? (:review state))))))
  (let [{:keys [error posts]} (binding [http/*before-write* #(u/fail! u/exit-conflict "gate revoked")]
                                (stage {}))]
    (is (:http/refused? (ex-data error)))
    (is (empty? posts))))

(deftest rejected-private-review
  (testing "a position outside the diff fails locally"
    (let [{:keys [error posts]} (stage {:input (assoc-in comments [0 :old-line] 100)})]
      (is (= u/exit-error (u/exit-code error)))
      (is (empty? posts))))
  (let [{:keys [error posts]} (stage {:reject (constantly [422 {:message "Check empty input"}])})]
    (is (= 1 (count posts)))
    (is (= 422 (http/status-of error)))
    (is (not (:http/outcome-unknown? (ex-data error))))
    (is (not (re-find #"Check empty input" (ex-message error)))))
  (testing "a pending review appears during Retry-After"
    (let [{:keys [error posts]} (stage {:reject (fn [state]
                                                  (swap! state update :reviews conj pending)
                                                  [429 {} {"Retry-After" "0"}])})]
      (is (= 1 (count posts)))
      (is (= u/exit-conflict (u/exit-code error))))))

(deftest uncertain-create
  (doseq [[reason respond id]
          [["lost response" (constantly [503 {:message "Keep the fallback"} {"Retry-After" "0"}]) nil]
           ["missing ID" #(vector 200 (dissoc % :id)) nil]
           ["wrong reviewer" #(vector 200 (assoc-in % [:user :id] 8)) 42]
           ["already submitted" #(vector 200 (assoc % :state "COMMENTED")) 42]
           ["wrong commit" #(vector 200 (assoc % :commit_id "other")) 42]]]
    (testing reason
      (let [{:keys [error posts state]} (stage {:respond respond})]
        (is (= 1 (count posts)))
        (is (= pending (:review state)))
        (is (= u/exit-manual (u/exit-code error)))
        (is (:http/outcome-unknown? (ex-data error)))
        (is (= (assoc evidence :review-id id :comment-ids []) (:receipt (ex-data error))))
        (is (not (re-find #"Keep the fallback|Check empty input" (str (ex-message error) (ex-data error)))))))))

(deftest interrupted-read-back
  (let [{:keys [error posts]} (stage {:after-create #(assoc % :fail-page true)})]
    (is (= 1 (count posts)))
    (is (= u/exit-manual (u/exit-code error)))
    (is (:http/outcome-unknown? (ex-data error)))
    (is (= (assoc evidence :review-id 42 :comment-ids [102]) (:receipt (ex-data error))))
    (is (not (re-find #"Check empty input" (ex-message error))))))

(deftest verify-private-review
  (doseq [[reason change]
          [["new head" #(assoc-in % [:pr :head :sha] "other")]
           ["another review" #(assoc-in % [:review :id] 99)]
           ["other reviewer" #(assoc-in % [:review :user :id] 8)]
           ["submitted" #(assoc-in % [:review :state] "COMMENTED")]
           ["commit" #(assoc-in % [:review :commit_id] "other")]
           ["missing comment" #(update % :notes pop)]
           ["extra comment" #(update % :notes conj (assoc (first (:notes %)) :id 200))]
           ["duplicate ID" #(assoc-in % [:notes 1 :id] 101)]
           ["comment author" #(assoc-in % [:notes 0 :user :id] 8)]
           ["comment review" #(assoc-in % [:notes 1 :pull_request_review_id] 99)]
           ["comment commit" #(assoc-in % [:notes 1 :original_commit_id] "other")]
           ["comment text" #(assoc-in % [:notes 1 :body] "edited")]
           ["path" #(assoc-in % [:notes 0 :path] "other.clj")]
           ["side" #(assoc-in % [:notes 0 :side] "RIGHT")]
           ["line" #(assoc-in % [:notes 0 :original_line] 11)]]]
    (testing reason
      (let [{:keys [error posts]} (stage {:after-create change})
            receipt (:receipt (ex-data error))]
        (is (= 1 (count posts)))
        (is (= u/exit-manual (u/exit-code error)))
        (is (:http/outcome-unknown? (ex-data error)))
        (is (= (assoc evidence :review-id 42) (dissoc receipt :comment-ids)))
        (when (= reason "new head")
          (is (= [101 102] (:comment-ids receipt))))))))
