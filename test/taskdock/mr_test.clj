(ns taskdock.mr-test
  "Merge request detail, discussion and alias checks through the CLI against both hosts."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.test-util :as tu :refer [run-cli]]))

(def ^:private date "2026-12-11T12:00:00Z")

(defn- gitlab
  "GitLab detail, approvals and two pages of discussions."
  [{:keys [uri query]}]
  (let [[_ suffix] (re-matches #"/api/v4/projects/group%2Fproject/merge_requests/12(.*)" uri)
        note {:id 90 :author {:username "alice"} :body "Update this line" :created_at date}]
    (case suffix
      "" [200 {:references {:full "group/project!12"} :state "opened" :draft true
               :title "Update export" :description "Export details" :web_url "https://example.com/mr/12"
               :source_branch "export" :target_branch "main" :author {:username "alice"}
               :head_pipeline {:status "running"} :detailed_merge_status "conflict"}]
      "/approvals" [200 {:approved_by [{}] :approvals_required 2}]
      "/discussions" (if (re-find #"(?:^|&)page=2(?:&|$)" query)
                       [200 [{:id "note" :notes [note]}]]
                       [200 [{:id "open" :notes [(assoc note :resolvable true :resolved false
                                                        :position {:old_path "old.clj" :old_line 3
                                                                   :new_path "new.clj"})]}
                             {:id "resolved" :notes [(assoc note :resolvable true :resolved true)]}]
                        {"X-Next-Page" "2"}])
      [404 {}])))

(defn- github
  "GitHub GraphQL detail and cursors for threads and replies, plus REST comments."
  [{:keys [uri json]}]
  (let [{:keys [query variables]} json
        note {:id "PRRC_a" :body "Update this line" :createdAt date :author {:login "alice"}}
        pr #(vector 200 {:data {:repository {:pullRequest %}}})]
    (cond
      (= uri "/api/v3/repos/owner/repo/issues/12/comments")
      [200 [{:id 3 :node_id "IC_a" :user {:login "alice"} :created_at date :body "Thanks"}]]

      (= uri "/api/graphql")
      (cond
        (str/includes? query "latestOpinionatedReviews")
        (pr {:title "Update export" :state "OPEN" :isDraft false
             :headRefName "export" :baseRefName "main" :author {:login "alice"}
             :statusCheckRollup {:state "SUCCESS"} :mergeable "MERGEABLE"
             :baseRef {:refUpdateRule {:requiredApprovingReviewCount 2}}
             :url "https://example.com/owner/repo/pull/12" :body "Export details"
             :latestOpinionatedReviews {:nodes [{:state "APPROVED"} {:state "CHANGES_REQUESTED"}]}})

        (= (:after variables) "reply")
        [200 {:data {:node {:comments {:nodes [(assoc note :id "PRRC_b" :body "Done")]}}}}]

        (= (:after variables) "thread")
        (pr {:reviewThreads {:nodes [{:id "PRRT_b" :isResolved true :comments {:nodes [note]}}]}})

        :else
        (pr {:reviewThreads {:nodes [{:id "PRRT_a" :isResolved false :path "new.clj" :originalLine 3
                                      :comments {:nodes [note]
                                                 :pageInfo {:hasNextPage true :endCursor "reply"}}}]
                             :pageInfo {:hasNextPage true :endCursor "thread"}}}))
      :else [404 {}])))

(defn- as-json
  "Decode successful command output, showing stderr if the command failed."
  [r]
  (is (zero? (:exit r)) (:err r))
  (when (zero? (:exit r)) (json/parse-string (:out r) true)))

(deftest gitlab-mr-reads
  (tu/with-isolated-config
    (tu/with-fake-server [srv gitlab]
      (let [root (tu/make-ws {:config {:git-host {:adapter :gitlab :base-url (:url srv)
                                                 :project-aliases {"project" "group/project"}}}})
            cli #(apply run-cli "--root" root "mr" %&)
            detail (as-json (cli "show" "project!12" "--json"))
            all (as-json (cli "threads" "group/project!12" "--json"))
            open (cli "threads" "project!12" "--unresolved")]
        (is (= ["draft" "export" "main" "alice" "running" "conflicts"]
               ((juxt :state :source :target :author :checks :mergeability) detail)))
        (is (= {:given 1 :required 2} (:approvals detail)))
        (is (str/ends-with? (:out (cli "show" "project!12")) "\n\nExport details"))
        (is (= ["open" "resolved" "note"] (mapv :id all)))
        (is (= ["old.clj" 3] ((juxt :file :line) (first all))))
        (is (= (str "open  unresolved  old.clj:3\nalice  " date "\nUpdate this line") (:out open)))
        (let [before (count @(:requests srv))]
          (is (= 1 (:exit (cli "show" "project!12" "-q"))))
          (is (= before (count @(:requests srv)))))
        (is (= 1 (:exit (cli "threads" "group/project!99"))))
        (is (every? #(= :get (:method %)) @(:requests srv)))))))

(deftest github-pr-reads
  (tu/with-isolated-config
    (tu/with-fake-server [srv github]
      (let [root (tu/make-ws {:config {:git-host {:adapter :github
                                                 :base-url (str (:url srv) "/api/v3")
                                                 :token-env "PATH"}}})
            cli #(apply run-cli "--root" root "pr" %&)
            detail (as-json (cli "show" "owner/repo/pull/12" "--json"))
            all (as-json (cli "threads" "owner/repo#12" "--json"))
            open (as-json (cli "threads" "owner/repo#12" "--json" "--unresolved"))]
        (is (= ["opened" "export" "main" "alice" "success" "mergeable"]
               ((juxt :state :source :target :author :checks :mergeability) detail)))
        (is (= {:given 1 :required 2} (:approvals detail)))
        (is (= ["PRRT_a" "PRRT_b" "IC_a"] (mapv :id all)))
        (is (= ["PRRT_a"] (mapv :id open)))
        (is (= ["Update this line" "Done"] (mapv :text (:notes (first open)))))
        (is (= 3 (:line (first open))))))))

(deftest alias-dispatch
  (is (= (run-cli "mr" "threads" "-h") (run-cli "pr" "threads" "-h")))
  (is (= (run-cli "mr" "-h") (run-cli "pr" "-h")))
  (is (= (run-cli "mr" "unknown") (run-cli "pr" "unknown")))
  (is (= (run-cli "mrs" "-h") (run-cli "prs" "-h"))))
