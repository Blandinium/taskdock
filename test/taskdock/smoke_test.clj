(ns taskdock.smoke-test
  "Offline tests of `bb smoke --write`: the refusals that keep the write checks away from a
  project the user did not name twice, and the scrubbing of recorded responses. The write
  checks themselves run only live."
  (:require [clojure.test :refer [deftest is testing]]
            [taskdock.it.checks :as ck]
            [taskdock.it.smoke :as smoke]))

(def env
  "An environment that allows writes to PROJ and alice/sandbox."
  {"TASKDOCK_SMOKE_WRITE_PROJECTS" "PROJ, alice/sandbox"
   "TASKDOCK_SMOKE_JIRA_TOKEN_FILE" "/tmp/jira.token"
   "TASKDOCK_SMOKE_GITHUB_TOKEN_FILE" "/tmp/github.token"})

(deftest write-refusals
  (testing "allowed targets"
    (is (nil? (smoke/write-refusal env :jira "PROJ")))
    (is (nil? (smoke/write-refusal env :github "alice/sandbox")))
    (is (nil? (smoke/write-refusal env :github "Alice/Sandbox")) "GitHub names ignore case"))
  (testing "no --project"
    (is (= "--write requires --project KEY" (smoke/write-refusal env :jira nil)))
    (is (= "--write requires --project owner/repo" (smoke/write-refusal env :github nil))))
  (testing "a project of the wrong shape"
    (is (= "--write requires --project KEY" (smoke/write-refusal env :jira "alice/sandbox")))
    (is (= "--write requires --project owner/repo" (smoke/write-refusal env :github "PROJ"))))
  (testing "a project not in TASKDOCK_SMOKE_WRITE_PROJECTS"
    (is (= "project must be in TASKDOCK_SMOKE_WRITE_PROJECTS" (smoke/write-refusal env :jira "OTHER")))
    (is (= "project must be in TASKDOCK_SMOKE_WRITE_PROJECTS"
           (smoke/write-refusal (dissoc env "TASKDOCK_SMOKE_WRITE_PROJECTS") :jira "PROJ"))
        "an unset allowlist allows nothing"))
  (testing "no token"
    (is (= "--write requires TASKDOCK_SMOKE_JIRA_TOKEN_FILE"
           (smoke/write-refusal (dissoc env "TASKDOCK_SMOKE_JIRA_TOKEN_FILE") :jira "PROJ"))))
  (testing "adapters without write checks here"
    (is (= "--write is available for jira and github" (smoke/write-refusal env :redmine "PROJ")))
    (is (= "--write is available for jira and github" (smoke/write-refusal env nil "PROJ")))))

(deftest who-am-i-is-scrubbed
  (testing "a top-level person, as Jira /myself returns it"
    (let [me {:accountId "abc123" :displayName "Alice Liddell" :emailAddress "alice.l@corp.example.org"
              :self "https://jira.corp.example.org/rest/api/3/user?accountId=abc123" :active true}
          out (ck/scrub-response "/rest/api/3/myself" me "jira.corp.example.org" [])]
      (is (not-any? #(re-find #"Alice|abc123|corp" (str %)) (vals out)) (pr-str out))
      (is (true? (:active out)))))
  (testing "other responses keep their top-level fields"
    (is (= {:key "PROJ-123" :summary "Fix it"}
           (ck/scrub-response "/rest/api/3/issue/PROJ-123" {:key "PROJ-123" :summary "Fix it"} nil [])))))

(deftest project-and-component-leads-are-scrubbed
  (let [lead {:accountId "abc123" :key "abc123" :displayName "Alice Liddell" :active true
              :avatarUrls {:48x48 "https://avatar.example.org/abc123/48"
                           :24x24 "https://avatar.example.org/abc123/24"}
              :followers_url "https://api.example.org/users/abc123/followers"}
        project (ck/scrub-response "/rest/api/3/project/PROJ" {:key "PROJ" :lead lead} nil [])
        components (ck/scrub-response "/rest/api/3/project/PROJ/components"
                                      [{:id "1" :lead lead :assignee lead :realAssignee lead}] nil [])]
    (is (not (re-find #"Alice|abc123" (pr-str project components))) (pr-str project components))
    (is (= "PROJ" (:key project)))
    (is (true? (get-in project [:lead :active])))))
