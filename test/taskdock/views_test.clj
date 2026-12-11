(ns taskdock.views-test
  "refs, tickets, mrs, link checks, MR states in status, the lookup cache and -q, agent spawn:
  through the CLI, against a fake Jira and a fake GitLab on localhost."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.test-util :as tu :refer [run-cli add!]]))

(defn- issue
  "A Jira issue in the search response shape."
  [k summary status-cat status version]
  {:key k :fields {:summary summary
                   :status {:name status :statusCategory {:key status-cat}}
                   :fixVersions (if version [{:name version}] [])
                   :comment {:comments [{:author {:displayName "Bob Example"} :created "2026-12-04T10:00:00.000+0100"}]}}})

(def jira-issues
  {"PROJ-1" (issue "PROJ-1" "Login fails" "indeterminate" "In Progress" "9.0")
   "PROJ-2" (issue "PROJ-2" "Old bug" "done" "Done" "9.0")
   "PROJ-3" (issue "PROJ-3" "Export slow" "new" "To Do" "9.10")
   "PROJ-4" (issue "PROJ-4" "Docs" "new" "To Do" "9.9")
   "PROJ-5" (issue "PROJ-5" "No version yet" "new" "To Do" nil)})

(def mrs
  {"grp/server!12" {:iid 12 :state "merged" :merged_at "2026-12-05T09:00:00Z" :title "Fix login" :references {:full "grp/server!12"}}
   "grp/server!13" {:iid 13 :state "opened" :draft true :title "Speed up" :references {:full "grp/server!13"}}})

(defn- handler
  "A fake Jira (search by `key in (...)` or by any other JQL) and a fake GitLab on one port."
  [r]
  (let [uri (:uri r)]
    (cond
      (= "/rest/api/3/search/jql" uri)
      (let [jql (get-in r [:json :jql])
            ks (if-let [[_ in] (re-find #"key in \(([^)]*)\)" jql)] (map #(str/replace % "\"" "") (str/split in #","))
                 (sort (keys jira-issues)))]
        [200 {:issues (vec (keep jira-issues ks)) :isLast true}])

      (str/starts-with? uri "/api/v4/projects/")
      (let [[_ p n] (re-find #"/api/v4/projects/(.+)/merge_requests/(\d+)" uri)
            p (java.net.URLDecoder/decode p "UTF-8")]
        (if-let [m (get mrs (str p "!" n))] [200 m] [404 {:message "404 Not found"}]))

      (= "/api/v4/merge_requests" uri) [200 [(get mrs "grp/server!13")] {"X-Next-Page" ""}]
      :else [404 {:message "no route"}])))

(defn- ws-with [url]
  (tu/make-ws {:config {:tickets {:adapter :jira :base-url url :email "alice@example.com"
                                  :token-env "PATH"   ; any set env var: the fake ignores auth
                                  :query "project = PROJ ORDER BY Rank"}
                        :git-host {:adapter :gitlab :base-url url :token-env "PATH"
                                   :project-aliases {"server" "grp/server"}}}}))

(deftest refs-tickets-mrs-status
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            a (add! root "Fix login" "--related" "PROJ-1, server!12")
            _b (add! root "Old work" "--related" "PROJ-2")
            c (add! root "Speed up" "--related" "server!13")]
        (testing "refs"
          (let [r (run-cli "refs" "--root" root a)]
            (is (zero? (:exit r)) (:err r))
            (is (re-find #"PROJ-1\s+ticket\s+In Progress\s+Login fails" (:out r)) (:out r))
            (is (re-find #"server!12\s+mr\s+MERGED 2026-12-05" (:out r)) (:out r)))
          (let [d (json/parse-string (:out (run-cli "refs" "--root" root a "--json")) true)]
            (is (= ["PROJ-1"] (map :ref (:tickets d))))
            (is (= "merged" (:state (first (:mrs d)))))))
        (testing "tickets: by version, numeric order, items that cover them, done candidates"
          (let [r (run-cli "tickets" "--root" root)
                out (:out r)]
            (is (zero? (:exit r)) (:err r))
            (is (< (str/index-of out "## 9.0: 2 open") (str/index-of out "## 9.9: 1 open")
                   (str/index-of out "## 9.10: 1 open") (str/index-of out "## No version: 1 open"))
                out)
            (is (re-find #"\| PROJ-1 \| In Progress \| 2026-12-04 Bob Example \| T1 \| Login fails \|" out) out)
            (is (str/includes? out "## Items whose tickets are all done or closed: 1"))
            (is (re-find #"\| T2 \| PROJ-2 \| Old work \|" out)))
          (let [out (:out (run-cli "tickets" "--root" root "--versions" "9.9,9.1"))]
            (is (str/includes? out "## 9.1: 0 open"))
            (is (str/includes? out "Not shown: 9.0 2, 9.10 1, no version 1") out)))
        (testing "mrs"
          (let [out (:out (run-cli "mrs" "--root" root))]
            (is (re-find #"grp/server!13\s+draft\s+T3\s+Speed up" out) out)
            (is (re-find #"T1\s+Fix login\s+server!12 MERGED 2026-12-05" out) out)))
        (testing "status: MR states of blocked items, UNBLOCKED? when all merged"
          (run-cli "block" "--root" root a "--reason" "waits on review of server!12" "--by" "alice")
          (run-cli "block" "--root" root c "--reason" "waits on server!13" "--by" "alice")
          (let [out (:out (run-cli "status" "--root" root))]
            (is (re-find #"MRs: server!12 MERGED 2026-12-05\s+<-- UNBLOCKED\?" out) out)
            (is (str/includes? out "MRs: server!13 opened (draft)") out)
            (is (= 1 (count (re-seq #"UNBLOCKED" out))))))
        (testing "-q uses the cache only: no request reaches the server"
          (let [before (count @(:requests srv))
                r (run-cli "refs" "--root" root a "-q")]
            (is (zero? (:exit r)))
            (is (str/includes? (:out r) "MERGED"))
            (is (= before (count @(:requests srv))))
            (is (re-find #"T4.*not cached|not cached" (:out (run-cli "refs" "--root" root (add! root "new" "--related" "PROJ-4" "-q") "-q"))))
            (is (= before (count @(:requests srv))))))
        (testing "a fresh cache is used without -q too"
          (let [before (count @(:requests srv))]
            (run-cli "refs" "--root" root a)
            (is (= before (count @(:requests srv))))))))))

(deftest tickets-offline-without-cache-exits-2
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))]
        (is (= 2 (:exit (run-cli "tickets" "--root" root "-q"))))
        (is (empty? @(:requests srv)))))))

(deftest link-checks-refs-exist
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            a (add! root "x")]
        (is (zero? (:exit (run-cli "link" "--root" root a "--ticket" "PROJ-1" "--mr" "server!12"))))
        (let [r (run-cli "link" "--root" root a "--ticket" "PROJ-77")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "PROJ-77: no such ticket")))
        (let [r (run-cli "link" "--root" root a "--mr" "server!99")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "server!99: no such merge request")))
        (testing "-q skips the check"
          (is (zero? (:exit (run-cli "link" "--root" root a "--ticket" "PROJ-77" "-q")))))))))

(deftest link-warns-when-server-is-down
  (tu/with-isolated-config
    (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
          root (ws-with (str "http://127.0.0.1:" port))
          a (add! root "x")
          r (run-cli "link" "--root" root a "--ticket" "PROJ-1")]
      (is (zero? (:exit r)))
      (is (str/includes? (:err r) "could not check PROJ-1")))))

(deftest add-checks-related
  (tu/with-isolated-config
    (tu/with-fake-server [srv handler]
      (let [root (ws-with (:url srv))
            other (tu/make-ws {:prefix "OPS" :name "ops"})
            _ (add! other "in another workspace")
            a (add! root "x")
            pf (str (fs/path (fs/parent root) "prompt.txt"))
            _ (spit pf "Prompt")
            add (fn [& args] (apply run-cli "add" "--root" root "--title" "y" "--prompt-file" pf args))
            id-of (fn [r] (str/replace (str (fs/file-name (:out r))) #"\.md$" ""))
            related (fn [r] (:related (json/parse-string (:out (run-cli "show" "--root" root (id-of r) "--json")) true)))]
        (testing "valid refs and item ids are kept, joined with ', ', without duplicates"
          (let [r (add "--related" "PROJ-1,server!12" "--related" (str a ", ops1") "--related" "PROJ-1")]
            (is (zero? (:exit r)) (:err r))
            (is (= "" (:err r)))
            (is (= "PROJ-1, server!12, T1, OPS1" (related r)))))
        (testing "other text is kept with a warning"
          (let [r (add "--related" "PROJ-1, the login thread")]
            (is (zero? (:exit r)) (:err r))
            (is (str/includes? (:err r) "kept as text: the login thread"))
            (is (= "PROJ-1, the login thread" (related r)))))
        (testing "a missing ticket, merge request or item is refused before the id is taken"
          (doseq [[v msg] [["PROJ-77" "PROJ-77: no such ticket"]
                           ["server!99" "server!99: no such merge request"]
                           ["T99" "no such item: T99"]
                           ["OPS9" "no such item: OPS9"]]]
            (let [r (add "--related" (str "PROJ-1, " v))]
              (is (= 1 (:exit r)) v)
              (is (str/includes? (:err r) msg) (:err r))))
          (is (str/ends-with? (:out (add)) "T4.md") "the refused adds used no id"))
        (testing "-q skips the server check, but not the item check"
          (let [before (count @(:requests srv))
                r (add "--related" "PROJ-77" "-q")]
            (is (zero? (:exit r)) (:err r))
            (is (= "PROJ-77" (related r)))
            (is (= before (count @(:requests srv))))
            (is (= 1 (:exit (add "--related" "T99" "-q"))))))))))

(deftest add-keeps-refs-it-cannot-check
  (tu/with-isolated-config
    (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
          root (ws-with (str "http://127.0.0.1:" port))
          pf (str (fs/path (fs/parent root) "prompt.txt"))
          _ (spit pf "Prompt")
          r (run-cli "add" "--root" root "--title" "x" "--prompt-file" pf "--related" "PROJ-1")]
      (is (zero? (:exit r)) (:err r))
      (is (str/includes? (:err r) "could not check PROJ-1"))
      (is (str/includes? (slurp (:out r)) "**Related:** PROJ-1")))))

(deftest spawn-prints-commands
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:agents {:claude {:cmd ["claude" "--model" "opus"]}}}})]
      ;; TASKDOCK_SPAWN is read from the environment; run as a process to set it.
      (let [r (tu/result (tu/spawn (merge (tu/env) {"TASKDOCK_SPAWN" "print"})
                                   "agent" "spawn" "-n" "2" "claude" "--root" root "--skip" "T3-T5"))]
        (is (zero? (:exit r)) (:err r))
        (is (= 2 (count (re-seq #"claude --model opus 'Read " (:out r)))) (:out r))
        (is (str/includes? (:out r) "--skip T3-T5"))
        (is (str/includes? (:out r) (str "TASKDOCK_ROOT=" root))))
      (is (= 1 (:exit (run-cli "agent" "spawn" "-n" "0" "claude" "--root" root))))
      (is (= 1 (:exit (run-cli "agent" "spawn" "-n" "1" "nosuch" "--root" root)))))))
