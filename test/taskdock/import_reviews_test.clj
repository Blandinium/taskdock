(ns taskdock.import-reviews-test
  "Review discovery through the CLI against synthetic GitLab and GitHub
  servers. Local repositories have origin URLs but never contact a remote."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch-test-util :refer [git-in]]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.lookups :as lookups]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli]]))

(def ^:private head (apply str (repeat 40 "a")))
(def ^:private target (apply str (repeat 40 "b")))
(def ^:private before "2026-12-01T10:00:00Z")
(def ^:private after "2026-12-01T11:00:00Z")

(defn- checkout! [parent folder remote]
  (let [dir (fs/create-dirs (fs/path parent folder))]
    (git-in dir "init" "-q")
    (git-in dir "remote" "add" "origin" (str remote ".git"))
    dir))

(defn- run-import [root & args]
  (let [r (apply run-cli "mr" "import-reviews" "--root" root "--json" args)]
    (is (not (str/blank? (:out r))) (:err r))
    (assoc r :data (json/parse-string (:out r) true))))

(defn- snapshot [root]
  (into {} (for [path (fs/glob root "**" {:hidden true})]
             [(str path) (when (fs/regular-file? path) (slurp (str path)))])))

(defn- gitlab [state {:keys [uri headers query]}]
  (let [base (str "http://" (get headers "host") "/tools/git")
        projects {1 "group/sub/app" 2 "other/sub/app" 3 "other/missing" 4 "group/lib" 5 "group/fork"}
        mr (fn [id n]
             (let [repo (projects id)]
               {:project_id id :iid n :state "opened" :title "Example" :user_notes_count (if (= n 2) 2 0)
                :references {:full (str repo "!" n)}
                :source_project_id (if (= 5 id) 6 id) :target_project_id id
                :web_url (str base "/" repo "/-/merge_requests/" n)
                :sha (:sha @state) :diff_refs {:start_sha target}}))
        path (str/replace-first uri "/tools/git/api/v4" "")]
    (case path
      "/user" [200 {:id 45}]
      "/merge_requests"
      (cond
        (not= "45" (get (tu/query-params query) "reviewer_id")) [400 {}]
        (:failed @state) [503 {}]
        (:empty @state) [200 []]
        :else [200 (concat (map #(mr % 1) (range 1 6))
                           (map #(mr 1 %) (range 2 8))
                           [(dissoc (mr 1 1) :references)])])
      (let [[_ project n endpoint] (re-matches #"/projects/(.+)/merge_requests/(\d+)(?:/(\w+))?" path)
            number (some-> n parse-long)
            id (some (fn [[id repo]] (when (= (java.net.URLDecoder/decode project "UTF-8") repo) id))
                     projects)]
        (case endpoint
          "reviewers" [200 [{:user {:id 45} :state (case number
                                                     (2 3) "requested_changes"
                                                     4 "approved"
                                                     5 "reviewed"
                                                     6 "unexpected"
                                                     "unreviewed")}]]
          "discussions" [200 [{:notes [{:author {:id 45} :created_at before :resolvable true}
                                       {:author {:id 46} :created_at after :resolvable true}]}]]
          "commits" [200 []]
          (cond
            (nil? id) [404 {}]
            (= number 7) [503 {}]
            :else [200 (mr id number)]))))))

(deftest gitlab-live-review-import
  (tu/with-isolated-config
    (let [state (atom {:sha head})]
      (tu/with-fake-server [srv (partial gitlab state)]
        (let [base (str (:url srv) "/tools/git")
              parent (tu/temp-dir)
              root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                         :git-host {:adapter :gitlab :base-url base
                                                    :review-instructions "Check migrations."}
                                         :fields [{:name "Area" :default "docs"}]}})
              ws (config/load-workspace root {} nil)
              get-item #(files/get-item! ws %)
              link #(str base "/" % "/-/merge_requests/1")]
          (doseq [[dir project] [["one" "group/sub/app"] ["two" "other/sub/app"]
                                 ["lib" "group/lib"] ["lib-copy" "group/lib"] ["fork" "group/fork"]]]
            (checkout! parent dir (str base "/" project)))
          (let [unrelated (tu/add! root "Implementation" "-q" "--mr" "group/sub/app!1")
                original (:doc (get-item unrelated))
                initial (snapshot root)
                draft (run-import root "draft")
                rows (get-in draft [:data :results])]
            (testing "read-only draft reports partial errors and reasons, including replies with no commits"
              (is (= 1 (:exit draft)))
              (is (str/includes? (:err draft) "unknown-review-state"))
              (is (true? (get-in draft [:data :draft])))
              (is (= [] (get-in draft [:data :selected-ids])))
              (is (= initial (snapshot root)))
              (is (= ["create" "create" "skip" "skip" "skip" "create" "skip" "skip" "skip" "skip" "skip" "skip"]
                     (mapv :action rows)))
              (is (= [nil nil "no-checkout" "ambiguous-checkout" "unsupported-repository" nil
                      "no-fresh-activity" "approved" "waiting-on-author" "unknown-review-state" "api-error" "duplicate"]
                     (mapv :reason rows)))
              (is (= (link "group/sub/app") (:url (last rows))))
              (is (= [503 (str base "/group/sub/app/-/merge_requests/7")]
                     ((juxt :http-status :url) (nth rows 10))))
              (is (= ["changes-requested" {:replies 1}]
                     ((juxt :review-state :review-reasons) (nth rows 5))))
              (is (= (mapv #(vector (subs (:url srv) 7) % 1 (link %))
                           ["group/sub/app" "other/sub/app" "other/missing" "group/lib" "group/fork"])
                     (mapv (juxt :host :repo :number :url) (take 5 rows)))))
            (testing "one explicit link per item, separate IDs and URLs for equal numbers"
              (let [r (run-import root)
                    ids (get-in r [:data :selected-ids])]
                (is (= 1 (:exit r)))
                (is (= ["T2" "T3" "T4"] ids))
                (is (= ["one" "two" "one"] (mapv (comp :checkout get-item) ids)))
                (is (= ["group/sub/app!1" "other/sub/app!1" "group/sub/app!2"]
                       (mapv (comp :related get-item) ids)))
                (doseq [id ids
                        :let [{:keys [doc needs]} (get-item id)
                              row (first (filter #(= id (:id %)) (get-in r [:data :results])))]]
                  (is (nil? needs))
                  (is (= "created" (:action row)))
                  (is (= (:path (get-item id)) (:path row)))
                  (is (= [(:ref row)] (lookups/mr-refs (lookups/env ws true) (lookups/item-text (get-item id)))))
                  (is (str/includes? (item/prompt doc) "Check migrations."))
                  (is (= [(:host row) (:repo row) (str (:number row)) (:url row) head target "docs"]
                         (mapv #(item/field doc %) ["Review host" "Review repo" "Review number" "Review URL"
                                                    "Review head" "Review target" "Area"]))))))
            (testing "re-discover live revisions, keep edits, never adopt unrelated items"
              (is (zero? (:exit (run-cli "edit" "T2" "--root" root "--title" "Edited review"))))
              (swap! state assoc :sha (apply str (repeat 40 "c")))
              (let [before (snapshot root)
                    preview (:data (run-import root "draft"))]
                (is (= before (snapshot root)))
                (is (= "reuse" (get-in preview [:results 0 :action])))
                (is (= ["T2" "T3" "T4"] (:selected-ids preview))))
              (let [again (:data (run-import root))]
                (is (= ["T2" "T3" "T4"] (:selected-ids again)))
                (is (= "reused" (get-in again [:results 0 :action])))
                (is (= "Edited review" (:title (get-item "T2"))))
                (is (= (:sha @state) (item/field (:doc (get-item "T2")) "Review head")))
                (is (= original (:doc (get-item unrelated))))
                (is (= 4 (count (files/load-all ws))))))
            (testing "an empty list and an unavailable host are distinct"
              (swap! state assoc :empty true)
              (let [r (run-import root)]
                (is (zero? (:exit r)))
                (is (= {:draft false :selected-ids [] :results []} (:data r))))
              (swap! state assoc :failed true)
              (let [r (run-import root)]
                (is (= 1 (:exit r)))
                (is (= [] (get-in r [:data :selected-ids])))
                (is (= {:action "skip" :host (subs (:url srv) 7) :reason "api-error" :http-status 503}
                       (get-in r [:data :results 0]))))
              (let [calls (count @(:requests srv))]
                (is (= 1 (:exit (run-cli "mr" "import-reviews" "--root" root "-q"))))
                (is (= calls (count @(:requests srv))))))
            (is (every? #(= :get (:method %)) @(:requests srv)))))))))

(defn- github [{:keys [uri headers json query]}]
  (let [base (str "http://" (get headers "host") "/code")
        url #(str base "/org/app/pull/" %)
        hit (fn [n] {:number n :repository_url (str base "/api/v3/repos/org/app") :html_url (url n)})
        n (get-in json [:variables :number])]
    (case uri
      "/code/api/v3/user" [200 {:id 7 :login "alice"}]
      "/code/api/v3/search/issues"
      (case (get (tu/query-params query) "q")
        "is:pr is:open user-review-requested:@me" [200 {:items [(hit 1)]}]
        "is:pr is:open reviewed-by:alice" [200 {:items [(hit 2) (hit 3)]}]
        [400 {}])
      "/code/api/graphql"
      [200 {:data {:repository
                   {:pullRequest
                    {:state "OPEN" :url (url n) :headRefOid head
                     :reviewRequests {:nodes (when (= 1 n) [{:requestedReviewer {:login "alice"}}])}
                     :reviews {:nodes (when (not= 1 n)
                                        [{:author {:login "alice"} :submittedAt before :commit {:oid head}
                                          :state (if (= 3 n) "APPROVED" "COMMENTED")}])}
                     :reviewThreads {:nodes (when (= 2 n)
                                              [{:isResolved false
                                                :comments {:nodes [{:author {:login "alice"} :createdAt before}
                                                                   {:author {:login "bob"} :createdAt after}]}}])}}}}}]
      (if-let [[_ number] (re-matches #"/code/api/v3/repos/org/app/pulls/([12])" uri)]
        [200 {:number (parse-long number) :state "open" :html_url (url number)
              :head {:sha head :repo {:full_name "org/app"}}
              :base {:sha target :repo {:full_name "org/app"}}}]
        [404 {}]))))

(deftest github-live-review-import
  (tu/with-isolated-config
    (tu/with-fake-server [srv github]
      (let [base (str (:url srv) "/code")
            parent (tu/temp-dir)
            repo (checkout! parent "app" (str base "/org/app"))
            root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                       :git-host {:adapter :github :base-url (str base "/api/v3")
                                                  :token-env "PATH"}}})
            r (run-import root)
            rows (get-in r [:data :results])
            ws (config/load-workspace root {} nil)]
        (is (zero? (:exit r)) (:err r))
        (is (= ["T1" "T2"] (get-in r [:data :selected-ids])))
        (is (= [["requested" nil nil] ["re-check" {:replies 1} nil] ["approved" nil "approved"]]
               (mapv (juxt :review-state :review-reasons :reason) rows)))
        (is (= ["org/app/pull/1" "org/app/pull/2"] (mapv :related (files/load-all ws))))
        (is (= (mapv #(str base "/org/app/pull/" %) [1 2 3]) (mapv :url rows)))
        (is (every? #(= "org/app" (:repo %)) rows))
        (is (= ["T1" "T2"] (get-in (run-import root) [:data :selected-ids])))
        (testing "preserve new questions, and leave an active review alone"
          (is (zero? (:exit (run-cli "edit" "T1" "--root" root "--needs" "Check on staging?"))))
          (is (zero? (:exit (run-cli "claim" "T2" "--root" root "--by" "alice"))))
          (let [before (snapshot root)
                data (:data (run-import root))]
            (is (= [] (:selected-ids data)))
            (is (= ["unanswered-questions" "review-in-progress-or-blocked" "approved"]
                   (mapv :reason (:results data))))
            (is (= before (snapshot root)))))
        (testing "mismatched push remotes are unusable even with matching directory names"
          (git-in repo "remote" "set-url" "--push" "origin" (str base "/other/app.git"))
          (is (= "no-checkout" (get-in (run-import root) [:data :results 0 :reason]))))))))
