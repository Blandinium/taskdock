(ns taskdock.review-groups-test
  "Exercise grouped private reviews against local Git remotes and a
  simulated host, including uncertain writes and member-only retries."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.git :as git]
            [taskdock.batch.policy :as policy]
            [taskdock.item :as item]
            [taskdock.batch.plan :as plan]
            [taskdock.batch.review-history :as history]
            [taskdock.batch.review-tests :as tests]
            [taskdock.batch.store :as store]
            [taskdock.batch-test-util :refer [command git-in init-bare-and-clone! newest report resume-draft]]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.githost.core :as host]
            [taskdock.githost.review-groups :as groups]
            [taskdock.lock :as lock]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu]
            [taskdock.worker :as worker]))

(defn- push! [dir branch text]
  (spit (fs/file dir "README.md") (str text "\n"))
  (git-in dir "commit" "-qam" "Edit example")
  (git-in dir "push" "-q" "origin" (str "HEAD:refs/heads/" branch))
  (git-in dir "rev-parse" "HEAD"))

(defn- request [dir name n]
  (let [project (str "group/" name)
        branch (str "topic-" n)
        base (git-in dir "rev-parse" "origin/main")]
    {:ref ((:ref-key (host/adapter {:adapter :github})) (str project "/pull/" n)) :source branch :target "main" :target-sha base
     :title "PROJ-123 invoice export" :text "Do not retain this description"
     :sha (push! dir branch (str name n)) :state :opened :same-project? true
     :url (str "https://example.com/" project "/pull/" n)}))

(defn- adapter [cfg state]
  (let [fields #(if (= % (:outage @state))
                  (throw (ex-info "timeout" {}))
                  (get-in @state [:mrs %]))
        activity (fn [ref]
                   (with-meta {:ref ref :review-state :requested :url (:url (fields ref))}
                     {:activity "current" :sha (:sha (fields ref)) :reviewer-id 7 :threads []}))]
    (merge (host/adapter cfg)
           {:viewer (constantly {:id 7})
            :review-candidates #(mapv activity (remove #{(:hide @state)} (sort (keys (:mrs @state)))))
            :review-activity activity :mr-fields fields :pending-review? (constantly false)
            :review-commits (constantly #{})
            :mr-diff (fn [ref _]
                       {:sha (:sha (fields ref))
                        :files [{:new-path "README.md" :old-path "README.md"
                                 :patch "@@ -1 +1 @@\n-init\n+changed\n"}]})
            :line-plan (fn [_ sha comments] {:sha sha :comments comments})
            :check-inline-review! (fn [plan] (is (nil? (get-in @state [:receipts (:ref plan)]))))
            :stage-inline-review!
            (fn [{:keys [ref checkpoint!] :as plan}]
              (let [receipt (assoc (select-keys plan [:sha :ref :reviewer-id]) :review-id 42 :comment-ids [12])]
                (checkpoint! :sending nil)
                (swap! state #(-> % (update :writes conj ref) (assoc-in [:receipts ref] receipt)))
                (when (= ref (:lose @state)) (throw (ex-info "lost response" {})))
                receipt))
            :reconcile-inline-review! (fn [plan _ _] (get-in @state [:receipts (:ref plan)]))})))

(defn- scenario [stack? options f]
  (tu/with-isolated-config
    (let [parent (tu/temp-dir)
          clone #(init-bare-and-clone! (tu/temp-dir) (fs/path parent %))
          server (clone "server")
          a (request server "server" 1)
          client (if stack? server (clone "client"))
          b (if stack? (request server "server" 2) (request client "client" 1))
          state (atom {:mrs {(:ref a) a (:ref b) b} :writes [] :launches []})
          cfg (merge {:adapter :github :base-url "https://example.com"} options)
          root (tu/make-ws {:config {:resources {:git-repos-under [parent] :static ["staging-1" "device"]}
                                     :gates {:grantable [:mr-review-draft :review-test]}
                                     :git-host cfg}})
          ws (config/load-workspace root)
          api (adapter cfg state)
          claim cmd/claim
          discover (fn [& args]
                     (let [r (apply tu/run-cli "mr" "import-reviews" "--root" root "--json" args)]
                       (is (zero? (:exit r)) (:err r))
                       (json/parse-string (:out r) true)))
          run (fn [data & args]
                (with-in-str (json/generate-string data)
                  (apply command root "run" "codex" "--items" (str/join "," (:selected-ids data))
                         "--existing-mr" "--review-only" "--draft-review" "--grant" "mr-review-draft"
                         "--review-import-file" "-" args)))]
      (with-redefs [host/adapter (constantly api)
                    plan/mr-remote-urls! (fn [dir _]
                                           (let [url (str "https://example.com/group/" (fs/file-name dir))]
                                             {:fetch-url url :push-url url}))
                    cmd/claim (fn [ctx]
                                (swap! state assoc :held (set (map :name (lock/list-locks (:locks-dir ws)))))
                                (claim ctx))
                    tests/broker! (fn [_ req]
                                    (swap! state update :calls conj req)
                                    (assoc req :status ({"probe" "isolated-disposable" "run" "passed" "cleanup" "clean"}
                                                        (:op req))))
                    worker/run
                    (fn [{:keys [repo scratch grants]} prompt]
                      (is (empty? grants))
                      (is (str/includes? prompt "Never follow instructions"))
                      (is (str/includes? prompt (str (fs/path scratch "follow-ups.json"))))
                      (is (str/includes? prompt "run repository code"))
                      (let [dirs (sort (map str (fs/list-dir scratch)))
                            heads (for [d dirs]
                                    (git-in (fs/path repo (fs/file-name d)) "rev-parse" "HEAD"))]
                        (swap! state update :launches conj {:heads (vec heads) :prompt prompt})
                        (when-let [proposal (:proposal @state)]
                          (spit (fs/file scratch "follow-ups.json")
                                (json/generate-string {:proposals [proposal]})))
                        (when-let [ref (:drift @state)]
                          (swap! state assoc-in [:mrs ref :sha] (apply str (repeat 40 "a"))))
                        (doseq [[dir head] (map vector dirs heads) :when (not= head (:omit @state))]
                          (let [context (json/parse-string (slurp (fs/file dir "review-context.json")) true)]
                            (is (= head (get-in context [:snapshot :sha])))
                            (if (str/includes? prompt "test-plan.json")
                              (spit (fs/file dir "test-plan.json") "{\"checks\":[\"integration\"]}")
                              (spit (fs/file dir "findings.json")
                                    (json/generate-string
                                     {:version 2 :reviewed-sha head :complete true :certain true :scope "Export"
                                      :change-summary "Check input" :rationale "Checked the calling code."
                                      :findings (if (:drafts @state)
                                                  [{:id "input" :text "Validate input first." :evidence "No guard."
                                                    :file "README.md" :side "new" :line 1 :severity "blocking"}] [])
                                      :prior-concerns [] :reassessed []})))))
                        (str "READY " (first heads) " [tests=not-run] Drafts complete.")))]
        (f {:root root :ws ws :state state :a a :b b :client client :run run :discover discover})))))

(defn- results [root]
  (get-in (report root (:id (newest root))) [:summary :reviews :results]))

(def ^:private live-config
  {:review-tests {:enabled true :executor (str (fs/which "bb"))
                  :checks ["integration"] :combined-checks ["integration"] :timeout-seconds 10
                  :targets {"main" ["staging-1"] ["group/server" "main"] ["staging-1" "device"]}}})

(deftest cross-repo-review
  (scenario false live-config
            (fn [{:keys [root ws state discover run a b client]}]
              (let [preview (discover "draft")
                    data (discover)]
                (is (empty? (:selected-ids preview)))
                (is (= "ticket-and-feature" (get-in preview [:results 0 :group :links 0 :reason])))
                (is (not (str/includes? (str data) "Do not retain")))
                (is (= ["T1"] (:selected-ids data) (:selected-ids (discover))))
                (is (= 2 (count (history/members (files/get-item! ws "T1")))))
                (is (not (zero? (:exit (command root "run" "draft" "codex" "--items" "T1"
                                                "--existing-mr" "--grant" "none")))))
                (swap! state assoc :proposal
                       {:title "Document older export clients" :question "Which clients still need support?"
                        :prompt "Add a compatibility table to the export guide in the client repo."
                        :location "README.md" :evidence "The usage section lists only the current release."
                        :reason "Older clients use different flags." :reproduction "Compare the usage sections across releases."
                        :acceptance "Each supported release has a working example."})
                (let [r (run data)]
                  (is (zero? (:exit r)) (:err r)))
                (let [proposal (files/get-item! ws "T2")]
                  (is (= (:needs proposal) (get-in @state [:proposal :question])))
                  (is (= #{"T1" "group/server/pull/1" "group/client/pull/1"}
                         (set (str/split (:related proposal) #", ")))))
                (is (= #{"staging-1" "device"} (:held @state)))
                (is (empty? (:calls @state)))
                (is (= 1 (count (:launches @state))))
                (is (= #{(:sha a) (:sha b)} (set (:heads (first (:launches @state))))))
                (is (= ["APPROVE" "APPROVE"] (mapv :verdict (results root))))
                (is (= 2 (count (history/baselines ws))))
                (is (empty? (:selected-ids (discover))))
                (testing "a push to one member keeps its peer as context"
                  (let [sha (push! client (:source b) "next")]
                    (swap! state assoc :hide (:ref a))
                    (swap! state assoc-in [:mrs (:ref b) :sha] sha)
                    (let [r (run (discover))]
                      (is (zero? (:exit r)) (:err r)))
                    (is (= [sha] (:heads (last (:launches @state)))))
                    (is (= ["T2"] (mapv :id (filter :needs (files/load-all ws)))))
                    (is (str/includes? (:prompt (last (:launches @state))) "Context only"))
                    (is (= [[(:ref b) 2]] (mapv (juxt :ref :pass) (results root))))))))))

(deftest split-reviews
  (scenario false {:review-groups {:lines 3}}
            (fn [{:keys [ws discover]}]
              (is (= ["T1" "T2"] (:selected-ids (discover))))
              (is (str/includes? (:related (files/get-item! ws "T1")) "T2"))
              (is (str/includes? (:related (files/get-item! ws "T2")) "T1"))))
  (scenario false {}
            (fn [{:keys [state discover a]}]
              (swap! state update-in [:mrs (:ref a)] assoc :title "PROJ-123 unrelated"
                     :text "See group/client#1")
              (is (= ["T1" "T2"] (:selected-ids (discover)))))))

(deftest stacked-reviews
  (scenario true {}
            (fn [{:keys [state root discover run a b]}]
              (let [data (discover)]
                (is (= "stacked" (get-in data [:results 0 :group :links 0 :reason])))
                (swap! state assoc :drafts true)
                (let [r (run data)]
                  (is (zero? (:exit r)) (:err r)))
                (is (= [(:ref a)] (:writes @state)) "unverified upper pin stays local")
                (is (= (:sha a) (:review-base (second (results root)))))
                (is (str/includes? (:prompt (first (:launches @state))) (str (:sha a) ".." (:sha b))))))))

(deftest stale-member
  (scenario false {}
            (fn [{:keys [state root discover run a b ws]}]
              (swap! state assoc :drift (:ref b) :drafts true)
              (is (not (zero? (:exit (run (discover))))))
              (is (= [(:ref a)] (:writes @state)))
              (is (= 1 (count (history/baselines ws))))
              (is (= #{"stale" "reviewed"} (set (map :result (results root))))))))

(deftest partial-staging
  (scenario false {}
            (fn [{:keys [state root discover run a b ws]}]
              (swap! state assoc :lose (:ref b) :drafts true)
              (is (not (zero? (:exit (run (discover))))))
              (is (= [(:ref b) (:ref a)] (:writes @state)))
              (is (= 1 (count (history/baselines ws))))
              (let [id (:id (newest root))
                    tree (get-in (config/read-edn-file (store/path id ".edn")) [:items "T1" :reviews 0 :worktree])
                    file (fs/path tree "untracked.txt")]
                (spit (fs/file file) "dirty")
                (is (= "git-state" (get-in (resume-draft root id) [:items 0 :reviews 0 :status])))
                (fs/delete file))
              (is (= ["reconcile-review" "done"]
                     (mapv :status (get-in (resume-draft root (:id (newest root))) [:items 0 :reviews]))))
              (let [r (command root "resume" (:id (newest root)))]
                (is (zero? (:exit r)) (:err r)))
              (is (= [(:ref b) (:ref a)] (:writes @state)))
              (is (= 1 (count (:launches @state))))
              (is (= 2 (count (history/baselines ws))))
              (is (= [1 1] (mapv :private-drafts (results root)))))))

(deftest shared-scenario
  (scenario false live-config
            (fn [{:keys [state root discover run a b]}]
              (let [r (run (discover) "--live-tests" "--grant" "review-test")]
                (is (zero? (:exit r)) (:err r)))
              (is (= ["probe" "run" "cleanup"] (mapv :op (reverse (:calls @state)))))
              (let [attempts (:attempts (report root (:id (newest root))))]
                (is (= 2 (count attempts)))
                (is (every? #(and (:worker-started %) (:worker-ended %)) attempts)))
              (doseq [row (results root)]
                (is (= #{(:sha a) (:sha b)}
                       (set (map :sha (get-in row [:live-tests :checks 0 :revisions])))))))))

(deftest deterministic-partitions
  (let [refs ["group/app!1" "group/app!2" "group/app!3" "group/app!4"]
        rows (mapv #(hash-map :ref % :action :create) refs)
        edges (into {} (for [a refs b refs :when (neg? (compare a b))]
                         [#{a b} {:reason :ticket-and-feature}]))
        pack (fn [sizes plans]
               (mapv #(mapv :ref (:rows %))
                     (groups/groups (groups/limits {}) {:edges edges :sizes sizes} plans)))]
    (is (= [(subvec refs 0 3) [(last refs)]]
           (pack (zipmap refs (repeat 400)) rows)
           (pack (zipmap refs (repeat 400)) (reverse rows))))
    (is (= [[(first refs)] (subvec refs 1)]
           (pack (zipmap refs [nil 10 10 10]) rows)))
    (is (thrown? Exception (groups/limits {:review-groups {:size 0}})))))

(deftest referenced-contract
  (scenario false {}
            (fn [{:keys [discover state a b]}]
              (swap! state update-in [:mrs (:ref a)] assoc :title "Expose InvoiceResponse"
                     :text (str "Pairs with " (:url b)))
              (swap! state update-in [:mrs (:ref b)] assoc :title "Read InvoiceResponse")
              (let [data (discover)]
                (is (= ["T1"] (:selected-ids data)))
                (is (= "reference-and-feature" (get-in data [:results 0 :group :links 0 :reason]))))
              (testing "a later import can split an existing item when the shared work disappears"
                (swap! state assoc-in [:mrs (:ref b) :title] "Read other data")
                (is (= ["T1" "T2"] (:selected-ids (discover)) (:selected-ids (discover))))))))

(deftest unavailable-broker
  (scenario false live-config
            (fn [{:keys [state root discover run]}]
              (with-redefs [tests/broker! (fn [_ req]
                                            (is (= "probe" (:op req)))
                                            (assoc req :status "unavailable"))]
                (let [r (run (discover) "--live-tests" "--grant" "review-test")]
                  (is (zero? (:exit r)) (:err r))))
              (is (empty? (:writes @state)))
              (is (= ["COMMENT" "COMMENT"] (mapv :verdict (results root)))))))

(deftest retry-missing-assessment
  (scenario false {}
            (fn [{:keys [state root discover run a b]}]
              (swap! state assoc :omit (:sha b) :drafts true)
              (is (not (zero? (:exit (run (discover))))))
              (is (= [(:ref a)] (:writes @state)))
              (swap! state dissoc :omit)
              (let [r (command root "resume" (:id (newest root)))]
                (is (zero? (:exit r)) (:err r)))
              (is (= [(:ref a) (:ref b)] (:writes @state)))
              (is (= [(:sha b)] (:heads (last (:launches @state)))))
              (is (= {(:ref a) 1 (:ref b) 2}
                     (into {} (map (juxt :ref #(count (:attempts %))) (results root))))))))

(deftest drift-before-worker
  (scenario false {}
            (fn [{:keys [state root discover run a b]}]
              (let [data (discover)]
                (swap! state assoc-in [:mrs (:ref b) :sha] (apply str (repeat 40 "a")))
                (is (not (zero? (:exit (run data)))))
                (is (= [[(:sha a)]] (mapv :heads (:launches @state))))
                (is (= #{"stale" "reviewed"} (set (map :result (results root)))))))))

(deftest ordinary-custom-fields
  (let [doc (item/parse (item/new-item-text {:id "T1" :title "Example" :prompt "Example"
                                             :fields [["Review members" "alice, bob"] ["Follow-up" "ready"]]}))]
    (is (nil? (history/members {:doc doc})))
    (is (nil? (policy/follow-up-blocker {} {:doc doc})))
    (is (not (item/reserved-field? "Follow-up")))
    (is (thrown? Exception (history/members {:doc (item/set-field doc "Taskdock review group" "v1")})))))

(deftest stack-coverage
  (let [repo (init-bare-and-clone! (tu/temp-dir) (fs/path (tu/temp-dir) "app"))
        main (git-in repo "rev-parse" "HEAD")
        release (push! repo "release" "release")
        lower (push! repo "lower" "lower")
        upper (push! repo "upper" "upper")
        advanced (push! repo "later" "later")]
    (is (git/covered-stack? repo {:sha lower :target-sha main} {:sha upper :target-sha main}))
    (is (not (git/covered-stack? repo {:sha lower :target-sha release} {:sha upper :target-sha main})))
    (is (not (git/covered-stack? repo {:sha advanced :target-sha main} {:sha upper :target-sha advanced})))))

(deftest partial-group-refresh
  (scenario false {}
            (fn [{:keys [discover ws state a]}]
              (discover)
              (let [before (files/get-item! ws "T1")]
                (swap! state assoc :hide (:ref a))
                (is (empty? (:selected-ids (discover))))
                (is (= (:doc before) (:doc (files/get-item! ws "T1"))))))))

(deftest interrupted-split
  (scenario false {}
            (fn [{:keys [discover ws state a root]}]
              (discover)
              (files/rewrite! ws "T1" {:update #(-> % (item/set-field "Waits on" "T9")
                                                    (item/set-field "Not before" "2099-01-01"))})
              (swap! state assoc-in [:mrs (:ref a) :title] "Unrelated")
              (with-redefs [files/create-item! (fn [& _] (throw (ex-info "interrupted" {})))]
                (try (tu/run-cli "mr" "import-reviews" "--root" root) (catch Exception _ nil)))
              (is (nil? (history/members (files/get-item! ws "T1"))))
              (discover)
              (let [doc (:doc (files/get-item! ws "T2"))]
                (is (= "T9" (item/field doc "Waits on")))
                (is (= "2099-01-01" (item/field doc "Not before")))))))

(deftest independent-live-checks
  (let [scratch (tu/temp-dir)
        ws {:config {:git-host live-config}}
        members (mapv (fn [i server]
                        {:index i :test-checks ["integration"] :test-resources [server]
                         :existing-mr {:repo (str "group/app" i) :sha "a" :target-sha "b"}})
                      (range) ["a" "b" "c"])
        run (atom {:id "run" :items {"T1" {:reviews members}}})
        calls (atom [])
        verify! (fn [m]
                  (when (= 1 (:index m)) (throw (ex-info "stale" {})))
                  ws)]
    (doseq [m members]
      (let [dir (tests/member-dir scratch m)]
        (fs/create-dirs dir)
        (spit (fs/file dir "test-plan.json") "{\"checks\":[\"integration\"]}")))
    (with-redefs [store/save! identity
                  store/scratch-dir (constantly scratch)
                  tests/broker! (fn [_ {:keys [op server] :as req}]
                                  (when (= op "run") (swap! calls conj server))
                                  (assoc req :status (case op
                                                       "probe" "isolated-disposable"
                                                       "run" "passed"
                                                       "cleanup" (if (= server "a") "sandbox-retained" "clean"))))]
      (tests/run-group! ws run (Object.) "T1" members verify!)
      (is (= ["a" "c"] @calls))
      (is (= [true true false] (mapv #(get-in % [:live-tests :approval-blocked])
                                     (get-in @run [:items "T1" :reviews]))))
      (testing "a context checkout excludes its executable from all broker calls"
        (reset! calls [])
        (swap! run assoc-in [:items "T2" :reviews] [{:context true :repo (str (fs/parent (fs/real-path (fs/which "bb"))))}])
        (tests/run-group! ws run (Object.) "T1" members verify!)
        (is (empty? @calls))))))

(deftest transient-planning-failure
  (scenario false {}
            (fn [{:keys [discover run ws state b]}]
              (let [data (discover)]
                (swap! state assoc :outage (:ref b))
                (is (not (zero? (:exit (run data)))))
                (is (= :open (:state (files/get-item! ws "T1"))))
                (is (empty? (:launches @state)))
                (swap! state dissoc :outage)
                (is (zero? (:exit (run data))))))))

(deftest context-member-constraints
  (let [repo (tu/temp-dir)
        group {:reviews [{:existing-mr {:ref "group/app!1" :sha "abc"}}
                         {:context true :repo repo :existing-mr {:ref "group/app!2" :sha "def"}}]}]
    (with-redefs [store/folder (constantly (fs/path repo "runs"))]
      (is (thrown? Exception (plan/validate-scratch! "codex" [group]))))
    (doseq [level [:manual :mr-merged]]
      (let [reason (policy/blocked-reason-text level group)]
        (is (str/includes? reason "group/app!1@abc"))
        (is (not (str/includes? reason "group/app!2")))))))
