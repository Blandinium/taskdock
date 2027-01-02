(ns taskdock.batch-report-test
  "Tests for `agent report` summaries: elapsed vs active timing, slowest workers, worker
  retries vs publication/completion recovery, verified commits, partial/paused/resumed runs,
  unchanged HEAD, repeated SHAs, and legacy/incomplete checkpoints."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.git :as bgit]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.review-report :as reports]
            [taskdock.batch.store :as bstore]
            [taskdock.batch-test-util :as fixture :refer [bare-origin! command failing-origin! git git-in
                                                          init-bare-and-clone! latest newest
                                                          ready ready-in report setup! start]]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.hooks :as hooks]
            [taskdock.http :as http]
            [taskdock.test-util :as tu :refer [add!]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]))

(deftest setup-failure-preserves-publication-error
  (let [error {:category :conflict}
        facts {:history [{:kind :publication :publication-error error} {:kind :setup}]}]
    (is (= error (:publication-error (bstore/sanitize-item-for-report facts))))
    (is (nil? (:publication-error
               (bstore/sanitize-item-for-report (update facts :history conj {:kind :publication})))))))

(defn- write-checkpoint!
  "Write a synthetic checkpoint map directly to <state-dir>/runs/<id>.edn and return its id."
  [run]
  (let [id (or (:id run) (str (random-uuid)))
        dir (fs/create-dirs (fs/path (config/state-dir) "runs"))
        path (fs/path dir (str id ".edn"))]
    (spit (str path) (pr-str (assoc run :id id)))
    id))

(defn- review-item [id repo url outcome]
  {:id id :mode :existing-mr :review-url url
   :existing-mr {:ref (str repo "!7") :repo repo :reviewer-id 9
                 :host {:kind :gitlab :host "example.com" :port "8443" :path-prefix "/code"}}
   :completion {:stage (if (= :skipped outcome) :skipped :pending)}
   :history [{:outcome outcome :kind :check}]})

(deftest offline-review-summary
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          link #(str "https://example.com:8443/code/" % "/-/merge_requests/7")
          skip (fn [repo reason]
                 {:host "example.com:8443" :instance "gitlab/code" :reviewer-id 9
                  :repo repo :number 7 :ref (str repo "!7") :url (link repo)
                  :action "skip" :reason reason})
          imports [(assoc (skip "one/sub/app" nil) :action "reused" :id "T1")
                   (skip "one/sub/app" "duplicate") (skip "TWO/sub/app" "already-reviewed")
                   (skip "three/sub/app" "pending-review") (skip "three/sub/app" "pending-review")
                   (skip "four/sub/app" "no-checkout")
                   (assoc (skip "four/sub/app" "no-checkout") :reviewer-id 10)
                   (assoc (skip "five/sub/app" "api-error") :http-status 503
                          :url (str (link "five/sub/app") "?token=private-value"))
                   {:action "skip" :host "example.com" :reason "api-error"}]
          id (write-checkpoint!
              {:workspace root :agent "codex" :status :failed :updated 1000
               :order ["T1" "T2" "T3" "T4"]
               :items {"T1" (review-item "T1" "one/sub/app" nil :skipped)
                       "T2" (review-item "T2" "two/sub/app" (link "two/sub/app") :failed)
                       "T3" (review-item "T3" "TWO/sub/app" nil :failed)
                       "T4" (review-item "T4" "six/sub/app" nil :skipped)}
               :import-results {:selected-ids ["T1"] :results imports}})
          file (bstore/path id ".edn")
          before (slurp (str file))
          unexpected (fn [& _] (is false "offline reports cannot write, notify or call a host"))]
      (with-redefs [hooks/invoke! unexpected http/request! unexpected bstore/save! unexpected]
        (let [data (report root id)
              {:keys [results totals discovery as-of manual-submission]} (get-in data [:summary :reviews])]
          (is (= [1000 "unknown"] [as-of manual-submission]))
          (is (= [3 2 1 0] ((juxt :reviews :skipped :failed :private-drafts) totals)))
          (is (= [["example.com:8443" "TWO/sub/app" 7 "TWO/sub/app!7" (link "two/sub/app")]
                  ["example.com:8443" "one/sub/app" 7 "one/sub/app!7" (link "one/sub/app")]
                  ["example.com:8443" "six/sub/app" 7 "six/sub/app!7" nil]]
                 (mapv (juxt :host :repo :number :ref :url) results)))
          (is (= [2 1 2] ((juxt :skipped :preserved :failed) discovery)))
          (is (= ["three/sub/app!7" "five/sub/app!7" nil "four/sub/app!7" "four/sub/app!7"]
                 (mapv :ref (:results discovery))))
          (is (nil? (get-in discovery [:results 1 :url])))
          (is (= (link "four/sub/app") (get-in discovery [:results 3 :url])))
          (is (not (str/includes? (str data) "private-value")))
          (doseq [opts [[] ["--full"]]]
            (let [{:keys [exit out]} (apply command root "report" id opts)]
              (is (zero? exit))
              (is (every? #(str/includes? out %) ["one/sub/app!7" "TWO/sub/app!7" "six/sub/app!7"
                                                  (str "one/sub/app!7  " (link "one/sub/app"))
                                                  (str "four/sub/app!7  " (link "four/sub/app"))
                                                  (link "two/sub/app")
                                                  "three/sub/app!7" "pending-review" "five/sub/app!7"
                                                  "Review discovery" "manual submission is unknown"]))
              (is (not (str/includes? out "private-value"))))))
        (is (= before (slurp (str file)))))
      (is (zero? (:exit (command root "resume" id "--report-only" "-q"))))
      (let [md (slurp (get-in (report root id) [:review-report :markdown]))]
        (doseq [repo ["one/sub/app" "four/sub/app"]]
          (is (str/includes? md (str "[" repo "!7](" (link repo) ")"))))
        (is (not (str/includes? md "private-value")))))))

(deftest review-receipts-by-project
  (let [sha (apply str (repeat 40 "a"))
        target (apply str (repeat 40 "b"))
        staged (fn [id repo]
                 (let [url (str "https://example.com:8443/code/" repo "/-/merge_requests/7")
                       it (-> (review-item id repo url :done)
                              (update :existing-mr assoc :sha sha :target-sha target)
                              (assoc :draft-review? true :grants #{:mr-review-draft}
                                     :execution {:stage :verified
                                                 :ready {:sha sha :reviewed-sha sha :summary "Checked" :work-digest "checked"
                                                         :findings {:count 2 :digest "saved" :complete true :certain true
                                                                    :version 2 :verdict "REQUEST CHANGES"
                                                                    :counts {"minor" 2 "blocking" 1}
                                                                    :action-counts {"Keep open" 1}}}}))
                       mr (select-keys (:existing-mr it) [:ref :sha])]
                   (assoc it :publication {:stage :verified :mr mr :draft-intent (policy/staging-intent it)
                                           :draft-receipt (assoc mr :reviewer-id 9 :diff-refs {:start_sha target}
                                                                 :draft-ids [1 2])})))
        run {:status :done :order ["T1" "T2"]
             :items {"T1" (staged "T1" "group/app") "T2" (staged "T2" "other/app")}}
        reviews #(get-in (bstore/report-data %) [:summary :reviews])
        {:keys [results totals]} (reviews run)]
    (is (= ["group/app!7" "other/app!7"] (mapv :ref results)))
    (is (= 2 (count (set (map :url results)))))
    (is (= [2 6 2 4 {"Keep open" 2}] ((juxt :reviews :findings :staged :private-drafts :action-counts) totals)))
    (testing "a verified stage label cannot make an incomplete or mismatched receipt count"
      (doseq [change [{:draft-ids [1]} {:draft-ids [1 1]} {:ref "other/app!7"} {:sha target}]]
        (let [report (reviews (update-in run [:items "T1" :publication :draft-receipt] merge change))]
          (is (= [:uncertain :staged] (mapv :status (:results report))))
          (is (= 2 (get-in report [:totals :private-drafts]))))))))

(deftest unsafe-review-links
  (let [path "/code/group/app/-/merge_requests/7"
        origin "https://example.com:8443"]
    (doseq [url [(str "https://alice:private-value@example.com:8443" path)
                 (str origin path "?access_token=private-value") (str origin path "#private-value")
                 (str origin "/code/group/app/-/merge_requests/8")
                 (str origin "/code/other/app/-/merge_requests/7")
                 (str origin "/code/%67roup/app/-/merge_requests/7")
                 (str "https://other.example.com:8443" path) (str "https://example.com" path)
                 (str "file://example.com:8443" path) "invalid URL" nil]]
      (let [data (bstore/report-data {:status :failed :order ["T1"]
                                      :items {"T1" (review-item "T1" "group/app" url :failed)}})
            row (get-in data [:summary :reviews :results 0])]
        (is (= ["group/app!7" nil] ((juxt :ref :url) row)))
        (is (contains? row :url))
        (is (not (str/includes? (str data) "private-value")))))))

(deftest private-review-report-recovery
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (str (random-uuid))
          link #(str "https://example.com:8443/code/" % "/-/merge_requests/7")
          sha (apply str (repeat 40 "a"))
          text (json/generate-string
                {:version 2 :reviewed-sha sha :scope "Whole change"
                 :change-summary "Bearer private-value" :rationale "Guard missing\n![image](https://example.com) <img>"
                 :thread-actions [{:thread-id 1 :action "Keep open" :evidence "Still reachable."}]
                 :findings [{:text "Check input" :evidence "password=private-value"}]})
          _ (bstore/reset-scratch-dir! id "T1")
          path (bstore/save-findings! id "T1" text)
          _ (bstore/cleanup-scratch-dir! id "T1")
          findings {:path path :count 1 :digest (u/text-digest text)}
          run (atom {:id id :workspace root :status :running :agent "codex" :strategy :existing-mr
                     :instructions "private-value" :order ["T1" "T2" "T3"]
                     :items {"T1" (assoc (review-item "T1" "one/sub/app" (link "one/sub/app") :done)
                                         :execution {:stage :verified :ready {:reviewed-sha sha :findings findings
                                                                              :summary "private-value"}}
                                         :completion {:stage :done})
                             "T2" (assoc (review-item "T2" "two/sub/app" (link "two/sub/app") :failed)
                                         :history [{:outcome :failed :failure "cannot verify review activity"
                                                    :transcript "private-value"}]
                                         :publication {:partial-receipt {:draft-ids [4] :body "private-value"}})
                             "T3" (review-item "T3" "legacy/app" nil :skipped)}})
          write! fsx/atomic-write!
          rebuild #(command root "resume" id "--report-only" "-q")
          unexpected (fn [& _] (is false "offline reconstruction only"))]
      (with-redefs [hooks/invoke! unexpected http/request! unexpected worker/run unexpected]
        (let [saved (binding [*err* (java.io.StringWriter.)]
                      (reports/finalize! {} run (Object.) #(assoc % :status :failed)))
              {:keys [json markdown snapshot-id]} (:review-report saved)
              first-md (slurp markdown)
              data (json/parse-string (slurp json) true)
              out (:out (command root "report" id "-q"))]
          (is (= [1 id snapshot-id (:updated saved) "failed"]
                 ((juxt :version :run-id :snapshot-id :as-of :status) data)))
          (is (= [3 1 1 0] ((juxt :reviews :skipped :failed :private-drafts) (:totals data))))
          (is (= [4] (get-in data [:results 0 :partial-receipt :draft-ids])))
          (is (every? #(str/includes? out %) [json markdown snapshot-id]))
          (is (not (str/includes? (str first-md data) "private-value")))
          (is (every? #(str/includes? first-md %) [snapshot-id "Still reachable." "Check input"
                                                   "cannot verify review activity" "\\!\\[image\\]" "\\<img\\>"]))
          (when-not (tu/windows?)
            (is (= ["rw-------" "rw-------" "rwx------"]
                   (mapv #(fs/posix->str (fs/posix-file-permissions %)) [json markdown (fs/parent json)]))))
          (testing "a torn pair is visible and read-only reports never repair it"
            (let [r (with-redefs [fsx/atomic-write! (fn [p content & opts]
                                                      (if (= (str p) markdown)
                                                        (throw (ex-info "private-value" {}))
                                                        (apply write! p content opts)))]
                      (rebuild))]
              (is (not (zero? (:exit r))))
              (is (str/includes? (:err r) "--report-only"))
              (is (not (str/includes? (:err r) "private-value"))))
            (let [torn (:snapshot-id (json/parse-string (slurp json) true))
                  before (slurp (str (bstore/path id ".edn")))]
              (is (not= snapshot-id torn))
              (is (= ["pending" torn] ((juxt :state :snapshot-id) (:review-report (report root id)))))
              (is (= first-md (slurp markdown)))
              (is (= before (slurp (str (bstore/path id ".edn")))))))
          (testing "one offline resume recovers both same-number targets, including after scratch cleanup"
            (is (zero? (:exit (rebuild))))
            (let [saved-again (config/read-edn-file (bstore/path id ".edn"))
                  doc (json/parse-string (slurp json) true)
                  md (slurp markdown)]
              (is (= (dissoc saved :review-report) (dissoc saved-again :review-report)))
              (is (= (dissoc data :snapshot-id) (dissoc doc :snapshot-id)))
              (is (= [:ready (:snapshot-id doc)] ((juxt :state :snapshot-id) (:review-report saved-again))))
              (is (= [(link "two/sub/app") (link "one/sub/app") nil] (mapv :url (:results doc))))
              (is (every? #(str/includes? md %) [(:snapshot-id doc) (link "one/sub/app") (link "two/sub/app")])))
            (spit path "changed")
            (is (zero? (:exit (rebuild))))
            (is (str/includes? (slurp markdown) "Evidence unavailable"))))))))

(defn- reviewed-item [run-id id repo pass verdict assessment]
  (fs/create-dirs (fs/path (bstore/folder) run-id))
  (let [url (str "https://example.com:8443/code/" repo "/-/merge_requests/7")
        sha (apply str (repeat 40 "a"))
        doc (merge {:version 2 :reviewed-sha sha :verdict verdict :complete true :certain true
                    :scope "Whole change" :change-summary "Check input before parsing."
                    :rationale "Checked the caller." :findings [] :local-findings [] :prior-concerns []}
                   assessment)
        raw (json/generate-string doc)
        findings (merge (select-keys doc [:version :verdict :complete :certain :counts :action-counts])
                        {:path (bstore/save-findings! run-id id raw) :digest (u/text-digest raw)
                         :count (count (:findings doc)) :local-count (count (:local-findings doc))
                         :prior-count (count (:prior-concerns doc))})
        ready {:attempt-id "worker" :sha sha :reviewed-sha sha :reviewed-at 1000 :findings findings}]
    (cond-> (assoc (review-item id repo url :done)
                   :review-pass pass :execution {:stage :verified :ready ready}
                   :completion {:stage :done}
                   :history [{:attempt-id "worker" :kind :worker :review ready :outcome :done}])
      (> pass 1) (assoc :previous-review {:pass (dec pass) :run-id (str (random-uuid))}))))

(defn- save-dashboard! [root id items]
  (let [run {:workspace root :id id :agent "codex" :strategy :existing-mr
             :order (mapv :id items) :items (into {} (map (juxt :id identity)) items)}]
    (:review-report (reports/finalize! {} (atom run) (Object.) #(assoc % :status :done)))))

(deftest review-completion-delivery
  (tu/with-isolated-config
    (let [root (tu/make-ws {:name "demo"})
          id (str (random-uuid))
          items [(reviewed-item id "T1" "group/clean" 1 "APPROVE" {:counts {}})
                 (reviewed-item id "T2" "group/api" 1 "REQUEST CHANGES" {:counts {"blocking" 1}})
                 (reviewed-item id "T3" "group/web" 1 "COMMENT" {:counts {"minor" 1}})]
          run {:workspace root :id id :agent "codex" :strategy :existing-mr
               :order (mapv :id items) :items (into {} (map (juxt :id identity)) items)}
          log (str (fs/path (config/user-config-dir) "events"))
          hook ["bb" "-e" "(spit \"events\" (slurp *in*) :append true)"]
          finish (fn [cfg status]
                   (reports/finalize! {:user-config cfg :ws {:name "demo"}} (atom run) (Object.)
                                      #(assoc % :status status)))
          enabled {:review-completed-cmd hook}
          write! fsx/atomic-write!]
      (doseq [cfg [{:attention-cmd hook} {:review-completed-cmd []}]]
        (finish cfg :done))
      (doseq [status [:paused :waiting]]
        (finish enabled status))
      (is (not (fs/exists? log)))
      (testing "a torn report never consumes a delivery attempt"
        (with-redefs [fsx/atomic-write! (fn [p content & opts]
                                          (if (= "review-report.md" (str (fs/file-name p)))
                                            (throw (ex-info "private error" {}))
                                            (apply write! p content opts)))]
          (is (thrown-with-msg? Exception #"Could not save both" (finish enabled :done))))
        (is (not (fs/exists? log))))
      (testing "a marker failure leaves the completed report usable and sends nothing"
        (let [err (java.io.StringWriter.)]
          (binding [*err* err]
            (with-redefs [fsx/create-exclusive! (fn [& _] (throw (ex-info "private error" {})))]
              (is (= :ready (get-in (finish enabled :done) [:review-report :state])))))
          (is (= "warning: review-completed-cmd failed" (str/trim (str err))))
          (is (not (fs/exists? log)))))
      (let [saved (finish enabled :done)
            event (json/parse-string (slurp log) true)]
        (is (= {:event "review-completed" :run id :workspace "demo" :status "done"
                :reviews 3 :no-findings 1 :outcome-counts {:reviewed 3}
                :verdict-counts {:APPROVE 1 :COMMENT 1 (keyword "REQUEST CHANGES") 1}
                :paths (select-keys (:review-report saved) [:json :markdown])
                :inspect (str "taskdock agent report " id)}
               event))))))

(deftest morning-dashboard
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (str (random-uuid))
          host "https://example.com:8443/code/"
          link #(str host % "/-/merge_requests/7")
          repo "group/subgroup/api"
          other "https://other.example.com/group/subgroup/api/-/merge_requests/7"
          github "https://github.example.com/owner/web/pull/7"
          fixed (str (link repo) "#note_31")
          clean (reviewed-item id "T1" "group/clean" 1 "APPROVE" {:counts {}})
          prior (reviewed-item id "T2" repo 2 "REQUEST CHANGES"
                               {:counts {"blocking" 1} :action-counts {"Keep open" 1 "Resolve" 1}
                                :thread-actions [{:thread-id "open" :finding-id "guard" :action "Keep open"
                                                  :url (str (link repo) "#note_30") :severity "blocking"
                                                  :concern "Check empty inputs." :evidence "Still reachable."}
                                                 {:thread-id "fixed" :action "Resolve" :url fixed
                                                  :evidence "Guard added." :reasoning "The guard runs first."}]})
          comment (-> (reviewed-item id "T3" "owner/web" 1 "COMMENT"
                                     {:counts {"minor" 1 "suggestion" 1}
                                      :local-findings [{:id "note" :text "Name the guard." :severity "suggestion"}]
                                      :findings [{:id "pin" :text "Label the error." :severity "minor"
                                                  :file "app.clj" :side "new" :line 1 :evidence "Empty label."}]})
                      (assoc :review-url github)
                      (assoc-in [:existing-mr :host] {:host "github.example.com" :kind :github})
                      (assoc-in [:existing-mr :ref] "owner/web#7"))
          failure (-> (review-item "T4" repo other :failed)
                      (assoc-in [:existing-mr :host] {:host "other.example.com" :kind :gitlab})
                      (assoc :history [{:kind :worker :outcome :failed :failure "cannot verify existing private drafts"}
                                       {:kind :check :outcome :failed :failure "completion failed"}]))
          preserved (assoc-in (review-item "T5" "group/pending" (link "group/pending") :failed)
                              [:history 0 :failure] "pending review preserved")
          unsafe (review-item "T6" "group/skipped" (link "other/repo") :skipped)
          {:keys [markdown json] :as paths} (save-dashboard! root id [clean prior comment failure preserved unsafe])
          md (slurp markdown)
          doc (json/parse-string (slurp json) true)
          unexpected (fn [& _] (is false "reports are read-only and offline"))]
      (with-redefs [fsx/atomic-write! unexpected fsx/create-exclusive! unexpected
                    http/request! unexpected worker/run unexpected hooks/invoke! unexpected]
        (let [data (report root id)
              reviews (get-in data [:summary :reviews])
              text (:out (command root "report" id "-q"))
              full (:out (command root "report" id "--full" "-q"))
              results (:results reviews)
              [failed kept blocker advice skip approved] results]
          (is (= (update reviews :results #(mapv (fn [r] (dissoc r :path)) %))
                 (select-keys doc (keys reviews))))
          (is (= (select-keys paths [:markdown :json]) (:paths reviews)))
          (is (= ["failed" "preserved" "reviewed" "reviewed" "skipped" "reviewed"] (mapv :result results)))
          (is (= ["T4" "T5" "T2" "T3" "T6" "T1"] (mapv :item results)))
          (is (= "owner/web/pull/7" (:ref advice) (get-in data [:items :T3 :existing-mr :ref])))
          (is (= ["completion failed" 2] [(:reason failed) (count (:attempts failed))]))
          (is (= [0 nil nil] ((juxt :private-drafts :remarks :verdict) kept)))
          (is (= [2 "REQUEST CHANGES" 0 1 1] [(:pass blocker) (:verdict blocker) (:private-drafts blocker)
                                              (get-in blocker [:outstanding-counts :blocking])
                                              (:fixed-awaiting-resolution blocker)]))
          (is (= {:blocking 0 :minor 1 :suggestion 1} (:new-counts advice)))
          (is (= [1 "No remarks"] ((juxt :pass :remarks) approved)))
          (is (= "No new remarks. 1 concern remains." (:remarks blocker)))
          (is (= [nil "group/skipped!7"] ((juxt :url :label) skip)))
          (is (not (str/includes? (str md text full reviews) (link "other/repo"))))
          (is (= ["MR reviews  total=6  failed=1  preserved=1  reviewed=3  skipped=1"
                  "Advisory verdicts  APPROVE=1  COMMENT=1  REQUEST CHANGES=1"]
                 (-> text (str/replace #"  as of .*" "") str/split-lines (subvec 0 2))))
          (doseq [[row label url] [[failed "other.example.com/group/subgroup/api!7" other]
                                   [kept "group/pending!7" (link "group/pending")]
                                   [blocker "example.com:8443/code/group/subgroup/api!7" (link repo)]
                                   [advice "owner/web/pull/7" github]
                                   [approved "group/clean!7" (link "group/clean")]]]
            (is (= [label url] ((juxt :label :url) row)))
            (is (str/includes? md (str "## [" label "](" url ")")))
            (is (str/includes? md (str "\n\n[" label "](" url ")")))
            (doseq [out [text full]]
              (is (str/includes? out (str label "  " url))))
            (is (str/includes? full (str "Review details  " label "  " url))))
          (is (str/includes? md "## group/skipped!7"))
          (is (str/includes? md (str "[thread-actions](" fixed ")")))
          (is (str/includes? md (str "[findings](" github ")")))
          (is (= github (get-in advice [:attempts 0 :assessment :findings 0 :url])))
          (is (= fixed (get-in blocker [:attempts 0 :assessment :thread-actions 1 :url])))
          (doseq [out [text full md]]
            (is (every? #(str/includes? out %) ["No new remarks" "No remarks" "Fixed threads awaiting manual resolution=1"
                                                "Outstanding  blocking=1" "New  blocking=0  minor=1  suggestion=1"
                                                "agent resume draft" "Check the existing private review"])))
          (doseq [out [full md]]
            (is (every? #(str/includes? out %) ["Check input before parsing." "Still reachable." "The guard runs first."
                                                "Empty label." "Name the guard." fixed])))
          (is (not (str/includes? text "Still reachable."))))))))

(deftest historical-approval-is-not-current
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (str (random-uuid))
          item #(dissoc (reviewed-item id (str "T" %) (str "group/project" %) 1 "APPROVE" {:counts {}})
                        :review-pass)
          failed (-> (item 1)
                     (assoc :completion {:stage :pending})
                     (update :history conj {:kind :completion :outcome :failed :failure "completion failed"}))
          stale (assoc-in (item 2) [:existing-mr :sha] (apply str (repeat 40 "b")))
          incomplete (assoc-in (item 3) [:execution :ready :findings :complete] false)
          {:keys [markdown json]} (save-dashboard! root id [failed stale incomplete])
          {:keys [totals results]} (get-in (report root id) [:summary :reviews])]
      (is (= ["failed" "stale" "incomplete"] (mapv :result results)))
      (is (not-any? :remarks results))
      (is (= [0 {}] ((juxt :no-findings :verdict-counts) totals)))
      (is (= totals (:totals (json/parse-string (slurp json) true))))
      (doseq [out [(slurp markdown) (:out (command root "report" id)) (:out (command root "report" id "--full"))]]
        (is (not (re-find #"No remarks|advisory=APPROVE" out)))
        (is (every? #(str/includes? out %) ["attempt-verdict=APPROVE" "agent resume draft"
                                            "mr import-reviews draft" "incomplete or uncertain"]))))))

(deftest clean-and-empty-dashboards
  (tu/with-isolated-config
    (let [root (tu/make-ws {})]
      (doseq [n [0 2]]
        (let [id (str (random-uuid))
              items (mapv #(reviewed-item id (str "T" %) (str "group/project" %) 1 "APPROVE" {:counts {}})
                          (range 1 (inc n)))
              {:keys [markdown json]} (save-dashboard! root id items)
              {:keys [totals results]} (get-in (report root id) [:summary :reviews])]
          (is (= [n n 0] ((juxt :reviews :no-findings :private-drafts) totals)))
          (is (= (vec (repeat n "No remarks")) (mapv :remarks results)))
          (is (= totals (:totals (json/parse-string (slurp json) true))))
          (doseq [out [(slurp markdown) (:out (command root "report" id)) (:out (command root "report" id "--full"))]]
            (is (str/includes? out (str "MR reviews  total=" n)))
            (is (= n (count (re-seq #"No remarks" out))))))))))

(deftest interrupted-checkout-live-changes
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (fixture/tracked-files!)
            _ (fixture/write! "replaced" "original")
            _ (fixture/write! "unchanged" "original")
            _ (git "add" "replaced" "unchanged")
            _ (git "commit" "-qm" "Track files")
            id (fixture/interrupt! root "commit"
                                   #(do (fixture/partial-work!)
                                        (fixture/write! "staged.txt" "private change")
                                        (fixture/write! "assets/second" "private contents")
                                        (git "rm" "--cached" "replaced")
                                        (fixture/write! ".taskdock.edn" "{}")))
            ;; An ordinary status would refresh the cached stat data for this file.
            _ (fs/set-last-modified-time (fs/path config/*cwd* "unchanged") 1000)
            index (git "ls-files" "--debug")
            saved (slurp (str (bstore/path id ".edn")))
            calls (atom 0)
            sh p/sh
            data (with-redefs [p/sh (fn [opts & args]
                                      (when (some #{"status"} args)
                                        (swap! calls inc)
                                        (is (= "0" (get-in opts [:extra-env "GIT_OPTIONAL_LOCKS"])))
                                        (is (= "1" (get-in opts [:extra-env "GIT_NO_LAZY_FETCH"]))))
                                      (apply sh opts args))]
                   (report root id))
            [first-item waiting] (:item-summaries data)
            dir (get-in data [:items :T1 :repo])]
        (is (= 1 @calls) "shared items and recovery use one Git status")
        (is (= {:state "dirty" :path dir :changed-files 5 :untracked 3}
               (:live-worktree first-item) (:live-worktree waiting)))
        (is (= [["--recover-worktree"] []] (mapv :recovery-flags (:item-summaries data))))
        (is (nil? (get-in data [:items :T1 :live-worktree])))
        (doseq [args [[] ["--full"] ["--json"]]]
          (let [{:keys [exit out err]} (apply command root "report" id "-q" args)]
            (is (zero? exit))
            (is (not (re-find #"private change|private contents|staged.txt|assets/|replaced" (str out err))))
            (when-not (= args ["--json"])
              (is (str/includes? out (str "T1,T2  live worktree  dirty  5 changed (3 untracked)  " dir)))
              (is (str/includes? out "--recover-worktree T1")))))
        (with-open [_ (bstore/acquire-run-lock! id)]
          (let [active (report root id)]
            (is (= "running" (:status active)))
            (is (every? nil? (map :recovery-flags (:item-summaries active))))))
        (is (= index (git "ls-files" "--debug")))
        (is (= saved (slurp (str (bstore/path id ".edn")))))))))

(deftest legacy-worktree-observations
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            repo (str (fs/canonicalize config/*cwd*))
            run {:workspace root :agent "codex" :items ["T1"] :index 0 :status :failed
                 :attempted true :repo repo :head (git "rev-parse" "HEAD") :branch "feature"}
            id (write-checkpoint! run)
            summary #(first (:item-summaries (report root %)))]
        (is (= {:path repo :state "clean" :changed-files 0 :untracked 0}
               (:live-worktree (summary id))))
        (is (= [] (:recovery-flags (summary id))))
        (fixture/write! "nested/file" "unfinished")
        (is (= ["--recover-worktree"] (:recovery-flags (summary id))))
        (let [other (summary (write-checkpoint! (assoc run :branch "other")))]
          (is (= "dirty" (get-in other [:live-worktree :state])))
          (is (= "git-state" (:recovery-blocker other)))
          (is (empty? (:recovery-flags other))))
        (doseq [[dir state] [[nil "unknown"]
                             [(str (fs/path repo "gone")) "missing"]
                             [(str (fs/path repo "nested")) "inaccessible"]
                             [(tu/temp-dir) "inaccessible"]]]
          (let [it (summary (write-checkpoint! (assoc run :repo dir)))]
            (is (= {:state state :path dir} (:live-worktree it)))
            (is (empty? (:recovery-flags it)))))
        (let [sh p/sh]
          (with-redefs [p/sh (fn [opts & args]
                               (if (some #{"status"} args)
                                 {:exit 0 :out "" :err "private warning"}
                                 (apply sh opts args)))]
            (let [it (summary id)]
              (is (= "inaccessible" (get-in it [:live-worktree :state])))
              (is (nil? (:recovery-flags it)))
              (is (not (str/includes? (str it) "private warning"))))))
        (with-redefs [bgit/git-sh (fn [& _] (throw (ex-info "private diagnostic" {})))]
          (let [data (report root id)]
            (is (= "inaccessible" (get-in data [:item-summaries 0 :live-worktree :state])))
            (is (not (str/includes? (str data) "private diagnostic")))))))))

(deftest no-repo-recovery-without-git
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          item (add! root "Review" "--checkout" "none")
          id (write-checkpoint! {:workspace root :status :failed :order [item]
                                 :items {item {:id item :mode :no-repo :grants #{:deploy}
                                               :execution {:stage :worker-started}}}})]
      (with-redefs [bgit/git-sh (fn [& _] (is false "Unexpected Git probe"))]
        (let [it (first (:item-summaries (report root id)))
              out (:out (command root "report" id))]
          (is (= {:state "no-repo" :path nil} (:live-worktree it)))
          (is (= ["--retry-item"] (:recovery-flags it)))
          (is (str/includes? out "--retry-item T1"))
          (is (not (str/includes? out "--recover-worktree"))))))))

(deftest optional-test-metrics
  (is (= {:rerun :failed}
         (policy/test-metrics :failed "tests=1.5 assertions=9223372036854775808 rerun=failed")))
  (is (= {:assertions 0}
         (policy/test-metrics :passed "tests=1 tests=2 assertions=0 rerun=failed")))
  (is (nil? (policy/test-metrics :not-run "tests=0 assertions=0 rerun=passed")))
  (is (nil? (policy/test-metrics :baseline-failures "tests=-1 rerun=passed"))))

(deftest worker-test-metrics-across-resume
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          rerun {:tests 629 :assertions 1842 :rerun "passed"}
          line "T1  Tests passed (629 tests, 1842 assertions, passed on rerun)"]
      (add! root "rerun")
      (add! root "first pass" "--waits-on" "T1")
      (add! root "retry" "--waits-on" "T2")
      (with-redefs [worker/run
                    (fn [{:keys [item]} prompt]
                      (is (str/includes? prompt "[metrics tests="))
                      (case item
                        "T1" "READY [tests=passed] [metrics tests=629 assertions=1842 rerun=passed] fixed"
                        "T2" "READY [tests=passed] [metrics tests=0 assertions=-1 log=private-log] checked"
                        "T3" "BLOCKED tests failed [metrics assertions=1 rerun=passed] private-log"))]
        (is (= 1 (:exit (command root "run" "codex" "--no-repo" "--items" "T1-T3" "--grant" "none")))))
      (let [id (:id (latest root))
            before (report root id)
            text (:out (command root "report" id))]
        (is (= ["passed" "passed" "failed"] (mapv :tests (:item-summaries before))))
        (is (= [rerun {:tests 0} {:assertions 1}] (mapv :test-metrics (:item-summaries before))))
        (is (zero? (get-in before [:summary :retries :worker-retries])))
        (is (str/includes? text line))
        (is (str/includes? text "T2  Tests passed (0 tests)"))
        (is (str/includes? text "T3  Tests failed (1 assertion)"))
        (is (not (str/includes? (slurp (str (bstore/path id ".edn"))) "private-log")))
        (with-redefs [worker/run (fn [_ _] "READY [tests=passed] 10 tests passed on rerun")]
          (is (zero? (:exit (command root "resume" id)))))
        (let [after (report root id)
              short (:out (command root "report" id))
              full (:out (command root "report" id "--full"))]
          (is (= 1 (get-in after [:summary :retries :worker-retries])))
          (is (= ["passed" "passed" "passed"] (mapv :tests (:item-summaries after))))
          (is (= [rerun {:tests 0} nil] (mapv :test-metrics (:item-summaries after))))
          (is (= [rerun {:tests 0} {:assertions 1} nil] (mapv :test-metrics (:attempts after))))
          (is (str/includes? short line))
          (is (not (str/includes? short "T3  Tests ")))
          (is (str/includes? full "T3 attempt=0  Tests failed (1 assertion)"))
          (is (not (str/includes? full "T3 attempt=1  Tests "))))))))

(deftest compact-and-full-offline-reports
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          mr "example-group/long-project-name/pull/42"
          failure "BLOCKED: tests failed. See the transcript of worker session example-session"
          id (write-checkpoint!
              {:workspace root :agent "codex" :status :failed :started 0 :updated 65000
               :order ["T2" "T1" "T3" "T4" "T5"]
               :items
               {"T2" {:id "T2" :mode :own-branch
                      :grants #{:commit :push :open-mr :ticket-note :ticket-update :deploy :custom}
                      :execution {:stage :verified :ready {:summary "[tests=passed] private remarks"}}
                      :publication {:mr {:ref mr :people-error "private provider message"}}
                      :completion {:stage :done}
                      :history [{:kind :worker :started 0 :ended 60000 :outcome :done
                                 :verification "clean HEAD; worker: tests passed"}]}
                "T1" {:id "T1" :mode :no-repo :grants #{:ticket-note}
                      :execution {:stage :verified :ready {:summary "[tests=not-run] private explanation"}}
                      :completion {:stage :done}
                      :history [{:kind :worker :started 60000 :ended 62000 :outcome :done
                                 :verification "verified; worker: tests not run"}]}
                "T3" {:id "T3" :history [{:kind :worker :started 62000 :ended 65000
                                          :outcome :failed :failure failure}]}
                "T4" {:id "T4" :completion {:stage :skipped}}
                "T5" {:id "T5" :completion {:stage :blocked}}}})
          short (:out (command root "report" id))
          full (:out (command root "report" id "--full"))
          data (report root id)
          table (-> short (str/split #"Items:\n") last (str/split #"\n\n") first str/split-lines)]
      (doseq [out [short full (str data)]]
        (is (not (str/includes? out "private"))))
      (doseq [out [short full]]
        (is (= ["Worker reply in Result: taskdock show T2" "Worker reply in Result: taskdock show T1"]
               (filter #(str/includes? % "taskdock show") (str/split-lines out))))
        (is (= ["T2  External gates granted (use unknown): custom, deploy"]
               (filter #(str/includes? % "External gates") (str/split-lines out)))))
      (is (= ["custom" "deploy"] (get-in data [:item-summaries 0 :external-grants])))
      (is (= ["passed" "not-run" "failed" nil nil] (mapv :tests (:item-summaries data))))
      (is (= ["verified" "verified" "failed" "skipped" "unknown"]
             (mapv #(get-in % [:outcomes :worker]) (:item-summaries data))))
      (is (= 3 (get-in data [:summary :counts :finished])))
      (is (= 2 (get-in data [:summary :outcomes :completed])))
      (is (= 6 (count table)))
      (is (every? #(<= (count %) 80) table))
      (is (= ["ITEM" "OUTCOME" "DURATION" "MR" "TESTS" "FAILURE"] (str/split (first table) #" +")))
      (is (re-find #"T2 +done +1m00s +….*pull/42 +passed +-" short))
      (is (re-find #"T1 +done +2s +- +not-run +-" short))
      (is (re-find #"T3 +failed +3s +- +failed +BLOCKED:" short))
      (doseq [detail ["WORKER-RETRIES" "Attempts:" "VERIFICATION" "WORKER-OUTCOME" mr failure]]
        (is (not (str/includes? short detail)))
        (is (str/includes? full detail))))))

(deftest verified-workers-before-uncertain-publication
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          order ["T1" "T2" "T3" "T4" "T5"]
          item (fn [id]
                 (let [done? (not= id "T5")
                       sha (str "abc" (last id))]
                   {:id id :mode :own-branch :grants #{:commit :push :open-mr :ticket-note}
                    :execution {:stage :verified :base-sha "base"
                                :ready {:sha sha :commit-shas [sha] :summary "private"}}
                    :publication {:stage (if done? :note-verified :opening) :pushed-sha sha}
                    :completion {:stage (if done? :done :pending)}
                    :history [{:kind :worker :agent "claude" :by "codex-1" :session id
                               :started 0 :ended 1000 :sha sha :verification "clean HEAD"
                               :outcome (if done? :done :failed)}]}))
          id (write-checkpoint! {:workspace root :agent "codex" :order order :status :failed
                                 :items (zipmap order (map item order))})
          path (str (bstore/path id ".edn"))
          saved (slurp path)
          data (report root id)
          fifth (last (:item-summaries data))]
      (is (= "failed" (:status data) (:outcome fifth) (:outcome (last (:attempts data)))))
      (is (= 1 (get-in data [:summary :counts :failed])))
      (is (= {:worker-success 5 :push-verified 5 :mr-verified 4 :ticket-note-verified 4 :completed 4}
             (get-in data [:summary :outcomes])))
      (is (not (contains? (:summary data) :shared-publication)))
      (is (= {:worker "verified" :push "verified" :mr "uncertain" :ticket-note "pending" :completion "pending"}
             (:outcomes fifth)))
      (is (= "claude" (:executor fifth)))
      (is (= "verified" (:worker-outcome (last (:attempts data)))
             (:worker-outcome (last (get-in data [:summary :slowest-workers])))))
      (doseq [text [(:out (command root "report" id)) (:out (command root "report" id "--full"))]]
        (is (str/includes? text "Worker success: 5/5  Completed: 4/5"))
        (is (str/includes? text "Verified: push=5  MR=4  ticket-note=4"))
        (is (re-find #"T5 +claude +verified +verified +uncertain +pending +pending" text))
        (is (not (str/includes? text "private"))))
      (is (= saved (slurp path))))))

(defn- shared-mr-checkpoints []
  (let [order (mapv #(str "T" %) (range 1 24))
        verified (fn [id]
                   {:id id :mode :shared-branch :repo "repo" :shared-mr true
                    :grants #{:commit :push :open-mr}
                    :execution {:stage :verified :base-sha "base"
                                :ready {:sha id :commit-shas [id] :work-digest "digest" :summary "verified"}}
                    :publication {:stage :pending}
                    :completion {:stage (if (= id "T23") :pending :awaiting-mr)}
                    :history [{:kind :worker :outcome :verified :sha id :verification "clean HEAD"}]})
        failed {:kind :worker :outcome :failed :failure "BLOCKED: tests failed"}
        run {:id "demo" :status :failed :shared-mr true :strategy :shared-branch
             :shared-branches {"repo" {:branch "feature"}} :order order
             :items (zipmap order (concat (map verified (take 18 order))
                                          (for [id (drop 18 order)]
                                            {:id id :mode :shared-branch :repo "repo" :shared-mr true
                                             :execution {:stage :pending} :publication {:stage :pending}
                                             :completion {:stage :pending}
                                             :history (if (= id "T19") [failed failed] [])})))}
        resumed (assoc run :status :running
                       :items (update-in (zipmap order (map verified order))
                                         ["T19" :history] #(into [failed failed] %)))
        push-lost (-> resumed
                      (assoc :status :failed)
                      (update-in [:items "T23" :history] conj
                                 {:kind :publication :outcome :failed
                                  :publication-error {:operation :push :category :transport
                                                      :outcome :unknown :next-action :check-remote}}))
        opening (-> push-lost
                    (assoc-in [:items "T23" :publication]
                              {:stage :opening :pushed-sha "T23" :mr {:sha "T23" :fields {:title "private"}}})
                    (update-in [:items "T23" :history] conj {:kind :publication :outcome :failed}))
        receipt {:stage :verified :pushed-sha "T23" :mr {:sha "T23" :ref "alice/example-widgets/pull/42"}}
        published (-> opening
                      (assoc :status :running)
                      (assoc-in [:items "T23" :publication] receipt)
                      (update-in [:items "T23" :history] conj {:kind :publication :outcome :verified}))
        closed (-> published
                   (assoc :status :done)
                   (update :items update-vals #(-> %
                                                   (assoc :publication receipt)
                                                   (assoc-in [:completion :stage] :done)
                                                   (update :history conj {:kind :completion :outcome :done}))))]
    {:run run :resumed resumed :push-lost push-lost :opening opening :published published :closed closed}))

(deftest shared-mr-progress-across-resume
  (let [{:keys [run resumed published closed]} (shared-mr-checkpoints)]
    (with-redefs [bstore/visible-status :status]
      (is (= "demo  failed  feature  verified-workers=18/23  commits=18  publication=pending  completed=0/23  failed=1"
             (bstore/describe-run run)))
      (is (str/includes? (bstore/describe-run resumed) "verified-workers=23/23  commits=23  publication=push-pending  completed=0/23"))
      (is (str/includes? (bstore/describe-run published) "commits=23  publication=verified  completed=0/23"))
      (is (str/includes? (bstore/describe-run closed) "verified-workers=23/23  commits=23  publication=verified  completed=23/23"))
      (let [path [:items "T19" :execution :ready :commit-shas]]
        (is (str/includes? (bstore/describe-run (assoc-in resumed path ["T18" "extra" "T19"])) "commits=24 "))
        (is (str/includes? (bstore/describe-run (assoc-in resumed path nil)) "commits=unknown "))))))

(deftest shared-mr-run-list-progress
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (str (random-uuid))
          {:keys [run resumed push-lost opening published closed]} (shared-mr-checkpoints)
          staged (reduce (fn [r item]
                           (assoc-in r [:items item] (assoc (get-in run [:items "T23"]) :id item)))
                         (assoc run :status :running) (drop 13 (:order run)))
          stage #(assoc-in published [:items "T23" :publication :stage] %)
          ;; Only the publisher has finished. The other claims still need their local links.
          finalizing (assoc-in published [:items "T23"] (get-in closed [:items "T23"]))
          unexpected (fn [& _] (is false "listing checkpoints must not probe Git or the network"))]
      (with-redefs [bstore/visible-status :status]
        (doseq [[checkpoint verified completed phase]
                [[staged 13 0 "pending"]
                 [run 18 0 "pending"]
                 [resumed 23 0 "push-pending"]
                 [push-lost 23 0 "push-uncertain"]
                 [(assoc-in push-lost [:items "T23" :history 1 :publication-error :outcome] :not-sent) 23 0 "push-failed"]
                 [(assoc-in (stage :pushed) [:items "T23" :publication :pushed-sha] "old") 23 0 "unknown"]
                 [(stage :pushed) 23 0 "pushed"]
                 [(assoc opening :status :running) 23 0 "opening"]
                 [opening 23 0 "open-uncertain"]
                 [(assoc opening :status :interrupted) 23 0 "open-uncertain"]
                 [(stage :open-failed) 23 0 "open-failed"]
                 [(stage :opened) 23 0 "opened"]
                 [(stage :linked) 23 0 "linked"]
                 [published 23 0 "finalizing"]
                 [finalizing 23 1 "finalizing"]
                 [(assoc-in closed [:items "T1" :completion :stage] :skipped) 23 22 "complete"]
                 [closed 23 23 "complete"]]]
          (testing (str phase " with " completed " completed")
            (write-checkpoint! (assoc checkpoint :id id :workspace root))
            (let [summary (:summary (report root id))
                  [listed text] (with-redefs [bgit/git-sh unexpected bgit/worktree-state unexpected http/request! unexpected]
                                  [(latest root) (:out (command root "runs"))])
                  {:keys [active waiting failed]} (:counts summary)]
              (is (= (select-keys summary [:counts :outcomes :shared-publication])
                     (select-keys listed [:counts :outcomes :shared-publication])))
              (is (= phase (:publication-phase listed)))
              (is (not (str/includes? (str listed) "private")))
              (is (= (str id "  " (name (:status checkpoint))
                          "  verified-workers=" verified "/23  completed=" completed "/23"
                          "  publication=" phase "  feature  " active "/" waiting "/" failed)
                     text)))))))))

(deftest shared-mr-report-across-resume
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          {:keys [resumed push-lost opening published closed]} (shared-mr-checkpoints)
          mr-ref "alice/example-widgets/pull/42"]
      ;; The publisher can be interrupted before its receipt reaches the other items.
      (doseq [[run push mr ref pushes mrs completed]
              [[resumed "pending" "pending" nil 0 0 0]
               [push-lost "uncertain" "pending" nil 0 0 0]
               [opening "verified" "uncertain" nil 1 0 0]
               [(assoc-in published [:items "T23" :publication :stage] :linked) "verified" "linked" mr-ref 1 0 0]
               [published "verified" "verified" mr-ref 1 1 0]
               [closed "verified" "verified" mr-ref 1 1 23]]]
        (testing (str "push=" push " MR=" mr " with " completed " completed")
          (let [id (write-checkpoint! (assoc run :workspace root :id (str (random-uuid))))
                path (str (bstore/path id ".edn"))
                saved (slurp path)
                data (report root id)
                rows (:item-summaries data)]
            (is (= {:worker-success 23 :push-verified pushes :mr-verified mrs
                    :ticket-note-verified 0 :completed completed}
                   (get-in data [:summary :outcomes])))
            (is (= {:push push :mr mr :ref ref} (get-in data [:summary :shared-publication])))
            (is (= (:order run) (mapv :item rows)))
            (is (every? #(and (:shared-mr %) (= ref (:mr %))
                              (= [push mr "not-applicable"] ((juxt :push :mr :ticket-note) (:outcomes %)))) rows))
            (is (not (str/includes? (str data) "private")))
            (doseq [args [[] ["--full"]]]
              (let [{:keys [exit out]} (apply command root "report" id args)]
                (is (zero? exit))
                (is (str/includes? out (str "Verified: push=" pushes "  MR=" mrs)))
                (is (str/includes? out (str "Shared publication: push=" push "  MR=" mr (when ref (str "  " ref)))))
                (is (re-find #"SHARED PUSH +SHARED MR" out))
                (is (re-find (re-pattern (str "T1 +- +verified +" push " +" mr " +n/a")) out))
                (is (not (str/includes? out "private")))))
            (is (= saved (slurp path)))))))))

(defn- shared-finalization-run []
  ;; The publisher finishes in its worker attempt. Earlier workers stage their
  ;; results, then the runner reacquires each claim to link the one shared MR.
  (let [{:keys [closed]} (shared-mr-checkpoints)
        history (fn [n id]
                  (let [start (* n 100)
                        link (+ 2300 (* n 10))
                        publisher? (= id (last (:order closed)))]
                    (cond-> []
                      (= "T19" id)
                      (conj {:kind :worker :agent "codex" :started (- start 40) :ended start
                             :outcome :failed :failure "BLOCKED: tests failed"})
                      true
                      (conj {:kind :worker :agent "codex" :started start :ended (+ start 60)
                             :outcome (if publisher? :done :verified) :sha id :verification "clean HEAD"})
                      (not publisher?)
                      (conj {:kind :publication :started link :ended (+ link 10)
                             :outcome :done :sha id :verification "reused verified result"}))))]
    (reduce-kv (fn [run n id] (assoc-in run [:items id :history] (history n id)))
               (assoc closed :started 0 :updated 2520) (:order closed))))

(deftest report-numbers-attempts-per-item
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          run (shared-finalization-run)]
      ;; Keep the publisher and one staged item, with or without a failed first worker.
      (doseq [[item retries expected]
              [["T1" 0 [[0 "worker"] [1 "finalization"]]]
               ["T19" 1 [[0 "worker"] [1 "worker"] [2 "finalization"]]]]]
        (let [order [item "T23"]
              id (write-checkpoint! (-> run
                                        (dissoc :id)
                                        (assoc :workspace root :order order)
                                        (update :items select-keys order)))
              {:keys [attempts summary]} (report root id)
              text (:out (command root "report" id "--full"))
              [heading & rows] (next (drop-while #(not= "Attempts:" %) (str/split-lines text)))]
          (is (= "ITEM  CHECKOUT  BRANCH  ATTEMPT  OUTCOME  EXECUTOR  CLAIM-OWNER  SESSION  START  END  SHA  VERIFICATION  FAILURE  DURATION  KIND  WORKER-OUTCOME"
                 heading))
          (is (= (mapv (comp str first) expected)
                 (mapv #(nth (str/split % #"  ") 3) (take (count expected) rows))))
          (is (= (conj expected [0 "worker"]) (mapv (juxt :attempt :kind) attempts)))
          (is (not-any? #(contains? % :retry) (concat attempts (:slowest-workers summary))))
          (is (= [retries 0] ((juxt :worker-retries :recovery-attempts) (:retries summary))))
          (is (str/includes? text (str "Retries: worker=" retries "  recovery=0"))))))))

(deftest shared-finalization-is-not-a-retry
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          run (assoc (shared-finalization-run) :workspace root)]
      (doseq [legacy? [false true]]
        (let [checkpoint (if legacy?
                           (update run :items update-vals
                                   #(update % :history (fn [xs] (mapv (fn [x] (dissoc x :kind)) xs))))
                           run)
              id (write-checkpoint! (dissoc checkpoint :id))
              data (report root id)
              timing (get-in data [:summary :timing])
              rows (:item-summaries data)
              finals (filter #(= "finalization" (:kind %)) (:attempts data))]
          (is (= {:worker-attempts 24 :worker-retries 1 :recovery-attempts 0
                  :publication-recoveries 0 :completion-recoveries 0 :preflight-failures 0 :complete? true}
                 (get-in data [:summary :retries])))
          (is (= [24 1] ((juxt :attempts :retries) (first (get-in data [:summary :agents])))))
          (is (= (butlast (:order run)) (map :item finals)))
          (is (every? #(and (nil? (:worker-outcome %)) (nil? (:executor %))) finals))
          (is (= ["T19"] (map :item (filter #(pos? (get-in % [:retries :worker-retries])) rows))))
          (is (= #{0} (set (map #(get-in % [:retries :recovery-attempts]) rows))))
          (is (= [1420 1640 nil] ((juxt :worker-ms :active-ms :recovery-ms) timing)))
          (doseq [args [[] ["--full"]]]
            (let [text (:out (apply command root "report" id args))]
              (is (str/includes? text "Retries: worker=1  recovery=0 (publication=0, completion=0)"))
              (when (seq args)
                (is (= 22 (count (re-seq #"  finalization  -" text))))))))))))

(deftest interrupted-shared-publication-and-completion
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          run (shared-finalization-run)
          [worker link] (get-in run [:items "T1" :history])
          publisher (first (get-in run [:items "T23" :history]))
          interrupted #(-> % (assoc :outcome :interrupted) (dissoc :ended))
          checkpoint (-> run
                         (assoc :workspace root :id (str (random-uuid)))
                         (assoc-in [:items "T23" :history]
                                   [(interrupted publisher)
                                    (assoc link :sha "T23" :started 2270 :ended 2290)])
                         (assoc-in [:items "T1" :history]
                                   [worker {:kind :check :outcome :failed :started 2290 :ended 2290}
                                    (interrupted link)
                                    (assoc link :outcome :failed :failure "completion failed")
                                    {:kind :completion :verification "resumed completion"
                                     :outcome :done :started 2520 :ended 2530}])
                         (assoc :updated 2530))
          id (write-checkpoint! checkpoint)
          data (report root id)
          text (:out (command root "report" id "--full"))
          attempts (group-by :item (:attempts data))]
      (is (= ["worker" "check" "finalization" "publication" "completion"]
             (mapv :kind (attempts "T1"))))
      (is (= [0 1 2 3 4] (mapv :attempt (attempts "T1"))))
      (is (= ["worker" "publication"] (mapv :kind (attempts "T23"))))
      (is (= [1 3 2 1] ((juxt :worker-retries :recovery-attempts :publication-recoveries
                              :completion-recoveries) (get-in data [:summary :retries]))))
      (is (= 40 (get-in data [:summary :timing :recovery-ms])))
      (is (str/includes? text "Retries: worker=1  recovery=3 (publication=2, completion=1)  preflight-failures=1")))))

(deftest incomplete-reuse-history
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          run (shared-finalization-run)
          [_ link] (get-in run [:items "T1" :history])]
      ;; A missing staged attempt or an interruption with no saved phase
      ;; cannot establish what was being recovered from grants alone.
      (doseq [[item history] [["T1" [link]]
                              ["T23" [{:kind :worker :verification "clean HEAD" :outcome :interrupted}
                                      {:verification "reused verified result" :outcome :done}]]]]
        (let [id (write-checkpoint! (-> run
                                        (assoc :workspace root :id (str (random-uuid)))
                                        (assoc-in [:items item :history] history)))
              data (report root id)
              row (first (filter #(= item (:item %)) (:item-summaries data)))]
          (is (= "unknown" (:kind (last (filter #(= item (:item %)) (:attempts data))))))
          (doseq [retries [(:retries row) (get-in data [:summary :retries])]]
            (is (false? (:complete? retries)))
            (is (nil? (:recovery-attempts retries))))
          (is (str/includes? (:out (command root "report" id)) "Retries: unknown (incomplete checkpoint)")))))))

(deftest publication-progress-requires-verification
  (let [outcomes (fn [stage completion]
                   (let [item {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr :ticket-note}
                               :execution {:stage :verified :ready {:sha "abc"}}
                               :publication {:stage stage :pushed-sha "abc" :mr {:ref "app!1"}}
                               :completion {:stage completion}}]
                     (get-in (bstore/report-data {:order ["T1"] :status :failed :items {"T1" item}})
                             [:item-summaries 0 :outcomes])))]
    ;; A reset can keep the old pushed SHA and MR reference.
    (is (= {:worker :verified :push :pending :mr :pending :ticket-note :pending :completion :pending}
           (outcomes :pending :pending)))
    (is (= {:worker :verified :push :verified :mr :skipped :ticket-note :skipped :completion :skipped}
           (outcomes :pushed :skipped)))
    (doseq [[stage mr note] [[:open-failed :failed :pending]
                             [:opened :opened :pending]
                             [:linked :linked :pending]
                             [:verified :verified :pending]
                             [:note-missing :verified :failed]
                             [:note-failed :verified :failed]
                             [:note-posted :verified :posted]]]
      (is (= [mr note] ((juxt :mr :ticket-note) (outcomes stage :pending))) (name stage)))))

(deftest runner-lock-evidence
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          id (write-checkpoint!
              {:workspace root :agent "codex" :strategy :no-repo
               :status :running :pid (u/pid) :order ["T1"]
               :items {"T1" {:id "T1" :mode :no-repo
                             :history [{:kind :worker :started 1000 :outcome :running}]}}})
          checkpoint (bstore/path id ".edn")
          saved (slurp (str checkpoint))
          lock-file (bstore/path id ".lock")
          check (fn [status outcome active failed]
                  (let [run (latest root)
                        data (report root id)]
                    (is (= status (:status run) (:status data)))
                    (is (= {:finished 0 :total 1 :active active :waiting 0 :failed failed}
                           (:counts run) (get-in data [:summary :counts])))
                    (is (= outcome (get-in data [:attempts 0 :outcome])
                           (get-in data [:item-summaries 0 :outcome])))
                    (is (= (str id "  " status "  0/1  no-repo  " active "/0/" failed
                                (when (= "running" status)
                                  "\n  T1  worker  elapsed=-  last-event=unknown  silent=-"))
                           (:out (command root "runs"))))
                    (is (= (if (= "running" status)
                             [{:item "T1" :phase "worker" :elapsed-ms nil :last-event nil
                               :last-event-ms nil :silent-ms nil :inactive nil}]
                             [])
                           (:activity run)))
                    (is (str/starts-with? (:out (command root "report" id))
                                          (str id "  saved-agent=codex  " status "  ")))
                    (is (= saved (slurp (str checkpoint))))))]
      (testing "a missing lock leaves activity unconfirmed, regardless of PID visibility"
        (check "unknown" "running" 1 0)
        (with-redefs [u/pid-alive? (constantly false)]
          (check "unknown" "running" 1 0))
        (is (not (fs/exists? lock-file))))
      (testing "the lock is held even when the PID is hidden"
        (with-open [_ (bstore/acquire-run-lock! id)]
          (with-redefs [u/pid-alive? (constantly false)]
            (check "running" "running" 1 0))))
      (testing "a free lock proves interruption even if the PID has been reused"
        (check "interrupted" "interrupted" 0 1)
        (with-redefs [u/pid-alive? (constantly false)]
          (check "interrupted" "interrupted" 0 1))
        (is (zero? (fs/size lock-file)))))))

(deftest activity-after-worker-exit
  (let [it {:id "T1" :mode :own-branch :grants #{:push}
            :execution {:stage :worker-started :worker-exited? true}
            :history [{:kind :worker :outcome :running :started 0 :worker-started 50
                       :worker-ended 200 :last-event-ms 100 :last-event :message}]}
        activity (fn [item]
                   (:activity (bstore/run-summary {:status :running :order ["T1"] :items {"T1" item}})))]
    (with-redefs [bstore/visible-status :status u/epoch-ms (constantly 900000)]
      (doseq [[phase item] [[:verification it]
                            [:publication (assoc-in it [:execution :stage] :verified)]
                            [:completion (assoc-in it [:completion :stage] :completing)]
                            [:setup (update it :history conj {:kind :setup :outcome :running :started 0})]]]
        (is (= [{:item "T1" :phase phase :elapsed-ms 900000}] (activity item)))))))

(deftest report-parallel-timing-slowest-workers-and-pause-gap
  (testing "elapsed vs active vs worker time across overlapping parallel workers and a pause gap"
    (let [run {:id "00000000-0000-0000-0000-000000000001"
               :workspace "/tmp/ws"
               :agent "opencode"
               :strategy :own-branch
               :parallel 3
               :worktrees true
               :worktree-dir "/tmp/wt"
               :status :done
               :started 1000
               ;; Wave 1: 1000..121000 (T1=120s, T2=90s, T3=60s)
               ;; Pause gap: 121000..721000 (10m idle)
               ;; Wave 2: 721000..871000 (T4=150s, T5=45s, T6=30s)
               :updated 872000
               :order ["T1" "T2" "T3" "T4" "T5" "T6"]
               :shared-branches {}
               :items
               {"T1" {:id "T1" :mode :own-branch :checkout "app" :branch "b1" :worktree "/tmp/wt/T1"
                      :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "1111" :commit-shas ["1111"] :summary "secret"}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w1" :session "s1" :kind :worker :started 1000 :ended 121000
                                 :outcome :done :sha "1111" :verification "clean HEAD"}]}
                "T2" {:id "T2" :mode :own-branch :checkout "app" :branch "b2" :worktree "/tmp/wt/T2"
                      :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "2222" :commit-shas ["2222" "abcd"]}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w2" :session "s2" :kind :worker :started 1000 :ended 91000
                                 :outcome :done :sha "2222" :verification "clean HEAD"}]}
                "T3" {:id "T3" :mode :own-branch :checkout "app" :branch "b3" :worktree "/tmp/wt/T3"
                      :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "3333" :commit-shas ["3333"]}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w3" :session "s3" :kind :worker :started 1000 :ended 61000
                                 :outcome :done :sha "3333" :verification "clean HEAD"}]}
                "T4" {:id "T4" :mode :own-branch :checkout "app" :branch "b4" :worktree "/tmp/wt/T4"
                      :grants #{:commit :push}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "4444" :commit-shas ["4444"]}}
                      :publication {:stage :pushed :pushed-sha "4444"}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w4" :session "s4" :kind :worker :started 721000 :ended 871000
                                 :outcome :done :sha "4444" :verification "clean HEAD"}]}
                "T5" {:id "T5" :mode :own-branch :checkout "app" :branch "b5" :worktree "/tmp/wt/T5"
                      :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "5555" :commit-shas ["5555"]}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w5" :session "s5" :kind :worker :started 721000 :ended 766000
                                 :outcome :done :sha "5555" :verification "clean HEAD"}]}
                "T6" {:id "T6" :mode :own-branch :checkout "app" :branch "b6" :worktree "/tmp/wt/T6"
                      :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :ready {:sha "6666" :commit-shas ["6666"]}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w6" :session "s6" :kind :worker :started 721000 :ended 751000
                                 :outcome :done :sha "6666" :verification "clean HEAD"}]}}}
          data (bstore/report-data run)
          text (bstore/format-report data)
          timing (get-in data [:summary :timing])
          commits (get-in data [:summary :commits])
          slowest (get-in data [:summary :slowest-workers])]
      ;; Elapsed covers full wall clock including the 10m pause gap (871s).
      (is (= 871000 (:elapsed-ms timing)))
      ;; Active merges overlapping intervals across both waves: 120s + 150s = 270s.
      (is (= 270000 (:active-ms timing)))
      ;; Cumulative worker time sums all 6 parallel workers: 120+90+60+150+45+30 = 495s.
      (is (= 495000 (:worker-ms timing)))
      (is (= 495000 (:attempt-total-ms timing)))
      (is (true? (:complete? timing)))
      (is (false? (:partial? timing)))
      ;; Slowest workers capped at top 5, descending by duration.
      (is (= ["T4" "T1" "T2" "T3" "T5"] (mapv :item slowest)))
      (is (= [150000 120000 90000 60000 45000] (mapv :duration-ms slowest)))
      ;; Commits exact across all 6 branches.
      (is (true? (:exact? commits)))
      (is (= 7 (:commit-count commits)))
      (is (= 6 (:changed-items commits)))
      (is (= 0 (:unchanged-items commits)))
      ;; Text includes summary lines and omits private summary prose.
      (is (str/includes? text "Timing: elapsed=14m31s  active=4m30s  worker=8m15s"))
      (is (str/includes? text "Slowest workers: T4 2m30s, T1 2m00s"))
      (is (str/includes? (bstore/format-report data true)
                         "Slowest workers: T4 2m30s (verified, session=s4), T1 2m00s (verified, session=s1)"))
      (is (str/includes? text "Commits: 7 verified (6/6 changed, 0 unchanged, 6 distinct HEADs)"))
      (is (not (str/includes? text "secret"))))))

(deftest report-distinguishes-worker-retries-from-publication-and-completion-recovery
  (testing "worker retries, preflight failures, MR/push publication recovery and :completing recovery"
    (let [make-run
          (fn [with-kinds?]
            {:id "00000000-0000-0000-0000-000000000002"
             :workspace "/tmp/ws"
             :agent "codex"
             :strategy :own-branch
             :parallel 1
             :status :done
             :started 1000
             :updated 300000
             :order ["T1"]
             :shared-branches {}
             :items
             {"T1" {:id "T1" :mode :own-branch :checkout "app" :branch "feat/t1"
                    :grants #{:commit :push :open-mr}
                    :execution {:stage :verified :base-sha "aaaa" :before-sha "aaaa"
                                :ready {:sha "bbbb" :commit-shas ["bbbb" "abcd"] :summary "private"}}
                    :publication {:stage :verified :pushed-sha "bbbb" :mr {:ref "org/app/pull/7"}}
                    :completion {:stage :done :target-state :done}
                    :history
                    (mapv #(if with-kinds? % (dissoc % :kind))
                          [{:by "w1" :session "s1" :kind :worker :started 1000 :ended 31000
                            :outcome :failed :failure "BLOCKED: tests failed"}
                           {:by "w1" :kind :check :started 40000 :ended 40000
                            :outcome :failed :failure "working tree has changes, inspect before continuing"}
                           {:by "w1" :session "s2" :agent "claude" :kind :worker :started 50000 :ended 140000
                            :outcome :failed :sha "bbbb" :verification "clean HEAD; worker: tests passed"
                            :failure "MR creation failed"}
                           {:by "w1" :kind :publication :started 200000 :ended 210000
                            :outcome :failed :sha "bbbb" :verification "reused verified result"
                            :failure "completion failed"}
                           {:by "w1" :kind :completion :started 250000 :ended 255000
                            :outcome :done :sha "bbbb" :verification "resumed completion"}])}}})]
      ;; Verify both explicit :kind (new checkpoints) and inferred classification (older checkpoints).
      (doseq [with-kinds? [true false]]
        (let [data (bstore/report-data (make-run with-kinds?))
              text (bstore/format-report data)
              retries (get-in data [:summary :retries])
              timing (get-in data [:summary :timing])
              commits (get-in data [:summary :commits])
              slowest (get-in data [:summary :slowest-workers])
              item-sum (first (:item-summaries data))]
          (is (nil? (get-in data [:attempts 2 :publication-error])) "legacy failure has no inferred cause")
          (is (= :passed (:tests item-sum)))
          (is (= "claude" (:executor item-sum)))
          (is (= [:failed nil :verified nil nil] (mapv :worker-outcome (:attempts data))))
          (is (= ["codex" nil "claude" nil nil] (mapv :agent (:attempts data))))
          (is (= {:worker-success 1 :push-verified 1 :mr-verified 1 :ticket-note-verified 0 :completed 1}
                 (get-in data [:summary :outcomes])))
          (is (nil? (:failure item-sum)))
          (is (not (str/includes? text "BLOCKED: tests failed")))
          (is (= [:worker :check :worker :publication :completion]
                 (mapv :kind (:attempts data)))
              (str "with-kinds?=" with-kinds?))
          (is (true? (:complete? retries)))
          (is (= 2 (:worker-attempts retries)))
          (is (= 1 (:worker-retries retries)))
          (is (= 1 (:publication-recoveries retries)))
          (is (= 1 (:completion-recoveries retries)))
          (is (= 2 (:recovery-attempts retries)))
          (is (= 1 (:preflight-failures retries)))
          ;; Item elapsed: 1000..255000 = 254s; active: 30s + 0s + 90s + 10s + 5s = 135s.
          (is (= 254000 (get-in item-sum [:timing :elapsed-ms])))
          (is (= 135000 (get-in item-sum [:timing :active-ms])))
          (is (= 120000 (:worker-ms timing)))
          (is (= 15000 (:recovery-ms timing)))
          ;; Slowest workers include ONLY the two worker launches (90s and 30s), never recoveries or checks.
          (is (= [90000 30000] (mapv :duration-ms slowest)))
          (is (= ["s2" "s1"] (mapv :session slowest)))
          (is (= [2 0] (mapv :attempt slowest)))
          (is (str/includes? (bstore/format-report data true) "verified, attempt=2, session=s2"))
          ;; Repeated SHA "bbbb" across worker + publication + completion is counted ONCE (2 commits).
          (is (true? (:exact? commits)))
          (is (= 2 (:commit-count commits)))
          (is (= ["bbbb"] (:changed-shas commits)))
          (is (str/includes? text "Retries: worker=1  recovery=2 (publication=1, completion=1)  preflight-failures=1"))
          (is (str/includes? text "recovery=15s")))))))

(deftest report-paused-resumed-partial-and-interrupted-runs
  (testing "paused run reports partial timing and verified-so-far commits without claiming exact run total"
    (let [run {:id "00000000-0000-0000-0000-000000000003"
               :workspace "/tmp/ws"
               :agent "codex"
               :strategy :shared-branch
               :parallel 1
               :status :paused
               :started 1000
               :updated 62000
               :order ["T1" "T2"]
               :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1" "T2"]
                                           :initial-head "0000" :head "1111"}}
               :items
               {"T1" {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                      :execution {:stage :verified :base-sha "0000" :before-sha "0000"
                                  :ready {:sha "1111" :commit-shas ["1111" "abcd"]}}
                      :publication {:stage :pending}
                      :completion {:stage :done :target-state :done}
                      :history [{:by "w1" :session "s1" :kind :worker :started 2000 :ended 62000
                                 :outcome :done :sha "1111" :verification "clean HEAD"}]}
                "T2" {:id "T2" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                      :execution {:stage :pending}
                      :publication {:stage :pending}
                      :completion {:stage :pending}
                      :history []}}}
          data (bstore/report-data run)
          text (bstore/format-report data)
          [s1 s2] (:item-summaries data)]
      (is (= 61000 (get-in data [:summary :timing :elapsed-ms])))
      (is (= 60000 (get-in data [:summary :timing :active-ms])))
      (is (true? (get-in data [:summary :timing :partial?])))
      (is (false? (get-in data [:summary :commits :exact?])))
      (is (nil? (get-in data [:summary :commits :commit-count])))
      (is (= 2 (get-in data [:summary :commits :verified-commits])))
      (is (= 2 (get-in s1 [:commits :commit-count])))
      (is (nil? (get-in s2 [:commits :commit-count])))
      (is (= :pending (:outcome s2)))
      (is (= {:worker :pending :push :not-applicable :mr :not-applicable
              :ticket-note :not-applicable :completion :pending} (:outcomes s2)))
      (is (nil? (get-in s2 [:timing :elapsed-ms])))
      (is (str/includes? text "(partial)"))
      (is (str/includes? text "Commits: 2 verified so far (1/2 repo items verified, 1 changed, 0 unchanged; partial)"))))

  (testing "interrupted run and resumed-after-interrupt handle missing :ended honestly"
    (let [interrupted-run
          {:id "00000000-0000-0000-0000-000000000004"
           :workspace "/tmp/ws"
           :agent "codex"
           :strategy :shared-branch
           :parallel 1
           :status :running
           :pid 999999999
           :started 1000
           :updated 5000
           :order ["T1"]
           :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1"] :head "0000"}}
           :items
           {"T1" {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                  :execution {:stage :worker-started :by "w1" :base-sha "0000" :before-sha "0000"}
                  :publication {:stage :pending}
                  :completion {:stage :pending}
                  :history [{:by "w1" :kind :worker :started 2000 :outcome :running}]}}}
          interrupted-data (tu/with-isolated-config
                             (fs/create-dirs (bstore/folder))
                             (fs/create-file (bstore/path (:id interrupted-run) ".lock"))
                             (bstore/report-data interrupted-run))
          interrupted-text (bstore/format-report interrupted-data)]
      (is (= :interrupted (:status interrupted-data)))
      (is (= :interrupted (get-in interrupted-data [:item-summaries 0 :outcomes :worker])))
      (is (= 1 (get-in interrupted-data [:summary :timing :incomplete-attempts])))
      (is (nil? (get-in interrupted-data [:summary :timing :active-ms])))
      (is (empty? (get-in interrupted-data [:summary :slowest-workers])))
      (is (nil? (get-in interrupted-data [:summary :commits :commit-count])))
      (is (str/includes? interrupted-text "1 incomplete attempt"))
      (is (str/includes? interrupted-text "Slowest workers: -")))

    (let [resumed-run
          {:id "00000000-0000-0000-0000-000000000005"
           :workspace "/tmp/ws"
           :agent "codex"
           :strategy :shared-branch
           :parallel 1
           :status :done
           :started 1000
           :updated 100000
           :order ["T1"]
           :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1"]
                                       :initial-head "0000" :head "1111"}}
           :items
           {"T1" {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                  :execution {:stage :verified :base-sha "0000" :before-sha "0000"
                              :ready {:sha "1111" :commit-shas ["1111"]}}
                  :publication {:stage :pending}
                  :completion {:stage :done :target-state :done}
                  :history [{:by "w1" :kind :worker :started 2000 :outcome :interrupted}
                            {:by "w1" :session "s2" :kind :worker :started 70000 :ended 100000
                             :outcome :done :sha "1111" :verification "clean HEAD"}]}}}
          data (bstore/report-data resumed-run)
          item-sum (first (:item-summaries data))]
      ;; Item elapsed covers from interrupted attempt start (2000) to resumed end (100000) = 98s.
      (is (= 98000 (get-in item-sum [:timing :elapsed-ms])))
      ;; Active time includes only closed attempt (30s) and marks partial because attempt 0 had no :ended.
      (is (= 30000 (get-in item-sum [:timing :active-ms])))
      (is (= 1 (get-in item-sum [:timing :incomplete-attempts])))
      (is (true? (get-in data [:summary :timing :partial?])))
      (is (= 1 (get-in data [:summary :retries :worker-retries])))
      (is (= 1 (get-in data [:summary :commits :commit-count]))))))

(deftest report-legacy-incomplete-checkpoints-and-repeated-shas
  (testing "legacy failure strings are preserved without guessing provider facts"
    (let [reason "worker process failed: antigravity run failed with exit 3: status ERROR"
          run (policy/normalize-run {:id "00000000-0000-0000-0000-000000000009"
                                     :agent "antigravity" :items ["T1"] :status :failed :failure reason
                                     :history {"T1" [{:outcome :failed :failure reason}]}})
          data (bstore/report-data run)
          attempt (first (:attempts data))]
      (is (= reason (:failure attempt) (:failure (bstore/run-summary run))))
      (is (nil? (:provider-error attempt)))
      (is (str/includes? (bstore/format-report data true) reason))))

  (testing "v1 legacy checkpoint without timestamps or history never invents timing, retries or commit counts"
    (let [v1-no-ts (policy/normalize-run
                    {:workspace "/tmp/ws" :id "00000000-0000-0000-0000-000000000010"
                     :agent "codex" :items ["T1" "T2"] :index 1 :status :failed :by "alice" :push true
                     :ready {:summary "private"}})
          data (bstore/report-data v1-no-ts)
          text (bstore/format-report data)]
      (is (= {:worker :unknown :push :unknown :mr :not-applicable :ticket-note :not-applicable
              :completion :done} (get-in data [:item-summaries 0 :outcomes])))
      (is (every? nil? (map :executor (:item-summaries data))))
      (is (nil? (get-in data [:summary :timing :elapsed-ms])))
      (is (nil? (get-in data [:summary :timing :active-ms])))
      (is (true? (get-in data [:summary :timing :partial?])))
      (is (false? (get-in data [:summary :retries :complete?])))
      (is (nil? (get-in data [:summary :retries :worker-retries])))
      (is (false? (get-in data [:summary :commits :exact?])))
      (is (nil? (get-in data [:summary :commits :commit-count])))
      (is (nil? (get-in data [:summary :commits :verified-commits])))
      (is (empty? (get-in data [:summary :slowest-workers])))
      (is (str/includes? text "Timing: elapsed=-  active=-  worker=-"))
      (is (str/includes? text "Retries: unknown (incomplete checkpoint)"))
      (is (str/includes? text "Commits: unknown exact count"))
      (is (not (str/includes? text "private")))))

  (testing "v1 legacy checkpoint with :created but no :updated does not report 0s elapsed"
    (let [v1-created (policy/normalize-run
                      {:workspace "/tmp/ws" :id "00000000-0000-0000-0000-000000000011"
                       :agent "codex" :items ["T1"] :index 1 :status :done :created 1700000000000})
          data (bstore/report-data v1-created)]
      (is (nil? (:updated data)))
      (is (nil? (get-in data [:summary :timing :elapsed-ms])))))

  (testing "older v2 checkpoint without :commit-shas does not claim an exact commit count and deduplicates repeated SHAs"
    (let [older-v2 {:id "00000000-0000-0000-0000-000000000012"
                    :workspace "/tmp/ws"
                    :agent "codex"
                    :strategy :shared-branch
                    :parallel 1
                    :status :done
                    :started 1000
                    :updated 50000
                    :order ["T1" "T2" "T3"]
                    :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1" "T2" "T3"] :head "bbb"}}
                    :items
                    {"T1" {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                           :execution {:stage :verified :before-sha "aaa" :ready {:sha "bbb"}}
                           :publication {:stage :pending}
                           :completion {:stage :done :target-state :done}
                           :history [{:by "w1" :started 1000 :ended 20000 :outcome :done :sha "bbb" :verification "clean HEAD"}]}
                     "T2" {:id "T2" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                           :execution {:stage :verified :before-sha "bbb" :ready {:sha "bbb"}}
                           :publication {:stage :pending}
                           :completion {:stage :done :target-state :done}
                           :history [{:by "w2" :started 21000 :ended 35000 :outcome :done :sha "bbb" :verification "clean HEAD"}]}
                     "T3" {:id "T3" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                           :execution {:stage :verified :ready {:sha "bbb"}}
                           :publication {:stage :pending}
                           :completion {:stage :done :target-state :done}
                           :history [{:by "w3" :started 36000 :ended 50000 :outcome :done :sha "bbb" :verification "clean HEAD"}]}}}
          data (bstore/report-data older-v2)
          text (bstore/format-report data true)
          [s1 s2 s3] (:item-summaries data)
          commits (get-in data [:summary :commits])]
      ;; T1 changed HEAD (aaa -> bbb), exact count unknown (could be 1 or more).
      (is (true? (get-in s1 [:commits :head-changed])))
      (is (nil? (get-in s1 [:commits :commit-count])))
      (is (false? (get-in s1 [:commits :exact?])))
      ;; T2 and T3 repeated "bbb" -> unchanged HEAD (0 new commits), never counted as new commits!
      (is (false? (get-in s2 [:commits :head-changed])))
      (is (= 0 (get-in s2 [:commits :commit-count])))
      (is (false? (get-in s3 [:commits :head-changed])))
      (is (= 0 (get-in s3 [:commits :commit-count])))
      ;; Aggregate never claims exact commit count, and lists "bbb" once.
      (is (false? (:exact? commits)))
      (is (nil? (:commit-count commits)))
      (is (nil? (:verified-commits commits)))
      (is (= 1 (:changed-items commits)))
      (is (= 2 (:unchanged-items commits)))
      (is (= ["bbb"] (:verified-shas commits)))
      (is (= ["bbb"] (:changed-shas commits)))
      (is (str/includes? text "Commits: unknown exact count (3/3 repo items verified, 1 changed HEAD, 2 unchanged HEAD, 1 distinct HEAD; incomplete checkpoint)"))
      (is (str/includes? text "T1  shared-branch  done"))
      (is (str/includes? text "  1+  bbb  -")))))

(deftest failed-push-read-back
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (bare-origin!)
            pushed? (atom false)
            push bgit/push-branch!
            remote bgit/remote]
        (with-redefs [worker/run (fn [_ _] (ready))
                      bgit/push-branch! (fn [& args] (apply push args) (reset! pushed? true))
                      bgit/remote (fn [target]
                                    (if @pushed?
                                      (throw (ex-info "private Git output" {}))
                                      (remote target)))]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature"
                                   "--items" "T1" "--grant" "commit,push")))))
        (let [run (latest root)]
          (is (= {:operation "verify-push" :category "unknown" :outcome "unknown" :next-action "check-remote"}
                 (get-in run [:items :T1 :publication-error])))
          (is (not (str/includes? (slurp (str (bstore/path (:id run) ".edn"))) "private Git output")))
          (with-redefs [bgit/push-branch! (fn [& _] (is false "already pushed"))
                        worker/run (fn [& _] (is false "already verified"))]
            (is (zero? (:exit (command root "resume" (:id run)))))))))))

(deftest report-end-to-end-unchanged-head-push-recovery-branch-per-item-and-no-repo
  (when (fs/which "git")
    (testing "shared-branch end-to-end: unchanged HEAD, multi-commit item, repeated SHA, and push recovery"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (add! root "third" "--resources" "repo")
              _ (failing-origin!)
              step (atom 0)]
          (with-redefs [worker/run (fn [{:keys [item on-session]} _]
                                     (when on-session (on-session (str "sess-" item "-" (swap! step inc))))
                                     (case item
                                       ;; T1: unchanged HEAD (0 new commits)
                                       "T1" (str "READY " (git "rev-parse" "HEAD")
                                                 " [tests=baseline-failures] [metrics tests=3] suite/a")
                                       ;; T2: 2 new commits after the push recovery
                                       "T2" (do
                                              (git "commit" "--allow-empty" "-qm" "T2 first commit")
                                              (git "commit" "--allow-empty" "-qm" "T2 second commit")
                                              (ready))
                                       ;; T3: unchanged HEAD repeating T2's SHA (0 new commits)
                                       "T3" (ready)))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1-T3" "--grant" "commit,push")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "git push failed")))
            (let [id (:id (latest root))
                  partial-rep (report root id)]
              (is (= {:operation "push" :category "unknown" :outcome "unknown" :next-action "check-remote"}
                     (get-in partial-rep [:attempts 0 :publication-error])))
              (is (str/includes? (:out (command root "report" id "--full")) "T1 attempt=0  "))
              (is (= "uncertain" (get-in partial-rep [:item-summaries 0 :outcomes :push])))
              (is (= {:tests 3} (get-in partial-rep [:item-summaries 0 :test-metrics])))
              ;; T1 verified with 0 commits, push failed before T1 finished (or on T1).
              (is (false? (get-in partial-rep [:summary :commits :exact?])))
              (is (nil? (get-in partial-rep [:summary :commits :commit-count]))))
            (git "config" "--unset" "remote.origin.receivepack")
            (let [id (:id (latest root))
                  r (command root "resume" id)]
              (is (zero? (:exit r)) r)
              (let [rep (report root id)
                    text (:out (command root "report" id "-q"))
                    by-item (into {} (map (juxt :item identity)) (:item-summaries rep))]
                (is (= "done" (:status rep)))
                (is (= {:worker-success 3 :push-verified 3 :mr-verified 0 :ticket-note-verified 0 :completed 3}
                       (get-in rep [:summary :outcomes])))
                ;; T1: 0 commits (unchanged HEAD), 0 worker retries, 1 publication recovery (push failed -> resumed).
                (is (= ["suite/a"] (get-in by-item ["T1" :baseline-tests])))
                (is (str/includes? text "T1  Tests baseline-failures (3 tests)"))
                (is (= 0 (get-in by-item ["T1" :commits :commit-count])))
                (is (false? (get-in by-item ["T1" :commits :head-changed])))
                (is (= 0 (get-in by-item ["T1" :retries :worker-retries])))
                (is (= 1 (get-in by-item ["T1" :retries :publication-recoveries])))
                ;; T2: 2 commits, 0 worker retries, 0 recoveries.
                (is (= 2 (get-in by-item ["T2" :commits :commit-count])))
                (is (true? (get-in by-item ["T2" :commits :head-changed])))
                ;; T3: 0 commits (repeated T2's SHA, unchanged HEAD).
                (is (= 0 (get-in by-item ["T3" :commits :commit-count])))
                (is (false? (get-in by-item ["T3" :commits :head-changed])))
                (is (= (get-in by-item ["T2" :commits :sha])
                       (get-in by-item ["T3" :commits :sha])))
                ;; Aggregate: exact 2 verified commits, 0 worker retries, 1 publication recovery.
                (is (true? (get-in rep [:summary :commits :exact?])))
                (is (= 2 (get-in rep [:summary :commits :commit-count])))
                (is (= 1 (get-in rep [:summary :commits :changed-items])))
                (is (= 2 (get-in rep [:summary :commits :unchanged-items])))
                (is (= 1 (count (get-in rep [:summary :commits :changed-shas]))))
                (is (= 0 (get-in rep [:summary :retries :worker-retries])))
                (is (= 1 (get-in rep [:summary :retries :publication-recoveries])))
                (is (= 0 (get-in rep [:summary :retries :completion-recoveries])))
                (is (= 3 (count (get-in rep [:summary :slowest-workers]))))
                (is (str/includes? text "Commits: 2 verified (1/3 changed, 2 unchanged, 1 distinct HEAD)"))
                (is (str/includes? text "Retries: worker=0  recovery=1 (publication=1, completion=0)"))))))))

    (testing "branch-per-item with --parallel 2 and --worktrees reports exact multi-commit counts"
      (tu/with-isolated-config
        (let [base-tmp (tu/temp-dir)
              repos-dir (fs/path base-tmp "repos")
              _ (fs/create-dirs repos-dir)
              _ (init-bare-and-clone! (fs/path base-tmp "remote.git") (fs/path repos-dir "app"))
              wt-base (fs/create-temp-dir {:prefix "td-rep-wt-"})
              root (tu/make-ws {:config {:resources {:git-repos-under [(str repos-dir)]}}})]
          (try
            (add! root "first" "--checkout" "app")
            (add! root "second" "--checkout" "app")
            (with-redefs [worker/run (fn [{:keys [item repo on-session]} _]
                                       (when on-session (on-session (str "wt-" item)))
                                       (git-in repo "commit" "--allow-empty" "-qm" (str item " commit 1"))
                                       (when (= "T2" item)
                                         (git-in repo "commit" "--allow-empty" "-qm" "T2 commit 2")
                                         (git-in repo "commit" "--allow-empty" "-qm" "T2 commit 3"))
                                       (ready-in repo))]
              (let [r (command root "run" "codex" "--branch-per-item" "--worktrees"
                               "--worktree-dir" (str wt-base) "--parallel" "2"
                               "--items" "T1,T2" "--grant" "commit")
                    run (newest root)
                    rep (report root (:id run))
                    text (:out (command root "report" (:id run) "-q"))
                    by-item (into {} (map (juxt :item identity)) (:item-summaries rep))]
                (is (zero? (:exit r)) r)
                (is (= 2 (:parallel rep)))
                (is (= 1 (get-in by-item ["T1" :commits :commit-count])))
                (is (= 3 (get-in by-item ["T2" :commits :commit-count])))
                (is (true? (get-in rep [:summary :commits :exact?])))
                (is (= 4 (get-in rep [:summary :commits :commit-count])))
                (is (= 2 (count (get-in rep [:summary :commits :changed-shas]))))
                (is (str/includes? text "own-branch  parallel=2  2/2"))
                (is (str/includes? text "Commits: 4 verified (2/2 changed, 0 unchanged, 2 distinct HEADs)"))))
            (finally
              (fs/delete-tree wt-base))))))

    (testing "--no-repo run reports timing, retries and slowest workers with n/a commits"
      (tu/with-isolated-config
        (let [root (tu/make-ws {})]
          (add! root "first")
          (add! root "second")
          (let [calls (atom 0)]
            (with-redefs [worker/run (fn [{:keys [item on-session]} _]
                                       (let [n (swap! calls inc)]
                                         (when on-session (on-session (str "nr-" n)))
                                         (if (and (= "T1" item) (= 1 n))
                                           "BLOCKED needs a decision"
                                           "READY [tests=passed] finished")))]
              (let [r1 (command root "run" "codex" "--no-repo" "--items" "T1,T2" "--grant" "none")
                    run-id (:id (latest root))]
                (is (= 1 (:exit r1)) r1)
                (let [r2 (command root "resume" run-id)]
                  (is (zero? (:exit r2)) r2))
                (let [rep (report root run-id)
                      text (:out (command root "report" run-id "-q"))]
                  (is (= "done" (:status rep)))
                  (is (false? (get-in rep [:summary :commits :applicable?])))
                  (is (= 0 (get-in rep [:summary :commits :repo-items])))
                  (is (= 2 (get-in rep [:summary :commits :no-repo-items])))
                  (is (= 2 (get-in rep [:summary :outcomes :worker-success])))
                  (is (= {:worker "verified" :push "not-applicable" :mr "not-applicable"
                          :ticket-note "not-applicable" :completion "done"}
                         (get-in rep [:item-summaries 0 :outcomes])))
                  (is (nil? (get-in rep [:summary :commits :commit-count])))
                  (is (= 1 (get-in rep [:summary :retries :worker-retries])))
                  (is (= 0 (get-in rep [:summary :retries :recovery-attempts])))
                  (is (= 3 (count (get-in rep [:summary :slowest-workers]))))
                  (is (str/includes? text "Commits: n/a (no-repo)"))
                  (is (str/includes? text "Retries: worker=1  recovery=0 (publication=0, completion=0)"))))))))

      (testing "CLI report --json works offline on a written synthetic checkpoint"
        (tu/with-isolated-config
          (let [root (tu/make-ws {})
                id (write-checkpoint!
                    {:workspace root
                     :agent "codex"
                     :strategy :no-repo
                     :parallel 1
                     :status :done
                     :started 1000
                     :updated 6000
                     :order ["T1"]
                     :shared-branches {}
                     :items {"T1" {:id "T1" :mode :no-repo :grants #{}
                                   :execution {:stage :verified :ready {:sha nil :summary "hidden"}}
                                   :publication {:stage :pending}
                                   :completion {:stage :done :target-state :done}
                                   :history [{:by "w1" :session "s1" :kind :worker :started 1000 :ended 6000
                                              :outcome :done :verification "verified"}]}}})
                r (command root "report" id "--json" "-q")
                parsed (json/parse-string (:out r) true)]
            (is (zero? (:exit r)) r)
            (is (= 5000 (get-in parsed [:summary :timing :elapsed-ms])))
            (is (= 5000 (get-in parsed [:summary :timing :active-ms])))
            (is (not (str/includes? (:out r) "hidden"))))))

      (testing "all-unchanged-HEAD completed run and mixed repo + no-repo run"
        (let [unchanged-run {:id "00000000-0000-0000-0000-000000000020"
                             :workspace "/tmp/ws"
                             :agent "codex"
                             :strategy :shared-branch
                             :parallel 1
                             :status :done
                             :started 1000
                             :updated 5000
                             :order ["T1" "T2"]
                             :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1" "T2"]
                                                         :initial-head "aaaa" :head "aaaa"}}
                             :items
                             {"T1" {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                                    :execution {:stage :verified :base-sha "aaaa" :before-sha "aaaa"
                                                :ready {:sha "aaaa" :commit-shas []}}
                                    :publication {:stage :pending}
                                    :completion {:stage :done :target-state :done}
                                    :history [{:by "w1" :kind :worker :started 1000 :ended 3000
                                               :outcome :done :sha "aaaa" :verification "clean HEAD"}]}
                              "T2" {:id "T2" :mode :shared-branch :repo "/tmp/r" :branch "feature" :grants #{:commit}
                                    :execution {:stage :verified :base-sha "aaaa" :before-sha "aaaa"
                                                :ready {:sha "aaaa" :commit-shas []}}
                                    :publication {:stage :pending}
                                    :completion {:stage :done :target-state :done}
                                    :history [{:by "w2" :kind :worker :started 3000 :ended 5000
                                               :outcome :done :sha "aaaa" :verification "clean HEAD"}]}}}
              udata (bstore/report-data unchanged-run)
              utext (bstore/format-report udata)]
          (is (true? (get-in udata [:summary :commits :exact?])))
          (is (= 0 (get-in udata [:summary :commits :commit-count])))
          (is (= 0 (get-in udata [:summary :commits :changed-items])))
          (is (= 2 (get-in udata [:summary :commits :unchanged-items])))
          (is (empty? (get-in udata [:summary :commits :changed-shas])))
          (is (str/includes? utext "Commits: 0 verified (2/2 unchanged HEAD)")))

        (let [mixed-run {:id "00000000-0000-0000-0000-000000000021"
                         :workspace "/tmp/ws"
                         :agent "codex"
                         :strategy :own-branch
                         :parallel 2
                         :status :done
                         :started 1000
                         :updated 9000
                         :order ["T1" "T2"]
                         :shared-branches {}
                         :items
                         {"T1" {:id "T1" :mode :own-branch :checkout "app" :branch "b1" :grants #{:commit}
                                :execution {:stage :verified :base-sha "0000" :ready {:sha "1111" :commit-shas ["1111" "abcd"]}}
                                :publication {:stage :pending}
                                :completion {:stage :done :target-state :done}
                                :history [{:by "w1" :kind :worker :started 1000 :ended 9000
                                           :outcome :done :sha "1111" :verification "clean HEAD"}]}
                          "T2" {:id "T2" :mode :no-repo :grants #{}
                                :execution {:stage :verified :ready {:sha nil}}
                                :publication {:stage :pending}
                                :completion {:stage :done :target-state :done}
                                :history [{:by "w2" :kind :worker :started 1000 :ended 4000
                                           :outcome :done :verification "verified"}]}}}
              mdata (bstore/report-data mixed-run)
              [s1 s2] (:item-summaries mdata)]
          (is (true? (get-in mdata [:summary :commits :applicable?])))
          (is (= 1 (get-in mdata [:summary :commits :repo-items])))
          (is (= 1 (get-in mdata [:summary :commits :no-repo-items])))
          (is (true? (get-in mdata [:summary :commits :exact?])))
          (is (= 2 (get-in mdata [:summary :commits :commit-count])))
          (is (true? (get-in s1 [:commits :applicable?])))
          (is (false? (get-in s2 [:commits :applicable?])))
          (is (= 8000 (get-in mdata [:summary :timing :active-ms])))
          (is (= 11000 (get-in mdata [:summary :timing :worker-ms]))))))))

(deftest report-end-to-end-pause-resume-and-completing-recovery
  (when (fs/which "git")
    (testing "paused via agent stop, then resumed to completion"
      (tu/with-isolated-config
        (let [root (setup!)]
          (with-redefs [worker/run (fn [{:keys [id item]} _]
                                     (git "commit" "--allow-empty" "-qm" (str "work " item))
                                     (when (= "T1" item)
                                       (is (zero? (:exit (command root "stop" id)))))
                                     (ready))]
            (is (zero? (:exit (start root "codex" "--grant" "commit"))))
            (let [id (:id (latest root))
                  paused-rep (report root id)
                  paused-text (:out (command root "report" id "-q"))]
              (is (= "paused" (:status paused-rep)))
              (is (true? (get-in paused-rep [:summary :timing :partial?])))
              (is (false? (get-in paused-rep [:summary :commits :exact?])))
              (is (nil? (get-in paused-rep [:summary :commits :commit-count])))
              (is (= 1 (get-in paused-rep [:summary :commits :verified-commits])))
              (is (str/includes? paused-text "verified so far"))
              (is (zero? (:exit (command root "resume" id))))
              (let [done-rep (report root id)]
                (is (= "done" (:status done-rep)))
                (is (true? (get-in done-rep [:summary :timing :complete?])))
                (is (true? (get-in done-rep [:summary :commits :exact?])))
                (is (= 2 (get-in done-rep [:summary :commits :commit-count])))
                (is (= 0 (get-in done-rep [:summary :retries :worker-retries])))
                (is (= 0 (get-in done-rep [:summary :retries :recovery-attempts])))))))))

    (testing ":completing crash recovery records completion-recoveries=1 and worker-retries=0"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (bare-origin!)
              crashed? (atom false)]
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (git "commit" "--allow-empty" "-qm" (str "work " item))
                                     (ready))]
            ;; Inject a simulated crash right after :completing is persisted on T1.
            (let [orig-done cmd/done]
              (with-redefs [cmd/done
                            (fn [& args]
                              (if (compare-and-set! crashed? false true)
                                (throw (ex-info "simulated crash during done" {}))
                                (apply orig-done args)))]
                (is (= 1 (:exit (start root "codex" "--grant" "commit"))))))
            (let [id (:id (latest root))]
              (is (= "completing" (get-in (latest root) [:items :T1 :completion :stage])))
              (is (zero? (:exit (command root "resume" id))))
              (let [rep (report root id)
                    by-item (into {} (map (juxt :item identity)) (:item-summaries rep))]
                (is (= "done" (:status rep)))
                (is (= 0 (get-in by-item ["T1" :retries :worker-retries])))
                (is (= 0 (get-in by-item ["T1" :retries :publication-recoveries])))
                (is (= 1 (get-in by-item ["T1" :retries :completion-recoveries])))
                (is (= 1 (get-in rep [:summary :retries :completion-recoveries])))
                (is (= 0 (get-in rep [:summary :retries :worker-retries])))
                (is (= 2 (get-in rep [:summary :commits :commit-count])))))))))))

(deftest overlapping-branches-and-worker-only-timing
  (let [item (fn [id commits end worker-end]
               {:id id :mode :own-branch
                :execution {:stage :verified :base-sha "base"
                            :ready {:sha (first commits) :commit-shas commits}}
                :completion {:stage :done}
                :history [{:kind :worker :started 0 :ended end :outcome :done
                           :worker-started 100 :worker-ended worker-end}]})
        run {:order ["T1" "T2" "T3"] :status :done :started 0 :updated 30000
             :items {"T1" (item "T1" ["a" "shared"] 30000 1100)
                     "T2" (item "T2" ["b" "shared"] 4000 3100)
                     "T3" (item "T3" ["a" "shared"] 2000 1600)}}
        {:keys [summary item-summaries]} (bstore/report-data run)]
    (is (= 3 (get-in summary [:commits :commit-count])))
    (is (= [2 2 2] (mapv #(get-in % [:commits :commit-count]) item-summaries)))
    (is (= ["T2" "T3" "T1"] (mapv :item (:slowest-workers summary))))
    (is (= 5500 (get-in summary [:timing :worker-ms])))
    (is (= 30000 (get-in summary [:timing :active-ms])))
    (is (nil? (get-in (bstore/report-data (update-in run [:items "T1" :execution :ready] dissoc :commit-shas))
                      [:summary :commits :commit-count])))))

(deftest closed-attempt-with-missing-worker-time
  (doseq [[timestamps expected-ms complete?] [[{:worker-started 10} 90 false]
                                              [{:worker-ended 90} 90 false]
                                              [{} 190 true]]]
    (testing (str "First attempt worker timestamps " timestamps)
      (let [history [(merge {:kind :worker :started 0 :ended 100 :outcome :failed} timestamps)
                     {:kind :worker :started 100 :ended 200 :outcome :done
                      :worker-started 110 :worker-ended 200}]
            run {:order ["T1"] :status :done :started 0 :updated 200
                 :items {"T1" {:id "T1" :mode :no-repo :completion {:stage :done}
                               :history history}}}
            {:keys [summary item-summaries] :as data} (bstore/report-data run)
            row (first (filter #(str/starts-with? % "T1  no-repo  ")
                               (str/split-lines (bstore/format-report data true))))]
        (is (str/ends-with? row (if complete? "  complete" "  partial")))
        (doseq [timing (map :timing [summary (first item-summaries)])]
          (is (= 2 (:closed-attempts timing)))
          (is (= expected-ms (:worker-ms timing)))
          (is (= complete? (:complete? timing)))
          (is (= (not complete?) (:partial? timing))))))))

(deftest executor-switch-and-publication-recovery
  (tu/with-isolated-config
    (let [root (tu/make-ws {})
          owner "antigravity-1"
          item {:id "T1" :mode :own-branch :grants #{:commit :push :open-mr}
                :execution {:stage :verified :by owner :ready {:sha "abc"}}
                :completion {:stage :done}
                :publication {:stage :verified :pushed-sha "abc" :mr {:ref "alice/app/pull/7"}}
                :history [{:kind :worker :agent "antigravity" :by owner :outcome :failed
                           :provider-error {:category :quota-exhausted} :started 0 :ended 10}
                          {:kind :worker :agent "codex" :by owner :outcome :failed
                           :verification "clean HEAD" :started 20 :ended 30
                           :failure "MR creation failed"}
                          {:kind :publication :by owner :outcome :done :started 40 :ended 50}]}
          run {:workspace root :agent "antigravity" :status :done :order ["T1"] :items {"T1" item}}
          id (write-checkpoint! run)
          data (report root id)
          [failed retry] (get-in data [:summary :agents])
          text (:out (command root "report" id "--full"))]
      (is (= "antigravity" (:agent data) (:agent failed)))
      (is (= ["antigravity" "codex" nil] (mapv :executor (:attempts data))))
      (is (every? #(= owner (:by %) (:claim-owner %)) (:attempts data)))
      (is (= {:quota-exhausted 1} (:failures failed)))
      (is (= ["codex" 1 1 1 {:verified 1} {} []]
             ((juxt :agent :items :attempts :retries :outcomes :failures :quota) retry)))
      (is (= 1 (get-in data [:summary :outcomes :completed])))
      (is (= "alice/app/pull/7" (get-in data [:item-summaries 0 :mr])))
      (is (not-any? :mr (:attempts data)))
      (is (= 1 (count (re-seq #"alice/app/pull/7" text))))
      (testing "immediate publication and recovered publication give the same worker totals"
        (let [direct (-> run
                         (update-in [:items "T1" :history] pop)
                         (update-in [:items "T1" :history 1] #(-> % (assoc :outcome :done) (dissoc :failure))))
              result (report root (write-checkpoint! direct))]
          (is (= ["failed" "done"] (mapv :outcome (:attempts result))))
          (is (= [failed retry] (get-in result [:summary :agents])))
          (is (= "codex" (get-in result [:item-summaries 0 :executor])))
          (is (not-any? :mr (:attempts result)))))
      (doseq [label ["saved-agent=antigravity" "antigravity  antigravity-1" "codex  antigravity-1"
                     "quota-exhausted=1" "codex  not checked"]]
        (is (str/includes? text label) text)))))

(deftest executor-overlap-legacy-and-quota-windows
  (let [launch (fn [start end at reset pct]
                 {:kind :worker :agent "codex" :started 0 :ended 100 :worker-started start :worker-ended end
                  :outcome :done :verification "verified"
                  :quota [{:provider "example" :pool "shared" :status "fresh" :observed-at at
                           :windows [{:window "5h" :resets-at reset :remaining-percent pct}]}]})
        run {:order ["T1" "T2" "T3"] :status :done :agent "codex"
             :items {"T1" {:id "T1" :history [(launch 10 30 "2026-01-01T01:00:00Z" "2026-01-01T05:00:00Z" 70)
                                              (launch 50 60 "2026-01-01T06:00:00Z" "2026-01-01T10:00:00Z" 99)]}
                     "T2" {:id "T2" :history [(launch 20 40 "2026-01-01T02:00:00Z" "2026-01-01T05:00:00Z" 55)]}
                     "T3" {:id "T3" :history [{:session "old" :outcome :failed}]}}}
        [codex legacy] (get-in (bstore/report-data run) [:summary :agents])]
    (is (= [2 3 1 40 50] ((juxt :items :attempts :retries :active-ms :worker-ms) codex)))
    (is (= [-15 nil] (mapv :change-pp (:quota codex))))
    (is (= "fresh" (:quota-status codex)))
    (is (= "not-checked" (:quota-status legacy)))
    (let [failed (assoc-in run [:items "T1" :history 0 :quota] [{:status "unavailable"}])]
      (is (= "mixed" (get-in (bstore/report-data failed) [:summary :agents 0 :quota-status]))))
    (is (every? nil? (map :attributable-usage-pp (:quota codex))))
    (is (= ["unknown" nil true []] ((juxt :agent :active-ms :partial? :quota) legacy)))))
