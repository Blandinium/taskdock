(ns taskdock.worker-test
  "Tests for noninteractive worker CLIs (Codex, Claude, Copilot, OpenCode, Antigravity), event parsing, test markers, and sanitized worker environments."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.policy :as policy]
            [taskdock.batch-test-util :refer [git git-init! setup! command start latest finished-count item-by report ready]]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]
            [taskdock.worker.failure :as failure]))

(defn- lines [& events]
  (str/join "\n" (map json/generate-string events)))

(defn- copilot-message [text]
  {:type "assistant.message" :data {:content text :toolRequests []}})

(def ^:private copilot-success {:type "result" :exitCode 0})

(defn- copilot-output [& events]
  (str "(slurp *in*) (println " (pr-str (apply lines events)) ")"))

(defn- prompt-dir [prompt]
  (when-let [[_ path] (re-find #"private scratch directory (.*) for build logs" prompt)]
    ["--add-dir" path]))

(defn- fake-copilot [script]
  (let [process p/process]
    (fn [opts & args]
      (if (= "git" (first args))
        (apply process opts args)
        (do
          (is (= (concat ["copilot" "-s" "--output-format" "json" "--no-ask-user"
                          "--allow-tool=read" "--allow-tool=write" "--allow-tool=shell"
                          "--deny-tool=shell(git push)" "--trust-folder"]
                         (prompt-dir (:in opts))) args))
          (is (= [config/*cwd* :discard] [(:dir opts) (:err opts)]))
          (process opts "bb" "-e"
                   (str "(binding [*out* *err*] (println \"private error\")) " (script (:in opts)))))))))

(defn- antigravity-response
  ([index text] (antigravity-response index "DONE" text))
  ([index state text]
   {:event "step_update"
    :step_update (cond-> {:step_index index :state state :step_type "agent_response"}
                   (some? text) (assoc :text_delta text))}))

(defn- antigravity-success [& [fields]]
  {:event "result" :result (merge {:status "SUCCESS" :response ""} fields)})

(defn- antigravity-output [& events]
  (str "(slurp *in*) (println " (pr-str (apply lines events)) ")"))

(defn- fake-antigravity
  ([script] (fake-antigravity [] script))
  ([flags script]
   (let [process p/process]
     (fn [opts & args]
       (if (= "git" (first args))
         (apply process opts args)
         (do
           (is (= (concat ["agy" "--input-format" "stream-json" "--output-format" "stream-json"
                           "--mode" "auto" "--disable-slash-commands"] flags (prompt-dir (get-in (json/parse-string (:in opts) true) [:message :content])))
                  args))
           (is (= [config/*cwd* nil] [(:dir opts) (:err opts)]))
           (let [payload (json/parse-string (:in opts) true)]
             (is (= "user" (:event payload)))
             (is (string? (get-in payload [:message :content])))
             (process opts "bb" "-e"
                      (str "(binding [*out* *err*] (println \"private error\")) "
                           (script (get-in payload [:message :content])))))))))))

(defn- step [id text reason]
  (str/join "\n" (map json/generate-string
                      [{:type "step_start" :part {:messageID id}}
                       {:type "text" :part {:messageID id :text text}}
                       {:type "step_finish" :part {:messageID id :reason reason}}])))

(defn- fake-opencode [reply]
  (let [process p/process]
    (fn [opts & args]
      (if (= "git" (first args))
        (apply process opts args)
        (do
          (is (= ["opencode" "run" "--standalone" "--format" "json"] args))
          (is (= config/*cwd* (:dir opts)))
          (let [[out exit] (reply (:in opts))]
            (process (update opts :env #(merge (or % (into {} (System/getenv))) {"EVENTS" out})) "bb" "-e"
                     "(slurp *in*) (println (System/getenv \"EVENTS\"))
                      (when (= \"1\" (first *command-line-args*))
                        (throw (ex-info \"failed\" {:babashka/exit 1})))" (str exit))))))))

(defn- fake-claude
  "Stand in for the claude CLI: check argv, print the events, then exit. The prompt arrives on
  stdin and is echoed as the last result when out is nil."
  [flags out exit]
  (let [process p/process]
    (fn [opts & args]
      (is (= (concat ["claude" "-p" "--output-format" "stream-json" "--verbose"
                      "--permission-mode" "auto" "--permission-prompts" "none"] flags)
             args))
      (is (= [config/*cwd* :discard] [(:dir opts) (:err opts)]))
      (process (update opts :env #(merge (or % (into {} (System/getenv))) {"EVENTS" (or out "")})) "bb" "-e"
               (pr-str '(let [in (slurp *in*)
                              out (System/getenv "EVENTS")]
                          (println (if (seq out)
                                     out
                                     "{\"type\":\"system\",\"subtype\":\"init\",\"permissionMode\":\"auto\"}"))
                          (when-not (seq out)
                            (println (cheshire.core/generate-string
                                      {:type "result" :subtype "success" :is_error false :result in})))
                          (System/exit (parse-long (first *command-line-args*)))))
               (str exit)))))

(defn- result-event [text & [fields]]
  (merge {:type "result" :subtype "success" :is_error false :result text} fields))

(def ^:private claude-init {:type "system" :subtype "init" :permissionMode "auto"})

(deftest provider-failure-events
  (tu/with-isolated-config
    (let [process p/process
          session (str (random-uuid))
          rejected {:type "rate_limit_event" :rate_limit_info {:status "rejected" :resetsAt 1893456000}}
          throttle {:category :throttled :http-status 429}
          quota {:category :quota-exhausted :http-status 429 :reset-at "2030-01-01T00:00:00Z"}]
      (doseq [[agent events expected]
              [["codex" [{:type "thread.started" :thread_id session}
                         {:type "turn.failed" :error {:message "private" :code "usage_limit_reached"
                                                      :status 429 :resets_at 1893456000}}] quota]
               ["codex" [{:type "error" :message "unexpected status 401 Unauthorized: private"}]
                {:category :authentication :http-status 401}]
               ["claude" [claude-init rejected] {:category :throttled :reset-at (:reset-at quota)}]
               ["claude" [claude-init rejected (result-event "READY" {})] {:category :unknown}]
               ["claude" [claude-init rejected {:type "rate_limit_event" :rate_limit_info {:status "allowed"}}]
                {:category :unknown}]
               ["claude" [claude-init rejected
                          (result-event "private" {:is_error true :api_error_status 429})]
                (assoc throttle :reset-at (:reset-at quota))]
               ["claude" [claude-init (result-event "private" {:is_error true :api_error_status 403})]
                {:category :permission :http-status 403}]
               ["claude" [claude-init (result-event "private" {:is_error true :api_error_status 999999})]
                {:category :unknown}]
               ["copilot" [{:type "session.error" :agentId "child" :data {:errorType "authentication"}}
                           {:type "session.error" :data {:errorType "rate_limit" :statusCode 429 :message "private"}}
                           {:type "result" :exitCode 1}] throttle]
               ["copilot" [{:type "session.error" :data {:errorType "hook" :message "HTTP 429 private"}}
                           {:type "result" :exitCode 1}] {:category :unknown}]
               ["opencode" [{:type "error" :error {:type "provider.quota" :resetAt "not a date"
                                                   :data {:responseBody "private" :statusCode 429}}}]
                (dissoc quota :reset-at)]
               ["opencode" [{:type "error" :error {:type "provider.auth" :message "private"}}]
                {:category :authentication}]
               ["antigravity" [{:event "result" :result {:status "ERROR"
                                                         :error {:code 429 :status "RESOURCE_EXHAUSTED"
                                                                 :details [{:reason "QUOTA_EXHAUSTED"
                                                                            :metadata {:quotaResetTime "2030-01-01T01:00:00+01:00"
                                                                                       :account "private"}}]}}}] quota]
               ["antigravity" [(antigravity-response 1 "HTTP 429 quota exceeded")
                               {:event "result" :result {:status "ERROR" :error "private 429"}}]
                {:category :unknown}]]]
        (testing (str agent " " expected)
          (let [saved (atom nil)
                activity (atom [])
                batch {:agent agent :repo config/*cwd* :on-session #(reset! saved %)
                       :on-event #(swap! activity conj %)}
                fake (fn [opts & _]
                       (process opts "bb" "-e"
                                "(slurp *in*) (println (first *command-line-args*)) (System/exit 3)"
                                (apply lines events)))
                error (with-redefs [p/process fake]
                        (try (worker/run batch "private prompt") nil (catch Exception e e)))]
            (is (= expected (::worker/provider-error (ex-data error))))
            (is (= (count events) (count @activity)))
            (is (every? #{:session :message :result :step :error :other} @activity))
            (is (not (str/includes? (str error (ex-data error)) "private")))
            (when (= "thread.started" (:type (first events))) (is (= session @saved)))))))))

(deftest provider-facts-validate-optional-fields
  (doseq [message ["HTTP 429.5" "error code: 401.5"]]
    (is (= {:category :unknown} (failure/facts message))))
  (doseq [reset [nil "2030-02-29T12:00:00Z" "2030-01-01T12:00:00" "2030-01-01T12:00:00Zprivate"
                 -1 60 1.5 {} ["private"]]]
    (is (= {:category :quota-exhausted}
           (failure/facts {:type "provider.quota" :resetAt reset}))))
  (doseq [status [nil -1 99 600 429.5 "429 private" {:status 403}]]
    (is (= {:category :unknown}
           (failure/facts {:statusCode status :body "HTTP 429" :resetAt "2030-01-01T12:00:00Z"}))))
  (is (= {:category :throttled :http-status 429}
         (failure/facts "HTTP 429. Reset at 2030-02-30T12:00:00Z")))
  (doseq [message ["HTTP 429: You have reached your quota. Reset after 2030-01-01 00:00:00 UTC."
                   (str "RESOURCE_EXHAUSTED: "
                        (json/generate-string {:code 429 :reason "QUOTA_EXHAUSTED"
                                               :metadata {:quotaResetTime "2030-01-01T00:00:00Z"}}))]]
    (is (= {:category :quota-exhausted :http-status 429 :reset-at "2030-01-01T00:00:00Z"}
           (failure/facts message)))))

(deftest codex-command
  (tu/with-isolated-config
    (let [process p/process
          thread (str (random-uuid))
          session (atom nil)
          activity (atom [])
          message "Work on this item only.\nNo questions."]
      (with-redefs [p/process
                    (fn [opts & args]
                      (is (= :discard (:err opts)))
                      (is (= ["codex" "exec" "--approve-for-me" "-c" "model_reasoning_effort=\"high\"" "-o"]
                             (take 6 args)))
                      (is (= "-" (last args)))
                      ;; Exercise stdin and the final-message file without starting Codex.
                      (is (= "--json" (nth args 7)))
                      (process opts "bb" "-e" "(spit (first *command-line-args*) (slurp *in*))
                                               (println \"plain text warning {\")
                                               (println (second *command-line-args*))
                                               (println \"[unfinished\")"
                               (nth args 6) (json/generate-string {:type "thread.started" :thread_id thread})))]
        (is (= message (worker/run {:agent "codex" :repo config/*cwd* :reasoning "high"
                                    :on-session #(reset! session %)
                                    :on-event #(swap! activity conj %)} message)))
        (is (= [:session] @activity) "ignore non-JSON diagnostics")
        (is (= thread @session))))))

(deftest opencode-activity-omits-provider-text
  (tu/with-isolated-config
    (let [activity (atom [])
          out (str (lines {:type "tool_use" :part {:output "private command output"}}
                          {:type "private event name"}) "\n" (step "final" "READY done" "stop"))]
      (with-redefs [p/process (fake-opencode (constantly [out 0]))]
        (is (= "READY done" (worker/run {:agent "opencode" :repo config/*cwd*
                                         :on-event #(swap! activity conj %)} "test")))
        (is (= [:tool :other :step :message :step] @activity))))))

(deftest copilot-batch
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            sessions {"T1" (str (random-uuid)) "T2" (str (random-uuid))}
            answer (ready)
            script (fn [prompt]
                     (swap! calls conj (second (re-find #"^Handle only (T\d+) as copilot-" prompt)))
                     (copilot-output
                      {:type "session.start" :data {:sessionId (sessions (peek @calls))}}
                      {:type "assistant.message" :data {:content "I'll check that file first."
                                                        :toolRequests [{:name "view"}]}}
                      {:type "tool.execution_complete" :data {:result {:content "BLOCKED tests failed"}}}
                      {:type "assistant.turn_start"}
                      (copilot-message answer)
                      {:type "assistant.turn_end"}
                      copilot-success))]
        (with-redefs [p/process (fake-copilot script)]
          (let [r (start root "copilot" "--grant" "commit")]
            (is (zero? (:exit r)) r)
            (is (= ["T1" "T2"] @calls))
            (is (= (mapv sessions @calls) (mapv :session (:attempts (report root (:id (latest root)))))))))))))

(deftest copilot-session-on-retry
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            first-id (str (random-uuid))
            retry-id (str (random-uuid))
            failed (str (copilot-output {:type "session.start" :data {:sessionId first-id}})
                        " (System/exit 7)")
            resumed (copilot-output {:type "session.start" :agentId "child" :data {:sessionId (str (random-uuid))}}
                                    {:type "session.start" :data {:sessionId "private invalid ID"}}
                                    (copilot-message (ready))
                                    (assoc copilot-success :sessionId retry-id))]
        (with-redefs [p/process (fake-copilot (constantly failed))]
          (is (= 1 (:exit (command root "run" "copilot" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
        (let [id (:id (latest root))]
          (is (str/includes? (:out (command root "report" id "--full")) first-id))
          (with-redefs [p/process (fake-copilot (constantly resumed))]
            (is (zero? (:exit (command root "resume" id)))))
          (let [attempts (:attempts (report root id))]
            (is (= ["failed" "done"] (mapv :outcome attempts)))
            (is (= [first-id retry-id] (mapv :session attempts)))
            (is (apply = (map :by attempts)))))))))

(deftest copilot-command
  (tu/with-isolated-config
    (let [batch {:agent "copilot" :repo config/*cwd*
                 :on-session (fn [_] (is false "no session ID in these events"))}
          prompt "A private prompt.\nSecond line."
          echo (pr-str '(do (println (cheshire.core/generate-string
                                      {:type "assistant.message" :data {:content (slurp *in*)}}))
                            (println (cheshire.core/generate-string {:type "result" :exitCode 0}))))
          good (copilot-message "READY 123 private")
          success (copilot-output good copilot-success)]
      (with-redefs [p/process (fake-copilot (constantly echo))]
        (is (= prompt (worker/run batch prompt))))
      (let [blocked "BLOCKED tests failed"
            out (copilot-output good (copilot-message blocked) copilot-success)]
        (with-redefs [p/process (fake-copilot (constantly out))]
          (is (= blocked (worker/run batch prompt)))))
      (let [chunk (fn [i text] (update (copilot-message text) :data assoc
                                       :apiCallId "call-1" :chunkIndex i :chunkCount 2))
            error {:type "session.error" :data {:errorType "hook" :message "private"}}
            tool #(assoc-in % [:data :toolRequests] [{:name "view"}])]
        (testing "an error that Copilot recovered from does not fail the run"
          (doseq [out [(copilot-output error good copilot-success)
                       (copilot-output good error copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (= "READY 123 private" (worker/run batch prompt))))))
        (testing "chunks of one response are joined, separate responses are not"
          (doseq [out [(copilot-output (chunk 0 "READY 123 ") (chunk 1 "private") copilot-success)
                       (copilot-output (chunk 0 "READY 123 private") (chunk 1 "") copilot-success)
                       (copilot-output (copilot-message "Working.") (chunk 0 "READY 123 ")
                                       (chunk 1 "private") copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (= "READY 123 private" (worker/run batch prompt))))))
        (testing "a tool call in any chunk means the response is not an answer"
          (doseq [out [(copilot-output (tool (chunk 0 "READY 123 ")) (chunk 1 "private") copilot-success)
                       (copilot-output (chunk 0 "READY 123 ") (tool (chunk 1 "private")) copilot-success)]]
            (with-redefs [p/process (fake-copilot (constantly out))]
              (is (thrown-with-msg? Exception #"missing final answer" (worker/run batch prompt)))))))
      (doseq [[script expected]
              [[(str success " (System/exit 7)") "with exit 7"]
               [(copilot-output good {:type "result" :exitCode 1}) "unsuccessful result"]
               [(copilot-output copilot-success good copilot-success) "unexpected output after result"]
               [(copilot-output good {:type "session.error"} {:type "result" :exitCode 1}) "session error"]
               [(copilot-output good {:type "session.error"}) "session error"]
               [(str (copilot-output {:type "session.error"}) " (System/exit 7)") "with exit 7: session error"]
               [(copilot-output good) "missing final answer"]
               [(copilot-output good (copilot-message " ") copilot-success) "missing final answer"]
               [(copilot-output good {:type "assistant.turn_start"} copilot-success) "missing final answer"]
               [(copilot-output (assoc good :agentId "child") copilot-success) "missing final answer"]
               [(copilot-output (assoc-in good [:data :toolRequests] [{:name "view"}]) copilot-success)
                "missing final answer"]
               [(str success " (println \"private output\")") "invalid JSON"]
               [(str success " (.write System/out 255) (.flush System/out)") "unreadable output"]]]
        (with-redefs [p/process (fake-copilot (constantly script))]
          (let [e (try (worker/run batch prompt) nil (catch Exception e e))]
            (is (str/includes? (ex-message e) expected))
            (is (= (ex-message e) (::worker/failure (ex-data e))))
            (is (not (str/includes? (str e (ex-data e)) "private")))))))))

(deftest antigravity-batch
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            sessions {"T1" (str (random-uuid)) "T2" (str (random-uuid))}
            answer (ready)
            half (subs answer 0 10)
            rest-answer (subs answer 10)
            script (fn [prompt]
                     (swap! calls conj (second (re-find #"^Handle only (T\d+) as antigravity-" prompt)))
                     (let [cid (sessions (peek @calls))]
                       (antigravity-output
                        {:event "init" :conversation_id cid :init {:permission_mode "request-review"}}
                        {:event "step_update" :step_update {:conversation_id cid :step_index 0
                                                            :state "DONE" :step_type "user_input"}}
                        (antigravity-response 1 "I'll check that file first.\n")
                        {:event "step_update"
                         :step_update {:conversation_id cid :step_index 2 :state "DONE" :step_type "tool"
                                       :tool_name "run_command"
                                       :tool_info {:output "BLOCKED tests failed"}}}
                        (antigravity-response 3 "ACTIVE" half)
                        (antigravity-response 3 "DONE" (str rest-answer "\n"))
                        {:event "step_update" :step_update {:conversation_id cid :step_index 4
                                                            :state "DONE" :step_type "checkpoint"}}
                        (antigravity-success {:conversation_id cid
                                              :response (str "I'll check that file first.\n" answer "\n")}))))]
        (with-redefs [p/process (fake-antigravity script)]
          (let [r (start root "antigravity" "--grant" "commit")]
            (is (zero? (:exit r)) r)
            (is (= ["T1" "T2"] @calls))
            (is (= (mapv sessions @calls) (mapv :session (:attempts (report root (:id (latest root)))))))))))))

(deftest antigravity-quota-in-checkpoint-and-reports
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            session (str (random-uuid))
            reset "2030-01-02T03:04:05Z"
            facts {:category "quota-exhausted" :http-status 429 :reset-at reset}
            result {:status "ERROR" :conversation_id session
                    :error (str "HTTP 429: individual quota exhausted. Quota resets at " reset
                                ". Authorization: private. Request body: private.")}
            script (str (antigravity-output {:event "result" :result result}) " (System/exit 3)")
            r (with-redefs [p/process (fake-antigravity (constantly script))]
                (start root "antigravity" "--grant" "commit"))
            run (latest root)
            id (:id run)
            checkpoint (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
            attempt (first (:attempts (report root id)))
            listing (:out (command root "runs"))
            text (:out (command root "report" id "--full"))]
        (is (= 1 (:exit r)))
        (is (= (assoc facts :category :quota-exhausted)
               (get-in checkpoint [:items "T1" :history 0 :provider-error])))
        (is (= facts (:provider-error attempt) (get-in run [:items :T1 :provider-error])))
        (doseq [out [(:err r) (:failure attempt) listing text]]
          (doseq [expected ["exit 3: status ERROR" "quota-exhausted" "HTTP 429" reset session]]
            (is (str/includes? out expected))))
        (is (not (str/includes? (str checkpoint run attempt r listing text) "private")))))))

(def ^:private denial-notice
  (str "Edit required the private approval that headless mode cannot prompt for, so it was auto-denied. "
       "Add an allow-rule under permissions.allow in settings.json (e.g. private)"))

(defn- with-notice [script]
  ;; The diagnostic can arrive after stdout closes.
  (str script " (flush) (.close System/out) (binding [*out* *err*] (println " (pr-str denial-notice) "))"))

(deftest antigravity-confirmation-in-reports
  (when (fs/which "git")
    (doseq [[notice? native?] [[true true] [false true] [false false]]]
      (tu/with-isolated-config
        (let [root (setup!)
              session (when native? (str (random-uuid)))
              commentary (ready)
              script (antigravity-output
                      {:event "init" :conversation_id (or session "private invalid ID")}
                      (antigravity-response 1 commentary)
                      {:event "step_update"
                       :step_update {:step_type "tool" :step_index 2 :state "DONE" :tool_name "private"
                                     :tool_info {:parameters {:path "private"} :output denial-notice}}}
                      (antigravity-success {:response commentary}))
              r (with-redefs [p/process (fake-antigravity (constantly (cond-> script notice? with-notice)))]
                  (start root "antigravity" "--grant" "commit"))
              run (latest root)
              id (:id run)
              checkpoint (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
              attempt (first (:attempts (report root id)))
              category (if notice? :permission :unknown)
              listing (:out (command root "runs"))
              text (:out (command root "report" id "--full"))]
          (is (= 1 (:exit r)))
          (is (zero? (finished-count run)))
          (is (= {:category category} (get-in checkpoint [:items "T1" :history 0 :provider-error])))
          (is (= {:category (name category)} (:provider-error attempt) (get-in run [:items :T1 :provider-error])))
          (doseq [out [(:err r) (:failure attempt) listing text]]
            (is (str/includes? out "transcript"))
            (is (str/includes? out (if session (str "agy --resume " session)
                                       (str "taskdock session " (item-by run "T1")))))
            (when-not session (is (not (str/includes? out "agy --resume"))))
            (is (str/includes? out (if notice? "tool permission denied" "missing final answer")))
            (when-not notice?
              (is (str/includes? out "whether a tool needed confirmation"))
              (is (not (str/includes? out "permission denied")))))
          (is (not (str/includes? (str checkpoint run attempt r listing text) "private"))))))))

(deftest antigravity-denial-and-cancellation
  (tu/with-isolated-config
    (let [batch {:agent "antigravity" :repo config/*cwd*}
          canceled {:event "result" :result {:status "CANCELED"}}
          tool (fn [error] {:event "step_update"
                            :step_update {:step_type "tool" :step_index 2 :state "DONE"
                                          :tool_info {:error error :parameters {:path "private"}}}})
          denied (tool {:type "PERMISSION_DENIED" :message "private"})
          commentary (antigravity-response 1 "READY private")
          answer (antigravity-response 3 "READY verified")]
      (doseq [[script expected category]
              [[(antigravity-output commentary canceled) "status CANCELED" :unknown]
               [(with-notice (antigravity-output commentary canceled)) "status CANCELED" :permission]
               [(antigravity-output (assoc-in canceled [:result :error] "PERMISSION_DENIED: private"))
                "status CANCELED" :permission]
               [(antigravity-output commentary denied (antigravity-success {:response "READY private"}))
                "tool permission denied" :permission]
               [(antigravity-output (tool {:message "tool call denied: confirmation declined: private"}) canceled)
                "status CANCELED" :permission]
               [(antigravity-output (assoc-in canceled [:result :error] "headless soft-deny tool confirmation"))
                "tool permission denied" :permission]
               [(str "(binding [*out* *err*] (println \"Print mode: soft-denying tool confirmation private at step 1\")) "
                     (antigravity-output canceled))
                "status CANCELED" :permission]
               [(str (antigravity-output denied) " (System/exit 7)") "exit 7" :permission]
               [(antigravity-output (tool {:type "CANCELED" :message "private"}) (antigravity-success))
                "missing final answer" :unknown]
               [(antigravity-output denied {:event "result" :result {:status "ERROR" :error "HTTP 429 private"}})
                "status ERROR" :throttled]]]
        (with-redefs [p/process (fake-antigravity (constantly script))]
          (let [e (try (worker/run batch "test") nil (catch Exception e e))]
            (is (= category (:category (::worker/provider-error (ex-data e)))))
            (is (str/includes? (ex-message e) expected))
            (is (not (str/includes? (str e (ex-data e)) "private"))))))
      (testing "a later final answer can recover from a soft denial"
        (let [script (with-notice (antigravity-output commentary denied answer (antigravity-success)))]
          (with-redefs [p/process (fake-antigravity (constantly script))]
            (is (= "READY verified" (worker/run batch "test")))))))))

(deftest antigravity-session-on-retry
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            first-id (str (random-uuid))
            retry-id (str (random-uuid))
            failed (str (antigravity-output {:event "init" :conversation_id first-id}
                                            {:event "result" :result {:status "ERROR" :error "private"}})
                        " (System/exit 7)")
            resumed (antigravity-output {:event "init" :conversation_id "private invalid ID"}
                                        (antigravity-response 1 (ready))
                                        (antigravity-success {:conversation_id retry-id}))]
        (with-redefs [p/process (fake-antigravity (constantly failed))]
          (let [r (command root "run" "antigravity" "--branch" "feature" "--items" "T1" "--grant" "commit")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) (str "worker session " first-id)))
            (is (not (str/includes? (:err r) "private")))))
        (let [id (:id (latest root))]
          (is (str/includes? (:out (command root "report" id "--full")) first-id))
          (with-redefs [p/process (fake-antigravity (constantly resumed))]
            (is (zero? (:exit (command root "resume" id)))))
          (let [attempts (:attempts (report root id))]
            (is (= ["failed" "done"] (mapv :outcome attempts)))
            (is (= [{:category "unknown"} nil] (mapv :provider-error attempts)))
            (is (nil? (get-in (latest root) [:items :T1 :provider-error])))
            (is (= [first-id retry-id] (mapv :session attempts)))
            (is (apply = (map :by attempts)))))))))

(deftest antigravity-command
  (tu/with-isolated-config
    (let [batch {:agent "antigravity" :repo config/*cwd*
                 :on-session (fn [_] (is false "no session ID in these events"))}
          prompt "A private prompt.\nSecond line."
          echo (pr-str '(let [msg (cheshire.core/parse-string (slurp *in*) true)
                              text (get-in msg [:message :content])]
                          (println (cheshire.core/generate-string
                                    {:event "step_update"
                                     :step_update {:step_index 1 :state "DONE" :step_type "agent_response"
                                                   :text_delta text}}))
                          (println (cheshire.core/generate-string
                                    {:event "result" :result {:status "SUCCESS" :response text}}))))
          good (antigravity-response 1 "READY 123 private")
          success (antigravity-output good (antigravity-success {:response "READY 123 private"}))]
      (with-redefs [p/process (fake-antigravity (constantly echo))]
        (is (= prompt (worker/run batch prompt))))
      (with-redefs [p/process (fake-antigravity ["--effort" "max"] (constantly echo))]
        (is (= prompt (worker/run (assoc batch :reasoning "max") prompt))))
      (testing "chunks of one response are joined, separate responses replace earlier ones"
        (doseq [out [(antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 ")
                                         (antigravity-response 1 "DONE" "private\n")
                                         (antigravity-success))
                     (antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 private")
                                         (antigravity-response 1 "DONE" nil)
                                         {:event "step_update" :step_update {:step_index 2 :state "DONE"
                                                                             :step_type "checkpoint"}}
                                         (antigravity-success))
                     (antigravity-output (antigravity-response 1 "Working.")
                                         (antigravity-response 2 "ACTIVE" "READY 123 ")
                                         (antigravity-response 2 "DONE" "private")
                                         (antigravity-success))]]
          (with-redefs [p/process (fake-antigravity (constantly out))]
            (is (= "READY 123 private" (worker/run batch prompt))))))
      (doseq [[script expected]
              [[(str success " (System/exit 7)") "with exit 7"]
               [(antigravity-output good {:event "result" :result {:status "ERROR" :error "private provider message"}})
                "status ERROR"]
               [(antigravity-output good {:event "result" :result {:status "CANCELED"}}) "status CANCELED"]
               [(antigravity-output good {:event "result" :result {:status "WAITING"}}) "status WAITING"]
               [(antigravity-output good {:event "result" :result {:status "private_status"}}) "unsuccessful result"]
               [(antigravity-output {:event "result" :result {:status "ERROR" :error "private"}}
                                    good (antigravity-success)) "status ERROR"]
               [(antigravity-output good (antigravity-success) good) "unexpected output after result"]
               [(antigravity-output good) "missing final answer"]
               [(antigravity-output (antigravity-response 1 " \n") (antigravity-success)) "missing final answer"]
               [(antigravity-output (antigravity-response 1 "ACTIVE" "READY 123 private") (antigravity-success))
                "missing final answer"]
               [(antigravity-output good (antigravity-response 2 "ACTIVE" "partial") (antigravity-success))
                "missing final answer"]
               [(antigravity-output good
                                    {:event "step_update" :step_update {:step_index 2 :state "DONE" :step_type "tool"}}
                                    (antigravity-success {:response "READY 123 private"}))
                "missing final answer"]
               [(antigravity-output {:event "step_update"
                                     :step_update {:state "DONE" :step_type "agent_response" :text_delta "READY 123"}}
                                    (antigravity-success))
                "missing final answer"]
               [(str success " (println \"private output\")") "invalid JSON"]
               [(str success " (.write System/out 255) (.flush System/out)") "unreadable output"]]]
        (with-redefs [p/process (fake-antigravity (constantly script))]
          (let [e (try (worker/run batch prompt) nil (catch Exception e e))]
            (is (str/includes? (ex-message e) expected) (ex-message e))
            (is (= (ex-message e) (::worker/failure (ex-data e))))
            (is (not (str/includes? (str e (ex-data e)) "private")))))))))

(deftest antigravity-needs-auto-mode
  (tu/with-isolated-config
    (let [expected "antigravity run failed: auto mode is unavailable"
          warning (str "warning: --mode auto is not available: user namespaces are disabled "
                       "(private reason); continuing in the default mode.")
          good (antigravity-response 1 "READY 123 verified")
          success (antigravity-output good (antigravity-success {:response "READY 123 verified"}))
          run-bounded (fn [batch script]
                        (let [started (atom nil)
                              fake (fake-antigravity (constantly script))]
                          (with-redefs [p/process (fn [opts & args]
                                                    (let [proc (apply fake opts args)]
                                                      (reset! started proc)
                                                      proc))]
                            (let [fut (future
                                        (try [:ok (worker/run batch "test")]
                                             (catch Exception e [:err e])))]
                              (try
                                (let [res (deref fut 15000 ::timeout)]
                                  (is (not= ::timeout res) "worker did not finish promptly")
                                  [res @started])
                                (finally
                                  (when (and @started (p/alive? @started))
                                    (p/destroy-tree @started)
                                    (deref fut 5000 nil))))))))]
      (testing "warning on stderr fails even after a valid SUCCESS response and exit 0"
        (doseq [script [(str "(binding [*out* *err*] (println " (pr-str warning) ") (flush)) "
                             success)
                        ;; Stdout finishes first; stderr warning arrives after and must still win.
                        (str success " (flush) (.close System/out) (Thread/sleep 50) "
                             "(binding [*out* *err*] (println " (pr-str warning) ") (flush))")
                        ;; Malformed UTF-8 before the warning must not hide it.
                        (str "(.write System/err (byte-array [(byte -1) (byte -2) (byte 10)])) "
                             "(binding [*out* *err*] (println " (pr-str warning) ") (flush)) "
                             success)]]
          (let [id (str (random-uuid))
                saved (atom nil)
                with-init (str "(println " (pr-str (lines {:event "init" :conversation_id id
                                                           :init {:permission_mode "request-review"}})) ") "
                               "(flush) " script)
                [[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*
                                             :on-session #(reset! saved %)} with-init)]
            (is (= :err kind) (pr-str val))
            (when (= :err kind)
              (is (= expected (ex-message val)))
              (is (= expected (::worker/failure (ex-data val))))
              (is (not (str/includes? (str (ex-message val) (ex-data val)) "private")))
              (is (not (str/includes? (str (ex-message val) (ex-data val)) "namespaces"))))
            (is (= id @saved)))))
      (testing "even after a denial, the warning stops the worker promptly and preserves its session ID"
        (let [id (str (random-uuid))
              saved (atom nil)
              script (str "(println " (pr-str (lines {:event "init" :conversation_id id
                                                      :init {:permission_mode "request-review"}})) ") "
                          "(flush) "
                          "(binding [*out* *err*] (println " (pr-str denial-notice) ") "
                          "(println " (pr-str warning) ") (flush)) "
                          "(Thread/sleep 60000)")
              [[kind val] proc] (run-bounded {:agent "antigravity" :repo config/*cwd*
                                              :on-session #(reset! saved %)} script)]
          (is (= :err kind) (pr-str val))
          (when (= :err kind)
            (is (= expected (ex-message val)))
            (is (= expected (::worker/failure (ex-data val))))
            (is (not (str/includes? (str (ex-message val) (ex-data val)) "private"))))
          (is (= id @saved))
          (is (and proc (not (p/alive? proc))))))
      (testing "large stderr output without the warning is drained and succeeds"
        (let [script (str "(let [chunk (str (apply str (repeat 1023 \"x\")) \"\\n\")] "
                          "  (binding [*out* *err*] (dotimes [_ 1024] (print chunk)) (flush))) "
                          success)
              [[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*} script)]
          (is (= [:ok "READY 123 verified"] [kind val]))))
      (testing "malformed UTF-8, mid-line warning text on stderr, and warning text on stdout succeed"
        (doseq [script [(str "(.write System/err (byte-array [(byte -1) (byte -2) (byte 10)])) "
                             "(.flush System/err) " success)
                        (str "(binding [*out* *err*] "
                             "(println " (pr-str (str "note: " warning)) ") "
                             "(println " (pr-str (str " " warning)) ") "
                             "(flush)) " success)
                        (antigravity-output
                         {:event "step_update"
                          :step_update {:step_index 0 :state "DONE" :step_type "tool"
                                        :tool_name "run_command"
                                        :tool_info {:output warning}}}
                         (antigravity-response 1 warning)
                         (antigravity-response 2 "READY 123 verified")
                         (antigravity-success {:response (str warning "\nREADY 123 verified")}))]]
          (let [[[kind val] _] (run-bounded {:agent "antigravity" :repo config/*cwd*} script)]
            (is (= [:ok "READY 123 verified"] [kind val]))))))))

(deftest opencode-command
  (tu/with-isolated-config
    (let [batch {:agent "opencode" :repo config/*cwd*}
          answer "READY 123 verified"
          success (step "last" answer "stop")]
      (doseq [[out exit] [[success 1]
                          [(str success "\n{\"type\":\"error\"}") 0]
                          [(str success "\ninvalid") 0]
                          [(step "first" answer "tool-calls") 0]
                          [(step "last" answer "length") 0]
                          [(str success "\n{\"type\":\"step_start\"}") 0]
                          ["" 0]]]
        (with-redefs [p/process (fake-opencode (constantly [out exit]))]
          (is (thrown-with-msg? Exception #"opencode run failed" (worker/run batch "test"))))))))

(deftest opencode-provider-retry
  (tu/with-isolated-config
    (let [answer "READY 123 verified"
          events (str/join "\n" (map json/generate-string
                                     [{:type "step_start" :part {:messageID "m"}}
                                      {:type "retry" :messageID "m" :error {:type "provider.rate-limit"}}
                                      {:type "text" :part {:messageID "m" :text answer}}
                                      {:type "step_finish" :part {:messageID "m" :reason "stop"}}]))]
      (with-redefs [p/process (fake-opencode (constantly [events 0]))]
        (is (= answer (worker/run {:agent "opencode" :repo config/*cwd*} "test")))))))

(deftest opencode-diagnostics
  (tu/with-isolated-config
    (let [error #(json/generate-string {:type "error" :error {:type % :message "private provider message"}})
          success (step "last" "READY 123 verified" "stop")]
      (doseq [[out exit expected]
              [[success 1 "exit 1"]
               [(error "provider.auth") 1 "exit 1: provider.auth"]
               [(str (error "provider.no-route") "\n" success) 0 "provider.no-route"]
               [(error "private-type") 0 "unknown error"]
               ["private invalid output" 0 "invalid JSON"]
               ["" 0 "missing final answer"]]]
        (with-redefs [p/process (fake-opencode (constantly [out exit]))]
          (let [message (try (worker/run {:agent "opencode" :repo config/*cwd*} "private prompt")
                             (catch Exception e (ex-message e)))]
            (is (str/includes? message expected) message)
            (is (not (str/includes? message "private")))))))))

(deftest claude-command
  (tu/with-isolated-config
    (let [message "Work on this item only.\nNo questions."
          batch {:agent "claude" :repo config/*cwd*}]
      (with-redefs [p/process (fake-claude [] nil 0)]
        (is (= message (worker/run batch message))))
      (with-redefs [p/process (fake-claude ["--effort" "max"] nil 0)]
        (is (= message (worker/run (assoc batch :reasoning "max") message)))))))

(deftest claude-last-result
  (tu/with-isolated-config
    (let [id (str (random-uuid))
          init (assoc claude-init :session_id id)
          answer "READY 123 verified"]
      (doseq [[first-text last-text] [["WAITING" answer] [answer "WAITING"]]]
        (let [sessions (atom [])
              out (lines init (result-event first-text {:session_id id})
                         init (result-event last-text {:session_id id}))]
          (with-redefs [p/process (fake-claude [] out 0)]
            (is (= last-text (worker/run {:agent "claude" :repo config/*cwd*
                                          :on-session #(swap! sessions conj %)} "test")))
            (is (= [id] @sessions))))))))

(deftest claude-diagnostics
  (tu/with-isolated-config
    (let [good (result-event "READY 123 private")
          api-error (result-event "private provider message" {:is_error true :api_error_status 404})]
      (doseq [[out exit expected]
              [[(lines good) 1 "claude run failed with exit 1"]
               [(lines api-error) 1 "exit 1: API status 404"]
               [(lines api-error) 0 "claude run failed: API status 404"]
               [(lines good api-error) 0 "API status 404"]
               ;; A background command can start another turn after an error.
               [(lines api-error claude-init good) 0 "claude run failed: API status 404"]
               [(lines (assoc api-error :api_error_status "private")) 0 "error result"]
               [(lines (dissoc good :is_error)) 0 "error result"]
               [(lines (assoc good :subtype "private_subtype")) 0 "error result"]
               [(lines (result-event " ")) 0 "missing final answer"]
               [(lines (result-event {:text "private"})) 0 "missing final answer"]
               ;; READY in assistant text or tool output is not an answer.
               [(lines {:type "assistant" :message {:content [{:type "text" :text "READY 123 private"}]}}
                       {:type "user" :message {:content [{:type "tool_result" :content "READY 123 private"}]}})
                0 "missing final answer"]
               [(str (lines good) "\nprivate invalid output") 0 "invalid JSON"]]]
        (with-redefs [p/process (fake-claude [] (str (lines claude-init) "\n" out) exit)]
          (let [message (try (worker/run {:agent "claude" :repo config/*cwd*} "private prompt")
                             (catch Exception e (ex-message e)))]
            (is (str/includes? message expected) message)
            (is (not (str/includes? message "private")))))))))

(deftest claude-needs-auto-mode
  (tu/with-isolated-config
    (let [process p/process
          good (result-event "READY 123 private")
          manual {:type "system" :subtype "status" :permissionMode "default"}
          run #(try (worker/run {:agent "claude" :repo config/*cwd*} "test")
                    (catch Exception e (ex-message e)))]
      ;; Claude 2.1.358 first reports auto, then the real mode in a status event.
      (doseq [events [[claude-init manual good]
                      [(assoc claude-init :permissionMode "default") good]
                      [(dissoc claude-init :permissionMode) good]
                      [claude-init good (assoc claude-init :permissionMode "default") good]]]
        (let [started (atom nil)]
          ;; This worker would go on for a minute: the runner must kill it.
          (with-redefs [p/process (fn [opts & _]
                                    (reset! started
                                            (process opts "bb" "-e"
                                                     "(println (first *command-line-args*)) (Thread/sleep 60000)"
                                                     (apply lines events))))]
            (let [begin (System/nanoTime)
                  message (run)]
              (is (str/includes? message "auto mode is unavailable") message)
              (is (not (str/includes? message "private")))
              (is (< (/ (- (System/nanoTime) begin) 1e9) 30))
              (is (not (p/alive? @started)))))))
      (with-redefs [p/process (fake-claude [] (lines good) 0)]
        (is (str/includes? (run) "auto mode was not confirmed"))))))

(deftest claude-stops-before-a-slow-save
  (tu/with-isolated-config
    (let [process p/process
          id (str (random-uuid))
          init (assoc claude-init :session_id id)
          run (fn [events on-session]
                (let [started (promise)]
                  (with-redefs [p/process (fn [opts & _]
                                            (let [proc (process opts "bb" "-e"
                                                                "(println (first *command-line-args*)) (Thread/sleep 60000)"
                                                                (apply lines events))]
                                              (deliver started proc)
                                              proc))]
                    (try (worker/run {:agent "claude" :repo config/*cwd*
                                      :on-session #(on-session @started %)} "test")
                         (catch Exception e (ex-message e))))))]
      ;; The mode can be wrong in the event that has the ID, or in the one after it.
      (doseq [events [[(assoc init :permissionMode "default")]
                      [init {:type "system" :subtype "status" :permissionMode "default"}]]]
        (let [saved (atom nil)
              ;; This save only finishes once the worker is dead, or after 20 seconds.
              message (run events (fn [proc id]
                                    (let [dead? (.waitFor ^Process (:proc proc) 20
                                                          java.util.concurrent.TimeUnit/SECONDS)]
                                      (reset! saved [id dead?]))))]
          (is (str/includes? message "auto mode is unavailable") message)
          (is (= [id true] @saved) "killed during the save, which still completes")))
      (let [message (run [init] (fn [_ _] (throw (ex-info "private path" {}))))]
        (is (str/includes? message "could not save the session") message)
        (is (not (str/includes? message "private")))))))

(deftest worker-stop-reasons
  (when (fs/which "git")
    (doseq [[answer expected]
            [["BLOCKED tests failed" "BLOCKED: tests failed"]
             ["BLOCKED tests failed token=private" "BLOCKED: tests failed"]
             ["BLOCKED cannot verify. private" "BLOCKED: cannot verify"]
             ["BLOCKED needs a decision: confirm the deploy gate" "BLOCKED: needs a decision (confirm the deploy gate)"]
             ["BLOCKED needs a decision" "BLOCKED: needs a decision."]
             ["BLOCKED needs a decision: choose between deploy and private" "BLOCKED: needs a decision."]
             ["BLOCKED needs a decision: confirm the deploy gate token=private" "BLOCKED: needs a decision."]
             ["BLOCKED needs a decision: clarify the scope\nprivate transcript" "BLOCKED: needs a decision."]
             ["BLOCKED private tests failed" "BLOCKED: other blocker"]
             ["BLOCKED unrelated changes private" "BLOCKED: other blocker"]
             ["READY private" "malformed worker reply"]
             [(str "READY " (apply str (repeat 40 "0")) " private") "verification failed"]
             [nil "opencode run failed with exit 1: provider.auth"]]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (tu/temp-dir)
              calls (atom 0)
              reply (fn [prompt]
                      (is (str/includes? prompt "Put the reason first"))
                      (swap! calls inc)
                      [(str (step "first" "private transcript" "tool-calls") "\n"
                            (if answer (step "last" answer "stop")
                                (json/generate-string {:type "error" :error {:type "provider.auth"
                                                                             :message "private"}})))
                       (if answer 0 1)])]
          (git "init" "--bare" "-q" remote)
          (git "remote" "add" "origin" remote)
          (with-redefs [p/process (fake-opencode reply)]
            (let [r (start root "opencode" "--grant" "commit,push")
                  run (latest root)
                  {:keys [id failure status]} run
                  state (slurp (str (fs/path (config/state-dir) "runs" (str id ".edn"))))
                  listing (:out (command root "runs"))
                  detail (report root id)]
              (is (= [1 "failed" 0 1] [(:exit r) status (finished-count run) @calls]))
              (is (str/includes? (:err r) failure))
              (is (str/includes? listing (str "0/2  feature  0/1/1  " failure)))
              (is (str/includes? failure expected))
              (when (str/starts-with? expected "BLOCKED:")
                (is (str/includes? failure (str "taskdock session " (item-by run "T1"))))
                (is (str/includes? failure "transcript"))
                (is (not (str/includes? failure "opencode --session"))))
              (is (str/includes? failure (str "agent resume " id)))
              (is (str/includes? (-> detail :attempts first :failure) expected))
              (is (not (str/includes? (str r state listing detail
                                           (command root "report" id)
                                           (command root "report" id "--full")) "private")))
              (is (empty? (git "ls-remote" "origin")))
              (is (fs/exists? (fs/path root "in-progress" "T1.md")))
              (is (fs/exists? (fs/path root "open" "T2.md"))))))))))

(deftest unattended-decisions
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom [])
          gate "choose between ticket-note and ticket-update"
          scope "clarify the scope"
          ;; Reading even once fails instead of silently getting EOF.
          closed (doto (java.io.BufferedReader. (java.io.StringReader. "")) (.close))]
      (add! root "first")
      (add! root "second" "--waits-on" "T1")
      (binding [*in* closed]
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (is (str/includes? prompt "BLOCKED needs a decision: <summary>"))
                                   (is (str/includes? prompt "without asking or waiting"))
                                   (case (count (swap! calls conj item))
                                     2 (str "BLOCKED needs a decision: " gate)
                                     3 (str "BLOCKED needs a decision: " scope)
                                     "READY finished"))]
          (let [start (command root "run" "codex" "--no-repo" "--items" "T1-T2"
                               "--grant" "T1=none" "--grant" "T2=deploy")
                id (:id (latest root))
                retry #(command root "resume" id "--retry-item" "T2")
                check (fn [result summary]
                        (is (= 1 (:exit result)))
                        (is (= ["failed" 1] ((juxt :status finished-count) (latest root))))
                        (is (str/includes? (:err result) (str "agent resume " id)))
                        (doseq [message [(:err result) (:out (command root "report" id))
                                         (:out (command root "report" id "--full"))
                                         (:failure (last (:attempts (report root id))))]]
                          (is (str/includes? message (str "BLOCKED: needs a decision (" summary ")")))
                          (is (str/includes? message "before resuming"))))]
            (check start gate)
            (testing "a refused retry keeps both the decision and the consent requirement"
              (is (= u/exit-manual (:exit (command root "resume" id))))
              (is (= ["T1" "T2"] @calls))
              (is (str/includes? (:out (command root "report" id)) gate))
              (let [second-item (last (:item-summaries (report root id)))]
                (is (str/includes? (:decision second-item) gate))
                (is (= ["--retry-item"] (:recovery-flags second-item)))))
            (check (retry) scope)
            (is (not (str/includes? (:out (command root "report" id)) gate)))
            (is (zero? (:exit (retry))))
            (is (= ["T1" "T2" "T2" "T2"] @calls))
            (is (= "done" (:status (latest root))))
            (is (not (str/includes? (:out (command root "report" id)) "needs a decision")))
            (is (str/includes? (:out (command root "report" id "--full")) gate))))))))

(deftest blocked-worker-session
  (doseq [[agent prefix] [["codex" "codex resume "]
                          ["claude" "claude --resume "]
                          ["copilot" "copilot --resume="]
                          ["opencode" "opencode --session "]
                          ["antigravity" "agy --resume "]]]
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            session (if (= "opencode" agent) "ses_example01" (str (random-uuid)))]
        (add! root "first")
        (with-redefs [worker/run (fn [{:keys [on-session]} prompt]
                                   (is (str/includes? prompt "Put the reason first"))
                                   (on-session session)
                                   "BLOCKED cannot verify: private\nmore private text")]
          (let [r (command root "run" agent "--no-repo" "--items" "T1" "--grant" "none")
                {:keys [id failure]} (latest root)
                detail (report root id)
                text (:out (command root "report" id "--full"))]
            (is (= 1 (:exit r)))
            (doseq [message [(:err r) failure (-> detail :attempts first :failure) text]]
              (is (str/includes? message "BLOCKED: cannot verify"))
              (is (str/includes? message (str "worker session " session)))
              (is (str/includes? message "transcript"))
              (is (str/includes? message (str prefix session))))
            (is (not (str/includes? (str r failure detail text) "private")))))))))

(deftest refuse-failed-or-invalid-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            answer (atom nil)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _] (str "READY " (git "rev-parse" "HEAD") " " @answer))]
          (doseq [[reply reason] [["[tests=failed] private" "BLOCKED: tests failed"]
                                  ["[ tests=failed ] private" "BLOCKED: tests failed"]
                                  ["[ tests=passed ] private" "malformed worker reply"]
                                  ["[tests=passed] private [tests=failed]" "BLOCKED: tests failed"]
                                  ["[tests=unknown] private" "malformed worker reply"]
                                  ["[tests=baseline-failures]" "malformed worker reply"]
                                  ["[tests=baseline-failures] , " "malformed worker reply"]
                                  ["[tests=passed]" "malformed worker reply"]]]
            (reset! answer reply)
            (let [r (if-let [id (:id (latest root))]
                      (command root "resume" id)
                      (start root "codex" "--grant" "commit,push"))]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) reason))
              (is (not (str/includes? (:err r) "private")))
              (is (zero? (finished-count (latest root))))
              (is (empty? (git "ls-remote" "origin"))))))))))

(deftest test-markers-allow-prose-about-tests
  (doseq [[outcome summary] [[:passed "[tests=passed] Fix the [tests] heading in the docs"]
                             [:baseline-failures "[tests=baseline-failures] example.test/a, spec.py::test_b[status=200]"]
                             [:not-run "[tests=not-run] Rename [tests/unit]"]
                             [nil "Fix the [tests] heading"]
                             [:failed "[tests=passed] private [tests=failed]"]
                             [:failed "[tests=passed] private [\ttests = failed ]"]
                             [:failed "[\u00a0tests=failed ] private"]
                             [:malformed "tests=failed private"]
                             [:malformed "  [ tests ] private"]
                             [:malformed "[tests=passed] private [ tests=unknown ]"]
                             [:malformed "[tests=passed] private [tests=not-run]"]
                             [:malformed "[tests] private"]
                             [:malformed "private [tests failed]"]
                             [:malformed "private [tests=passed]"]]]
    (is (= outcome (policy/test-outcome summary)) summary)))

(deftest worker-test-results-need-an-explicit-marker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (is (str/includes? prompt "[tests=passed]"))
                                   (is (str/includes? prompt "[tests=not-run]"))
                                   (if (= "T1" item)
                                     (str (ready) ", only 2 of 8 tests passed")
                                     (str "READY " (git "rev-parse" "HEAD") " [tests=not-run] reviewed docs")))]
          (is (zero? (:exit (start root "codex" "--grant" "commit"))))
          (is (= ["clean HEAD" "clean HEAD; worker: tests not run"]
                 (mapv :verification (:attempts (report root (:id (latest root))))))))))))

(deftest opencode-failure-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])
            reply (fn [prompt]
                    (swap! calls conj prompt)
                    [(str (json/generate-string {:type "step_start" :sessionID (str "ses_example0" (count @calls))}) "\n"
                          (step "progress" (ready) "tool-calls") "\n"
                          (json/generate-string {:type "tool_use" :part {:output (ready)}}) "\n"
                          (step "final" (if (= 1 (count @calls)) "BLOCKED tests failed"
                                            (str "READY " (git "rev-parse" "HEAD")
                                                 " [tests=passed] private")) "stop")) 0])]
        (with-redefs [p/process (fake-opencode reply)]
          (is (= 1 (:exit (start root "opencode" "--grant" "commit"))))
          (let [run (latest root)
                {:keys [id status]} run
                by (item-by run "T1")]
            (is (= "failed" status))
            (is (str/includes? (:out (run-cli "lock" "list" "--root" root)) by))
            (is (fs/exists? (fs/path root "open" "T2.md")))
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r))
            (is (= "done" (:status (latest root))))
            (is (nil? (:failure (latest root))))
            (is (= 3 (count @calls)))
            (let [detail (report root id)
                  text (:out (command root "report" id "--full"))
                  [failed resumed] (:attempts detail)]
              (is (= "ses_example01" (:session failed)))
              (is (= "ses_example02" (:session resumed)))
              (is (= by (:by failed) (:by resumed)))
              (let [[first-claim retry-claim] (map #(item/field (item/parse %) "Claimed") @calls)]
                (is (some? first-claim))
                (is (= first-claim retry-claim)))
              (is (= (git "rev-parse" "HEAD") (:sha resumed)))
              (is (= "clean HEAD; worker: tests passed" (:verification resumed)))
              (is (str/includes? text "BLOCKED: tests failed"))
              (is (str/includes? text "ses_example02"))
              (is (not (str/includes? (str detail text) "private"))))
            (is (every? #(str/starts-with? % (str "Handle only T1 as " by)) (take 2 @calls)))
            (is (str/starts-with? (last @calls) "Handle only T2 as opencode-"))))))))

(deftest sanitized-worker-env-and-spawn-tracking
  (testing "worker/build-env strips inherited Taskdock vars, sets one workspace var, and gates TASKDOCK_BY on audited remote-write grants"
    (let [parent {"PATH" "/usr/bin"
                  "HOME" "/home/alice"
                  "TASKDOCK_BY" "alice-parent"
                  "TASKDOCK_ROOT" "/wrong/root"
                  "TASKDOCK_WORKSPACE" "wrong-ws"}]
      ;; Unregistered workspace + commit,push,deploy -> TASKDOCK_ROOT only, NO TASKDOCK_BY.
      (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name nil
                                          :by "codex-1" :grants #{:commit :push :deploy :open-mr}})]
        (is (= "/usr/bin" (get env "PATH")))
        (is (= "/real/ws" (get env "TASKDOCK_ROOT")))
        (is (not (contains? env "TASKDOCK_WORKSPACE")))
        (is (not (contains? env "TASKDOCK_BY"))))
      ;; Registered workspace + audited write grant -> TASKDOCK_WORKSPACE only + TASKDOCK_BY.
      (doseq [g [:mr-review-draft :mr-comment :ticket-create :ticket-note :ticket-update]]
        (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name "myws"
                                            :by "codex-1" :grants #{:commit g}})]
          (is (= "myws" (get env "TASKDOCK_WORKSPACE")) g)
          (is (not (contains? env "TASKDOCK_ROOT")) g)
          (is (= "codex-1" (get env "TASKDOCK_BY")) g)))
      ;; Runner-owned post-MR ticket-note (open-mr + ticket-note): NO TASKDOCK_BY unless
      ;; another worker write gate is also granted.
      (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name "myws"
                                          :by "codex-1" :grants #{:commit :push :open-mr :ticket-note}})]
        (is (= "myws" (get env "TASKDOCK_WORKSPACE")))
        (is (not (contains? env "TASKDOCK_BY"))))
      (let [env (worker/build-env parent {:workspace "/real/ws" :workspace-name "myws"
                                          :by "codex-1" :grants #{:commit :push :open-mr :ticket-note :ticket-update}})]
        (is (= "codex-1" (get env "TASKDOCK_BY"))))
      ;; Case-insensitive stripping on Windows.
      (with-redefs [u/windows? (constantly true)]
        (let [win-parent {"Path" "C:\\bin" "taskdock_by" "alice" "Taskdock_Root" "C:\\wrong" "TASKDOCK_WORKSPACE" "other"}
              env (worker/build-env win-parent {:workspace "C:\\ws" :workspace-name nil
                                                :by "codex-1" :grants #{:commit}})]
          (is (= "C:\\ws" (get env "TASKDOCK_ROOT")))
          (is (= #{"Path" "TASKDOCK_ROOT"} (set (keys env))))))))

  (when (fs/which "git")
    (testing "end-to-end: worker spawn passes sanitized :env and persists then clears :worker-proc"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-note]}}})
              _ (add! root "first" "--resources" "repo")
              _ (add! root "second" "--resources" "repo")
              captured (atom [])
              ckpt-during (atom {})
              process p/process
              answer (ready)]
          ;; Register workspace for T1 check? First run unregistered, then test registered below.
          (with-redefs [p/process
                        (fn [opts & args]
                          (if (= "git" (first args))
                            (apply process opts args)
                            (let [item-id (second (re-find #"^Handle only (T\d+) as " (:in opts)))
                                  gate (fs/create-temp-file)
                                  _ (fs/delete-if-exists gate)
                                  proc (process opts "bb" "-e"
                                                (str "(while (not (babashka.fs/exists? " (pr-str (str gate)) ")) (Thread/sleep 10)) "
                                                     (copilot-output (copilot-message answer) copilot-success)))]
                              (swap! captured conj {:item item-id :env (:env opts)})
                              ;; Wait deterministically until :on-start writes :worker-proc, then release the worker.
                              (future
                                (try
                                  (tu/wait-until 5000
                                                 #(when-let [run (latest root)]
                                                    (let [ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id run) ".edn")))
                                                          exec (get-in ckpt [:items item-id :execution])]
                                                      (when (integer? (get-in exec [:worker-proc :pid]))
                                                        (swap! ckpt-during assoc item-id exec)
                                                        true))))
                                  (finally
                                    (spit (str gate) "go"))))
                              proc)))]
            (let [r (command root "run" "copilot" "--branch" "feature" "--items" "T1,T2"
                             "--grant" "T1=commit" "--grant" "T2=commit,ticket-note")]
              (is (zero? (:exit r)) r)))
          (let [by-item (into {} (map (juxt :item :env) @captured))
                e1 (get by-item "T1")
                e2 (get by-item "T2")
                ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str (:id (latest root)) ".edn")))]
            ;; Unregistered workspace -> TASKDOCK_ROOT set, TASKDOCK_WORKSPACE unset.
            (is (= root (get e1 "TASKDOCK_ROOT")))
            (is (not (contains? e1 "TASKDOCK_WORKSPACE")))
            (is (not (contains? e1 "TASKDOCK_BY")))
            ;; T2 has audited write grant ticket-note -> TASKDOCK_BY set to T2's runner session!
            (is (= root (get e2 "TASKDOCK_ROOT")))
            (is (= (get-in ckpt [:items "T2" :execution :by]) (get e2 "TASKDOCK_BY")))
            ;; While running, :worker-proc was persisted; after exit, cleared and :worker-exited? true.
            (doseq [item-id ["T1" "T2"]]
              (is (integer? (get-in @ckpt-during [item-id :worker-proc :pid])) item-id)
              (is (= (u/hostname) (get-in @ckpt-during [item-id :worker-proc :host])) item-id)
              (is (= (u/pid-namespace) (get-in @ckpt-during [item-id :worker-proc :pid-ns])) item-id)
              (is (nil? (get-in ckpt [:items item-id :execution :worker-proc])) item-id)
              (is (true? (get-in ckpt [:items item-id :execution :worker-exited?])) item-id)))))

      (testing "registered workspace sets TASKDOCK_WORKSPACE instead of TASKDOCK_ROOT"
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:name "myreg" :config {:resources {:static ["repo"]}}})
                _ (add! root "first" "--resources" "repo")
                captured (atom nil)
                process p/process
                answer (ready)]
            (with-redefs [p/process
                          (fn [opts & args]
                            (if (= "git" (first args))
                              (apply process opts args)
                              (do
                                (reset! captured (:env opts))
                                (process opts "bb" "-e"
                                         (copilot-output (copilot-message answer) copilot-success)))))]
              (let [r (command root "run" "copilot" "--branch" "feature" "--items" "T1" "--grant" "commit")]
                (is (zero? (:exit r)) r)))
            (is (= "myreg" (get @captured "TASKDOCK_WORKSPACE")))
            (is (not (contains? @captured "TASKDOCK_ROOT")))
            (is (not (contains? @captured "TASKDOCK_BY")))))))))

(deftest scoped-scratch-writes
  (tu/with-isolated-config
    (let [process p/process
          base (tu/temp-dir)
          target (fs/create-dirs (fs/path base "state with spaces"))
          parent (if (u/windows?) target (fs/create-sym-link (fs/path base "alias") target))]
      (doseq [[agent output] {"codex" ""
                              "claude" (lines claude-init (result-event "READY"))
                              "antigravity" (lines (antigravity-response 1 "READY") (antigravity-success))
                              "copilot" (lines (copilot-message "READY") copilot-success)
                              "opencode" (step "message" "READY" "stop")}]
        (testing agent
          (let [scratch (str (fs/create-dirs (fs/path parent agent)))
                draft (str (fs/path scratch "ticket-note.md"))]
            (with-redefs [p/process
                          (fn [opts & args]
                            (let [values (fn [flag] (for [[k v] (partition 2 1 args) :when (= k flag)] v))
                                  config (get-in opts [:env "OPENCODE_CONFIG_CONTENT"])
                                  dir (if (= agent "opencode")
                                        (let [rules (get-in (json/parse-string config) ["permission" "external_directory"])]
                                          (is (= {(str (fs/unixify (fs/real-path scratch)) "/*") "allow"} rules))
                                          (str/replace (ffirst rules) #"\/\*$" ""))
                                        (do (is (= [scratch] (values "--add-dir")))
                                            (first (values "--add-dir"))))]
                              (is (not-any? #{"--allow-all" "--allow-all-paths" "--dangerously-skip-permissions"
                                              "--dangerously-bypass-approvals-and-sandbox" "--auto"} args))
                              (process opts "bb" "-e"
                                       (pr-str '(let [[dir out result] *command-line-args*]
                                                  (slurp *in*)
                                                  (spit (str (babashka.fs/path dir "ticket-note.md")) "draft")
                                                  (when result (spit result "READY"))
                                                  (println out)))
                                       dir output (or (first (values "-o")) (str (fs/path scratch "answer"))))))]
              (is (= "READY" (worker/run {:agent agent :repo config/*cwd* :scratch scratch} draft)))
              (is (= "draft" (slurp draft))))))))))

(deftest opencode-scratch-preflight
  (tu/with-isolated-config
    (when-not (u/windows?)
      (let [base (tu/temp-dir)
            target (fs/create-dirs (fs/path base "state*"))]
        (binding [config/*state-dir* (fs/create-sym-link (fs/path base "alias") target)]
          (is (thrown-with-msg? Exception #"without"
                                (worker/validate-scratch! "opencode" [{:mode :own-branch}]))))))
    (binding [config/*state-dir* (fs/path (tu/temp-dir) "state{one,two}")]
      (is (thrown-with-msg? Exception #"OpenCode scratch access"
                            (worker/validate-scratch! "opencode" [{:mode :own-branch}])))
      (is (nil? (worker/validate-scratch! "opencode" [{:mode :no-repo}]))))))
