(ns taskdock.worker
  "Noninteractive CLIs for agent run. Each invocation gets a fresh session and returns
  the worker's final answer or safe failure facts. The batch runner verifies answers against Git."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.gates :as gates]
            [taskdock.util :as u]
            [taskdock.worker.failure :as failure])
  (:import [java.io InputStreamReader]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent TimeUnit]))

(def ^:private reasoning-levels
  ;; Claude only warns about an unknown level and runs at its default, so check here.
  {"codex" ["low" "medium" "high" "xhigh"]
   "claude" ["low" "medium" "high" "xhigh" "max"]
   "antigravity" ["low" "medium" "high" "xhigh" "max"]})

(defn- opencode-path [dir]
  (when (System/getenv "OPENCODE_CONFIG_CONTENT")
    (u/fail! u/exit-error "OpenCode scratch access needs OPENCODE_CONFIG_CONTENT unset. Move your settings to an OpenCode config file."))
  ;; OpenCode matches resolved paths. A symlink target can introduce wildcards.
  (let [path (fs/unixify (fs/canonicalize dir))]
    (when (re-find #"[?*{}]" path)
      (u/fail! u/exit-error "OpenCode scratch access requires a state path without ?, *, { or }"))
    path))

(defn validate-scratch!
  "Check external directory support before a repository batch starts or resumes."
  [agent items]
  ;; OpenCode takes a pattern, so a wildcard in the state path could grant siblings.
  (when (and (= agent "opencode") (some #(not= :no-repo (:mode %)) items))
    (opencode-path (config/state-dir))))

(defn validate-skills!
  "Require a discovery mechanism that does not grant writes to the skill source."
  [agent dir write-roots]
  (case agent
    ;; In particular a literal directory named ** would grant its parent.
    "codex" (when (some #(re-find #"[?*\[\]{}\p{Cntrl}]" (str %)) write-roots)
              (u/fail! u/exit-error "Codex --skills-dir needs write paths without glob or control characters"))
    "claude" nil
    "copilot" (when (str/includes? dir ",")
                (u/fail! u/exit-error "Copilot --skills-dir cannot contain a comma"))
    "opencode" (do
                 (when (System/getenv "OPENCODE_CONFIG_CONTENT")
                   (u/fail! u/exit-error "OpenCode --skills-dir needs OPENCODE_CONFIG_CONTENT unset"))
                 (when (re-find #"[{}]" dir)
                   (u/fail! u/exit-error "OpenCode --skills-dir cannot contain braces")))
    (u/fail! u/exit-error (str "--skills-dir is not supported for " agent))))

(defn validate!
  "Check both new plans and saved settings before the runner claims an item."
  [{:keys [agent reasoning]}]
  (case agent
    ("codex" "claude" "antigravity")
    (let [levels (reasoning-levels agent)]
      (when (and (some? reasoning) (not (some #{reasoning} levels)))
        (u/fail! u/exit-error (str "bad --reasoning for " agent ": use " (str/join ", " levels)))))
    ("opencode" "copilot")
    (when (some? reasoning)
      (u/fail! u/exit-error (str "--reasoning is not supported for " agent)))
    (u/fail! u/exit-error "agent run supports codex, claude, copilot, opencode and antigravity")))

(defn check-available!
  "Check an explicit replacement CLI before changing the run or its items."
  [agent]
  (let [exe (if (= agent "antigravity") "agy" agent)]
    (when-not (fs/which exe)
      (u/fail! u/exit-error (str exe " not found on PATH")))))

(defn resume-command
  "How to open a validated native session ID in the worker CLI, if known."
  [agent session]
  (when-let [prefix (case agent
                      "codex" "codex resume "
                      "claude" "claude --resume "
                      "copilot" "copilot --resume="
                      "opencode" "opencode --session "
                      "antigravity" "agy --resume "
                      nil)]
    (str prefix session)))

(defn- failure!
  "Fail with a runner-generated message safe to record in checkpoint history."
  ([message] (failure! message nil))
  ([message facts]
   (u/fail! u/exit-error message {::failure message
                                  ::provider-error (or facts {:category :unknown})})))

(def ^:private uuid-pattern #"[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}")

(defn- observe-event! [on-event {:keys [type event step_update]}]
  ;; Even the event name is provider input. Only pass fixed labels to the runner.
  (when (and on-event (string? (or type event)))
    (on-event
     (case (or type event)
       ("thread.started" "session.start" "init") :session
       ("tool_use" "tool.execution_start" "tool.execution_complete") :tool
       ("text" "assistant" "assistant.message") :message
       ("item.started" "item.updated" "item.completed") :item
       ("step_start" "step_finish") :step
       "step_update" (if (= "tool" (:step_type step_update)) :tool :step)
       "reasoning" :reasoning
       "retry" :retry
       ("error" "turn.failed" "session.error") :error
       ("result" "turn.completed") :result
       :other))))

(defn- codex-events!
  "Save the session ID and retain only safe failure facts. The answer comes from the -o file, so
  a line that is not JSON must never stop a running worker."
  [proc {:keys [on-session on-event]}]
  (with-open [reader (io/reader (:out proc) :encoding "UTF-8")]
    (reduce (fn [state line]
              (let [event (try (json/parse-string line true) (catch Exception _ nil))
                    id (:thread_id event)]
                (observe-event! on-event event)
                (case (:type event)
                  "thread.started"
                  (if (and on-session (not (:recorded? state)) (string? id) (re-matches uuid-pattern id))
                    (do (on-session id) (assoc state :recorded? true))
                    state)
                  ("error" "turn.failed") (assoc state :provider-error (failure/facts event))
                  "turn.completed" (dissoc state :provider-error)
                  state)))
            {} (line-seq reader))))

(defn- events
  "Fold step over the JSON events on stdout, to the end. session-id finds the native session
  ID in an event; id-pattern says what a valid one looks like. When step sets :stop?, kill
  the worker and read no further."
  [proc step {:keys [on-session on-event]} session-id id-pattern]
  ;; Save the first native session ID as soon as it arrives, even if the worker
  ;; later exits abnormally. Never forward a transcript or a parser diagnostic.
  (let [saving (volatile! nil)
        ;; Save on another thread. A slow disk must not delay the next event: it can be the
        ;; one that says to stop the worker.
        save! (fn [id]
                (future (try (on-session id)
                             ;; Without a checkpoint the run cannot continue.
                             (catch Exception e
                               (p/destroy-tree proc)
                               (throw e)))))
        result (try
                 ;; A replacement character could hide malformed UTF-8 in a valid answer.
                 (with-open [reader (InputStreamReader. (:out proc) (.newDecoder StandardCharsets/UTF_8))]
                   (reduce (fn [state event]
                             (let [state (step state event)
                                   id (session-id event)]
                               ;; Kill first: until then the worker can run commands.
                               (when (:stop? state) (p/destroy-tree proc))
                               (observe-event! on-event event)
                               (when (and on-session (not @saving)
                                          (string? id) (re-matches id-pattern id))
                                 (vreset! saving (save! id)))
                               (if (:stop? state) (reduced state) state)))
                           nil (json/parsed-seq reader true)))
                 (catch Exception _
                   (when (p/alive? proc) (p/destroy-tree proc))
                   {:failure "invalid JSON or unreadable output"}))]
    ;; The runner writes the same checkpoint next, so wait for this save on every path.
    (try
      (some-> @saving deref)
      result
      (catch Exception _ {:failure "could not save the session"}))))

(def ^:private stripped-env-vars
  "Parent environment variables stripped from every worker so a user's session or another
  workspace pointer never leaks into the child process."
  #{"TASKDOCK_BY" "TASKDOCK_ROOT" "TASKDOCK_WORKSPACE"})

(def taskdock-write-gates
  "Worker-exercisable Taskdock-mediated write gates that require TASKDOCK_BY in the worker env."
  gates/taskdock-write-gates)

(defn build-env
  "Build an explicit child process :env map from base-env (defaulting to System/getenv).
  Strips any inherited TASKDOCK_BY, TASKDOCK_ROOT and TASKDOCK_WORKSPACE (matching
  case-insensitively on Windows), then sets:
  1. Exactly one workspace pointer: TASKDOCK_WORKSPACE when :workspace-name is present,
     else TASKDOCK_ROOT when :workspace is present.
  2. TASKDOCK_BY only when :by is present and :grants includes at least one worker-owned
     gate in taskdock-write-gates (:ticket-note is runner-owned when combined with :open-mr)."
  ([batch] (build-env (System/getenv) batch))
  ([base-env {:keys [workspace workspace-name by grants]}]
   (let [win? (u/windows?)
         strip? (if win?
                  #(contains? stripped-env-vars (str/upper-case (str %)))
                  #(contains? stripped-env-vars (str %)))
         cleaned (into {} (remove (comp strip? key)) base-env)
         g (set grants)
         worker-grants (if (and (contains? g :open-mr) (contains? g :ticket-note))
                         (disj g :ticket-note)
                         g)
         expose-by? (and (seq by) (boolean (some taskdock-write-gates worker-grants)))]
     (cond-> cleaned
       (some-> workspace-name str not-empty) (assoc "TASKDOCK_WORKSPACE" (str workspace-name))
       (and (not (some-> workspace-name str not-empty))
            (some-> workspace str not-empty)) (assoc "TASKDOCK_ROOT" (str workspace))
       expose-by? (assoc "TASKDOCK_BY" (str by))))))

(defn- destroy-and-wait!
  "Terminate a worker process tree and wait briefly for it to exit (escalating to
  destroyForcibly if needed) before returning so callers never clear :worker-proc while
  the child is still running."
  [proc]
  (try (p/destroy-tree proc) (catch Exception _ nil))
  (when-let [^Process p (:proc proc)]
    (when (instance? Process p)
      (try
        (when-not (.waitFor p 2000 TimeUnit/MILLISECONDS)
          (.destroyForcibly p)
          (.waitFor p 1000 TimeUnit/MILLISECONDS))
        (catch Exception _ nil)))))

(defn- record-start!
  "Report the spawned child's process identity via :on-start before reading stdout/events.
  Tolerates mock process maps whose :proc is nil or not a real Process."
  [proc {:keys [on-start]}]
  (when on-start
    (when-let [pid (try (some-> ^Process (:proc proc) .pid)
                        (catch Exception _ nil))]
      (on-start {:pid pid
                 :start (u/process-start pid)
                 :host (u/hostname)
                 :pid-ns (u/pid-namespace)}))))

(defn- extra-dir [{:keys [scratch no-repo?]}]
  ;; Repo-free workers already start in their private directory.
  (when (and scratch (not no-repo?)) ["--add-dir" scratch]))

(defn- codex-skills [{:keys [repo scratch]}]
  ;; Codex scans from cwd. Its built-in workspace profile would make cwd
  ;; writable too. List only the original write roots in a strict profile,
  ;; retaining the normal protections on project metadata under each root.
  (let [writes (for [dir (distinct [repo scratch])]
                 (str (pr-str (str dir)) "=\"write\""))]
    ["--skip-git-repo-check" "--add-dir" repo "--strict-config"
     "-c" "default_permissions=\"taskdock\""
     "-c" (str "permissions.taskdock.filesystem={\":root\"=\"read\","
               "\":workspace_roots\"={\".git\"=\"read\",\".agents\"=\"read\",\".codex\"=\"read\"},"
               (str/join "," writes) "}")]))

(defn argv
  "Build the unattended command line shared by worker launch and preflight."
  [{:keys [agent reasoning no-repo? skills-dir] :as batch} out]
  (case agent
    "codex" (concat ["codex" "exec" "--approve-for-me"]
                    (extra-dir batch)
                    (cond skills-dir (codex-skills batch)
                          (or no-repo? (:review-group? batch)) ["--skip-git-repo-check"])
                    (when reasoning ["-c" (str "model_reasoning_effort=" (pr-str reasoning))])
                    ["-o" (str out) "--json" "-"])
    "claude" (concat ["claude" "-p" "--output-format" "stream-json" "--verbose"
                      "--permission-mode" "auto" "--permission-prompts" "none"]
                     (extra-dir batch)
                     (when skills-dir ["--plugin-dir" (str (fs/path skills-dir ".agents"))])
                     (when reasoning ["--effort" reasoning]))
    "antigravity" (concat ["agy" "--input-format" "stream-json" "--output-format" "stream-json"
                           "--mode" "auto" "--disable-slash-commands"]
                          (extra-dir batch)
                          (when reasoning ["--effort" reasoning]))
    "copilot" (concat ["copilot" "-s" "--output-format" "json" "--no-ask-user"
                       "--allow-tool=read" "--allow-tool=write" "--allow-tool=shell"
                       "--deny-tool=shell(git push)" "--trust-folder"]
                      (extra-dir batch))
    "opencode" ["opencode" "run" "--standalone" "--format" "json"]))

(defn- spawn!
  "Start the worker CLI with a sanitized :env and record its process identity via :on-start
  before reading stdout/events."
  [opts {:keys [agent skills-dir] :as batch} args]
  (let [source (when skills-dir (str (fs/path skills-dir ".agents" "skills")))
        env (cond-> (build-env batch)
              (and source (= "copilot" agent))
              (update "COPILOT_SKILLS_DIRS" #(str/join "," (remove str/blank? [source %])))
              (and (= "opencode" agent) (or source (extra-dir batch)))
              (assoc "OPENCODE_CONFIG_CONTENT"
                     (json/generate-string
                      (cond-> {}
                        source (assoc :skills [source])
                        (extra-dir batch) (assoc :permission {:external_directory
                                                              {(str (opencode-path (:scratch batch)) "/*") "allow"}})))))
        proc (apply p/process (assoc opts :env env) args)]
    (try
      (when-let [observe (:on-process batch)] (observe proc))
      (record-start! proc batch)
      (catch Exception _
        (destroy-and-wait! proc)
        (failure! "could not record worker process")))
    proc))

(defn- codex
  "Run one noninteractive Codex CLI worker and return its trimmed final answer."
  [{:keys [repo skills-dir] :as batch} prompt]
  (let [out (fs/create-temp-file)]
    (try
      (let [args (argv batch out)
            proc (spawn! {:dir (or skills-dir repo) :in prompt :err :discard :shutdown p/destroy-tree} batch args)
            result (try (codex-events! proc batch)
                        ;; Without a reader or a checkpoint the run cannot continue.
                        ;; Do not leave Codex running behind it.
                        (catch Exception _
                          (destroy-and-wait! proc)
                          (failure! "could not read codex output or save its session")))
            exit (:exit @proc)]
        (when-not (zero? exit)
          (failure! (str "codex exec failed with exit " exit) (:provider-error result)))
        (str/trim (fsx/read-text out)))
      (finally (fsx/delete! out)))))

(def ^:private opencode-errors
  ;; Only print known OpenCode error types. Other event fields can contain provider data.
  #{"aborted" "provider.auth" "provider.budget-limit" "provider.content-filter"
    "provider.error" "provider.internal" "provider.invalid-output" "provider.invalid-request"
    "provider.no-route" "provider.quota" "provider.rate-limit" "provider.timeout"
    "provider.transport" "provider.unknown" "provider.unsupported-operation"})

(defn- opencode-event
  "Reduce one OpenCode JSON event into the running answer/failure state."
  [step {:keys [type part error]}]
  ;; A tool step can quote READY in its text or output. Only a final assistant
  ;; step that stopped normally can confirm the result.
  ;; Drain stdout after an error so the CLI can exit with its own status.
  (if (:failure step)
    step
    (case type
      "step_start" {:message (:messageID part)}
      ;; A retry before the first token does not repeat step_start.
      ("retry" "reasoning") step
      "text" (when (and (:message step) (= (:message step) (:messageID part))
                        (string? (:text part)))
               (update step :text str (:text part)))
      "step_finish" (when (and (:text step) (= (:message step) (:messageID part))
                               (= "stop" (:reason part)))
                      {:answer (:text step)})
      "error" {:failure (or (opencode-errors (:type error)) "unknown error")
               :provider-error (failure/facts error)}
      nil)))

(defn- final-answer!
  "Wait for the worker to exit and return its answer. Fail on a nonzero exit, a failure found
  in its events or a blank answer."
  [agent proc result]
  (let [exit (:exit @proc)
        failure (or (:failure result)
                    (when (and (zero? exit) (str/blank? (:answer result))) "missing final answer"))]
    (when (or failure (not (zero? exit)))
      (failure! (str agent " run failed"
                     (when-not (zero? exit) (str " with exit " exit))
                     (when failure (str ": " failure)))
                (:provider-error result)))
    (str/trim (:answer result))))

(defn- copilot-message
  "Add an assistant message to the state. Copilot can split one model response into chunks,
  so join the chunks of one API call. A response that calls a tool in any chunk is not an answer."
  [{:keys [message] :as state} {:keys [apiCallId chunkIndex content toolRequests]}]
  (let [chunk? (and message (integer? chunkIndex) (pos? chunkIndex) (= apiCallId (:call message)))
        text (when (and (string? content) (empty? toolRequests)) content)]
    (assoc state :message
           {:call apiCallId
            ;; nil marks a response that cannot be the answer. Later chunks do not revive it.
            :text (if chunk?
                    (when (and text (:text message)) (str (:text message) text))
                    text)})))

(defn- copilot-event
  "Reduce one Copilot JSON event into the running answer/failure state."
  [state {:keys [type data agentId exitCode]}]
  ;; Even silent text includes commentary before tool calls. Keep only the main
  ;; agent's last response and wait for the CLI's result before accepting it.
  (cond
    (:failure state) state
    (contains? state :answer) {:failure "unexpected output after result"}
    agentId state
    :else
    (case type
      "assistant.turn_start" (dissoc state :message)
      "assistant.message" (copilot-message state data)
      ;; Copilot can recover, for example from a failed hook or model call. Its result says
      ;; whether the run failed; the error only explains a failure.
      "session.error" (assoc state :provider-error (if (#{"hook" "tool"} (:errorType data))
                                                     {:category :unknown}
                                                     (failure/facts data)))
      "result" (if (= 0 exitCode)
                 {:answer (get-in state [:message :text])}
                 {:failure (if (:provider-error state) "session error" "unsuccessful result")
                  :provider-error (:provider-error state)})
      state)))

(defn- copilot-session-id
  "Extract the main Copilot session ID from a session.start or result event."
  [{:keys [type agentId data sessionId]}]
  ;; Only the main session belongs in the report. The CLI repeats its ID on
  ;; the final result, where it is a top-level field.
  (when-not agentId
    (case type
      "session.start" (:sessionId data)
      "result" sessionId
      nil)))

(defn- copilot
  "Run one noninteractive GitHub Copilot CLI worker and return its trimmed final answer."
  [{:keys [repo] :as batch} prompt]
  ;; Piped stdin selects prompt mode and keeps the item off argv. The runner owns the push.
  ;; Keep path checks enabled. The push deny rule only matches the command.
  (let [proc (spawn! {:dir repo :in prompt :err :discard :shutdown p/destroy-tree}
                     batch
                     (argv batch nil))
        result (events proc copilot-event batch copilot-session-id uuid-pattern)]
    (final-answer! "copilot" proc
                   ;; Without a result event, an earlier error is the best explanation.
                   (cond-> result
                     (and (:provider-error result) (not (:failure result))) (assoc :failure "session error")))))

(defn- opencode
  "Run one noninteractive OpenCode CLI worker and return its trimmed final answer."
  [{:keys [repo] :as batch} prompt]
  ;; Keep the prompt off argv. Stream the events: tool output can be large and
  ;; both it and permission diagnostics on stderr may contain private data.
  (let [proc (spawn! {:dir repo :in prompt :err :discard :shutdown p/destroy-tree}
                     batch
                     (argv batch nil))]
    (final-answer! "opencode" proc
                   (events proc opencode-event batch #(or (:sessionID %) (get-in % [:part :sessionID]))
                           #"ses_[A-Za-z0-9]{8,64}"))))

(defn- claude-event
  "Reduce one Claude Code stream-json event, enforcing auto permission mode."
  [state {:keys [type subtype is_error result permissionMode rate_limit_info] :as event}]
  (cond
    ;; When auto mode is unavailable, Claude goes on in manual mode, which honors broad
    ;; permission rules that auto mode ignores. The first init can still say auto, with the
    ;; real mode in a status event right after it, so check every event that has a mode.
    (or permissionMode (= "init" subtype))
    (if (= "auto" permissionMode)
      (assoc state :auto? true)
      {:failure (or (:failure state) "auto mode is unavailable") :stop? true})

    ;; Warnings about approaching a limit are routine even on successful turns.
    (and (= "rate_limit_event" type) (not (:failure state)))
    (if (= "rejected" (:status rate_limit_info))
      ;; Claude can exit without a result. Save safe facts now in case it does.
      (let [limit {:errorType "rate_limit" :resetsAt (:resetsAt rate_limit_info)}]
        (assoc state :limit limit :provider-error (failure/facts limit)))
      (dissoc state :limit :provider-error))

    ;; Claude can end a turn while a background command runs, then continue with a new
    ;; turn and another result. The last result is the answer, but a later success must not
    ;; hide an error. Assistant text and tool output can quote READY, so they never count.
    (and (= "result" type) (not (:failure state)))
    (cond
      ;; An API error can say subtype "success", so is_error must be false as well. The
      ;; result text of an error is the provider's message.
      (not (and (false? is_error) (= "success" subtype)))
      (let [facts (failure/facts (merge (:limit state) event {:message result}))
            status (:http-status facts)]
        (assoc state :failure (if status (str "API status " status) "error result")
               :provider-error facts))
      (not (:auto? state)) (assoc state :failure "auto mode was not confirmed")
      :else (assoc (dissoc state :limit :provider-error) :answer (when (string? result) result)))

    :else state))

(defn- claude
  "Run one noninteractive Claude Code CLI worker and return its trimmed final answer."
  [{:keys [repo] :as batch} prompt]
  ;; Without a permission host, `none` denies what auto mode does not allow, so the run
  ;; cannot hang on a question. stream-json needs --verbose. The prompt goes on stdin.
  (let [proc (spawn! {:dir repo :in prompt :err :discard :shutdown p/destroy-tree}
                     batch
                     (argv batch nil))]
    (final-answer! "claude" proc (events proc claude-event batch :session_id uuid-pattern))))

(def ^:private antigravity-statuses
  ;; Only report documented Antigravity terminal statuses. The error field can contain provider data.
  #{"ERROR" "CANCELED" "INTERRUPTED" "INVALID" "WAITING" "RUNNING"})

(defn- antigravity-denial? [error]
  ;; agy 1.6.7 can include an allow rule with the target on stderr. Match the fixed
  ;; diagnostic only. Never search the transcript, tool parameters or tool output.
  (let [message (if (map? error) (:message error) error)]
    (and (string? message)
         (or (str/includes? message "that headless mode cannot prompt for, so it was auto-denied")
             (str/includes? message "that headless mode cannot prompt for, so they were auto-denied")
             (str/starts-with? message "Print mode: soft-denying tool confirmation ")
             (= message "headless soft-deny tool confirmation")
             (str/starts-with? message "tool call denied automatically: confirmation required")
             (str/starts-with? message "tool call denied: confirmation declined")))))

(defn- antigravity-step
  "Track the latest agent_response step by index. Commentary before a tool call is cleared
  once another step runs; checkpoint steps after the final response keep it."
  [{:keys [response] :as state} {:keys [step_index step_type text_delta tool_info] step-state :state}]
  (case step_type
    "agent_response"
    (if (integer? step_index)
      (let [same? (and response (= step_index (:index response)))
            text (if (string? text_delta) text_delta "")]
        (assoc state :response
               {:index step_index
                :text (if same? (str (:text response) text) text)
                :done? (= "DONE" step-state)}))
      (dissoc state :response))
    "tool"
    (let [error (:error tool_info)]
      (cond-> (dissoc state :response)
        (or (antigravity-denial? error)
            (and (string? (:type error))
                 (re-matches #"(?i)permission_denied|confirmation_declined" (:type error))))
        (assoc :denied? true)))
    "checkpoint" state
    (dissoc state :response)))

(defn- antigravity-result [state {:keys [status error] :as result}]
  (let [denied? (or (:denied? state) (antigravity-denial? error))]
    (if (= "SUCCESS" status)
      {:answer (when (get-in state [:response :done?]) (get-in state [:response :text]))
       :denied? denied?}
      ;; A canceled turn can report an explicit permission error even with exit 0.
      (let [facts (failure/facts result)]
        {:terminal-error (if (antigravity-statuses status) (str "status " status) "unsuccessful result")
         :provider-error (when (or (= "ERROR" status) (= :permission (:category facts))) facts)
         :denied? denied?}))))

(defn- antigravity-event
  "Reduce one Antigravity stream-json event into the running answer/failure state."
  [state {:keys [event step_update result]}]
  ;; result.response concatenates every agent_response step in the turn, including commentary
  ;; before tool calls. Keep only the last completed agent_response after any tool step and
  ;; wait for a SUCCESS result before accepting it.
  (cond
    (or (:failure state) (:terminal-error state)) state
    (contains? state :answer) {:failure "unexpected output after result"}
    :else
    (case event
      "step_update" (antigravity-step state step_update)
      "result" (antigravity-result state result)
      state)))

(defn- antigravity-session-id
  "Extract the Antigravity conversation ID from an init, step_update or result event."
  [{:keys [event conversation_id step_update result]}]
  (case event
    "init" conversation_id
    "step_update" (:conversation_id step_update)
    "result" (:conversation_id result)
    nil))

(def ^:private antigravity-auto-warning "warning: --mode auto is not available")

(defn- antigravity-stderr!
  "Drain agy's stderr concurrently. A soft denial allows recovery, but fallback from
  auto mode must stop the process immediately, even after a denial."
  [proc]
  (future
    (let [signal (volatile! nil)]
      (try
        ;; Decode with replacement: malformed UTF-8 on stderr must not fail the run, and no
        ;; stderr text is kept, printed or logged.
        (with-open [reader (io/reader (:err proc) :encoding "UTF-8")]
          (when (some (fn [line]
                        (when (antigravity-denial? line) (vreset! signal :denied))
                        (str/starts-with? line antigravity-auto-warning))
                      (line-seq reader))
            (vreset! signal :auto-unavailable)
            (p/destroy-tree proc)))
        (catch Exception _ nil))
      @signal)))

(defn- antigravity-outcome [{:keys [answer failure terminal-error denied? provider-error] :as result} stderr]
  ;; A soft denial can be followed by a valid final answer or an unrelated API failure.
  ;; Keep those outcomes, as well as local errors such as an unreadable event stream.
  (cond
    (or failure (not (str/blank? answer))) result
    (and (or denied? (= :denied stderr))
         (or (nil? provider-error) (#{:unknown :permission} (:category provider-error))))
    {:failure (str (when terminal-error (str terminal-error ", ")) "tool permission denied in print mode")
     :provider-error (assoc provider-error :category :permission)}
    terminal-error {:failure terminal-error :provider-error provider-error}
    :else {:failure "missing final answer. Check whether a tool needed confirmation in print mode"}))

(defn- antigravity
  "Run one noninteractive Antigravity CLI worker and return its trimmed final answer."
  [{:keys [repo] :as batch} prompt]
  ;; Stream-JSON input keeps the prompt off argv; closing stdin ends the session after one turn.
  ;; Read stderr alongside stdout: agy's init event reports the same permission_mode
  ;; ("request-review") with and without auto mode, so init cannot tell when agy fell back to
  ;; default mode; only the stderr warning can.
  (let [input (str (json/generate-string {:event "user" :message {:content prompt}}) "\n")
        proc (spawn! {:dir repo :in input :shutdown p/destroy-tree}
                     batch
                     (argv batch nil))
        stderr (antigravity-stderr! proc)
        result (events proc antigravity-event batch antigravity-session-id uuid-pattern)
        signal @stderr]
    ;; Wait for stderr to finish before accepting any answer: the warning can arrive or be read
    ;; after stdout's SUCCESS result, and it must win over effects of stopping the process.
    (if (= :auto-unavailable signal)
      (do @proc
          (failure! "antigravity run failed: auto mode is unavailable"))
      (final-answer! "antigravity" proc (antigravity-outcome result signal)))))

(defn run
  "Start one worker with the supplied item prompt and optional external skills."
  [{:keys [agent skills-dir repo scratch] :as batch} prompt]
  (when skills-dir (validate-skills! agent skills-dir [repo scratch]))
  (case agent
    "codex" (codex batch prompt)
    "claude" (claude batch prompt)
    "copilot" (copilot batch prompt)
    "opencode" (opencode batch prompt)
    "antigravity" (antigravity batch prompt)))
