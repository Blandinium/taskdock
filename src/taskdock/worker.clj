(ns taskdock.worker
  "Noninteractive CLIs for agent run. Each invocation gets a fresh session and returns
  only the worker's final answer. The batch runner verifies that answer against Git."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn validate!
  "Check both new plans and saved settings before the runner claims an item."
  [{:keys [agent reasoning]}]
  (case agent
    "codex" (when (and (some? reasoning) (not (#{"low" "medium" "high" "xhigh"} reasoning)))
              (u/fail! u/exit-error "bad --reasoning"))
    "opencode" (when (some? reasoning)
                 (u/fail! u/exit-error "--reasoning is only supported for codex"))
    (u/fail! u/exit-error "agent run supports codex and opencode")))

(defn- failure! [message]
  ;; Only runner-generated messages may cross the process boundary into run state.
  (u/fail! u/exit-error message {::failure message}))

(defn- codex-session!
  "Read all of Codex's stdout and save the session ID. The answer comes from the -o file, so
  a line that is not JSON must never stop a running worker."
  [proc {:keys [on-session]}]
  (with-open [reader (io/reader (:out proc) :encoding "UTF-8")]
    (reduce (fn [recorded? line]
              ;; Once the ID is saved, only drain: a full pipe would block Codex.
              (or recorded?
                  (let [event (try (json/parse-string line true) (catch Exception _ nil))
                        id (when (and (map? event) (= "thread.started" (:type event))) (:thread_id event))]
                    (when (and on-session (string? id)
                               (re-matches #"[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}" id))
                      (on-session id)
                      true))))
            false (line-seq reader))))

(defn- events [proc batch step]
  ;; Save the first native session ID as soon as it arrives, even if the worker
  ;; later exits abnormally. Never forward a transcript or a parser diagnostic.
  (let [recorded (volatile! false)]
    (try
      (with-open [reader (io/reader (:out proc) :encoding "UTF-8")]
        (reduce (fn [state event]
                  (when (and (:on-session batch) (not @recorded))
                    (let [id (or (:sessionID event) (get-in event [:part :sessionID]))]
                      (when (and (string? id) (re-matches #"ses_[A-Za-z0-9]{8,64}" id))
                        ((:on-session batch) id)
                        (vreset! recorded true))))
                  (step state event)) nil (json/parsed-seq reader true)))
      (catch Exception _
        (when (p/alive? proc) (p/destroy-tree proc))
        {:failure "invalid JSON or unreadable output"}))))

(defn- codex [{:keys [repo reasoning] :as batch} prompt]
  (let [out (fs/create-temp-file)]
    (try
      (let [args (concat ["codex" "exec" "--approve-for-me"]
                         (when reasoning ["-c" (str "model_reasoning_effort=" (pr-str reasoning))])
                         ["-o" (str out) "--json" "-"])
            proc (apply p/process {:dir repo :in prompt :err :discard :shutdown p/destroy-tree} args)
            _ (try (codex-session! proc batch)
                   ;; Without a reader or a checkpoint the run cannot continue. Do not
                   ;; leave Codex running behind it.
                   (catch Exception _
                     (p/destroy-tree proc)
                     (failure! "could not read codex output or save its session")))
            exit (:exit @proc)]
        (when-not (zero? exit) (failure! (str "codex exec failed with exit " exit)))
        (str/trim (fsx/read-text out)))
      (finally (fsx/delete! out)))))

(def ^:private opencode-errors
  ;; Only print known OpenCode error types. Other event fields can contain provider data.
  #{"aborted" "provider.auth" "provider.budget-limit" "provider.content-filter"
    "provider.error" "provider.internal" "provider.invalid-output" "provider.invalid-request"
    "provider.no-route" "provider.quota" "provider.rate-limit" "provider.timeout"
    "provider.transport" "provider.unknown" "provider.unsupported-operation"})

(defn- opencode-event [step {:keys [type part error]}]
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
      "error" {:failure (or (opencode-errors (:type error)) "unknown error")}
      nil)))

(defn- opencode [{:keys [repo] :as batch} prompt]
  ;; Keep the prompt off argv. Stream the events: tool output can be large and
  ;; both it and permission diagnostics on stderr may contain private data.
  (let [proc (p/process {:dir repo :in prompt :err :discard :shutdown p/destroy-tree}
                        "opencode" "run" "--standalone" "--format" "json")
        result (events proc batch opencode-event)
        exit (:exit @proc)
        failure (or (:failure result)
                    (when (and (zero? exit) (str/blank? (:answer result))) "missing final answer"))]
    (when (or failure (not (zero? exit)))
      (failure! (str "opencode run failed"
                     (when-not (zero? exit) (str " with exit " exit))
                     (when failure (str ": " failure)))))
    (str/trim (:answer result))))

(defn run
  "Start one worker in the saved checkout with the supplied item prompt."
  [{:keys [agent] :as batch} prompt]
  (case agent
    "codex" (codex batch prompt)
    "opencode" (opencode batch prompt)))
