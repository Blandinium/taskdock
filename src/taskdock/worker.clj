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

(defn- codex [{:keys [repo reasoning]} prompt]
  (let [out (fs/create-temp-file)]
    (try
      (let [args (concat ["codex" "exec" "--approve-for-me"]
                         (when reasoning ["-c" (str "model_reasoning_effort=" (pr-str reasoning))])
                         ["-o" (str out) "-"])
            r @(apply p/process {:dir repo :in prompt :out :discard :err :inherit
                                 :shutdown p/destroy-tree} args)]
        (when-not (zero? (:exit r)) (u/fail! u/exit-error "codex exec failed"))
        (str/trim (fsx/read-text out)))
      (finally (fsx/delete! out)))))

(defn- opencode-event [step {:keys [type part]}]
  ;; A tool step can quote READY in its text or output. Only a final assistant
  ;; step that stopped normally can confirm the result.
  (case type
    "step_start" {:message (:messageID part)}
    "text" (when (and (:message step) (= (:message step) (:messageID part))
                      (string? (:text part)))
             (update step :text str (:text part)))
    "step_finish" (when (and (:text step) (= (:message step) (:messageID part))
                             (= "stop" (:reason part)))
                    {:answer (:text step)})
    "error" (u/fail! u/exit-error "opencode run failed")
    "reasoning" step
    nil))

(defn- opencode [{:keys [repo]} prompt]
  ;; Keep the prompt off argv. Stream the events: tool output can be large and
  ;; both it and permission diagnostics on stderr may contain private data.
  (let [proc (p/process {:dir repo :in prompt :err :discard :shutdown p/destroy-tree}
                        "opencode" "run" "--standalone" "--format" "json")
        result (try
                 (with-open [reader (io/reader (:out proc) :encoding "UTF-8")]
                   (reduce opencode-event nil (json/parsed-seq reader true)))
                 (catch Exception _
                   ;; A JSON parser error may include a fragment of the worker transcript.
                   (when (p/alive? proc) (p/destroy-tree proc))
                   nil))]
    (when-not (and (zero? (:exit @proc)) (:answer result))
      (u/fail! u/exit-error "opencode run failed or missing final answer"))
    (str/trim (:answer result))))

(defn run
  "Start one worker in the saved checkout with the supplied item prompt."
  [{:keys [agent] :as batch} prompt]
  (case agent
    "codex" (codex batch prompt)
    "opencode" (opencode batch prompt)))
