(ns taskdock.quota.probe
  "Read-only quota sources. Keep provider output inside the adapters. Never forward a
  diagnostic, RPC error, file name or JSON parser exception to the CLI."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u])
  (:import [java.time Instant]
           [java.util.concurrent TimeUnit]))

(defn- run-probe [argv read-response]
  ;; Bound the whole exchange, including a server that starts but never replies.
  ;; agy writes help to stderr. Discard stderr for every actual account read.
  (let [proc (p/process argv {:err (if (= "--help" (last argv)) :out :discard)
                              :shutdown p/destroy-tree})
        response (future (read-response proc))]
    (try
      (deref response 10000 ::timeout)
      (finally
        (when (p/alive? proc)
          (p/destroy-tree proc {:force true})
          (.waitFor ^Process (:proc proc) 1000 TimeUnit/MILLISECONDS))
        (future-cancel response)))))

(defn- send! [writer message]
  (.write writer (str (json/generate-string message) "\n"))
  (.flush writer))

(defn- json-object [s]
  ;; A concatenated log can start with a valid but out-of-date observation.
  (let [values (json/parsed-seq (java.io.StringReader. s) true)]
    (when (and (map? (first values)) (nil? (next values)))
      (first values))))

(defn- reply [reader id]
  ;; Notifications can arrive before either response, including during initialization.
  (loop []
    (when-let [line (.readLine reader)]
      (let [msg (json-object line)]
        (if (or (:method msg) (not= id (:id msg)))
          (recur)
          (when-not (:error msg) (:result msg)))))))

(defn- codex-response
  "Read the ChatGPT limits on a Codex app-server stdio connection. No thread or turn."
  [{:keys [in out]}]
  (with-open [writer (io/writer in :encoding "UTF-8")
              reader (io/reader out :encoding "UTF-8")]
    (send! writer {:id 1 :method "initialize"
                   :params {:clientInfo {:name "taskdock" :version "1.0"}}})
    (when (reply reader 1)
      (send! writer {:method "initialized"})
      (send! writer {:id 2 :method "account/rateLimits/read"})
      (reply reader 2))))

(defn- command-output [proc]
  (.close (:in proc))
  (let [s (slurp (:out proc) :encoding "UTF-8")]
    (when (zero? (:exit @proc)) s)))

(defn- agy []
  ;; Older versions may treat positional arguments as prompts. Require the subcommand
  ;; in top-level help before invoking it. Never fall back to print mode.
  (let [help (run-probe ["agy" "--help"] command-output)]
    (cond
      (= ::timeout help) ::timeout
      (not (re-find #"(?m)^\s+usage\s+" (or help ""))) ::unsupported
      :else (let [s (run-probe ["agy" "usage" "--json"] command-output)]
              (if (string? s) (json-object s) s)))))

(defn live
  "Read an account through its CLI. The caller handles offline mode before starting a process."
  [agent]
  (try
    (let [result (case agent
                   "codex" (run-probe ["codex" "app-server"] codex-response)
                   "antigravity" (agy))]
      (cond
        (= ::timeout result) {:reason "quota check timed out"}
        (= ::unsupported result) {:reason "agy usage is unavailable"}
        (map? result) {:value result :at (Instant/parse (u/utc-str))}
        :else {:reason "quota request failed"}))
    (catch Exception _ {:reason "CLI unavailable or invalid response"})))

(defn snapshot
  "Read only the file named by the user. Its modification time dates the observation."
  [file]
  (try
    (let [path (fs/file (fsx/expand-home file))]
      (when (and (fs/regular-file? path) (<= (fs/size path) 1048576))
        (let [at (.toInstant (fs/last-modified-time path))
              value (json-object (slurp path :encoding "UTF-8"))]
          (when value {:value value :at at}))))
    (catch Exception _ nil)))
