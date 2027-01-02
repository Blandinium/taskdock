(ns taskdock.hooks
  "Bounded, best-effort delivery of JSON events to local user commands.
  Callers choose the event, safe payload and user config key."
  (:require [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u])
  (:import [java.util.concurrent TimeUnit]))

(defn- execute! [cmd payload]
  ;; Resolve relative script arguments in the user's config folder, away from
  ;; the checkout. Do not copy the runner's credentials or session variables.
  (let [env (select-keys (System/getenv)
                         ["PATH" "HOME" "USERPROFILE" "SystemRoot" "TEMP" "TMP" "TMPDIR"
                          "LANG" "LC_ALL" "DISPLAY" "WAYLAND_DISPLAY" "XDG_RUNTIME_DIR"])
        proc (p/process (update cmd 0 fsx/expand-home)
                        {:dir (str (config/user-config-dir)) :env env
                         :in (str (json/generate-string payload) "\n") :in-enc "UTF-8"
                         :out :discard :err :discard :shutdown p/destroy-tree})
        ^Process child (:proc proc)]
    (try
      (if (.waitFor child 3 TimeUnit/SECONDS)
        (when-not (zero? (.exitValue child))
          (str "exited with status " (.exitValue child)))
        "timed out")
      (finally
        (when (p/alive? proc)
          (p/destroy-tree proc {:force true})
          (.waitFor child 1 TimeUnit/SECONDS))))))

(defn enabled?
  "Whether delivery is requested. Leave malformed commands to invoke! for a warning."
  [user-config k]
  (let [cmd (get user-config k)]
    (not (or (nil? cmd) (= [] cmd)))))

(defn invoke!
  "Send one JSON line on stdin to a configured argv vector. Missing, nil or
  empty vectors disable delivery. Warn without propagating hook failures."
  [user-config k payload]
  (let [cmd (get user-config k)]
    (when (enabled? user-config k)
      (when-let [warning (if (and (vector? cmd) (every? string? cmd)
                                  (not (str/blank? (first cmd))))
                           ;; Exceptions can include the command or private paths.
                           (try (execute! cmd payload)
                                (catch Exception _ "failed"))
                           "must be a vector of command arguments")]
        (u/warn! (str "warning: " (name k) " " warning))))))
