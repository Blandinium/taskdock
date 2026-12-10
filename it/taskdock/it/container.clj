(ns taskdock.it.container
  "Containers for the live adapter tests (it/README.md), with Docker or podman.

  Only commands both engines share are used: run, port, exec, logs, rm. TASKDOCK_CONTAINER
  picks the engine (`docker` or `podman`); otherwise the first one found on PATH. A test waits
  for readiness by polling a health URL with a timeout, never with a fixed sleep."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http]
            [babashka.process :as p]
            [clojure.string :as str]))

(defn engine
  "The container command to use: TASKDOCK_CONTAINER, else docker, else podman."
  []
  (or (not-empty (System/getenv "TASKDOCK_CONTAINER"))
      (some #(when (fs/which %) %) ["docker" "podman"])
      (throw (ex-info "no docker or podman on PATH (or set TASKDOCK_CONTAINER)" {}))))

(defn sh!
  "Run the engine with args; returns trimmed stdout, throws with stderr on failure."
  [& args]
  (let [r (apply p/sh (engine) (map str args))]
    (when-not (zero? (:exit r))
      (throw (ex-info (str (engine) " " (first args) " failed: " (str/trim (str (:err r)))) {})))
    (str/trim (:out r))))

(defn run!
  "Start a detached container named name from image, publishing container-port on a free
  localhost port. extra: more `run` args (env, memory). Returns {:name :url}."
  [name image container-port & [extra]]
  ;; A leftover from an aborted run would make the name clash.
  (p/sh (engine) "rm" "-f" name)
  (apply sh! (concat ["run" "-d" "--name" name "-p" (str "127.0.0.1::" container-port)] extra [image]))
  (let [port (last (str/split (first (str/split-lines (sh! "port" name container-port))) #":"))]
    {:name name :url (str "http://127.0.0.1:" port)}))

(defn exec!
  "Run a shell command inside the container; returns stdout."
  [name cmd]
  (sh! "exec" name "sh" "-c" cmd))

(defn rm! [name] (p/sh (engine) "rm" "-f" name))

(defn wait-ready!
  "Poll url until it answers 200 (or ok? on the response), or fail after timeout-s seconds.
  Polling here is fine: it is a test waiting for a server to boot, not taskdock waiting."
  [url timeout-s & [ok?]]
  (let [ok? (or ok? #(= 200 (:status %)))
        end (+ (System/currentTimeMillis) (* 1000 timeout-s))]
    (loop []
      (let [r (try (http/get url {:throw false :timeout 5000}) (catch Exception _ nil))]
        (cond
          (and r (ok? r)) true
          (> (System/currentTimeMillis) end) (throw (ex-info (str url " not ready after " timeout-s " s") {}))
          :else (do (Thread/sleep 2000) (recur)))))))
