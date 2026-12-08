(ns taskdock.test-util
  "Temp workspaces and running the CLI, in-process or as real bb processes."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.cli :as cli]
            [taskdock.config :as config]))

(def repo-root (str (fs/absolutize ".")))

(defn temp-dir [] (str (fs/create-temp-dir {:prefix "taskdock-test-"})))

(defmacro with-isolated-config
  "Run body with a fresh user config and state folder."
  [& body]
  `(let [d# (temp-dir)]
     (binding [config/*config-dir* (str (fs/path d# "cfg"))
               config/*state-dir* (str (fs/path d# "state"))]
       ~@body)))

(defn run-cli
  "Run taskdock in-process. Returns {:exit :out :err}."
  [& args]
  (let [err (java.io.StringWriter.)
        exit (atom nil)
        out (with-out-str
              (binding [*err* err]
                (reset! exit (cli/run (map str args)))))]
    {:exit @exit :out (str/trim out) :err (str/trim (str err))}))

(defn make-ws
  "A file-backed workspace in a temp folder. opts: :prefix, :config (merged into config.edn),
  :name (register it under this name in the user config)."
  [& [{:keys [prefix config name]}]]
  (let [d (temp-dir)
        root (str (fs/path d "ws"))
        r (apply run-cli "init" root "--prefix" (or prefix "T") (when name ["--name" name]))]
    (assert (zero? (:exit r)) (pr-str r))
    (when config
      (let [cfile (str (fs/path root "config.edn"))
            cur (read-string (slurp cfile))]
        (spit cfile (pr-str (merge cur config)))))
    root))

(defn add!
  "Add an item; returns its id."
  [root title & args]
  (let [pf (str (fs/path (fs/parent root) (str "prompt-" (random-uuid) ".txt")))]
    (spit pf (str "Prompt for " title))
    (let [r (apply run-cli "add" "--root" root "--title" title "--prompt-file" pf args)]
      (assert (zero? (:exit r)) (pr-str r))
      (str/replace (str (fs/file-name (:out r))) #"\.md$" ""))))

(defn env
  "Env vars that point a spawned process at the user config and state folder this test has
  bound, so in-process and spawned commands see the same registry and sessions."
  []
  {"TASKDOCK_CONFIG_DIR" (str (config/user-config-dir)) "TASKDOCK_STATE_DIR" (str (config/state-dir))})

(defn wait-until
  "Call f every 50 ms until it returns truthy or ms pass; returns its last value. Tests may
  poll: they watch a process from outside, taskdock itself never does."
  [ms f]
  (let [end (+ (System/currentTimeMillis) ms)]
    (loop []
      (or (f) (when (< (System/currentTimeMillis) end) (Thread/sleep 50) (recur))))))

(defn queue-files
  "Names of the queue entries in a locks folder."
  [locks-dir]
  (let [d (fs/path locks-dir ".queue")]
    (if (fs/exists? d) (sort (map #(str (fs/file-name %)) (fs/list-dir d))) [])))

(defn windows? [] (str/starts-with? (str/lower-case (System/getProperty "os.name")) "windows"))
(defn mac? [] (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))

(defn arm-ms
  "How long a waiter needs to arm its file watcher before a release tests the event path.
  PowerShell alone takes 1-4 s to start on Windows."
  []
  (if (windows?) 7000 1500))

(defn bb-cmd
  "Command vector to run taskdock as a separate bb process."
  [& args]
  (into ["bb" "--classpath" (str (fs/path repo-root "src")) "--main" "taskdock.cli"] (map str args)))

(defn spawn
  "Start taskdock as a real process. env: extra env vars."
  [env & args]
  (p/process (apply bb-cmd args) {:out :string :err :string :extra-env env}))

(defn result [proc]
  (let [r @proc] {:exit (:exit r) :out (str/trim (:out r)) :err (str/trim (:err r))}))
