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
  "A file-backed workspace in a temp folder. opts: :prefix, :config (merged into config.edn)."
  [& [{:keys [prefix config]}]]
  (let [d (temp-dir)
        root (str (fs/path d "ws"))
        r (run-cli "init" root "--prefix" (or prefix "T"))]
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
