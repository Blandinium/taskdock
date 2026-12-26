(ns taskdock.test-util
  "Temp workspaces and running the CLI, in-process or as real bb processes."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.server :as httpkit]
            [taskdock.cli :as cli]
            [taskdock.config :as config]))

(def repo-root (str (fs/absolutize ".")))

(defn temp-dir [] (str (fs/create-temp-dir {:prefix "taskdock-test-"})))

(defmacro with-isolated-config
  "Run body with a fresh user config and state folder, and workspace discovery starting in an
  empty temp folder, so a `.taskdock.edn` around the checkout (dog-fooding) is not found."
  [& body]
  `(let [d# (temp-dir)]
     (binding [config/*config-dir* (str (fs/path d# "cfg"))
               config/*state-dir* (str (fs/path d# "state"))
               config/*cwd* (str (fs/create-dirs (fs/path d# "cwd")))]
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

(def ^:private drafting?
  "True while run-approved makes its draft, so fake servers do not record those requests. An
  atom, not a binding: the server handles requests on its own threads."
  (atom false))

(defn draft-args
  "The args of the `ticket draft` or `mr draft` command for a write's args."
  [args]
  (let [[before [group & more]] (split-with (complement #{"ticket" "mr"}) (map str args))
        [head [_ _ & tail]] (split-with (complement #{"--approved"}) more)]
    (concat before [group "draft"] head tail)))

(defn draft-hash
  "The hash in the output of a draft, as text or --json, or nil."
  [out]
  (second (re-find #"(?:\nDraft hash: |\"draft-hash\":\")([0-9a-f]{12})" out)))

(defn run-approved
  "Run a write the way an agent does after a yes: when args have --approved but no --draft-hash,
  make the draft first and pass its hash. Any other command runs as it is. When there is no
  draft to approve, the write runs without a hash, so a test sees its own error."
  [& args]
  (let [args (map str args)
        hash (when (and (some #{"--approved"} args) (not-any? #{"--draft-hash" "approve"} args))
               (reset! drafting? true)
               (try (draft-hash (:out (apply run-cli (draft-args args))))
                    (finally (reset! drafting? false))))]
    (apply run-cli (concat args (when hash ["--draft-hash" hash])))))

(defn make-ws
  "A workspace in a temp folder. opts: :prefix, :config (merged into config.edn),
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
  ;; Run in an empty folder, so a `.taskdock.edn` around the checkout is not found.
  (p/process (apply bb-cmd args) {:out :string :err :string :extra-env env :dir (temp-dir)}))

(defn result [proc]
  (let [r @proc] {:exit (:exit r) :out (str/trim (:out r)) :err (str/trim (:err r))}))

;; ------------------------------------------------------------- fake HTTP servers

(defn fake-server
  "Start an http-kit server on a free localhost port. handler: request map -> response, where
  a response is a ring map, or [status body] with body a Clojure value sent as JSON (a string is
  sent as is). Returns {:url :requests (atom of {:method :uri :query :headers :body}) :stop}."
  [handler]
  (let [requests (atom [])
        srv (httpkit/run-server
             (fn [req]
               (let [body (some-> (:body req) slurp)
                     r {:method (:request-method req) :uri (:uri req) :query (:query-string req)
                        :headers (:headers req) :body body
                        :json (try (json/parse-string body true) (catch Exception _ nil))}]
                 (when-not @drafting? (swap! requests conj r))
                 (let [resp (handler r)]
                   (if (vector? resp)
                     (let [[status b headers] resp]
                       {:status status
                        :headers (merge {"Content-Type" "application/json"} headers)
                        :body (if (string? b) b (json/generate-string b))})
                     resp))))
             {:port 0 :ip "127.0.0.1" :legacy-return-value? false})]
    {:url (str "http://127.0.0.1:" (httpkit/server-port srv))
     :requests requests
     :stop #(httpkit/server-stop! srv)}))

(defmacro with-fake-server
  "Bind sym to a running fake-server for body, and stop it after."
  [[sym handler] & body]
  `(let [~sym (fake-server ~handler)]
     (try ~@body (finally ((:stop ~sym))))))

(defn query-params
  "A query string as a map of decoded params."
  [q]
  (into {} (for [kv (str/split (str q) #"&") :when (seq kv)
                 :let [[k v] (str/split kv #"=" 2)]]
             [(java.net.URLDecoder/decode k "UTF-8") (java.net.URLDecoder/decode (str v) "UTF-8")])))

(defn fixture
  "A recorded API response from test/resources/fixtures/<path>, parsed."
  [path]
  (json/parse-string (slurp (str (fs/path repo-root "test" "resources" "fixtures" path))) true))
