(ns taskdock.config
  "User config, workspace registry, finding the workspace, loading and checking config.

  Two configs: the user config (`~/.config/taskdock/config.edn`: the registry of named
  workspaces, a default workspace) and each workspace's own `config.edn` in its root (prefix,
  locks folder, resources, fields, adapters). A loaded workspace is the map `load-workspace`
  returns; most other namespaces take it as `ws`."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- places

;; An environment variable, with empty counted as unset.
(defn- env [k] (not-empty (System/getenv k)))

(def ^:dynamic *config-dir* "Override for tests." nil)
(def ^:dynamic *state-dir* "Override for tests." nil)
(def ^:dynamic *cwd*
  "Override for tests: the folder workspace discovery starts from. Without it, a test run in a
  checkout that has its own `.taskdock.edn` would find that workspace." nil)

(defn user-config-dir
  "The user config folder: a test override, then TASKDOCK_CONFIG_DIR, then the platform's
  usual place (XDG on Linux and macOS, %APPDATA% on Windows)."
  []
  (or (some-> *config-dir* fs/path)
      (some-> (env "TASKDOCK_CONFIG_DIR") fs/path)
      (if (u/windows?)
        (fs/path (or (env "APPDATA") (fs/path (fs/home) "AppData" "Roaming")) "taskdock")
        (fs/path (or (env "XDG_CONFIG_HOME") (fs/path (fs/home) ".config")) "taskdock"))))

(defn user-config-path [] (fs/path (user-config-dir) "config.edn"))

(defn state-dir
  "~/.local/state/taskdock, or %LOCALAPPDATA%\\taskdock on Windows. Holds per-machine state
  such as sessions; never shared between machines."
  []
  (or (some-> *state-dir* fs/path)
      (some-> (env "TASKDOCK_STATE_DIR") fs/path)
      (if (u/windows?)
        (fs/path (or (env "LOCALAPPDATA") (fs/path (fs/home) "AppData" "Local")) "taskdock")
        (fs/path (or (env "XDG_STATE_HOME") (fs/path (fs/home) ".local" "state")) "taskdock"))))

(defn read-edn-file
  "Read an EDN file; nil if missing. Fails with exit 1 when it does not parse."
  [p]
  (when (fs/exists? p)
    (try (edn/read-string (slurp (str p) :encoding "UTF-8"))
         (catch Exception e
           (u/fail! u/exit-error (str "cannot read " p ": " (ex-message e)))))))

(defn user-config
  "The user config map, or {} when there is no file."
  []
  (or (read-edn-file (user-config-path)) {}))

(defn registry
  "{name absolute-path-string} from the user config, in file order."
  ([] (registry (user-config)))
  ([ucfg]
   (into (array-map)
         ;; Relative paths in the registry are relative to the home folder.
         (map (fn [[n p]] [(str n) (str (fsx/resolve-path (fs/home) p))]))
         (:workspaces ucfg))))

;; ------------------------------------------------------------- defaults and checks

;; Coding agents taskdock knows. :background-wait says whether the agent can run a long
;; `start --wait` in the background and is told when it exits; the others get :max-block, the
;; longest a single blocking call may take, below the agent's own limit for one command.
;; Checked against the vendor docs on 2026-12-08 (see taskdock.agents/facts):
;; - Claude Code and opencode both run background commands and report when they end.
;; - Codex CLI polls a long command in windows of up to 5 min; Copilot CLI documents no limit.
;;   4 min stays inside both; the user overrides it in config if their agent allows more.
;; :prompt-flag is how `agent spawn` hands the first prompt to an interactive session: nil means
;; a positional argument (`claude "..."`, `codex "..."`); Copilot CLI takes `-i PROMPT` (`-p`
;; would run once and exit) and the opencode TUI `--prompt PROMPT` (vendor docs, 2026-12-08).
;; Antigravity CLI (`agy`, checked 2026-12-10, version 1.5.28): its docs say nothing about a
;; background shell command waking the session, nor about a limit on a foreground one, so it
;; waits in the foreground like Copilot; `-i PROMPT` keeps the session open (`-p` prints, exits).
(def default-agents
  {:claude {:cmd ["claude"] :background-wait true :max-block "9m"}
   :codex {:cmd ["codex"] :background-wait false :max-block "4m"}
   :copilot {:cmd ["copilot"] :background-wait false :max-block "4m" :prompt-flag "-i"}
   :opencode {:cmd ["opencode"] :background-wait true :max-block "90s" :prompt-flag "--prompt"}
   :antigravity {:cmd ["agy"] :background-wait false :max-block "4m" :prompt-flag "-i"}})

;; Every workspace config key with its default. The raw config is deep-merged over this, so
;; code can read any key without checking for nil. See templates/config-files.edn for what each
;; key means.
(def defaults
  {:id-prefix "T"
   :locks-dir "locks"
   :user {}
   :resources {:static [] :git-repos-under []}
   :versions {:token-regex "\\b\\d+\\.\\d+\\b" :from-resource []}
   :fields []
   :tickets {:adapter :none}
   :git-host {:adapter :none}
   :gates {}
   :done-at :commit
   :fairness :fifo
   :cache {:max-age "2m"}
   :notify-cmd nil
   :agent {}
   :agents default-agents})

;; Keys that may appear in a workspace config; others get an "unknown key" warning (a typo
;; should not silently do nothing).
(def known-keys (set (keys defaults)))

(defn- str-vec? [x] (and (vector? x) (every? string? x)))
(defn- opt-str? [x] (or (nil? x) (string? x)))
(defn- regex-ok? [s] (try (some? (re-pattern s)) (catch Exception _ false)))

(defn- field-defaults? [m]
  (and (map? m)
       (every? (fn [[field value]]
                 (and (string? field) (not (str/blank? field))
                      (or (string? value) (and (str-vec? value) (seq value)))))
               m)))

(defn- redmine-defaults? [m]
  (or (nil? m)
      (and (map? m)
           (every? (fn [[project defaults]]
                     (and (string? project) (map? defaults)
                          (field-defaults? (dissoc defaults :trackers))
                          (or (not (contains? defaults :trackers))
                              (let [trackers (:trackers defaults)]
                                (and (map? trackers) (every? string? (keys trackers))
                                     (every? field-defaults? (vals trackers)))))))
                   m))))

(defn- follow-ups? [opts]
  (or (nil? opts)
      (and (map? opts)
           (every? #{:allow-unattended :fields} (keys opts))
           (boolean? (get opts :allow-unattended false))
           (map? (get opts :fields {}))
           (every? (fn [[n v]]
                     (and (string? n) (not (str/blank? n)) (not (item/reserved-field? n))
                          (re-matches #"[^\r\n:*]+" n)
                          (string? v) (not (re-find #"[\r\n]" v))))
                   (:fields opts)))))

(def ^:private checks
  "[key-path predicate what-it-must-be]. Each check runs on the merged config, so a missing
  key is checked against its default (see `check`)."
  [[[:id-prefix] ids/valid-prefix? "1-8 ASCII letters"]
   [[:locks-dir] string? "a string"]
   [[:user] map? "a map"]
   [[:user :name] #(or (nil? %) (string? %)) "a string"]
   [[:user :by] #(or (nil? %) (and (string? %) (re-matches u/by-pattern %))) "a --by name ([A-Za-z0-9._-]{3,64})"]
   [[:resources] map? "a map"]
   [[:resources :static] #(or (nil? %) (str-vec? %)) "a vector of strings"]
   [[:resources :git-repos-under] #(or (nil? %) (str-vec? %)) "a vector of strings"]
   [[:resources :pattern] #(or (nil? %) (and (string? %) (regex-ok? %))) "a regex string"]
   [[:versions] map? "a map"]
   [[:versions :token-regex] #(or (nil? %) (and (string? %) (regex-ok? %))) "a regex string"]
   [[:versions :from-resource] #(or (nil? %) (and (vector? %) (every? (fn [r] (and (vector? r) (= 2 (count r)) (every? string? r) (regex-ok? (first r)))) %)))
    "a vector of [regex replacement] pairs"]
   [[:fields] vector? "a vector of maps"]
   [[:tickets] map? "a map"]
   [[:tickets :adapter] #{:none :jira :redmine :github :gitlab} ":none, :jira, :redmine, :github or :gitlab"]
   [[:tickets :base-url] opt-str? "a URL string"]
   [[:tickets :token-file] opt-str? "a path string"]
   [[:tickets :token-env] opt-str? "an env var name"]
   [[:tickets :token-cmd] #(or (nil? %) (str-vec? %)) "a vector of strings (a command)"]
   [[:tickets :text-format] #(contains? #{nil :plain :markdown} %) ":plain or :markdown"]
   [[:tickets :email] opt-str? "a string"]
   [[:tickets :email-cmd] #(or (nil? %) (str-vec? %)) "a vector of strings (a command)"]
   [[:tickets :deployment] #(contains? #{nil :cloud :datacenter} %) ":cloud or :datacenter (Jira)"]
   [[:tickets :query] #(or (nil? %) (string? %) (map? %)) "a string (Jira, GitHub) or a map (Redmine, GitLab)"]
   [[:tickets :group-by] #(contains? #{nil :version :project} %) ":version or :project"]
   [[:tickets :project-lines] #(or (nil? %)
                                   (and (map? %)
                                        (every? string? (keys %))
                                        (every? (fn [line] (and (string? line) (not (str/blank? line)))) (vals %))))
    "a map of project strings to non-blank line names"]
   [[:tickets :ref-regex] #(or (nil? %) (and (string? %) (regex-ok? %))) "a regex string"]
   [[:tickets :repo] opt-str? "owner/repo (GitHub)"]
   [[:tickets :project] opt-str? "group/project (GitLab)"]
   [[:tickets :in-progress-statuses] #(or (nil? %) (str-vec? %)) "a vector of status names (Redmine)"]
   [[:tickets :create :fields] redmine-defaults?
    "a map of project identifiers to custom field defaults, with optional :trackers overrides (Redmine only)"]
   [[:git-host] map? "a map"]
   [[:git-host :adapter] #{:none :gitlab :github} ":none, :gitlab or :github"]
   [[:git-host :base-url] opt-str? "a URL string"]
   [[:git-host :review-instructions] opt-str? "review instructions as text"]
   [[:git-host :token-file] opt-str? "a path string"]
   [[:git-host :token-env] opt-str? "an env var name"]
   [[:git-host :token-cmd] #(or (nil? %) (str-vec? %)) "a vector of strings (a command)"]
   [[:git-host :project-aliases] #(or (nil? %) (and (map? %) (every? string? (keys %)) (every? string? (vals %))))
    "a map of short name to group/project strings"]
   [[:git-host :project-namespace] #(or (nil? %) (and (string? %) (re-matches #"[\w.-]+(?:/[\w.-]+)*" %)))
    "a GitLab namespace such as group or group/subgroup"]
   [[:gates] map? "a map"]
   [[:done-at] #{:commit :push :mr-open :mr-merged :manual} ":commit, :push, :mr-open, :mr-merged or :manual"]
   [[:fairness] #{:fifo :none} ":fifo or :none"]
   [[:cache] map? "a map"]
   [[:notify-cmd] #(or (nil? %) (str-vec? %)) "nil or a vector of strings"]
   [[:agent] map? "a map"]
   [[:agent :follow-ups] follow-ups? "a map with optional boolean :allow-unattended and extra string :fields"]
   [[:agent :skills-dir] #(or (nil? %) (and (string? %) (not (str/blank? %)) (not (re-find #"[\r\n]" %)))) "a single-line path"]
   [[:agents] map? "a map"]])

(defn check-fields
  "Problems in :fields, as strings."
  [fields]
  (let [names (map :name fields)]
    (concat
     ;; One message per bad entry (the first problem found), then one per duplicated name.
     (keep-indexed (fn [i f]
                     (cond
                       (not (map? f)) (str ":fields " i ": must be a map")
                       (not (and (string? (:name f)) (not (str/blank? (:name f)))))
                       (str ":fields " i " :name: must be a non-empty string")
                       (item/reserved-field? (:name f))
                       (str ":fields " i " :name: \"" (:name f) "\" clashes with a built-in field")
                       (and (:values f) (not (str-vec? (:values f))))
                       (str ":fields " i " :values: must be a vector of strings")
                       (and (:default f) (not (string? (:default f))))
                       (str ":fields " i " :default: must be a string")))
                   fields)
     (->> names (filter string?) (map str/lower-case) frequencies
          (keep (fn [[n c]] (when (> c 1) (str ":fields: \"" n "\" is defined " c " times"))))))))

(defn check
  "Check a raw workspace config. Returns {:errors [...] :warnings [...]}."
  [raw]
  (if-not (map? raw)
    {:errors ["config.edn must hold one map"] :warnings []}
    (let [merged (merge defaults raw)
          errors (concat
                  (keep (fn [[path ok? what]]
                          ;; A nested check such as [:user :by] only runs when the user wrote
                          ;; the top key. Top-level checks always run.
                          (let [present? (or (contains? raw (first path))
                                             (= 1 (count path)))
                                v (get-in merged path)]
                            (when (and present? (not (ok? v)))
                              (str (str/join " " path) ": must be " what ", got " (pr-str v)))))
                        checks)
                  (when (vector? (:fields merged)) (check-fields (:fields merged))))
          warnings (keep (fn [k]
                           (cond
                             (known-keys k) nil
                             ;; Older configs (from `init` before ticket-backed workspaces were
                             ;; dropped) carry `:items :files`; say why it is gone.
                             (= k :items) "config key :items is gone (every workspace is file-backed): delete the line"
                             :else (str "unknown config key " k " (ignored)")))
                         (keys raw))]
      {:errors (vec errors) :warnings (vec warnings)})))

;; ------------------------------------------------------------- finding the workspace

(defn- find-up
  "The first fname in dir or one of its parents, or nil."
  [dir fname]
  (loop [d (fs/absolutize dir)]
    (when d
      (let [f (fs/path d fname)]
        (if (fs/exists? f) f (recur (fs/parent d)))))))

(defn- by-name
  "The registry entry n as a found workspace; fails with the registered names if n is unknown.
  how is the rule that named it, for the error and for `config show`."
  [ucfg n how]
  (if-let [p (get (registry ucfg) n)]
    {:root p :name n :rule how}
    (u/fail! u/exit-error (str "unknown workspace \"" n "\" (" how "). Registered: "
                               (str/join ", " (keys (registry ucfg)))))))

(defn find-workspace
  "Which workspace a command runs in, and which rule chose it.
  Returns {:root abs-path-string :name name-or-nil :rule text} or nil.
  The first rule that applies wins: --root, --workspace, env TASKDOCK_ROOT, env
  TASKDOCK_WORKSPACE, a `.taskdock.edn` in this folder or a parent, the user's default."
  [{:keys [root workspace]} ucfg]
  (let [cwd (or (some-> *cwd* fs/path) (fs/cwd))]
    (cond
      root {:root (str (fsx/resolve-path cwd root)) :rule "--root"}
      workspace (by-name ucfg workspace "--workspace")
      (env "TASKDOCK_ROOT") {:root (str (fsx/resolve-path cwd (env "TASKDOCK_ROOT")))
                             :rule "env TASKDOCK_ROOT"}
      (env "TASKDOCK_WORKSPACE") (by-name ucfg (env "TASKDOCK_WORKSPACE") "env TASKDOCK_WORKSPACE")
      :else
      ;; A `.taskdock.edn` in a code checkout points at the workspace its agents use. A
      ;; relative :root in it is relative to the file, not to the current folder.
      (if-let [f (find-up cwd ".taskdock.edn")]
        (let [m (read-edn-file f)
              rule (str f)]
          (cond
            (:root m) {:root (str (fsx/resolve-path (fs/parent f) (:root m))) :rule rule}
            (:workspace m) (by-name ucfg (:workspace m) rule)
            :else (u/fail! u/exit-error (str f ": needs {:root \"...\"} or {:workspace \"...\"}"))))
        (when-let [d (:default-workspace ucfg)]
          (by-name ucfg d "user config :default-workspace"))))))

(defn workspace-name
  "The registry name of root, else its folder name."
  [ucfg root]
  (or (some (fn [[n p]] (when (= (str (fs/normalize (fs/absolutize p))) (str root)) n))
            (registry ucfg))
      (str (fs/file-name root))))

;; ------------------------------------------------------------- loading

(defn deep-merge
  "Merge maps recursively; for anything else b wins. Lets a config set one nested key, such as
  [:versions :token-regex], and keep the other defaults."
  [a b]
  (if (and (map? a) (map? b)) (merge-with deep-merge a b) b))

(defn load-workspace
  "Load the workspace at root. Returns {:root Path :name :config :raw :config-file :locks-dir Path
  :warnings [...]}. Fails with exit 1 on a bad config."
  ([root] (load-workspace root (user-config) nil))
  ([root ucfg found]
   (let [root (fs/normalize (fs/absolutize root))
         cfile (fs/path root "config.edn")
         raw (or (read-edn-file cfile) {})
         {:keys [errors warnings]} (check raw)]
     (when (seq errors)
       (u/fail! u/exit-error (str cfile ": " (str/join "; " errors))))
     (let [cfg (deep-merge defaults raw)]
       {:root root
        :name (or (:name found) (workspace-name ucfg root))
        :rule (:rule found)
        :config cfg
        :raw raw
        :config-file (when (fs/exists? cfile) cfile)
        :locks-dir (fsx/resolve-path root (:locks-dir cfg))
        :warnings warnings}))))

(defn prefix
  "The workspace's id prefix, upper case."
  [ws]
  (str/upper-case (get-in ws [:config :id-prefix] "T")))

;; ------------------------------------------------------------- resources
;; A resource is anything two agents must not use at once: a test server, a repo checkout, a
;; database. Its name is the name of its lock. Names must be known, so a typo does not create
;; a lock nobody else ever takes.

(defn- git-repos-under
  "[name path] of each git checkout directly in dir, name in lower case. Each is a resource, so
  adding a checkout needs no config change."
  [dir]
  (let [d (fsx/expand-home dir)]
    (->> (fsx/list-dirs d)
         (filter #(fs/exists? (fs/path % ".git")))
         (map (juxt #(str/lower-case (str (fs/file-name %))) str)))))

(defn shared-resources
  "The :resources map in <locks>/resources.edn, or {}. Workspaces that share a locks folder
  share this list, so they agree on resource names."
  [locks-dir]
  (or (read-edn-file (fs/path locks-dir "resources.edn")) {}))

(defn resource-spec
  "The union of the workspace :resources and the shared list. {:names #{...} :patterns [re...]}."
  [ws]
  (let [own (get-in ws [:config :resources])
        shared (shared-resources (:locks-dir ws))
        specs [own shared]]
    {:names (set (concat (mapcat #(map str/lower-case (:static %)) specs)
                         (map first (mapcat #(mapcat git-repos-under (:git-repos-under %)) specs))))
     :patterns (vec (keep #(some-> (:pattern %) re-pattern) specs))}))

(defn repo-dirs
  "{name path} of the repo resources: the checkouts under :git-repos-under, in the workspace
  config and the shared list. When two folders hold a checkout of the same name, the first wins:
  they are one resource."
  [ws]
  (let [specs [(get-in ws [:config :resources]) (shared-resources (:locks-dir ws))]]
    (reduce (fn [m [n p]] (if (contains? m n) m (assoc m n p)))
            {}
            (mapcat #(mapcat git-repos-under (:git-repos-under %)) specs))))

(defn known-resource?
  "true when name is in the spec, by name or by pattern. Case is ignored."
  [{:keys [names patterns]} name]
  (let [n (str/lower-case name)]
    (or (contains? names n)
        (boolean (some #(re-matches % n) patterns)))))

(defn check-resources!
  "Lower-case names, fail with exit 1 on an unknown one."
  [ws names]
  (let [spec (resource-spec ws)
        names (mapv (comp str/lower-case str/trim) names)
        bad (remove #(known-resource? spec %) names)]
    (when (seq bad)
      (u/fail! u/exit-error (str "unknown resource: " (str/join ", " bad)
                                 ". Known: " (str/join ", " (sort (:names spec)))
                                 (when (seq (:patterns spec))
                                   (str " (and names matching " (str/join " " (map str (:patterns spec))) ")")))))
    names))

(defn check-checkout!
  "Validate a Checkout value: must be \"none\" or a configured repo resource name in
  `repo-dirs` (case-insensitive). Returns the normalized lower-case value, or fails with
  exit 1."
  [ws value]
  (let [s (str value)]
    (when (re-find #"[\r\n]" s)
      (u/fail! u/exit-error "Checkout is one line"))
    (let [v (str/lower-case (str/trim s))]
      (when (str/blank? v)
        (u/fail! u/exit-error "Checkout cannot be empty"))
      (if (= "none" v)
        "none"
        (let [repos (repo-dirs ws)]
          (if (contains? repos v)
            v
            (u/fail! u/exit-error
                     (str "unknown checkout: " v ". Use none"
                          (if (seq repos)
                            (str " or a configured repo resource: " (str/join ", " (sort (keys repos))))
                            " (no git repos configured in :git-repos-under)")))))))))

;; ------------------------------------------------------------- one filesystem

(defn check-filesystem-read-only!
  "Check the volume of the locks folder or its nearest existing parent without creating it."
  [{:keys [root locks-dir]}]
  (let [dir (first (filter fs/exists? (take-while some? (iterate fs/parent locks-dir))))]
    (when-not (and dir (fsx/same-file-store? root dir))
      (u/fail! u/exit-manual
               (str "workspace " root " and locks folder " locks-dir
                    " are on different file systems. Put them on one local file system (:locks-dir in config.edn).")))
    (when (fsx/network-fs? dir)
      (u/warn! (str "warning: " locks-dir " is on a network file system ("
                    (fsx/fs-type dir) "): locks are not reliable there.")))))

(defn check-filesystem!
  "Ensure the locks folder exists on the workspace volume for atomic moves and exclusive creation."
  [ws]
  (fsx/ensure-dir! (:locks-dir ws))
  (check-filesystem-read-only! ws))
