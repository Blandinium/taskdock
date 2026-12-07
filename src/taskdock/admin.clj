(ns taskdock.admin
  "Workspace commands: init, config, doctor, import; the workspace AGENTS.md."
  (:require [babashka.fs :as fs]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.gates :as gates]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

;; *file* is only bound while the namespace loads, so keep it for later.
(def ^:private this-file *file*)

(defn templates-dir
  "The templates folder: TASKDOCK_TEMPLATES, else `templates/` next to `src/` in this checkout."
  []
  (or (some-> (System/getenv "TASKDOCK_TEMPLATES") fs/path)
      ;; src/taskdock/admin.clj -> <repo>/templates
      (fs/path (-> this-file fs/path fs/absolutize fs/parent fs/parent fs/parent) "templates")))

(defn template
  "The text of a template file. A missing one means a broken install: exit 4."
  [name]
  (let [p (fs/path (templates-dir) name)]
    (if (fs/exists? p)
      (slurp (str p) :encoding "UTF-8")
      (u/fail! u/exit-manual (str "template missing: " p)))))

(defn fill
  "Replace each `{{key}}` in text with its value from m."
  [text m]
  (reduce (fn [t [k v]] (str/replace t (str "{{" (name k) "}}") (str v))) text m))

;; ------------------------------------------------------------- AGENTS.md

(defn- agents-table
  "The per-agent table in the workspace AGENTS.md: how each agent waits for locks and gets a
  session id. Agents that can wait in the background block in one call; the others loop on a
  timeout shorter than their own tool timeout."
  [cfg]
  (str "| Agent | Wait for locks | Session id |\n|---|---|---|\n"
       (str/join "\n"
                 (map (fn [[k {:keys [background-wait max-block]}]]
                        (str "| " (name k) " | "
                             (if background-wait
                               "`taskdock start ITEM --wait` as a background command; you are woken when it exits"
                               (str "foreground loop: `taskdock start ITEM --wait --timeout " (or max-block "9m")
                                    "`, run again while it exits 2"))
                             " | `taskdock session new --agent " (name k) "` |"))
                      (:agents cfg)))))

(defn agents-md
  "The workspace AGENTS.md, filled from config: gate lists, the agent table, when work counts
  as done, extra fields."
  [ws]
  (let [cfg (:config ws)
        g (gates/effective (:gates cfg))
        gate-list (fn [gs] (str/join "\n" (map #(str "- `" (name (:id %)) "`: " (:desc %)) gs)))
        fields (:fields cfg)]
    (fill (template "AGENTS.md")
          {:kind (if (config/files? ws) "file-backed" "ticket-backed")
           :prefix (config/prefix ws)
           :user (or (get-in cfg [:user :name]) "the user")
           :grantable (str/join ", " (map #(str "`" (name %) "`") (:grantable g)))
           :approval (gate-list (:approval g))
           :forbidden (gate-list (:forbidden g))
           :agents (agents-table cfg)
           :done-at (case (:done-at cfg)
                      :mr-open "Code work is done when its merge request is open, not when it merges. Review remarks are new work."
                      :mr-merged "Code work is done when its merge request is merged."
                      :manual "The item's \"Done when\" line says when the work is done.")
           :fields (if (seq fields)
                     (str "\nExtra fields: "
                          (str/join "; " (map (fn [f] (str (:name f)
                                                           (when (:required f) " (required)")
                                                           (when (:values f) (str ": one of " (str/join ", " (:values f))))
                                                           (when (:default f) (str ", default " (:default f)))))
                                              fields))
                          ". Give them with `--field NAME=VALUE`.")
                     "")})))

;; ------------------------------------------------------------- init

(defn- register!
  "Add n -> root to the user config's registry (and make it the default if there is none).
  Fails if n is taken by another folder. Returns the user config path."
  [n root]
  (let [p (config/user-config-path)
        ucfg (config/user-config)
        cur (get (config/registry ucfg) n)]
    (when (and cur (not= cur (str root)))
      (u/fail! u/exit-error (str "workspace name " n " is already registered for " cur)))
    ;; Rewriting with pprint drops comments in the user config. Acceptable for now: the file
    ;; is ours to write, and an existing entry is left alone.
    (when-not cur
      (fsx/ensure-dir! (fs/parent p))
      (fsx/atomic-write! p (with-out-str
                             (pp/pprint (cond-> (assoc-in ucfg [:workspaces n] (str root))
                                          (not (:default-workspace ucfg)) (assoc :default-workspace n))))))
    p))

(defn init
  "Create a workspace in DIR: the state folders, config.edn, the agent instruction files and an
  example block. With --force, an existing folder gets only the parts it lacks; no file that
  exists is overwritten."
  [ctx]
  (let [{:keys [opts args]} ctx
        dir (or (first args) (u/fail! u/exit-error "missing DIR"))
        root (fsx/resolve-path (fs/cwd) dir)
        prefix (str/upper-case (or (:prefix opts) "T"))
        kind (keyword (or (:items opts) "files"))]
    (when-not (ids/valid-prefix? prefix) (u/fail! u/exit-error "--prefix: 1-8 ASCII letters"))
    (when-not (#{:files :tickets} kind) (u/fail! u/exit-error "--items: files or tickets"))
    (when (= kind :tickets) (u/fail! u/exit-error "ticket-backed workspaces are not built yet (phase 4)"))
    (when (and (fs/exists? root) (seq (fs/list-dir root)) (not (:force opts)))
      (u/fail! u/exit-error (str root " is not empty; use --force to add the missing parts")))
    ;; Registered workspaces must not share a prefix: ids then name their workspace.
    (when-let [n (:name opts)]
      (when-let [other (some (fn [[wn p]]
                               (when (and (not= wn n) (fs/exists? p))
                                 (let [w (config/load-workspace p)]
                                   (when (= (config/prefix w) prefix) wn))))
                             (config/registry))]
        (u/fail! u/exit-error (str "workspace " other " already uses prefix " prefix ": pick another --prefix"))))
    (fsx/ensure-dir! root)
    ;; The login name goes into the config template as :user :by; fall back to a placeholder
    ;; when it would not be a valid --by.
    (let [user (or (System/getenv "USER") (System/getenv "USERNAME") "alice")
          user (if (re-matches u/by-pattern user) user "alice")
          written (atom [])
          ;; Write a file under root unless it exists, and note it for the output.
          write! (fn [rel text]
                   (let [p (apply fs/path root rel)]
                     (when-not (fs/exists? p)
                       (fsx/ensure-dir! (fs/parent p))
                       (fsx/atomic-write! p text)
                       (swap! written conj (str (apply fs/path rel))))))]
      (doseq [d ["open" "in-progress" "blocked" "done" "dropped" "ids" "blocks"]]
        (fsx/ensure-dir! (fs/path root d)))
      (write! ["config.edn"] (fill (template "config-files.edn") {:prefix prefix :user user}))
      ;; Load the config just written: AGENTS.md is filled from it.
      (let [ws (config/load-workspace root)]
        (fsx/ensure-dir! (:locks-dir ws))
        (write! ["AGENTS.md"] (agents-md ws))
        (write! ["CLAUDE.md"] (template "CLAUDE.md"))
        (write! [".github" "copilot-instructions.md"] (template "copilot-instructions.md"))
        (write! ["blocks" "example.md"] (template "blocks/example.md"))
        (config/check-filesystem! ws)
        (let [reg (when-let [n (:name opts)] (register! n root))]
          {:text (str "workspace " root
                      (when (seq @written) (str "\nwrote: " (str/join ", " @written)))
                      (when reg (str "\nregistered as " (:name opts) " in " reg)))
           :data {:root (str root) :written @written :registered (:name opts)}})))))

;; ------------------------------------------------------------- config

(defn show-config
  "`taskdock config`: which workspace, chosen by which rule, and every config value with where
  it came from (the config file or the default)."
  [ctx]
  (let [ws (cmd/ws! ctx)
        raw (:raw ws)
        src (fn [k] (if (contains? raw k) (str (:config-file ws)) "default"))
        cfg (:config ws)
        rows (map (fn [k] [(str k) (pr-str (get cfg k)) (src k)]) (sort (keys cfg)))]
    {:text (str/join "\n"
                     (concat [(str "workspace: " (:name ws) " (" (:root ws) ")")
                              (str "chosen by: " (:rule ws))
                              (str "config file: " (or (:config-file ws) "none (defaults)"))
                              (str "user config: " (config/user-config-path)
                                   (when-not (fs/exists? (config/user-config-path)) " (missing)"))
                              (str "locks folder: " (:locks-dir ws))
                              (str "state folder: " (config/state-dir))
                              ""]
                             (map (fn [[k v s]] (str k " " v "   ; " s)) rows)))
     :data {:workspace (:name ws) :root (str (:root ws)) :rule (:rule ws)
            :config-file (some-> (:config-file ws) str) :user-config (str (config/user-config-path))
            :locks-dir (str (:locks-dir ws))
            :values (into {} (map (fn [k] [k {:value (get cfg k) :from (src k)}]) (keys cfg)))}}))

;; ------------------------------------------------------------- doctor

(defn- problems-files
  "Every problem doctor finds in a file-backed workspace, as {:level :msg} maps. Levels:
  :error (exit 4), :fixable (an error --fix repairs), :warn and :info (exit 0)."
  [ws]
  (let [entries (files/item-entries ws)
        prefix (config/prefix ws)
        ;; [entry item] pairs; the item is nil if the file vanished while we read.
        loaded (map (fn [e] [e (files/load-entry ws e)]) entries)
        items (keep second loaded)
        lookup (cmd/lookup-fn items)
        spec (config/resource-spec ws)
        defs (cmd/field-defs ws)
        def-names (set (map (comp str/lower-case :name) defs))
        markers (set (files/marker-ids ws))
        locks (lock/list-locks (:locks-dir ws))]
    (concat
     ;; duplicate ids
     (->> entries (group-by :file-id) (filter #(> (count (val %)) 1))
          (map (fn [[id es]] {:level :error :msg (str "duplicate id " id ": " (str/join ", " (map (comp str :path) es)))})))
     ;; ids with another prefix, unparsable items, header mismatch
     (mapcat (fn [[e it]]
               (let [k (ids/parse-key (:file-id e))]
                 (cond-> []
                   (not (and k (= :file (:kind k)) (= (str (:project k) (:num k)) (:file-id e))))
                   (conj {:level :error :msg (str (:path e) ": file name is not an id like " prefix "12")})
                   (and k (= :file (:kind k)) (not= prefix (:project k)))
                   (conj {:level :error :msg (str (:path e) ": id has prefix " (:project k) ", this workspace uses " prefix)})
                   (:parse-error it) (conj {:level :error :msg (str (:path e) ": " (:parse-error it))})
                   (and (:header-id it) (not= (:header-id it) (:file-id e)))
                   (conj {:level :error :msg (str (:path e) ": header says " (:header-id it) ", file name says " (:file-id e))})
                   (and it (not (item/prompt-index (:doc it))))
                   (conj {:level :warn :msg (str (:id it) ": no **Prompt:** line")}))))
             loaded)
     ;; missing ids/ markers
     (keep (fn [it] (when-not (markers (:id it))
                      {:level :fixable :fix :marker :id (:id it) :msg (str "missing marker ids/" (:id it))}))
           items)
     ;; unknown resources
     (mapcat (fn [it] (keep #(when-not (config/known-resource? spec %)
                               {:level :error :msg (str (:id it) ": unknown resource " %)})
                            (:resources it)))
             (filter #(deps/live-states (:state %)) items))
     ;; waits: bad tokens, unknown ids, other workspaces, moved items
     (mapcat (fn [it]
               (concat
                (map #(hash-map :level :warn :msg (str (:id it) ": cannot read \"" % "\" in Waits on")) (:waits-bad it))
                (keep (fn [w]
                        (let [k (ids/parse-key w)]
                          (cond
                            (and (= :file (:kind k)) (not= prefix (:project k)))
                            {:level :warn :msg (str (:id it) ": waits on " w ", in an unknown workspace (holds nothing back)")}
                            (nil? (lookup w))
                            {:level :warn :msg (str (:id it) ": waits on " w ", which does not exist")}
                            (:moved-to (lookup w))
                            {:level :warn :msg (str (:id it) ": waits on " w ", moved to " (:moved-to (lookup w)) "; update it")})))
                      (:waits it))))
             (filter #(deps/live-states (:state %)) items))
     ;; cycles
     (map (fn [c] {:level :error :msg (subs (deps/cycle-warning c) (count "warning: "))})
          (deps/cycles items lookup))
     ;; extra fields: required ones present, values from the allowed list
     (mapcat (fn [it]
               (concat
                (keep (fn [d] (when (and (:required d) (u/no-value? (deps/extra-value it (:name d))))
                                {:level :error :msg (str (:id it) ": required field " (:name d) " is missing")}))
                      defs)
                (keep (fn [d] (let [v (deps/extra-value it (:name d))]
                                (when (and v (:values d) (not (some #(= (str/lower-case %) (str/lower-case v)) (:values d))))
                                  {:level :error :msg (str (:id it) ": " (:name d) " is " v ", not one of " (str/join ", " (:values d)))})))
                      defs)))
             (filter #(deps/live-states (:state %)) items))
     ;; fields in items that the config does not define: fine, but worth knowing
     (->> items (mapcat :extra) (map first) (remove #(def-names (str/lower-case %))) distinct
          (map #(hash-map :level :info :msg (str "field \"" % "\" is not in :fields (kept as it is)"))))
     ;; orphan locks: held for an item of this workspace that is no longer in progress
     (keep (fn [l] (when (and (:item l) (or (nil? (:workspace l)) (= (:workspace l) (:name ws)))
                              (not= :in-progress (:state (lookup (:item l)))))
                     {:level :warn :msg (str "lock " (:name l) " is for " (:item l) ", which is not in progress (held by "
                                             (:holder l) "). The user may release it: taskdock lock release " (:name l) " --force")}))
           locks))))

(defn- problems-registry
  "Problems in the user's registry: missing folders, and workspaces that share a prefix."
  []
  (let [reg (config/registry)]
    (concat
     (keep (fn [[n p]] (when-not (fs/exists? p) {:level :warn :msg (str "registered workspace " n ": " p " does not exist")})) reg)
     (->> reg
          ;; A workspace whose config does not load is skipped here; doctor in it reports why.
          (keep (fn [[n p]] (when (fs/exists? p)
                              (try [n (config/prefix (config/load-workspace p))] (catch Exception _ nil)))))
          (group-by second)
          (filter #(> (count (val %)) 1))
          (map (fn [[pfx ws]] {:level :error :msg (str "workspaces " (str/join ", " (map first ws)) " share prefix " pfx)}))))))

(defn doctor
  "Check the workspace and report every problem; exit 4 if any is an error. --fix repairs what
  is safe to repair without a person (missing id markers)."
  [ctx]
  (let [ws (cmd/files-ws! ctx)
        ;; A file system problem is reported like any other, not thrown.
        fs-problem (try (config/check-filesystem! ws) nil
                        (catch clojure.lang.ExceptionInfo e [{:level :error :msg (ex-message e)}]))
        {:keys [errors warnings]} (config/check (:raw ws))
        ps (vec (concat fs-problem
                        (map #(hash-map :level :error :msg (str "config: " %)) errors)
                        (map #(hash-map :level :warn :msg (str "config: " %)) warnings)
                        (problems-files ws)
                        (problems-registry)))
        fixed (when (get-in ctx [:opts :fix])
                (vec (keep (fn [p] (when (= :marker (:fix p))
                                     (fsx/ensure-dir! (files/ids-dir ws))
                                     (fsx/create-exclusive! (fs/path (files/ids-dir ws) (:id p)) "")
                                     (str "added ids/" (:id p))))
                           ps)))
        ;; With --fix, fixable problems are fixed and no longer reported.
        left (remove #(and fixed (:fix %)) ps)
        bad? (some #(#{:error :fixable} (:level %)) left)]
    {:text (str/join "\n" (concat (map #(str (name (if (= :fixable (:level %)) :error (:level %))) ": " (:msg %)) left)
                                  fixed
                                  [(if bad? "problems found" "ok")]))
     :data {:problems (mapv #(select-keys % [:level :msg]) left) :fixed fixed}
     :exit (if bad? u/exit-manual u/exit-ok)}))

;; ------------------------------------------------------------- import

(defn import-root
  "Copy another taskdock root's items, id markers and blocks into this workspace. All or
  nothing: every check runs before the first copy, so a clash copies nothing. Items keep their
  state folder and their ids, so they must use this workspace's prefix."
  [ctx]
  (let [ws (cmd/ws! ctx)
        _ (when-not (config/files? ws) (u/fail! u/exit-error "import works only in a file-backed workspace"))
        src (fsx/resolve-path (fs/cwd) (or (first (:args ctx)) (u/fail! u/exit-error "missing DIR")))
        _ (when (= (str src) (str (:root ws))) (u/fail! u/exit-error "DIR is this workspace"))
        _ (when-not (fs/directory? src) (u/fail! u/exit-error (str src " is not a folder")))
        ;; The source read as if it were this workspace (same prefix, same config).
        sws (assoc ws :root src)
        entries (files/item-entries sws)
        prefix (config/prefix ws)
        loaded (mapv (fn [e] [e (files/load-entry sws e)]) entries)
        bad (keep (fn [[e it]]
                    (let [k (ids/parse-key (:file-id e))]
                      (cond (not (and k (= :file (:kind k)) (= prefix (:project k))))
                            (str (:path e) ": not an id with prefix " prefix)
                            (:parse-error it) (str (:path e) ": " (:parse-error it)))))
                  loaded)
        _ (when (seq bad) (u/fail! u/exit-error (str "nothing copied:\n" (str/join "\n" bad))))
        ;; An id clashes if it is used here, as a file or as a marker of a deleted item.
        here-ids (set (concat (map :file-id (files/item-entries ws)) (files/marker-ids ws)))
        src-markers (files/marker-ids sws)
        clashes (filter here-ids (distinct (map :file-id entries)))
        dup (->> entries (group-by :file-id) (filter #(> (count (val %)) 1)) keys)
        block-files (fsx/list-files (fs/path src "blocks"))
        ;; A block with the same name is fine if it is the same text; a different one clashes.
        block-clash (filter #(let [t (fs/path (:root ws) "blocks" (fs/file-name %))]
                               (and (fs/exists? t) (not= (slurp (str t)) (slurp (str %)))))
                            block-files)]
    (when (or (seq clashes) (seq dup) (seq block-clash))
      (u/fail! u/exit-error (str "nothing copied: "
                                 (str/join "; " (concat (when (seq clashes) [(str "ids already here: " (str/join ", " (ids/sort-ids clashes)))])
                                                        (when (seq dup) [(str "duplicate ids in the source: " (str/join ", " dup))])
                                                        (when (seq block-clash) [(str "blocks that differ: " (str/join ", " (map fs/file-name block-clash)))]))))))
    (let [copied (atom [])]
      (doseq [[e _] loaded]
        (let [rel (fs/relativize src (:path e))
              dst (fs/path (:root ws) rel)]
          (fsx/ensure-dir! (fs/parent dst))
          (fsx/atomic-write! dst (slurp (str (:path e)) :encoding "UTF-8"))
          (swap! copied conj (:file-id e))))
      ;; Markers for every copied id and every source marker, so no id from the source is reused.
      (fsx/ensure-dir! (files/ids-dir ws))
      (doseq [m (distinct (concat src-markers (map :file-id entries)))]
        (when (re-matches #"[A-Za-z]{1,8}\d+" m)
          (fsx/create-exclusive! (fs/path (files/ids-dir ws) m) "")))
      (let [blocks (keep (fn [b] (let [t (fs/path (:root ws) "blocks" (fs/file-name b))]
                                   (when-not (fs/exists? t)
                                     (fsx/atomic-write! t (slurp (str b) :encoding "UTF-8"))
                                     (str (fs/file-name b)))))
                         block-files)]
        {:text (str "copied " (count @copied) " items"
                    (when (seq @copied) (str ": " (ids/render-list @copied)))
                    (when (seq blocks) (str "\ncopied blocks: " (str/join ", " blocks))))
         :data {:items (vec (ids/sort-ids @copied)) :blocks (vec blocks)}}))))
