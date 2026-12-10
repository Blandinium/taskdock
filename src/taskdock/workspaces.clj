(ns taskdock.workspaces
  "Several workspaces (README, Concepts: Several workspaces): the registered workspaces, which
  one an id names, and item lookups that reach across workspaces.

  Each registered workspace has its own id prefix, so an id such as OPS7 names one workspace.
  That is what lets a `Waits on` line name an item elsewhere, and lets `taskdock done OPS7` run
  in the right workspace from anywhere."
  (:require [babashka.fs :as fs]
            [taskdock.config :as config]
            [taskdock.ids :as ids]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn registered
  "Every registered workspace that exists and loads, in registry order, as loaded workspace maps.
  One that does not load is skipped with a warning: a broken neighbour must not stop work here
  (doctor reports it)."
  [ucfg]
  (vec (keep (fn [[n p]]
               (when (fs/exists? p)
                 (try (config/load-workspace p ucfg {:name n :root p :rule "registry"})
                      (catch clojure.lang.ExceptionInfo e
                        (u/warn! (str "warning: skipped workspace " n ": " (ex-message e)))
                        nil))))
             (config/registry ucfg))))

(defn prefixes
  "{prefix registry-name} of the registered workspaces. Read straight from each config.edn,
  without the full load, because every command needs it."
  [ucfg]
  (into {} (keep (fn [[n p]]
                   (let [raw (try (config/read-edn-file (fs/path p "config.edn")) (catch Exception _ nil))]
                     (when (fs/exists? p)
                       [(config/prefix {:config (merge config/defaults raw)}) n]))))
        (config/registry ucfg)))

(defn for-id
  "The registered workspace that id names by its prefix, as a found map {:root :name :rule},
  or nil (not an id, or no workspace has that prefix)."
  [ucfg id]
  (when-let [p (ids/id-prefix id)]
    (when-let [n (get (prefixes ucfg) p)]
      {:root (get (config/registry ucfg) n) :name n
       :rule (str "id " id ": prefix " p " is workspace " n)})))

(defn lookup
  "id -> item over this workspace's items, then over the registered workspace that id names.
  Other workspaces are loaded only when an id needs them, and once per lookup.
  An id of an unknown workspace gives nil, which holds nothing back: a wait on
  an item taskdock cannot find does not block."
  [ws items ucfg]
  (let [own (into {} (map (juxt :id identity) items))
        own-prefix (config/prefix ws)
        ;; prefix -> {id item}, filled the first time an id with that prefix is looked up.
        others (atom {})
        items-of (fn [prefix]
                   (or (get @others prefix)
                       (let [m (if-let [found (some (fn [[p n]] (when (= p prefix) n)) (prefixes ucfg))]
                                 (try
                                   (let [w (config/load-workspace (get (config/registry ucfg) found) ucfg
                                                                  {:name found})]
                                     (into {} (map (juxt :id identity) (files/load-all w))))
                                   (catch Exception _ {}))
                                 {})]
                         (swap! others assoc prefix m)
                         m)))]
    (fn [id]
      (or (get own id)
          (let [p (ids/id-prefix id)]
            (when (and p (not= own-prefix p))
              (get (items-of p) id)))))))

(defn current-lookup
  "Look up current items by ID for an operation that needs a fresh view after each wake.
  Cache workspace configuration for this lookup, not item state across wakes."
  [ws ucfg]
  (let [own-prefix (config/prefix ws)
        names (delay (prefixes ucfg))
        workspace (memoize
                   (fn [prefix]
                     (if (= prefix own-prefix)
                       ws
                       (when-let [n (get @names prefix)]
                         (try
                           (config/load-workspace (get (config/registry ucfg) n) ucfg {:name n})
                           (catch clojure.lang.ExceptionInfo _ nil))))))]
    (memoize (fn [id]
               (when-let [w (workspace (ids/id-prefix id))]
                 (files/find-item w id))))))

(defn known-prefix?
  "true when prefix is this workspace's or a registered one's."
  [ws ucfg prefix]
  (or (= prefix (config/prefix ws)) (contains? (prefixes ucfg) prefix)))

(defn scope
  "The workspaces a command with --all-workspaces covers: every registered one, in registry
  order, with the current one first if it is not registered. Without the flag: just ws."
  [ws ucfg all?]
  (if-not all?
    (if ws [ws] [])
    (let [reg (registered ucfg)]
      (if (and ws (not (some #(= (str (:root %)) (str (:root ws))) reg)))
        (into [ws] reg)
        (if (seq reg) reg (if ws [ws] []))))))
