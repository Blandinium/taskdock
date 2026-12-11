(ns taskdock.queue
  "The fair queue of lock waiters (README, Concepts: Locks): one file per waiter in <locks>/.queue/.

  All-or-nothing waits can starve a waiter that needs two resources behind a stream of waiters
  that need one: whenever one of its two is free, the other is held. So a waiter writes an entry
  `<epoch-ms>-<by>.edn` with its resource set, and every taker (waiting or not) yields to an older
  live entry whose set overlaps its own. Disjoint sets never block each other.

  The entry's time is its place. A `--timeout` waiter that runs again passes its first time
  back in, so it keeps its place. An entry whose process is gone is stale: it is skipped and
  deleted. Only a pid from this host and, on Linux, this PID namespace is judged: a container or
  sandbox has its own pids, so pid 2 there is not pid 2 here. Entries from another host or
  namespace, and Linux entries from older versions that did not record one, are never judged by
  pid; doctor reports them for the user to remove.

  `taskdock.lock/take!` uses this; nothing here takes locks."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn queue-dir [locks-dir] (fs/path locks-dir ".queue"))

;; `1765190400123-claude-20261208-0931-a1b2.edn` -> ms and by. The by pattern has no dash rule,
;; so split at the first dash only: the time is all digits.
(def ^:private name-re #"^(\d+)-([A-Za-z0-9._-]+)\.edn$")

(defn- parse-name [p]
  (when-let [[_ ms by] (re-matches name-re (str (fs/file-name p)))]
    {:ms (parse-long ms) :by by}))

(defn read-entry
  "The entry at p as a map with :path :ms :by and the body (:resources :workspace :item :host
  :pid :pid-start :pid-ns), or nil when it is gone or not an entry file. The body is written
  right after the file is created, so an empty file is read again briefly; a body that still
  does not parse leaves only the name's fields, with :resources nil."
  [p]
  (when-let [nm (parse-name p)]
    (loop [i 0]
      (let [t (fsx/read-text p)]
        (cond
          (nil? t) nil
          (and (str/blank? t) (< i 10)) (do (Thread/sleep 20) (recur (inc i)))
          :else (merge (try (let [m (edn/read-string t)] (when (map? m) m)) (catch Exception _ nil))
                       nm
                       {:path (str p)}))))))

(defn order-key
  "Queue order: older first; the same millisecond is broken by file name."
  [e]
  [(:ms e) (str (fs/file-name (:path e)))])

(defn entries
  "Every entry, oldest first."
  [locks-dir]
  (->> (fsx/list-files (queue-dir locks-dir) ".edn")
       (keep read-entry)
       (sort-by order-key)
       vec))

(defn pid-comparable?
  "true when e's pid names a process we can look up: written on this host and, on Linux, in
  this PID namespace. Linux entries without :pid-ns (older versions) are not comparable: they
  may come from a sandbox, where that pid is another process, and deleting a live waiter's
  entry ends its wait. Elsewhere there are no PID namespaces, so the host is enough."
  [e]
  (and (= (:host e) (u/hostname))
       (if (u/linux?)
         (let [ns (u/pid-namespace)]
           (and (some? ns) (= ns (:pid-ns e))))
         true)))

(defn stale?
  "true when e was written on this host, in this PID namespace, by a process that is no longer
  running."
  [e]
  (and (some? (:pid e))
       (pid-comparable? e)
       (not (u/process-alive? (:pid e) (:pid-start e)))))

(defn live-entries!
  "Every live entry, oldest first. Stale ones are deleted on the way: their waiter was killed
  without running its cleanup (kill -9, a crash), and no one else will remove them."
  [locks-dir]
  (vec (remove (fn [e] (when (stale? e) (fsx/delete! (:path e)) true))
               (entries locks-dir))))

(defn remove-stale!
  "Delete stale entries; returns them. Read-only commands may call this: a
  stale entry belongs to a waiter that no longer runs."
  [locks-dir]
  (vec (filter (fn [e] (when (stale? e) (fsx/delete! (:path e)) true)) (entries locks-dir))))

(defn blocker
  "The oldest live entry ahead of me whose resources overlap names, or nil.
  me is my own entry (nil when I have none: then every entry is ahead of me). An entry whose
  body could not be read (:resources nil) blocks nobody: it is either being written right now,
  and then it is younger than any decision we make, or it is broken and doctor reports it."
  [live me names]
  (let [want (set names)
        ahead (if me
                (take-while #(neg? (compare (order-key %) (order-key me))) live)
                live)]
    (first (filter (fn [e] (and (not= (:path e) (:path me))
                                (some want (:resources e))))
                   ahead))))

(defn enqueue!
  "Write my entry with time ms; returns it (as `read-entry` would). On a name clash: a stale
  entry of mine (same name: a killed earlier round) is replaced; a live one means this session
  already waits for the same thing in another process, exit 1."
  [locks-dir ms by body]
  (let [dir (fsx/ensure-dir! (queue-dir locks-dir))
        body (merge body {:by by :host (u/hostname) :pid (u/pid) :pid-start (u/process-start (u/pid))
                          :pid-ns (u/pid-namespace)})]
    (loop [tries 0]
      (let [p (fs/path dir (str ms "-" by ".edn"))]
        (cond
          (fsx/create-exclusive! p (pr-str body)) (assoc body :ms ms :path (str p))
          (> tries 3) (u/fail! u/exit-error (str "cannot write queue entry " p))
          :else
          (let [e (read-entry p)]
            (if (or (nil? e) (stale? e))
              (do (fsx/delete! p) (recur (inc tries)))
              (u/fail! u/exit-error
                       (str by " already waits in process " (:pid e) " on " (:host e)
                            " (queue entry " p "). Stop that wait first.")))))))))

(defn dequeue!
  "Delete my entry. true when this call deleted it."
  [e]
  (boolean (when e (fsx/delete! (:path e)))))

(defn waiter-counts
  "{resource number-of-live-waiters} for the `resources` view."
  [live]
  (frequencies (mapcat :resources live)))

(defn- hh-mm
  "The local time of epoch ms as HH:mm."
  [ms]
  (.format (java.time.LocalTime/ofInstant (java.time.Instant/ofEpochMilli ms) (java.time.ZoneId/systemDefault))
           (java.time.format.DateTimeFormatter/ofPattern "HH:mm")))

(defn queue-line
  "`staging-2: queued behind alice-1 for T41 (since 10:31)` for a blocking entry."
  [n e]
  (str n ": queued behind " (:by e)
       (when (:item e) (str " for " (:item e)))
       (when (:ms e) (str " (since " (hh-mm (:ms e)) ")"))))

(defn waiter-line
  "`waiting: T41 alice-1 (since 10:31)` for one waiter, as shown under a held lock."
  [e]
  (str "waiting: " (when (:item e) (str (:item e) " ")) (:by e)
       (when (:ms e) (str " (since " (hh-mm (:ms e)) ")"))))

(defn with-waiters
  "Each lock with :waiters, the lines of the live entries (oldest first) that want it, so
  `lock list` and `status` show who waits before a lock is released."
  [locks live]
  (mapv (fn [l] (assoc l :waiters (vec (keep #(when (some #{(:name l)} (:resources %)) (waiter-line %))
                                             live))))
        locks))
