(ns taskdock.lock
  "Resource locks: one file per held resource, made with create-exclusive. Taking several is all
  or nothing, in sorted order. Waiting blocks on the platform's file watcher (taskdock.watch).

  A lock is the file <locks>/<resource>. If it exists, the resource is held; its body says by
  whom. Releasing deletes it. A waiter watches the folder for deletes.

  Why sorted and all or nothing: two sessions that each need {a, b} both start with a, so one
  of them gets nothing and waits, instead of each holding one and waiting for the other."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.queue :as queue]
            [taskdock.util :as u]
            [taskdock.watch :as watch]))

;; Resource names are file names, so they are kept to safe characters and lower case
;; (Windows and macOS file systems ignore case).
(def name-re #"^[a-z0-9][a-z0-9._@+-]{0,127}$")

(defn check-name!
  "n, or exit 1 if it is not a valid lock name. resources.edn is reserved: it lives in the same
  folder."
  [n]
  (when (or (not (re-matches name-re n)) (= n "resources.edn"))
    (u/fail! u/exit-error (str "bad resource name: " n " (letters, digits, . _ @ + -)")))
  n)

(defn lock-path
  "Path to the lock file for resource n inside locks-dir."
  [locks-dir n]
  (fs/path locks-dir n))

;; A body value on one line (the body is one `key: value` per line); blank becomes `-`.
(defn- one-line [s] (if (str/blank? (str s)) "-" (str/replace (str/trim (str s)) #"\s*[\r\n]+\s*" " ")))

(defn render-body
  "The text of a lock file. Written once, at create; never changed afterwards. :take, when
  given, names one acquisition, so its cleanup can tell its own lock from a later one with the
  same holder and item (see `release-taken!`)."
  [{:keys [holder item workspace since why host take]}]
  (str "holder: " holder "\n"
       "item: " (one-line item) "\n"
       "workspace: " (one-line workspace) "\n"
       "since: " (or since (u/stamp-str)) "\n"
       "why: " (one-line why) "\n"
       "host: " (or host (u/hostname)) "\n"
       (when take (str "take: " (one-line take) "\n"))))

(defn parse-body
  "Lock file text -> {:holder :item :workspace :since :why :host}; `-` becomes nil."
  [text]
  (into {}
        (keep (fn [l]
                (when-let [[_ k v] (re-matches #"^(\w+):\s?(.*?)\s*$" l)]
                  [(keyword k) (when-not (= v "-") v)])))
        (str/split-lines (str text))))

(defn read-lock
  "The lock body of name as a map with :name, or nil if it is not held. A lock file that is
  still empty (its writer is between create and write) is read again briefly."
  [locks-dir n]
  (loop [i 0]
    (let [t (fsx/read-text (lock-path locks-dir n))]
      (cond
        (nil? t) nil
        ;; create-exclusive makes the file, then writes it: a reader can land in between. This is
        ;; a short retry (at most 200 ms) on one file, not a wait for a lock.
        (and (str/blank? t) (< i 10)) (do (Thread/sleep 20) (recur (inc i)))
        :else (assoc (parse-body t) :name n)))))

(defn lock-names
  "Names of the locks held now, sorted. Other files in the folder are ignored."
  [locks-dir]
  (->> (fsx/list-files locks-dir)
       (map #(str (fs/file-name %)))
       (remove #(= % "resources.edn"))
       (filter #(re-matches name-re %))
       sort))

(defn list-locks
  "Every held lock as a map (see `read-lock`). A lock released while listing is left out."
  [locks-dir]
  (vec (keep #(read-lock locks-dir %) (lock-names locks-dir))))

(defn try-take!
  "Take every name, all or nothing, in sorted order. {:ok true :taken [...]} or
  {:ok false :held name :lock body}; on a clash this call's own locks are released first."
  [locks-dir names body]
  (fsx/ensure-dir! locks-dir)
  (loop [[n & more] (sort (distinct names)) taken []]
    (if-not n
      {:ok true :taken taken}
      (if (fsx/create-exclusive! (lock-path locks-dir n) body)
        (recur more (conj taken n))
        ;; Someone holds n: give back what this call took, so we never hold part of the set.
        (do (doseq [t (reverse taken)] (fsx/delete! (lock-path locks-dir t)))
            {:ok false :held n :lock (read-lock locks-dir n)})))))

(defn holder-line
  "`staging-2, held by alice for T42 (1h10m)`"
  [{:keys [held lock]}]
  (str held (when lock
              (str ", held by " (:holder lock)
                   (when (:item lock) (str " for " (:item lock)))
                   (when (:since lock) (str " (" (u/age-since (:since lock)) ")"))))))

(defn wait-line
  "What we wait for, in one line: `staging-2, held by ...` or `staging-2: queued behind ...`."
  [r]
  (if-let [e (:queued r)]
    (queue/queue-line (:held r) e)
    (holder-line r)))

(defn- attempt!
  "One try: yield to an older overlapping queue entry (when fair), else try-take! with the
  lock body rendered from m. A result blocked by the queue is {:ok false :held name :queued entry}."
  [locks-dir names m fair me]
  (let [b (when fair (queue/blocker (queue/live-entries! locks-dir) me names))]
    (if b
      ;; Name the first resource we share with the waiter ahead, for the messages.
      {:ok false :held (first (filter (set (:resources b)) (sort names))) :queued b}
      ;; Render the body now, not once before a wait: `since` must be when the lock file
      ;; is made, so the ages in `status` and `lock list` count from the take, not the wait start.
      (try-take! locks-dir names (render-body m)))))

(defn blocked-key
  "What a failed attempt waits on. on-wait reports it only when it changes, so the user sees
  \"waiting for X\" once, not every round."
  [r]
  (if-let [e (:queued r)]
    [:queue (:path e)]
    [:lock (:held r) (get-in r [:lock :holder]) (get-in r [:lock :item])]))

(defn unblocked?
  "The recheck after the watcher is armed: has what blocked r gone away? A lock file deleted, or
  the entry ahead deleted or left behind by a dead process."
  [locks-dir r]
  (if-let [e (:queued r)]
    (or (not (fs/exists? (:path e))) (queue/stale? e))
    (not (fs/exists? (lock-path locks-dir (:held r))))))

(defn take!
  "Take names with lock body fields m, all or nothing. Returns the try-take! result; a result
  blocked by an older waiter carries :queued (its entry); with :wait and a timeout, a failed
  result carries :timeout true.

  opts:
  - :wait: block until every name is free and no older overlapping waiter is ahead.
  - :timeout-ms: with :wait, give up after this long.
  - :fair: use the fair queue (config `:fairness :fifo`). Every taker yields to older
    overlapping waiters; with :wait it also queues itself.
  - :since-ms: with :wait and :fair, the queue time to use (an earlier round's, to keep its
    place); default now.
  - :queue-entry: with falsy :wait, an existing entry from `queue/enqueue!`. Passed as this
    taker's own entry so `queue/blocker` yields only to older overlapping waiters; on success
    the entry is dequeued automatically.
  - :on-wait: called with the failed result once per change of what we wait for."
  [locks-dir names m {:keys [wait timeout-ms on-wait fair since-ms queue-entry]}]
  ;; Each round: read the queue, try to take everything. If blocked, arm a watcher on the locks
  ;; folder and the queue folder and sleep until a file is deleted (a release, or a waiter
  ;; leaving the queue), then try again. Between rounds this session holds nothing.
  (let [deadline (when timeout-ms (+ (u/epoch-ms) timeout-ms))
        qdir (queue/queue-dir locks-dir)]
    ;; Fail now, not after the first clash, if this machine cannot wait.
    (when wait (watch/check-available!))
    (fsx/ensure-dir! locks-dir)
    (if-not wait
      (let [r (attempt! locks-dir names m fair queue-entry)]
        (when (and (:ok r) queue-entry)
          (queue/dequeue! queue-entry))
        r)
      ;; A fair waiter queues before its first try, so a waiter that runs again with its old
      ;; time is ahead of everyone who queued after it, from the first try on.
      (let [me (when fair
                 (fsx/ensure-dir! qdir)
                 (queue/enqueue! locks-dir (or since-ms (u/epoch-ms)) (:holder m)
                                 {:resources (vec (sort (distinct names))) :workspace (:workspace m)
                                  :item (:item m)}))
            ;; If taskdock is killed (Ctrl-C, kill) while waiting, remove the entry, so nobody
            ;; waits behind it. kill -9 runs no hook: then the entry goes stale and others skip it.
            hook (when me (Thread. ^Runnable (fn [] (queue/dequeue! me))))]
        (when hook (.addShutdownHook (Runtime/getRuntime) hook))
        (try
          (loop [last-key ::none]
            ;; `session end` (or the user) may delete our entry while we wait. Then stop:
            ;; whoever removed it meant this wait to end.
            (when (and me (not (fs/exists? (:path me))))
              (u/fail! u/exit-error "the queue entry of this wait was removed (session end?): stopped waiting"))
            (let [r (attempt! locks-dir names m fair me)]
              (if (:ok r)
                r
                (let [k (blocked-key r)
                      remaining (when deadline (- deadline (u/epoch-ms)))]
                  (when (and on-wait (not= k last-key)) (on-wait r))
                  (if (and remaining (<= remaining 0))
                    (assoc r :timeout true)
                    ;; The recheck covers a change that came before the watcher was armed.
                    ;; Whatever wait-for-delete! returns, the loop just tries again.
                    (do (watch/wait-for-delete! (if fair [locks-dir qdir] [locks-dir]) remaining
                                                #(unblocked? locks-dir r))
                        (recur k)))))))
          (finally
            ;; Got the locks, timed out or failed: leave the queue. Deleting the entry wakes
            ;; the waiters behind us, which is what we want in every case.
            (queue/dequeue! me)
            (when hook (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch Exception _ nil)))))))))

(defn releasable!
  "The bodies of the named locks that are held. Refuses (exit 3) a lock held by another holder
  unless force. Hand them to `release-locks!`."
  [locks-dir names by force]
  (let [locks (keep #(read-lock locks-dir %) (distinct names))
        others (remove #(= (:holder %) by) locks)]
    (when (and (seq others) (not force))
      (u/fail! u/exit-conflict
               (str (str/join "; " (map (fn [l] (str (:name l) " is held by " (:holder l)
                                                     (when (:item l) (str " for " (:item l)))))
                                        others))
                    ". Only the user breaks a lock, with --force.")))
    (vec locks)))

(defn release-locks!
  "Delete exactly these acquisitions: locks are bodies from `read-lock`. Between reading them and
  this call (a `git status` can take seconds) a lock may have been released and taken again; its
  body then has another take id, and it stays. Returns the names deleted."
  [locks-dir locks]
  ;; The whole body is compared, so a lock from an older version, without a take id, works too.
  ;; Read, then delete: file systems have no compare-and-delete, so a window of microseconds
  ;; is left.
  (vec (keep (fn [{n :name :as l}]
               (when (and (= l (read-lock locks-dir n)) (fsx/delete! (lock-path locks-dir n)))
                 n))
             locks)))

(defn release-taken!
  "Delete the named locks that acquisition take still holds: those whose body has `take: take`.
  A lock released meanwhile and taken again, even by the same session for the same item, has
  another take and stays. Returns the names deleted."
  [locks-dir names take]
  ;; Read, then delete: file systems have no compare-and-delete. A lock released and taken
  ;; again between the two would still be lost, but that window is microseconds, not the
  ;; whole start as before.
  (vec (keep (fn [n] (let [l (read-lock locks-dir n)]
                       (when (and l (= (:take l) take) (fsx/delete! (lock-path locks-dir n)))
                         n)))
             (distinct names))))

(defn item-locks
  "The bodies of every lock taken for item id in workspace ws-name. A lock without a workspace
  (from an older body) matches any workspace."
  [locks-dir ws-name id]
  (filterv #(and (= (:item %) id)
                 (or (nil? (:workspace %)) (= (:workspace %) ws-name)))
           (list-locks locks-dir)))
