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

(defn lock-path [locks-dir n] (fs/path locks-dir n))

;; A body value on one line (the body is one `key: value` per line); blank becomes `-`.
(defn- one-line [s] (if (str/blank? (str s)) "-" (str/replace (str/trim (str s)) #"\s*[\r\n]+\s*" " ")))

(defn render-body
  "The text of a lock file. Written once, at create; never changed afterwards."
  [{:keys [holder item workspace since why host]}]
  (str "holder: " holder "\n"
       "item: " (one-line item) "\n"
       "workspace: " (one-line workspace) "\n"
       "since: " (or since (u/stamp-str)) "\n"
       "why: " (one-line why) "\n"
       "host: " (or host (u/hostname)) "\n"))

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

(defn take!
  "Take names with lock body fields m. opts: :wait, :timeout-ms, :on-wait (called with the clash
  once per change of holder). Returns the try-take! result; with :wait and a timeout, a failed
  result carries :timeout true."
  [locks-dir names m {:keys [wait timeout-ms on-wait]}]
  ;; Each round: try to take everything. If a lock is held, arm a watcher on the folder and
  ;; sleep until a file is deleted (any release, ours to check), then try again. Between
  ;; rounds this session holds nothing.
  (let [body (render-body m)
        deadline (when timeout-ms (+ (System/currentTimeMillis) timeout-ms))]
    ;; Fail now, not after the first clash, if this machine cannot wait.
    (when wait (watch/check-available!))
    (loop [last-key ::none]
      (let [r (try-take! locks-dir names body)]
        (if (or (:ok r) (not wait))
          r
          ;; k identifies what we wait for; on-wait reports it only when it changes, so the
          ;; user sees "waiting for X, held by Y" once, not every round.
          (let [k [(:held r) (get-in r [:lock :holder]) (get-in r [:lock :item])]
                remaining (when deadline (- deadline (System/currentTimeMillis)))]
            (when (and on-wait (not= k last-key)) (on-wait r))
            (if (and remaining (<= remaining 0))
              (assoc r :timeout true)
              ;; The recheck covers a release that came before the watcher was armed. Whatever
              ;; wait-for-delete! returns, the loop just tries again.
              (do (watch/wait-for-delete! locks-dir remaining
                                          #(not (fs/exists? (lock-path locks-dir (:held r)))))
                  (recur k)))))))))

(defn release!
  "Delete the named locks. Refuses (exit 3) a lock held by another holder unless force.
  Returns {:released [...] :not-held [...]}."
  [locks-dir names by force]
  (let [locks (map (fn [n] [n (read-lock locks-dir n)]) (distinct names))
        others (filter (fn [[_ l]] (and l (not= (:holder l) by))) locks)]
    (when (and (seq others) (not force))
      (u/fail! u/exit-conflict
               (str (str/join "; " (map (fn [[n l]] (str n " is held by " (:holder l)
                                                         (when (:item l) (str " for " (:item l)))))
                                        others))
                    ". Only the user breaks a lock, with --force.")))
    ;; A lock that was not held, or that someone else deleted first, is reported as not held.
    (reduce (fn [acc [n l]]
              (if (and l (fsx/delete! (lock-path locks-dir n)))
                (update acc :released conj n)
                (update acc :not-held conj n)))
            {:released [] :not-held []}
            locks)))

(defn release-where!
  "Delete every lock whose body matches pred. Returns the names."
  [locks-dir pred]
  (vec (keep (fn [l] (when (and (pred l) (fsx/delete! (lock-path locks-dir (:name l))))
                       (:name l)))
             (list-locks locks-dir))))

(defn release-item-locks!
  "Release every lock of item id in workspace ws-name. Used when an item is done, dropped or
  blocked. A lock without a workspace (from an older body) matches any workspace."
  [locks-dir ws-name id]
  (release-where! locks-dir #(and (= (:item %) id)
                                  (or (nil? (:workspace %)) (= (:workspace %) ws-name)))))
