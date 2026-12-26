(ns taskdock.session
  "Agent sessions (README, Concepts: Agent sessions): one EDN file per session in the user's
  state folder, <state>/sessions/<by>.edn. The file lives outside every workspace, so one
  session id works in several workspaces at once.

  A session file holds:
      {:id :agent :started \"YYYY-MM-DD HH:MM\" :cwd :host :state :live|:ended
       :workspaces [{:name :root :locks-dir}]   every workspace this session used
       :queue {\"<key>\" epoch-ms}}               first queue time per wait (keep-place)

  The file says who a session is and where it worked. What it holds (locks, claims, queue
  entries) is never stored here: that is read from the workspaces themselves, so the file can
  never disagree with them."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.agents :as agents]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]))

(defn sessions-dir [] (fs/path (config/state-dir) "sessions"))
(defn session-path [by] (fs/path (sessions-dir) (str by ".edn")))

;; An agent kind in a session id: short, lower case, no dashes needed but allowed.
(def agent-re #"^[a-z][a-z0-9]{0,19}$")

(defn new-id
  "A fresh session id `<agent>-YYYYMMDD-HHMM-<4 hex>`."
  [agent]
  (str agent "-" (.format (u/now) (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd-HHmm"))
       "-" (format "%04x" (rand-int 0x10000))))

(defn read-session
  "The session map of by, or nil when there is no (readable) file."
  [by]
  (when-let [t (fsx/read-text (session-path by))]
    (try (let [m (edn/read-string t)] (when (map? m) m)) (catch Exception _ nil))))

(defn- write! [by m]
  (fsx/atomic-write! (session-path by) (pr-str m)))

(defn- base [id agent]
  {:id id :agent agent :started (u/stamp-str) :cwd (str (fs/cwd)) :host (u/hostname)
   :state :live :workspaces [] :queue {}})

(defn create!
  "Record a new session with create-exclusive. false when the id is taken."
  [id agent]
  (fsx/ensure-dir! (sessions-dir))
  (fsx/create-exclusive! (session-path id) (pr-str (base id agent))))

(defn- agent-of
  "The agent kind an unrecorded id names: the part before its first `-` when that is a known
  agent (`claude-$CLAUDE_CODE_SESSION_ID`), else `other`."
  [id]
  (let [[prefix more] (str/split id #"-" 2)]
    (if (and more (contains? agents/facts (keyword prefix))) prefix "other")))

(defn update!
  "Read the session file, apply f, write it back when it changed. Returns the new map.
  Two commands of one session can run at once (a background wait and a foreground command), and
  read-modify-write can then lose one change. What is stored here tolerates that: a lost
  workspace entry is covered because `session end` also visits every registered workspace, and
  a lost queue time only costs a waiter its place."
  [by f]
  (let [cur (read-session by)
        new (f (or cur (base by (agent-of by))))]
    (when (not= cur new) (write! by new))
    new))

(defn ws-entry [ws]
  {:name (:name ws) :root (str (:root ws)) :locks-dir (str (:locks-dir ws))})

(defn touch!
  "Note that session by used ws. The first state change of an unknown --by records it with
  the agent its id names (`agent-of`). An ended session is marked live again: an agent such as
  Claude Code keeps its id (`claude-$CLAUDE_CODE_SESSION_ID`) after `session end` when the user
  gives it more work, and its new locks must not look stale. The human (:user :by) is not a
  session and is never recorded."
  [by ws]
  (when-not (= by (get-in ws [:config :user :by]))
    (let [e (when ws (ws-entry ws))
          cur (read-session by)
          new-ws? (fn [m] (and e (not (some #(= (:root %) (:root e)) (:workspaces m)))))]
      ;; Write only when something is new: most commands of a session change nothing here.
      (when (or (nil? cur) (= :ended (:state cur)) (new-ws? cur))
        (update! by (fn [m] (cond-> m
                              (= :ended (:state m)) (-> (assoc :state :live :reopened (u/stamp-str))
                                                        (dissoc :ended))
                              (new-ws? m) (update :workspaces (fnil conj []) e))))))))

(defn queue-since
  "The first queue time stored for key, or nil."
  [by k]
  (get-in (read-session by) [:queue k]))

(defn set-queue-since!
  "Store the first queue time of a wait, unless one is stored already."
  [by k ms]
  (update! by #(if (get-in % [:queue k]) % (assoc-in % [:queue k] ms))))

(defn clear-queue-since!
  "Forget the queue time of a wait that got its locks."
  [by k]
  (when (get-in (read-session by) [:queue k])
    (update! by #(update % :queue dissoc k))))

(defn end!
  "Mark the session ended and forget its queue times. Returns the map, or nil when by has no
  session file."
  [by]
  (when (read-session by)
    (update! by #(assoc % :state :ended :ended (u/stamp-str) :queue {}))))

(defn all-sessions
  "Every session file's map, sorted by id."
  []
  (->> (fsx/list-files (sessions-dir) ".edn")
       (keep #(read-session (str/replace (str (fs/file-name %)) #"\.edn$" "")))
       (sort-by :id)
       vec))

(defn ended?
  "true when by has a session file that says it ended."
  [by]
  (= :ended (:state (read-session by))))
