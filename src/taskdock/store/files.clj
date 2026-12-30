(ns taskdock.store.files
  "File-backed store: the folder an item is in is its state. Every state change is one atomic
  rename; every rewrite is a temp file plus an atomic rename.

  Layout of a workspace root:

      open/T26.md                 ready or waiting
      in-progress/T27.md          claimed by a session
      blocked/T28.md              stuck; needs the user
      done/2026-01/T20.md         finished, filed by month
      dropped/2026-01/T21.md      given up, filed by month
      ids/T26                     empty marker: id T26 was handed out (never deleted)
      ids/.T26.write-lock         stable file for the item's short-lived write lock

   Claiming is moving open/T26.md to in-progress/. Item writers take the same short-lived
   lock so a rewrite cannot recreate the open file after a claim."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.util :as u])
  (:import [java.io RandomAccessFile]))

(def states [:open :in-progress :blocked :done :dropped])
(def state-names {:open "open" :in-progress "in-progress" :blocked "blocked"
                  :done "done" :dropped "dropped"})
;; States whose files are filed in month folders, so the folders stay small.
(def archived #{:done :dropped})

(defn parse-state
  "A state keyword from its name (\"in-progress\" -> :in-progress), or nil."
  [s]
  (let [s (str/lower-case (str/trim (str s)))]
    (some (fn [[k v]] (when (= v s) k)) state-names)))

(defn state-dir
  "Path to the workspace directory for item state (e.g. open, in-progress, done)."
  [ws state]
  (fs/path (:root ws) (state-names state)))

(defn ids-dir
  "Path to the workspace ids/ folder holding permanent ID markers and item write locks."
  [ws]
  (fs/path (:root ws) "ids"))

;; The id a file name gives: `T26.md` -> `T26`.
(defn- file-id [p] (str/replace (str (fs/file-name p)) #"\.md$" ""))

(defn item-entries
  "Every item file: [{:path :state :file-id}]. Archived states are read from their month folders
  (and, for safety, files placed straight in done/ or dropped/)."
  [ws]
  (vec
   (mapcat (fn [st]
             (let [d (state-dir ws st)
                   files (if (archived st)
                           (concat (fsx/list-files d ".md")
                                   (mapcat #(fsx/list-files % ".md") (fsx/list-dirs d)))
                           (fsx/list-files d ".md"))]
               (map (fn [p] {:path p :state st :file-id (file-id p)}) files)))
           states)))

(defn waits-ctx
  "The context `ids/parse-list` needs to read this workspace's `Waits on` lists."
  [ws]
  {:prefix (config/prefix ws)})

(defn split-names
  "A comma list of resource names, lower case; [] for a no-value."
  [s]
  (if (u/no-value? s) [] (mapv str/lower-case (u/split-list s))))

(defn doc->item
  "Build the item map used everywhere from a parsed doc.
  The id comes from the file name, not the header: the file name is what moves and what other
  sessions look up. A header that disagrees is reported by `doctor`."
  [ws {:keys [path state file-id]} doc]
  (let [{hid :id title :title} (item/header doc)
        f #(item/field doc %)
        claimed (f "Claimed")
        not-before (f "Not before")
        phase (f "Phase")]
    {:id (or (ids/canonical (config/prefix ws) file-id) file-id)
     :file-id file-id
     :header-id hid
     :parse-error (when-not hid "no `### <ID> - <title>` header line")
     :title title
     :state state
     :path (str path)
     :workspace (:name ws)
     :doc doc
     :added (f "Added")
     :not-before (when-not (u/no-value? not-before) not-before)
     :waits (:ids (ids/parse-list (waits-ctx ws) (f "Waits on")))
     :waits-bad (:bad (ids/parse-list (waits-ctx ws) (f "Waits on")))
     :resources (split-names (f "Resources"))
     :checkout (some-> (f "Checkout") str/trim not-empty str/lower-case)
     :branch (some-> (f "Branch") str/trim not-empty)
     :base (some-> (f "Base") str/trim not-empty)
     :needs (when-not (u/no-value? (f "Needs from the user")) (f "Needs from the user"))
     :done-when (f "Done when")
     :related (f "Related")
     ;; The part before the first comma is the session or phase name. Keep the full
     ;; Claimed value for comparing claim identities, including the UUID on new claims.
     :claimed-by (when-not (u/no-value? claimed) (str/trim (first (str/split claimed #","))))
     :claimed claimed
     :phase (when-not (u/no-value? phase) (str/trim (first (str/split phase #","))))
     :phase-line phase
     :blocked-by (f "Blocked by")
     :result (f "Result")
     :granted (f "Granted")
     :moved-to (some->> (f "Moved to") (ids/parse-list (waits-ctx ws)) :ids first)
     :moved-from (f "Moved from")
     :extra (item/extra-fields doc)}))

(defn load-entry
  "The item at entry, or nil when its file is gone (another session moved it meanwhile)."
  [ws entry]
  (when-let [text (fsx/read-text (:path entry))]
    (doc->item ws entry (item/parse text))))

(defn load-all
  "Every item, sorted by id."
  [ws]
  (->> (item-entries ws) (keep #(load-entry ws %)) (sort-by (comp ids/sort-key :id)) vec))

(defn find-entries
  "Every file of one id (more than one means a duplicate).
  Live states are checked by direct path; archived ones need a scan of their month folders."
  [ws id]
  (let [live (keep (fn [st]
                     (let [p (fs/path (state-dir ws st) (str id ".md"))]
                       (when (fs/exists? p) {:path p :state st :file-id id})))
                   [:open :in-progress :blocked])
        arch (filter #(= id (:file-id %))
                     (mapcat (fn [st]
                               (let [d (state-dir ws st)]
                                 (map (fn [p] {:path p :state st :file-id (file-id p)})
                                      (concat (fsx/list-files d ".md")
                                              (mapcat #(fsx/list-files % ".md") (fsx/list-dirs d))))))
                             [:done :dropped]))]
    (vec (concat live arch))))

(defn find-item
  "The item with id, or nil. With duplicates, the first in state order (live states first)."
  [ws id]
  ;; A file found by `find-entries` can be renamed by another session before we read it (a
  ;; claim moves open/T5.md to in-progress/). Then the item still exists, under a new path:
  ;; scan again, so the caller sees its new state (and a conflict, exit 3) instead of "no item".
  ;; Each rename is one atomic step, so a few rescans always find it unless it is really gone.
  (loop [tries 0]
    (let [es (find-entries ws id)]
      (or (some #(load-entry ws %) es)
          ;; A release can move an item from in-progress to open during the scan, after
          ;; the open path was already checked. Its ID marker survives that rename.
          (when (or (and (seq es) (< tries 5))
                    (and (zero? tries) (fs/exists? (fs/path (ids-dir ws) id))))
            (recur (inc tries)))))))

(defn get-item!
  "The item, or exit 1 when no item has that id."
  [ws id]
  (or (find-item ws id)
      (u/fail! u/exit-error (str "no item " id " in workspace " (:name ws)))))

;; ------------------------------------------------------------- ids

(defn marker-ids
  "Every id that has an `ids/` marker."
  [ws]
  (->> (fsx/list-files (ids-dir ws)) (map #(str (fs/file-name %)))))

(defn new-id!
  "A fresh id: max(numbers of all item files, numbers of ids/ markers) + 1, made with
  create-exclusive; on a clash try n+1.
  Markers outlive their items, so an id stays used even after its file is deleted. Two
  sessions adding at once both compute the same n; create-exclusive gives it to one of them
  and the other moves on to n+1."
  [ws]
  (let [p (config/prefix ws)
        nums (->> (concat (map :file-id (item-entries ws)) (marker-ids ws))
                  (keep #(ids/parse-key %))
                  (filter #(= p (:prefix %)))
                  (map :num))
        start (inc (reduce max 0 nums))]
    (fsx/ensure-dir! (ids-dir ws))
    (loop [n start tries 0]
      (when (> tries 1000) (u/fail! u/exit-manual "cannot make a new id marker in ids/"))
      (let [id (str p n)]
        (if (fsx/create-exclusive! (fs/path (ids-dir ws) id) "")
          id
          (recur (inc n) (inc tries)))))))

;; ------------------------------------------------------------- changes

(defn- target-path
  "Where an item with id goes in state: archived states file it under this month."
  [ws state id]
  (if (archived state)
    (fs/path (state-dir ws state) (u/month-str) (str id ".md"))
    (fs/path (state-dir ws state) (str id ".md"))))

;; CLI processes use the OS lock. Serialize in-process writers too, since Java file locks
;; are process-wide. The monitor is normally uncontended: the CLI runs one command per process.
(def ^:private write-monitor (Object.))

;; Items whose write lock this thread already holds: [root id]. Allows callers that inspect
;; and then transition or rewrite atomically under `with-item-write` to re-enter without
;; opening a second OS lock on the same file (OverlappingFileLockException).
(def ^:private ^:dynamic *held-write-locks* #{})

(defn- acquire-write-lock
  "Try immediately, then wait in the OS up to wait-ms (nil: do not wait). Returns the lock, or
  nil when the wait ran out. A timed-out wait is interrupted."
  [channel wait-ms]
  (or (.tryLock channel)
      (when wait-ms
        ;; FileChannel.lock has no time limit, so it runs in a future that the deref bounds.
        ;; An exception in that thread comes back wrapped in an ExecutionException.
        (let [pending (future (.lock channel))]
          (try
            (deref pending wait-ms nil)
            (finally (future-cancel pending)))))))

(defn with-item-write
  "Run f with exclusive write access to this item. Re-entrant on the same thread for the same
  item. Exit 3 if the lock is still held after wait-ms (ms, or nil to not wait); the error's
  data then has :write-lock :busy. Exit 3 also when taking the lock fails, with the reason on
  one line."
  [ws id wait-ms f]
  (let [k [(str (:root ws)) id]]
    (if (*held-write-locks* k)
      (f)
      (locking write-monitor
        (let [dir (fsx/ensure-dir! (ids-dir ws))
              path (fs/path dir (str "." id ".write-lock"))]
          ;; Keep the file so all writers lock the same inode, even across renames. The OS
          ;; drops the lock on process exit; it never needs manual cleanup after a crash.
          (with-open [file (RandomAccessFile. (str path) "rw")]
            ;; Closing the file also closes its channel and releases the lock.
            (let [lock (try
                         (acquire-write-lock (.getChannel file) wait-ms)
                         ;; Anything here (EDEADLK, an interrupt, an overlapping lock) is a Java
                         ;; exception without an exit code, which the CLI would print as a stack
                         ;; trace. The item is untouched, so it is a conflict to try again.
                         (catch Exception e
                           (let [cause (if (instance? java.util.concurrent.ExecutionException e)
                                         (or (ex-cause e) e)
                                         e)]
                             (u/fail! u/exit-conflict
                                      (str id ": cannot take its write lock: "
                                           (or (ex-message cause) (.getSimpleName (class cause))))))))]
              (when-not lock
                (u/fail! u/exit-conflict (str id " is being changed by another session; try again")
                         {:write-lock :busy}))
              (binding [*held-write-locks* (conj *held-write-locks* k)]
                (f)))))))))

(defn- rewrite-path!
  "Read path, apply f to its doc, write it back atomically. Exit 3 if the file is gone.
  An unchanged doc is not written, so the file's bytes and time stay as they were."
  [path f]
  (let [text (or (fsx/read-text path)
                 (u/fail! u/exit-conflict (str path " is gone: another session moved it")))
        doc (item/parse text)
        doc' (f doc)]
    (when (not= doc doc')
      ;; Older taskdock processes do not acquire the write lock; still catch a move by one
      ;; of them that finished while we read.
      (when-not (fs/exists? path)
        (u/fail! u/exit-conflict (str path " is gone: another session moved it")))
      (fsx/atomic-write! path (item/render doc')))
    doc'))

(defn check-state!
  "Exit 3 unless the item's state is in allowed. verb names the command in the message."
  [it allowed verb]
  (when-not (allowed (:state it))
    (u/fail! u/exit-conflict
             (str (:id it) " is " (state-names (:state it)) ": cannot " verb " it (needs "
                  (str/join " or " (map state-names (filter allowed states))) ")"))))

(defn check-holder!
  "An in-progress item claimed by another --by: exit 3. The human (:user :by) may act on any."
  [ws it by]
  (when (and (= :in-progress (:state it)) (:claimed-by it)
             (not= (:claimed-by it) by)
             (not= by (get-in ws [:config :user :by])))
    (u/fail! u/exit-conflict (str (:id it) " is claimed by " (:claimed-by it) ", not " (or by "you")))))

(defn transition!
  "Move an item to another state with one atomic rename, then rewrite it with update.
   Returns the item as it is after the change. The write lock covers both the move and
   its metadata update, so an edit sees the source before the move or the new state."
  [ws id {:keys [from to verb update write-wait-ms check]}]
  (with-item-write ws id write-wait-ms
    (fn []
      (let [it (get-item! ws id)
            src (fs/path (:path it))
            dst (target-path ws to id)]
        (check-state! it from verb)
        (when check (check it))
        (case (fsx/move! src dst)
          :gone (u/fail! u/exit-conflict (str id " was moved by another session (it was " (state-names (:state it)) ")"))
          ;; Two copies of one id: a person has to decide which is right.
          :target-exists (u/fail! u/exit-manual (str "cannot move " src ": " dst " exists. Fix it by hand (see taskdock doctor)."))
          :ok nil)
        (let [doc (rewrite-path! dst (or update identity))]
          (doc->item ws {:path dst :state to :file-id id} doc))))))

(defn rewrite!
  "Change an item's text without moving it, in any of the allowed states (nil: any state).
   \"In place\" means same folder; the write itself is still temp file plus rename."
  [ws id {:keys [states verb update write-wait-ms check]}]
  (with-item-write ws id write-wait-ms
    (fn []
      (let [it (get-item! ws id)]
        (when states (check-state! it states verb))
        (when check (check it))
        (let [doc (rewrite-path! (:path it) update)]
          (doc->item ws {:path (:path it) :state (:state it) :file-id id} doc))))))

(defn create-item!
  "Write a new item file into open/ (or another live state). Exit 4 if the file is there.
  The caller has just made the id marker, so an existing file means the markers and the files
  disagree; `doctor` explains how."
  ([ws id text] (create-item! ws id text :open))
  ([ws id text state]
   (let [p (fs/path (state-dir ws state) (str id ".md"))]
     (fsx/ensure-dir! (fs/parent p))
     (when (fs/exists? p) (u/fail! u/exit-manual (str p " exists; ids/" id " was missing. Run taskdock doctor.")))
     (fsx/atomic-write! p text)
     (load-entry ws {:path p :state state :file-id id}))))

(defn phase-value
  "A `Phase:` value: `phase, YYYY-MM-DD HH:MM[: note]`."
  [phase note]
  (str phase ", " (u/stamp-str) (when-not (str/blank? note) (str ": " note))))
