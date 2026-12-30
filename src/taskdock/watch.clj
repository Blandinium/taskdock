(ns taskdock.watch
  "Block on directory changes with the platform's own waiter:
  `inotifywait` (Linux), `fswatch` (macOS), PowerShell FileSystemWatcher (Windows). No polling.

  bb exposes java.nio WatchService but not the event kinds it needs, so taskdock runs a native
  waiter as a child process. Each wait arms a fresh watcher, so events from before the wait (such
  as this process's own rollback) never wake it."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [taskdock.util :as u])
  (:import [java.util.concurrent TimeUnit]))

(def safety-wake-ms
  "Wake at least this often and re-check everything, in case an event was missed."
  60000)

(defn- os
  "This platform as :windows, :macos or :linux (anything else is treated as Linux)."
  []
  (let [n (str/lower-case (System/getProperty "os.name" ""))]
    (cond (str/starts-with? n "windows") :windows
          (str/includes? n "mac") :macos
          :else :linux)))

(def ^:private ps-script
  ;; Windows waiter. PowerShell has no blocking "wait for this file event" command, so the
  ;; script registers .NET FileSystemWatcher events (one watcher per folder) and blocks in
  ;; Wait-Event until one fires. It prints the same "Watches established." line as inotifywait
  ;; once the watches are live, and exits 0 on an event, 2 on timeout. The folders (one per
  ;; line) and seconds come from environment variables so no path ever has to be quoted into
  ;; PowerShell source. $ws keeps the watchers referenced while the script waits.
  (str "$ErrorActionPreference='Stop';$ws=@();"
       "foreach($d in ($env:TASKDOCK_WATCH_DIRS -split [char]10)){if($d){"
       "$w=New-Object IO.FileSystemWatcher $d;"
       "Register-ObjectEvent $w Deleted | Out-Null;"
       "Register-ObjectEvent $w Renamed | Out-Null;"
       "if($env:TASKDOCK_WATCH_ARRIVALS -eq '1'){Register-ObjectEvent $w Created | Out-Null};"
       "$w.EnableRaisingEvents=$true;$ws+=$w}};"
       "[Console]::Error.WriteLine('Watches established.');[Console]::Error.Flush();"
       "$e=Wait-Event -Timeout $env:TASKDOCK_WATCH_SECS;"
       "if($e){exit 0}else{exit 2}"))

(defn waiter
  "The waiter for this platform, watching every folder in dirs: {:cmd [...] :env {...}
  :armed-line regex-or-nil}, or nil if its tool is missing."
  [dirs secs arrivals?]
  (let [dirs (mapv str dirs)]
    (case (os)
      ;; -t is the timeout in seconds. inotifywait prints "Watches established." on stderr once
      ;; the watches are live, exits 0 on an event and 2 on timeout. It watches only the direct
      ;; children of each folder, so the queue folder is passed on its own.
      :linux (when (fs/which "inotifywait")
               {:cmd (into ["inotifywait" "-e" (if arrivals? "delete,moved_from,create,moved_to" "delete,moved_from")
                            "-t" (str secs)] dirs)
                :armed-line #"Watches established"})
      :macos (when (fs/which "fswatch")
               ;; -1: exit after the first batch of events. fswatch has no timeout flag; the
               ;; `.waitFor` timeout below ends it instead. It prints no "armed" line, so a
               ;; release in the moment before the watch is live can be missed; the safety wake
               ;; bounds that.
               {:cmd (into (cond-> ["fswatch" "-1" "--latency" "0.1" "--event" "Removed" "--event" "Renamed"]
                             arrivals? (into ["--event" "Created" "--event" "MovedTo"])) dirs)
                :armed-line nil})
      :windows (when-let [ps (or (fs/which "pwsh") (fs/which "powershell"))]
                 {:cmd [(str ps) "-NoProfile" "-NonInteractive" "-Command" ps-script]
                  :env {"TASKDOCK_WATCH_DIRS" (str/join "\n" dirs) "TASKDOCK_WATCH_SECS" (str secs)
                        "TASKDOCK_WATCH_ARRIVALS" (if arrivals? "1" "0")}
                  :armed-line #"Watches established"}))))

(defn missing-tool-message
  "What to tell the user when the waiter tool is missing. taskdock fails rather than poll."
  []
  (case (os)
    :linux "cannot wait: `inotifywait` not found. Install inotify-tools (apt/dnf/zypper install inotify-tools)."
    :macos "cannot wait: `fswatch` not found. Install it: brew install fswatch."
    :windows "cannot wait: PowerShell (pwsh or powershell) not found."))

(defn check-available!
  "Fail with exit 1 when this platform's waiter tool is missing."
  []
  (when-not (waiter ["."] 1 false)
    (u/fail! u/exit-error (missing-tool-message))))

(defn- kill!
  "Stop the waiter and any children (pwsh may start some). Errors are ignored: it may be gone."
  [proc]
  (try (p/destroy-tree proc) (catch Exception _ nil)))

(defn cancel-handle
  "Create a cancellable handle for `wait-for-change!` or `wait-for-delete!`.
  Pass it to `cancel!` from another thread to wake a blocked wait immediately."
  []
  (atom {:cancelled? false :proc nil}))

(defn cancel!
  "Cancel a handle created by `cancel-handle`, destroying any running watcher subprocess
  immediately. Safe to call before, during, or after a wait, repeatedly, or with nil."
  [handle]
  (when handle
    (let [[_ after] (swap-vals! handle assoc :cancelled? true)]
      (when-let [proc (:proc after)]
        (kill! proc)))))

(defn- cancelled? [cancel]
  (boolean (and cancel (:cancelled? @cancel))))

(defn- wait-for-event!
  "Arm a watcher on dirs (one folder or several), then call (recheck). If recheck returns
  truthy, return :recheck at once. Otherwise block until a file in one of the folders is deleted
  or renamed away (:event), cancelled via cancel (:cancelled), or until timeout-ms (capped at the
  safety wake) passes (:timeout). With arrivals? also wake on creates and renames into a folder."
  [dirs timeout-ms recheck arrivals? cancel]
  (if (cancelled? cancel)
    :cancelled
    (let [ms (long (max 1 (min (or timeout-ms safety-wake-ms) safety-wake-ms)))
          ;; The tools take whole seconds; round up so the tool never gives up before we do.
          secs (max 1 (long (Math/ceil (/ ms 1000.0))))
          {:keys [cmd env armed-line]} (or (waiter (if (sequential? dirs) dirs [dirs]) secs arrivals?)
                                           (u/fail! u/exit-error (missing-tool-message)))
          proc (p/process cmd (cond-> {:out :pipe :err :pipe}
                                env (assoc :extra-env env)))
          ;; If taskdock is killed (Ctrl-C) while waiting, do not leave the waiter running.
          hook (Thread. ^Runnable (fn [] (kill! proc)))]
      (.addShutdownHook (Runtime/getRuntime) hook)
      (try
        ;; Atomically publish proc into cancel; if cancel! ran while proc was starting, kill it
        ;; right away in finally and return :cancelled without waiting for armed-line.
        (if (when cancel (:cancelled? (swap! cancel assoc :proc proc)))
          :cancelled
          (let [arm-status
                ;; Step 1: block until the watcher reports that its watch is live. Only then is it
                ;; safe to look at the locks: a release from now on is sure to wake us.
                (when armed-line
                  (let [rdr (io/reader (:err proc))]
                    (try
                      (loop []
                        (let [l (.readLine ^java.io.BufferedReader rdr)]
                          (cond
                            (nil? l)
                            (if (cancelled? cancel)
                              :cancelled
                              (u/fail! u/exit-error (str "the file watcher stopped before it was armed: "
                                                         (first cmd))))
                            (re-find armed-line l) nil
                            :else (recur))))
                      (catch java.io.IOException e
                        (if (cancelled? cancel)
                          :cancelled
                          (throw e))))))]
            (cond
              (= :cancelled arm-status) :cancelled
              (cancelled? cancel) :cancelled
              ;; Step 2: look again. The lock may have been released between our failed attempt and
              ;; the watch going live; that release made no event we could see.
              (recheck) :recheck
              (cancelled? cancel) :cancelled
              ;; Step 3: block until the watcher exits (an event), is cancelled, or the time is up.
              ;; Exit 0 means an event for every tool; anything else (inotifywait's 2) is a timeout.
              :else
              (let [exited? (.waitFor ^Process (:proc proc) ms TimeUnit/MILLISECONDS)]
                (cond
                  (cancelled? cancel) :cancelled
                  (not exited?) :timeout
                  (zero? (.exitValue ^Process (:proc proc))) :event
                  :else :timeout)))))
        (finally
          (when cancel (swap! cancel assoc :proc nil))
          (kill! proc)
          (doseq [k [:out :err :in]]
            (when-let [s (get proc k)]
              (try (.close ^java.io.Closeable s) (catch Exception _ nil))))
          (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch Exception _ nil)))))))

(defn wait-for-delete!
  "Watch for deletions and renames away, rechecking after arming before blocking.
  Optional 4th argument `cancel` is a handle from `cancel-handle`."
  ([dirs timeout-ms recheck]
   (wait-for-event! dirs timeout-ms recheck false nil))
  ([dirs timeout-ms recheck cancel]
   (wait-for-event! dirs timeout-ms recheck false cancel)))

(defn wait-for-change!
  "Watch for arrivals and departures, rechecking after arming before blocking.
  Optional 4th argument `cancel` is a handle from `cancel-handle`."
  ([dirs timeout-ms recheck]
   (wait-for-event! dirs timeout-ms recheck true nil))
  ([dirs timeout-ms recheck cancel]
   (wait-for-event! dirs timeout-ms recheck true cancel)))
