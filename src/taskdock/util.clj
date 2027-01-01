(ns taskdock.util
  "Small helpers: errors with exit codes, time, durations, host name."
  (:require [babashka.fs :as fs]
            [clojure.string :as str])
  (:import [java.time LocalDateTime Duration Instant ZoneId]
           [java.time.format DateTimeFormatter]
           [java.time.temporal ChronoUnit]))

;; Exit codes (README, Command reference). Scripts and agents branch on these, so they never change.
(def exit-ok 0)          ; done
(def exit-error 1)       ; usage error or unexpected failure
(def exit-unavailable 2) ; nothing to do: no ready item, lock not free, wait timed out
(def exit-conflict 3)    ; someone else got there first: claimed, moved, holds the lock
(def exit-manual 4)      ; state is inconsistent and a person has to fix it

(defn text-digest
  "Base64 SHA-256 digest of arbitrary text (never exposes prose)."
  [text]
  (.encodeToString (java.util.Base64/getEncoder)
                   (.digest (java.security.MessageDigest/getInstance "SHA-256")
                            (.getBytes (str text) "UTF-8"))))

(defn shell-quote
  "Quote a single argument for a Bourne-style shell."
  [s]
  (if (re-matches #"[A-Za-z0-9_./=:@%+-]+" s)
    s
    (str "'" (str/replace s "'" "'\\''") "'")))

(defn fail!
  "Throw an error that the CLI turns into a message on stderr and an exit code.
  Commands never call System/exit themselves: `taskdock.cli/run` catches this and maps it."
  ([code msg] (fail! code msg nil))
  ([code msg data] (throw (ex-info msg (assoc data :taskdock/exit code)))))

(defn exit-code
  "The exit code carried by an exception from `fail!`, or nil for any other exception."
  [e]
  (:taskdock/exit (ex-data e)))

(defn warn!
  "Print a line to stderr. Warnings never go to stdout, which scripts parse."
  [& xs]
  (binding [*out* *err*]
    (println (str/join " " xs))
    (flush)))

;; ---------------------------------------------------------------- time

;; Tests bind this to a fixed time so stamps and ages are predictable.
(def ^:dynamic *now* nil)

(defn now
  "The current local time, or `*now*` when a test has bound it."
  ^LocalDateTime []
  (or *now* (LocalDateTime/now)))

(defn- fmt [^LocalDateTime t ^String pattern] (.format t (DateTimeFormatter/ofPattern pattern)))

;; The three stamp shapes used in items, lock files and archive folder names.
(defn date-str ([] (date-str (now))) ([t] (fmt t "yyyy-MM-dd")))
(defn stamp-str ([] (stamp-str (now))) ([t] (fmt t "yyyy-MM-dd HH:mm")))
(defn month-str ([] (month-str (now))) ([t] (fmt t "yyyy-MM")))

(defn utc-str
  "The current time in UTC to the second, like `2026-12-22T12:18:53Z`, for logs that may be read
  in another time zone. A bound `*now*` counts as local time."
  []
  ;; Read the instant itself: when clocks go back, a local time in the repeated hour fits two.
  (let [instant (if *now*
                  (.toInstant (.atZone ^LocalDateTime *now* (ZoneId/systemDefault)))
                  (Instant/now))]
    (str (.truncatedTo ^Instant instant ChronoUnit/SECONDS))))

(defn parse-not-before
  "Parse a whole local date (midnight) or timestamp. Unlike parse-stamp, never fall
  back to midnight on a bad time or ignore trailing text."
  [s]
  (when-let [[_ date time] (re-matches #"(\d{4}-\d{2}-\d{2})(?:[ T](\d{2}:\d{2}(?::\d{2})?))?" s)]
    (try (LocalDateTime/parse (str date "T" (or time "00:00")))
         (catch java.time.format.DateTimeParseException _ nil))))

(defn parse-stamp
  "Parse `YYYY-MM-DD HH:MM` (or a bare date) at the start of s; nil if it does not parse.
  Only the start is read, so a field like `2026-01-05 10:00 by alice` works as is."
  [s]
  (when s
    (let [s (str/trim s)]
      (or (when-let [[_ d t] (re-find #"^(\d{4}-\d{2}-\d{2})[ T](\d{2}:\d{2})" s)]
            (try (LocalDateTime/parse (str d "T" t)) (catch Exception _ nil)))
          ;; A bare date counts as midnight.
          (when-let [[_ d] (re-find #"^(\d{4}-\d{2}-\d{2})" s)]
            (try (LocalDateTime/parse (str d "T00:00")) (catch Exception _ nil)))))))

(defn minutes-between
  "Whole minutes from a to b (negative if b is before a)."
  [^LocalDateTime a ^LocalDateTime b]
  (.toMinutes (Duration/between a b)))

(defn fmt-age
  "Minutes as `12m`, `1h10m`, `3h07m`, `2d04h`. Negative or nil counts as 0."
  [mins]
  (let [mins (max 0 (long (or mins 0)))]
    (cond
      (< mins 60) (str mins "m")
      (< mins (* 24 60)) (format "%dh%02dm" (quot mins 60) (rem mins 60))
      ;; Past a day, minutes are noise: show days and hours.
      :else (format "%dd%02dh" (quot mins (* 24 60)) (quot (rem mins (* 24 60)) 60)))))

(defn fmt-wait
  "Milliseconds as `5s`, `3m12s`, `1h05m`: how long a lock wait took."
  [ms]
  (let [secs (quot (max 0 (long ms)) 1000)]
    (cond
      (< secs 60) (str secs "s")
      (< secs 3600) (format "%dm%02ds" (quot secs 60) (rem secs 60))
      :else (fmt-age (quot secs 60)))))

(defn age-since
  "Age of a `YYYY-MM-DD HH:MM` stamp, formatted; `?` if it does not parse."
  [stamp]
  (if-let [t (parse-stamp stamp)]
    (fmt-age (minutes-between t (now)))
    "?"))

(defn parse-duration-ms
  "`90`, `90s`, `30m`, `2h` -> milliseconds. nil for nil. Fails with exit 1 on bad input.
  A bare number means seconds."
  [s]
  (when (some? s)
    (let [s (str/trim (str s))
          [_ n unit] (re-matches #"(?i)(\d+)\s*(s|m|h)?" s)]
      (when-not n (fail! exit-error (str "bad duration: " s " (use 90, 90s, 30m or 2h)")))
      (* (parse-long n)
         (case (some-> unit str/lower-case)
           (nil "s") 1000
           "m" 60000
           "h" 3600000)))))

;; ---------------------------------------------------------------- misc

(defn no-value?
  "\"-\", \"none\", empty, \"None known\", \"n/a\" (any case) mean no value.
  People write all of these in item fields; they all mean the field is not set."
  [s]
  (or (nil? s)
      (contains? #{"" "-" "none" "none known" "n/a"} (str/lower-case (str/trim s)))))

(defn hostname
  "This machine's name, for lock files and claims. TASKDOCK_HOST wins so tests and containers
  can set a stable name; then Java's lookup, then the usual environment variables."
  []
  (or (not-empty (System/getenv "TASKDOCK_HOST"))
      (try (.getHostName (java.net.InetAddress/getLocalHost)) (catch Exception _ nil))
      (not-empty (System/getenv "HOSTNAME"))
      (not-empty (System/getenv "COMPUTERNAME"))
      "unknown-host"))

(defn pid
  "The process id of this taskdock process."
  []
  (.pid (java.lang.ProcessHandle/current)))

(defn linux? []
  (str/starts-with? (str/lower-case (System/getProperty "os.name" "")) "linux"))

(def ^:private own-pid-namespace
  ;; Read once: a process never changes PID namespace. The link reads like `pid:[4026531836]`.
  (delay (when (linux?)
           (try (str (fs/read-link (fs/path "/proc" "self" "ns" "pid")))
                (catch Exception _ nil)))))

(defn pid-namespace
  "The Linux PID namespace of this process, like `pid:[4026531836]`, or nil elsewhere or when
  /proc will not say. Containers and sandboxes on one host can each have their own: the same
  pid then names different processes, so a pid is only comparable within one namespace."
  []
  @own-pid-namespace)

(defn pid-alive?
  "true when a process with id p is running on this machine. Only meaningful for pids recorded
  on the same host; any error counts as not alive."
  [p]
  (try
    (let [h (.orElse (java.lang.ProcessHandle/of (long p)) nil)]
      (boolean (and h (.isAlive h))))
    (catch Exception _ false)))

(defn process-start
  "When process p started, as a string, or nil if it is gone or the platform will not say.
  Stored next to a pid so a pid the OS has reused for a new process is not taken for the old one."
  [p]
  (try
    (some-> (.orElse (java.lang.ProcessHandle/of (long p)) nil)
            .info .startInstant (.orElse nil) str)
    (catch Exception _ nil)))

(defn process-alive?
  "true when process p runs and, if start is known, is the same process that started then."
  [p start]
  (and (pid-alive? p)
       (or (nil? start)
           (let [now-start (process-start p)]
             (or (nil? now-start) (= now-start start))))))

(defn epoch-ms [] (System/currentTimeMillis))

(defn windows? []
  (str/starts-with? (str/lower-case (System/getProperty "os.name" "")) "windows"))

(defn truncate
  "s cut to at most n characters, ending in `…` when it was cut."
  [s n]
  (let [s (str s)]
    (if (> (count s) n) (str (subs s 0 (max 0 (dec n))) "…") s)))

(defn split-list
  "Split a comma list into trimmed, non-empty parts."
  [s]
  (->> (str/split (str s) #",")
       (map str/trim)
       (remove str/blank?)
       vec))

(defn split-lists
  "The values of a repeatable flag that takes comma lists (`--resources a,b --resources c`), as
  one vector of trimmed, non-empty parts. The rule for list flags (AGENTS.md, Naming rules): ids
  and names take comma lists and repeat; free text only repeats and is never split."
  [vals]
  (vec (mapcat split-list (flatten [vals]))))

(defn group-in-order
  "xs grouped by (f x), as a vector of groups in the order each key is first seen. Unlike
  group-by, the order holds for any number of keys."
  [f xs]
  (let [ks (distinct (map f xs))
        m (group-by f xs)]
    (mapv m ks)))

;; What a `--by` session name may look like. It ends up in file names and lock bodies, so it is
;; kept to safe characters.
(def by-pattern #"^[A-Za-z0-9._-]{3,64}$")
