(ns taskdock.writes
  "Shared text input, item grants, gate checks, draft hashes and audit for remote writes."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.gates :as gates]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u])
  (:import [java.io StringReader]
           [java.nio ByteBuffer]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file NoSuchFileException StandardOpenOption]
           [java.security MessageDigest]))

(defn text-input!
  "Read inline text, a UTF-8 file or stdin, requiring exactly one source."
  [{:keys [opts] :as ctx}]
  (let [{:keys [text text-file]} opts]
    (when (= (some? text) (some? text-file))
      (u/fail! u/exit-error "give exactly one of --text and --text-file"))
    (if text-file
      (let [path (cmd/opt! ctx :text-file)]
        (if (= "-" path) (slurp *in*) (slurp path :encoding "UTF-8")))
      text)))

(defn claimed-item!
  "Load the in-progress item owned by the acting session."
  [ws by id]
  (let [{:keys [id state claimed-by] :as it} (files/get-item! ws (cmd/canon! ws id))]
    (when (= :done state)
      (u/fail! u/exit-error
               (str id " is done. Rerun without --item. To record a follow-up, run "
                    "`taskdock link " id " --ticket REF` or `taskdock link " id " --mr REF`.")))
    (when-not (and (= :in-progress state) (= by claimed-by))
      (u/fail! u/exit-error (str id " must be in progress and claimed by " by)))
    it))

(defn item-grants
  "The gates explicitly recorded on this item, excluding words in approval notes and `none`."
  [it]
  ;; Each entry starts with gate names, followed by its dated note. Words in the note
  ;; are approval context, so they do not count as additional gates. `none` records that
  ;; nothing was granted.
  (let [entry #"\G\s*(?:;\s*)?([\w:, -]+) \(\d{4}-\d{2}-\d{2}(?:: .*?)?\)(?=;|$)"]
    (disj (into #{} (mapcat (comp gates/parse-gates second))
                (re-seq entry (or (item/field (:doc it) "Granted") "")))
          :none)))

(defn gate-checks
  "Check the required gates, using item grants only when the item covers the target."
  [ws it named? required approved]
  (let [{:keys [grantable forbidden]} (gates/effective (get-in ws [:config :gates]))
        grants (when (and it named?) (item-grants it))
        forbidden (set (map :id forbidden))]
    (mapv (fn [gate]
            (let [basis (cond
                          (forbidden gate) nil
                          (and (some #{gate} grantable) (contains? grants gate)) :grant
                          approved :approval)]
              {:gate gate :granted (boolean basis) :basis basis
               :forbidden (contains? forbidden gate)}))
          required)))

(def ^:private audit-lock (Object.))

(defn audit-path
  "Path to the workspace write log."
  [ws]
  (fs/path (:root ws) "writes.log"))

(defn append-audit!
  "Append one JSON entry to the workspace write log."
  [ws entry]
  (let [path (audit-path ws)
        bytes (.getBytes (str (json/generate-string entry) "\n") StandardCharsets/UTF_8)
        buffer (ByteBuffer/wrap bytes)]
    ;; The OS lock serializes CLI processes even when writing a long line takes multiple writes.
    ;; The JVM lock also prevents overlapping lock attempts in the in-process CLI.
    (locking audit-lock
      (with-open [channel (FileChannel/open path (into-array StandardOpenOption
                                                             [StandardOpenOption/CREATE
                                                              StandardOpenOption/WRITE]))
                  _lock (.lock channel)]
        (.position channel (.size channel))
        (while (.hasRemaining buffer)
          (.write channel buffer))))))

(defn audit-offset
  "Current byte size of the workspace write log under the audit lock, or 0 when the
  file does not exist yet."
  [ws]
  (let [path (audit-path ws)]
    (locking audit-lock
      (if-not (fs/exists? path)
        0
        (try
          (with-open [channel (FileChannel/open path (into-array StandardOpenOption
                                                                 [StandardOpenOption/READ]))
                      ;; Shared OS lock waits for any concurrent append-audit! exclusive lock
                      ;; in another process; audit-lock serializes threads in this JVM.
                      _lock (.lock channel 0 Long/MAX_VALUE true)]
            (.size channel))
          (catch NoSuchFileException _ 0))))))

(defn- parse-audit-lines!
  "Parse newline-delimited JSON objects from text; fail with exit 4 on malformed,
  non-object, or multi-value lines (e.g. concatenated objects without a newline)."
  [path text]
  (let [raw (str/split text #"\r?\n" -1)
        lines (if (and (seq raw) (= "" (peek raw))) (pop raw) raw)]
    (mapv (fn [idx line]
            (let [entries (try
                            (with-open [rdr (StringReader. line)]
                              (doall (json/parsed-seq rdr true)))
                            (catch Exception e
                              (u/fail! u/exit-manual
                                       (str path ": malformed JSON at line " (inc idx)
                                            ": " (ex-message e)))))]
              (when (not= 1 (count entries))
                (u/fail! u/exit-manual
                         (str path ": expected JSON object (found " (count entries) ") at line " (inc idx))))
              (let [entry (first entries)]
                (when-not (map? entry)
                  (u/fail! u/exit-manual
                           (str path ": expected JSON object at line " (inc idx))))
                entry)))
          (range) lines)))

(defn read-audit-since
  "Read and parse JSON entries appended to writes.log starting at byte offset (default 0),
  sharing the JVM and OS lock with `append-audit!`. A missing file counts as offset 0
  (returning [] for offset 0, failing with exit 4 for a positive offset). Fails with
  exit 4 if the file was truncated below offset or contains malformed JSON lines."
  ([ws] (read-audit-since ws 0))
  ([ws offset]
   (when-not (and (integer? offset) (not (neg? offset)))
     (u/fail! u/exit-error (str "bad writes.log offset: " (pr-str offset))))
   (let [path (audit-path ws)
         offset (long offset)
         text (locking audit-lock
                (if-not (fs/exists? path)
                  (if (zero? offset)
                    ""
                    (u/fail! u/exit-manual
                             (str path " is missing (saved offset was " offset ")")))
                  (try
                    (with-open [channel (FileChannel/open path (into-array StandardOpenOption
                                                                           [StandardOpenOption/READ]))
                                _lock (.lock channel 0 Long/MAX_VALUE true)]
                      (let [size (.size channel)]
                        (cond
                          (< size offset)
                          (u/fail! u/exit-manual
                                   (str path " was truncated below saved offset " offset
                                        " (current size " size ")"))

                          (= size offset)
                          ""

                          :else
                          (let [len (- size offset)
                                _ (when (> len Integer/MAX_VALUE)
                                    (u/fail! u/exit-manual (str path " delta exceeds readable size")))
                                buf (ByteBuffer/allocate (int len))]
                            (.position channel offset)
                            (while (.hasRemaining buf)
                              (let [n (.read channel buf)]
                                (when (neg? n)
                                  (u/fail! u/exit-manual
                                           (str path " ended unexpectedly while reading from offset " offset)))))
                            (String. (.array buf) StandardCharsets/UTF_8)))))
                    (catch NoSuchFileException _
                      (if (zero? offset)
                        ""
                        (u/fail! u/exit-manual
                                 (str path " is missing (saved offset was " offset ")")))))))]
     (if (empty? text)
       []
       (parse-audit-lines! path text)))))

(defn require-gates!
  "Refuse the write if any required gate lacks a grant or approval."
  [checks]
  (let [missing (remove :granted checks)]
    (when (seq missing)
      (u/fail! u/exit-error
               (str "missing or forbidden gates: " (str/join ", " (map (comp name :gate) missing)))))))

(defn draft-hash
  "A short hash of a planned write, shown with the draft and given back as --draft-hash.
  server is the base URL of the ticket system or git host: the same ref elsewhere is another
  target. changes holds only what the write sends or replaces. A value that can change without
  changing the write, such as a check result, would make a good approval fail."
  [server changes]
  (let [;; Map order depends on how a plan was built, so sort the keys.
        sorted (walk/postwalk #(if (map? %) (into (sorted-map) %) %) changes)
        bytes (.digest (MessageDigest/getInstance "SHA-256")
                       (.getBytes (json/generate-string [server sorted]) StandardCharsets/UTF_8))]
    ;; 12 hex digits: short enough to copy, and a chance match is out of the question.
    (subs (apply str (map #(format "%02x" %) bytes)) 0 12)))

(defn require-draft!
  "Refuse a write that is not the one the user saw. planned is the hash of the write as planned
  now, nil when there is nothing to do; given is --draft-hash. A gate that relies on --approved
  needs the hash, because that yes was for one draft. Item grants cover any change, so there
  the hash is optional, but it is checked when given."
  [checks planned given]
  (require-gates! checks)
  (cond
    ;; Do not print the planned hash: an agent could copy it without showing the new draft.
    (and given (not= planned (str/lower-case given)))
    (u/fail! u/exit-conflict (str "the change differs from the draft with this --draft-hash; nothing was written. "
                                  "Run the draft again and show it to the user"))
    (and (nil? given) (some #(= :approval (:basis %)) checks))
    (u/fail! u/exit-error (str "--approved needs --draft-hash with the hash from the draft that the user approved. "
                               "If you do not have it, run the draft again and show it to the user"))))

(defn- still-authorized?
  "Whether each gate still has the basis it was planned with. An approval covers its own
  command, so a grant added meanwhile changes nothing. A grant that was relied on must still
  stand: writes.log records it as the basis. A forbidden gate is never granted."
  [planned current]
  (and (= (count planned) (count current))
       (every? true? (map (fn [before now]
                            (and (:granted now)
                                 (or (= :approval (:basis before)) (= (:basis before) (:basis now)))))
                          planned current))))

(defn write-refused?
  "Only a known pre-send refusal or a redirect/client rejection permits a fresh
  MR or ticket note write. An earlier uncertain attempt always takes precedence."
  [e]
  (let [{:http/keys [status refused? outcome-unknown? timeout?]} (ex-data e)]
    (and (not outcome-unknown?) (not timeout?)
         (or (true? refused?)
             (and (u/exit-code e) (integer? status) (<= 300 status 499))))))

(defn apply-checked!
  "Run an authorized write while its claim and the basis of each gate still hold.
  Recheck before calling the adapter and on every HTTP write, including retries.
  If a recheck stops a write that an earlier attempt may have made, call record-unconfirmed!,
  which clears the cache and audits the write, before failing."
  [ws it checks check-gates write! record-unconfirmed!]
  ;; A slow lookup or Retry-After can outlast a claim or a workspace permission.
  ;; Refresh the gates without changing the adapter or target of the approved plan.
  (let [recheck! (fn []
                   (let [fresh (config/load-workspace (:root ws) {} nil)
                         ws (assoc-in ws [:config :gates] (get-in fresh [:config :gates]))
                         current (when it (files/get-item! ws (:id it)))]
                     (when it
                       (files/check-state! current #{:in-progress} "write for")
                       (cmd/check-claim! it current))
                     (when-not (still-authorized? checks (check-gates ws current))
                       (u/fail! u/exit-conflict (str (when it (str (:id it) " ")) "authorization changed")))))]
    ;; Mark preflight explicitly. An arbitrary exception after entering the adapter
    ;; (even one with a local exit code) is not proof that nothing was sent.
    (try
      (require-gates! checks)
      (recheck!)
      (catch Exception e
        (throw (ex-info (ex-message e) (assoc (ex-data e) :http/refused? true) e))))
    (try
      (binding [http/*before-write* recheck!]
        (write!))
      (catch clojure.lang.ExceptionInfo e
        (when (:http/outcome-unknown? (ex-data e))
          (try (record-unconfirmed!)
               ;; Keep the warning about the write itself: it matters more than the log.
               (catch Exception log-error
                 (u/fail! u/exit-manual (str (ex-message e) ". Recording it in writes.log failed: "
                                             (ex-message log-error))
                          (ex-data e)))))
        (throw e)))))

(defn verify!
  "Return the verifier's result, or fail when the read-back contradicts the intended write."
  [verify-write plan receipt ref]
  (or (verify-write plan receipt)
      (u/fail! u/exit-manual (str "read-back did not show the " (name (:op plan))
                                  " write for " ref) {:writes/mismatch? true})))
