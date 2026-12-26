(ns taskdock.writes
  "Shared text input, item grants, gate checks and audit for remote writes."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.gates :as gates]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u])
  (:import [java.nio ByteBuffer]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file StandardOpenOption]))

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
  "The gates explicitly recorded on this item, excluding words in approval notes."
  [it]
  ;; Each entry starts with gate names, followed by its dated note. Words in the note
  ;; are approval context, so they do not count as additional gates.
  (let [entry #"\G\s*(?:;\s*)?([\w:, -]+) \(\d{4}-\d{2}-\d{2}(?:: .*?)?\)(?=;|$)"]
    (into #{} (mapcat (comp gates/parse-gates second))
          (re-seq entry (or (item/field (:doc it) "Granted") "")))))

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

(defn append-audit!
  "Append one JSON entry to the workspace write log."
  [ws entry]
  (let [path (fs/path (:root ws) "writes.log")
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

(defn require-gates!
  "Refuse the write if any required gate lacks a grant or approval."
  [checks]
  (let [missing (remove :granted checks)]
    (when (seq missing)
      (u/fail! u/exit-error
               (str "missing or forbidden gates: " (str/join ", " (map (comp name :gate) missing)))))))

(defn- still-authorized?
  "Whether each gate still has the basis it was planned with. An approval covers its own
  command, so a grant added meanwhile changes nothing. A grant that was relied on must still
  stand: writes.log records it as the basis. A forbidden gate is never granted."
  [planned current]
  (every? true? (map (fn [before now]
                       (and (:granted now)
                            (or (= :approval (:basis before)) (= (:basis before) (:basis now)))))
                     planned current)))

(defn apply-checked!
  "Run an authorized write while its claim and the basis of each gate still hold.
  Recheck before calling the adapter and on every HTTP write, including retries.
  If a recheck stops a write that an earlier attempt may have made, call record-unconfirmed!,
  which clears the cache and audits the write, before failing."
  [ws it checks check-gates write! record-unconfirmed!]
  (require-gates! checks)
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
    (recheck!)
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
                                  " write for " ref))))
