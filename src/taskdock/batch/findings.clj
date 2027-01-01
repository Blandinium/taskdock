(ns taskdock.batch.findings
  "Pure decoding and validation of private review worker output. Only the runner
  supplies the pinned revision and diff. Worker data cannot select a destination."
  (:require [cheshire.core :as json]
            [cheshire.factory :as factory]
            [clojure.string :as str]
            [taskdock.batch.policy :as policy]
            [taskdock.githost.diff :as diff]
            [taskdock.util :as u]))

(def ^:private strict-json
  ;; In particular, a second findings key must never erase the first list.
  (factory/make-json-factory {:strict-duplicate-detection true
                              :allow-unquoted-control-chars false}))

(defn- invalid! [reason]
  ;; Only fixed diagnostics may enter the run history, never JSON or diff text.
  (u/fail! u/exit-error reason {::policy/safe-reason reason}))

(defn- check! [ok reason]
  (when-not ok (invalid! reason)))

(defn- decode [raw]
  (check! (some? raw) "missing findings.json")
  (try
    (binding [factory/*json-factory* strict-json]
      (let [values (json/parsed-seq (java.io.StringReader. raw))]
        (when-not (next values) (first values))))
    ;; JSON exceptions can quote the worker's private input.
    (catch Exception _ (invalid! "invalid findings.json"))))

(defn- git-path? [file]
  ;; Git paths use forward slashes on every platform. Compare literally, without
  ;; normalizing an absolute path, traversal or an escaped display name into a pin.
  (and (string? file) (not (str/blank? file))
       (not (re-find #"^[A-Za-z]:|[\\\p{Cc}]" file))
       (not-any? #{"" "." ".."} (str/split file #"/" -1))))

(defn- finding-v1 [entry]
  (check! (and (map? entry) (= #{"file" "side" "line" "text"} (set (keys entry))))
          "expected file, side, line and text in each finding")
  (let [{:strs [file side line text]} entry]
    (check! (git-path? file) "invalid finding path")
    (check! (and (#{"new" "old"} side) (integer? line) (<= 1 line Long/MAX_VALUE))
            "invalid finding side or line")
    (check! (and (string? text) (not (str/blank? text))
                 (not (re-find #"[\p{Cc}&&[^\t\r\n]]" text)))
            "invalid finding text")
    {:file file :side side :line line :text (str/trim (str/replace text #"\r\n?" "\n"))}))

(defn- validate-v1 [sha files doc]
  (check! (and (= #{"version" "reviewed-sha" "findings"} (set (keys doc)))
               (vector? (get doc "findings")))
          "expected a findings array in findings.json")
  (check! (= sha (get doc "reviewed-sha")) "findings do not match reviewed SHA")
  (let [findings (mapv finding-v1 (get doc "findings"))
        pins (mapv (fn [{:keys [file side line]}]
                     {:file file (if (= "old" side) :old-line :line) line})
                   findings)]
    (check! (= (count findings) (count (set findings))) "duplicate finding")
    ;; Resolve the whole set or reject the attempt. Never retain code from the
    ;; diff or expose worker-supplied paths in checkpoint errors.
    (try
      (diff/resolve-lines (remove :warning files) pins (constantly nil))
      (catch Exception _ (invalid! "finding does not match the pinned diff")))
    {:version 1 :reviewed-sha sha :findings findings}))

(defn validate
  "Return a versioned local document for one complete JSON value, or throw a
  safe error. Only an explicit empty array means the worker found nothing."
  [sha pinned-diff raw]
  (check! (and (string? sha) (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" sha)
               (= sha (:sha pinned-diff)) (vector? (:files pinned-diff))
               (empty? (:warnings pinned-diff)))
          "missing, incomplete or stale review diff")
  (let [doc (decode raw)]
    (check! (map? doc) "expected one object in findings.json")
    (case (get doc "version")
      1 (validate-v1 sha (:files pinned-diff) doc)
      (invalid! "unsupported findings.json version"))))
