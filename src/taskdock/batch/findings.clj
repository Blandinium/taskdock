(ns taskdock.batch.findings
  "Pure validation of private review worker output and local advisory verdicts.
  Only the caller supplies the pinned revision and diff. Worker data cannot
  select a destination or decide the verdict."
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

(defn- full-sha? [sha]
  (and (string? sha) (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" sha)))

(defn- review-text [text]
  (check! (and (string? text) (not (str/blank? text))
               (not (re-find #"[\p{Cc}&&[^\t\r\n]]" text)))
          "invalid finding text")
  (str/trim (str/replace text #"\r\n?" "\n")))

(defn- location [{:strs [file side line]}]
  (check! (git-path? file) "invalid finding path")
  (check! (and (#{"new" "old"} side) (integer? line) (<= 1 line Long/MAX_VALUE))
          "invalid finding side or line")
  {:file file :side side :line line})

(defn- pin [{:keys [file side line]}]
  {:file file (if (= "old" side) :old-line :line) line})

(defn- finding-v1 [entry]
  (check! (and (map? entry) (= #{"file" "side" "line" "text"} (set (keys entry))))
          "expected file, side, line and text in each finding")
  (assoc (location entry) :text (review-text (get entry "text"))))

(defn- validate-v1 [sha files doc]
  (check! (and (= #{"version" "reviewed-sha" "findings"} (set (keys doc)))
               (vector? (get doc "findings")))
          "expected a findings array in findings.json")
  (check! (= sha (get doc "reviewed-sha")) "findings do not match reviewed SHA")
  (let [findings (mapv finding-v1 (get doc "findings"))]
    (check! (= (count findings) (count (set findings))) "duplicate finding")
    ;; Resolve the whole set or reject the attempt. Never retain code from the
    ;; diff or expose worker-supplied paths in checkpoint errors.
    (try
      (diff/resolve-lines (remove :warning files) (mapv pin findings) (constantly nil))
      (catch Exception _ (invalid! "finding does not match the pinned diff")))
    {:version 1 :reviewed-sha sha :findings findings}))

(defn validate
  "Validate the runner's version 1 line comments. Only an explicit empty array
  means the worker found nothing. An incomplete review cannot satisfy this mode."
  [sha pinned-diff raw]
  (check! (and (full-sha? sha)
               (= sha (:sha pinned-diff)) (vector? (:files pinned-diff))
               (empty? (:warnings pinned-diff)))
          "missing, incomplete or stale review diff")
  (let [doc (decode raw)]
    (check! (map? doc) "expected one object in findings.json")
    (case (get doc "version")
      1 (validate-v1 sha (:files pinned-diff) doc)
      (invalid! "unsupported findings.json version"))))

;; Version 2 has a separate entry point so a partial assessment can never
;; masquerade as a successful version 1 review with zero line comments.
(defn- concern [entry]
  (check! (and (map? entry)
               (every? #{"id" "severity" "defect" "evidence" "text" "file" "side" "line"}
                       (keys entry)))
          "invalid review concern")
  (let [{:strs [id severity defect evidence text]} entry]
    (check! (and (string? id) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" id))
            "invalid concern id")
    (check! (#{"blocking" "minor" "suggestion"} severity) "invalid concern severity")
    ;; A defect needing correction overrides a worker's lower severity. Don't
    ;; guess from prose, which can also describe a risk that has been fixed.
    (when (contains? entry "defect")
      (check! (#{"correctness" "security" "data-loss"} defect) "invalid defect type"))
    (cond-> {:id id :severity (if defect "blocking" severity)
             :text (review-text text) :evidence (review-text evidence)}
      defect (assoc :defect defect)
      ;; A missing pin is valid. A partial or unsafe one is malformed.
      (some #(contains? entry %) ["file" "side" "line"]) (merge (location entry)))))

(defn- concerns [doc field]
  (when (contains? doc field)
    (let [entries (get doc field)]
      (check! (vector? entries) "expected an array of review concerns")
      (vec (distinct (map concern entries))))))

(defn- usable-patch? [{:keys [patch warning]}]
  ;; A stat-only diff can have a matching head but no lines to review.
  (and (not warning) (string? patch) (not (str/blank? patch))))

(defn- current-line? [files finding]
  ;; Resolve only after structural validation. A well-formed pin can have
  ;; disappeared from the current diff without the underlying issue going away.
  (boolean
   (and (seq files) (:file finding)
        (try
          (diff/resolve-lines files [(pin finding)] (constantly nil))
          (catch Exception _ false)))))

(defn- recommendation [gaps certain outstanding]
  (let [blockers (filter #(= "blocking" (:severity %)) outstanding)
        verdict (cond (or (seq gaps) (not certain)) "INCONCLUSIVE"
                      (seq blockers) "REQUEST CHANGES"
                      (seq outstanding) "COMMENT"
                      :else "APPROVE")]
    {:verdict verdict
     :complete (empty? gaps)
     :certain (boolean certain)
     :counts (frequencies (map :severity outstanding))
     :explanation
     (str/join " "
               (concat gaps
                       (when-not certain ["The assessment is uncertain."])
                       (cond
                         (seq blockers) (for [{:keys [id text evidence]} blockers]
                                          (str "Blocking concern " id " — " evidence " " text))
                         (seq outstanding) ["Only nonblocking concerns were reported."]
                         (= verdict "APPROVE") ["The review is complete with no new or outstanding prior concerns."])))}))

(defn- review-context [doc]
  (check! (and (map? doc) (= 2 (get doc "version"))
               (every? #{"version" "reviewed-sha" "scope" "change-summary" "rationale"
                         "complete" "certain" "advice" "findings" "prior-concerns" "reassessed"} (keys doc)))
          "expected a version 2 review object")
  (doseq [field ["complete" "certain"] :when (contains? doc field)]
    (check! (boolean? (get doc field)) "invalid review assessment flag"))
  ;; Advice is optional and has no vote, even when it conflicts with the evidence.
  (when (contains? doc "advice")
    (check! (#{"APPROVE" "COMMENT" "REQUEST CHANGES" "INCONCLUSIVE"} (get doc "advice"))
            "invalid review advice"))
  (into {} (for [k [:scope :change-summary :rationale]
                 :when (contains? doc (name k))]
             [k (review-text (get doc (name k)))])))

(defn- reassessments [doc context]
  (when (contains? doc "reassessed")
    (let [rows (get doc "reassessed")
          required (set (:required context))]
      (check! (and context (vector? rows)
                   (= (count rows) (count (set (map #(get % "id") rows)))))
              "invalid reassessments")
      (mapv (fn [row]
              (check! (and (map? row) (= #{"id" "evidence"} (set (keys row)))
                           (required (get row "id")))
                      "invalid reassessment")
              {:id (get row "id") :evidence (review-text (get row "evidence"))})
            rows))))

(defn- previous-finding? [context]
  ;; A worker can rediscover a defect on a different line or assign a new
  ;; ID to an existing comment. Neither is permission to draft it again.
  (let [ids (set (:prior-concern-ids context))
        normalize #(str/replace (str/trim %) #"\s+" " ")
        texts (into #{} (map (comp normalize :text))
                    (concat (:prior-concerns context) (mapcat :notes (:threads context))))]
    (fn [{:keys [id text]}] (or (ids id) (texts (normalize text))))))

(defn validate-review
  "Validate a version 2 worker JSON document against the expected SHA and host
  diff. Return a private assessment including the derived verdict and explanation.
  Only :findings have current lines. :local-findings and :prior-concerns still
  count toward the verdict. Never use the explanation in shared diagnostics."
  ([sha pinned-diff raw] (validate-review sha pinned-diff raw nil))
  ([sha pinned-diff raw history]
   (let [doc (decode raw)
         context (review-context doc)
         reassessed (reassessments doc history)]
     (check! (and (full-sha? sha) (= sha (get doc "reviewed-sha"))
                  (or (nil? (:sha pinned-diff)) (= sha (:sha pinned-diff))))
             "review does not match pinned SHA")
     (let [{:strs [complete certain]} doc
           reported-prior (concerns doc "prior-concerns")
           new-findings (concerns doc "findings")
           prior (vec (distinct (concat reported-prior (filter (previous-finding? history) new-findings))))
           ;; Count exact repeats once. A previously reported issue stays
           ;; local even if the worker repeats it as a new line comment.
           prior-ids (set (map :id prior))
           outstanding (distinct (concat prior new-findings))
           _ (check! (= (count outstanding) (count (set (map :id outstanding))))
                     "conflicting entries for the same concern id")
           files (:files pinned-diff)
           patches (when (and (= sha (:sha pinned-diff)) (vector? files) (empty? (:warnings pinned-diff)))
                     (filterv usable-patch? files))
           gaps (cond-> []
                  (or (nil? patches) (not= (count files) (count patches))) (conj "The diff is missing or incomplete.")
                  (not complete) (conj "Review evidence is incomplete.")
                  (not-every? context [:scope :change-summary :rationale]) (conj "Review context is missing.")
                  (nil? new-findings) (conj "New findings were not reported.")
                  (nil? reported-prior) (conj "Prior concerns were not assessed.")
                  (not-every? (set (map :id reassessed)) (:required history))
                  (conj "Missing evidence for earlier concerns, discussions or the full review."))
           by-line (group-by #(current-line? patches %)
                             (remove #(prior-ids (:id %)) new-findings))]
       (merge context
              (when history
                {:review-context (dissoc history :threads :prior-concerns)
                 :reassessed (vec reassessed)})
              {:version 2 :reviewed-sha sha
               :findings (get by-line true []) :local-findings (get by-line false [])
               :prior-concerns prior}
              (recommendation gaps certain outstanding))))))
