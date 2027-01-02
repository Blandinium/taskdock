(ns taskdock.batch.review-history
  "Match imported reviews to durable batch outcomes. Item fields describe a
  proposed review. Only verified checkpoint facts establish a baseline."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.batch.git :as git]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.review-summary :as summary]
            [taskdock.batch.store :as store]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.githost.review-ref :as review-ref]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn members
  "Read the ordered imported snapshots. A malformed group must never fall
  through to ordinary single-request handling."
  [{:keys [doc]}]
  (when (= "v1" (item/field doc "Taskdock review group"))
    (let [value (item/field doc "Review members")
          rows (try (json/parse-string-strict value true) (catch Exception _ nil))]
      (policy/check! (and (vector? rows) (<= 2 (count rows) 10)
                          (every? #(and (:review-key %) (:checkout %) (:ref %) (:link %)) rows)
                          (= (count rows) (count (set (map :review-key rows)))))
                     "invalid Review members")
      rows)))

(defn item-key
  "Only imported items carry review identity. Related alone is insufficient."
  [{:keys [doc member]}]
  (or (:review-key member)
      (when-let [host (item/field doc "Review host")]
        [host (item/field doc "Review instance") (item/field doc "Review reviewer")
         (some-> (item/field doc "Review repo") str/lower-case)
         (item/field doc "Review number")])))

(defn snapshot
  "Include retargeting even when two target branches currently share a tip."
  [row]
  (select-keys row [:sha :target-sha :target :activity :request]))

(defn success
  "Record a completed assessment separately from mutable attempt state. A
  later skip or failed retry must not replace the last successful baseline."
  [{:keys [existing-mr publication execution] :as facts}]
  (when (and (:activity existing-mr) (policy/ready-verified? facts)
             (= :verified (:stage publication))
             (= (:sha existing-mr) (get-in execution [:ready :reviewed-sha])))
    (policy/check-review-receipt! facts)
    (let [{:keys [reviewed-at findings]} (:ready execution)]
      (cond-> {:key (:review-key existing-mr) :snapshot (snapshot existing-mr) :at reviewed-at}
        ;; A later attempt can replace :ready. Keep the immutable reference
        ;; with this success, leaving all concern text in private storage.
        findings (assoc :assessment (select-keys findings [:path :digest]))
        ;; GitHub verifies pending comment identities in finding order.
        ;; GitLab draft note IDs are unrelated to eventual discussion IDs.
        (:draft-receipt publication)
        (assoc :receipt (select-keys (:draft-receipt publication) [:comment-ids :draft-ids]))))))

(defn- completing-success [ws {:keys [id completion existing-mr] :as facts}]
  ;; A concurrent import may see the archive rename before the final
  ;; checkpoint save. Require the runner's verified claim and work digest,
  ;; just as resume does. A manual close alone proves nothing.
  (when (and (:activity existing-mr) (= :completing (:stage completion))
             (= :done (:target-state completion)))
    (let [live (files/find-item ws id)]
      (when (and (= :done (:state live))
                 (#{:state-2-rewrite :state-3-cleanup}
                  (policy/classify-completing facts live (policy/work-digest live))))
        (success facts)))))

(defn- saved-success [{:keys [review-success execution existing-mr]}]
  ;; Older successes did not copy the path and digest. Recover them only
  ;; when the saved result still describes that exact assessment.
  (let [{:keys [reviewed-at reviewed-sha findings]} (:ready execution)]
    (cond-> review-success
      (and review-success (not (:assessment review-success)) findings
           (= reviewed-at (:at review-success))
           (= reviewed-sha (:sha existing-mr))
           (= (:snapshot review-success) (snapshot existing-mr)))
      (assoc :assessment (select-keys findings [:path :digest])))))

(defn baselines
  "Latest success per request in this workspace, independent of run status,
  scratch files and subsequent updates to other items in the same run."
  [ws]
  (let [runs (map config/read-edn-file (fsx/list-files (store/folder) ".edn"))]
    (reduce (fn [index {:keys [key at] :as result}]
              (if (> at (get-in index [key :at] -1)) (assoc index key result) index))
            {}
            (for [run runs :when (and (= (str (:root ws)) (:workspace run)) (map? (:items run)))
                  parent (vals (:items run)) facts (or (:reviews parent) [parent])
                  :let [result (or (completing-success ws facts) (saved-success facts))]
                  :when result]
              (cond-> result
                (:reviews parent)
                (assoc :peers (vec (for [m (:reviews parent)
                                         :when (or (:context m) (:review-success m))
                                         :let [mr (:existing-mr m)]
                                         :when (not= (:key result) (:review-key mr))]
                                     (select-keys mr [:review-key :reviewer-id :ref :repo])))))))))

(defn with-previous-reviews
  "Freeze the previous completed pass when starting a run. Re-rendering a
  historical report must never pick up later reviews. Unlike import baselines,
  this history also covers reviews without imported activity metadata."
  [{:keys [workspace items] :as run}]
  (if-not (some #(or (:reviews %) (:existing-mr %)) (vals items))
    run
    (let [successes
          (for [file (fsx/list-files (store/folder) ".edn")
                :let [prior (config/read-edn-file file)]
                :when (and (= workspace (:workspace prior)) (map? (:items prior)))
                [id parent] (:items prior)
                {:keys [review-success review-pass execution] :as it} (or (:reviews parent) [parent])
                ;; A manual closure, skip or failed staging is not a pass.
                :when (and (:existing-mr it) (or review-pass review-success))
                :let [ready (:ready execution)
                      target (summary/review-target it)]
                :when (:key target)]
            (merge target {:run-id (:id prior) :item id :attempt-id (:attempt-id ready)
                           :reviewed-sha (or (get-in review-success [:snapshot :sha]) (:reviewed-sha ready))
                           :reviewed-at (or (:at review-success) (:reviewed-at ready))
                           :pass review-pass}))
          ;; Legacy successes have no pass number. Count a run only once
          ;; per canonical key, regardless of retries or duplicate selections.
          previous (into {} (for [[key rows] (group-by :key successes)
                                  :let [latest (last (sort-by (juxt :reviewed-at :run-id) rows))]]
                              [key (-> latest (dissoc :key)
                                       (update :pass #(or % (count (set (map :run-id rows))))))]))
          attach (fn [it]
                   (if-let [row (and (:existing-mr it) (previous (:key (summary/review-target it))))]
                     (assoc it :previous-review row)
                     it))]
      (assoc run :items (update-vals items #(if (:reviews %)
                                              (update % :reviews (partial mapv attach))
                                              (attach %)))))))

(defn- same-activity? [previous {:keys [activity request]}]
  ;; Submitting drafts or withdrawing a request can remove the request.
  ;; Only a new incoming request is a reason to do the same work again.
  (and (= activity (:activity previous))
       (or (nil? request) (= request (:request previous)))))

(defn skip-reason
  "Check exact reviewed pins and first-review eligibility. Keep this check
  independent of what Git history happens to be available during a run."
  [baseline {:keys [review-state review-reasons] :as row}]
  (cond
    (and baseline (same-activity? (:snapshot baseline) row)
         (= (:target row) (get-in baseline [:snapshot :target]))
         (= (:sha row) (get-in baseline [:snapshot :sha]))
         (= (:target-sha row) (get-in baseline [:snapshot :target-sha])))
    :already-reviewed
    baseline nil
    (= :waiting-on-author review-state) :waiting-on-author
    (and (= :changes-requested review-state) (empty? review-reasons)) :no-fresh-activity))

(defn- full-sha? [sha]
  (boolean (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str sha))))

(defn- local-output [repo & args]
  (let [{:keys [exit out err]} (git/git-sh repo nil ["--no-replace-objects" "-c" "core.quotePath=true"] args)]
    (when (and (zero? exit) (str/blank? err)) out)))

(defn- merge-base [repo {:keys [sha target-sha]}]
  ;; Multiple merge bases are ambiguous. Never let Git pick one arbitrarily.
  (when (every? full-sha? [sha target-sha])
    (let [base (some-> (local-output repo "merge-base" "--all" target-sha sha) str/trim)]
      (when (full-sha? base) base))))

(defn- change [repo base sha]
  ;; Keep the old blob and hunk positions alongside the exact patch text.
  (when-let [patch (local-output repo "diff" "--no-color" "--no-ext-diff" "--no-textconv"
                                 "--no-renames" "--full-index" "--unified=3" "--ignore-submodules=none"
                                 "--submodule=short" base sha "--")]
    ;; Lossy decoding could make two different patches look identical.
    (when-not (str/includes? patch "\uFFFD")
      (mapv (fn [file]
              (let [index #"\nindex ([0-9a-f]+)\.\.[0-9a-f]+(?=(?: [0-7]+)?\n--- )"
                    hunk #"\n@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,\d+)? @@[^\n]*"]
                {:blob (second (re-find index file))
                 :positions (mapv (fn [[_ start n dest]]
                                    [(parse-long start) (parse-long (or n "1")) (parse-long dest)])
                                  (re-seq hunk file))
                 :body (-> file (str/replace index "\nindex") (str/replace hunk "\n@@"))}))
            (str/split patch #"(?m)^diff --git ")))))

(defn- mapped-start [edits start length]
  ;; Zero-context insertions name the preceding line. An edit touching
  ;; the reviewed range makes the mapping uncertain.
  (reduce (fn [line [_ pos removed added]]
            (let [n (parse-long (or removed "1"))
                  at (+ (parse-long pos) (if (zero? n) 1 0))]
              (cond
                (<= (+ at n) start) (+ line (- (parse-long (or added "1")) n))
                (>= at (+ start length)) (reduced line)
                :else (reduced nil))))
          start edits))

(defn- same-file-change? [repo old new]
  (and (= (:body old) (:body new))
       (= (count (:positions old)) (count (:positions new)))
       (if (= (:blob old) (:blob new))
         (= (:positions old) (:positions new))
         ;; For a changed base, only trust unchanged, unique stretches of
         ;; lines. Repeated context cannot establish which occurrence moved.
         (let [lines (fn [blob]
                       (when (full-sha? blob)
                         (when-let [s (local-output repo "cat-file" "blob" blob)]
                           (when-not (str/includes? s "\uFFFD") (str/split s #"\n" -1)))))
               a (lines (:blob old)) b (lines (:blob new))
               delta (when (and a b)
                       (local-output repo "diff" "--no-ext-diff" "--no-textconv" "--unified=0"
                                     (:blob old) (:blob new)))
               edits (when delta (re-seq #"(?m)^@@ -(\d+)(?:,(\d+))? \+\d+(?:,(\d+))? @@" delta))
               unique? (fn [xs part]
                         (let [text (str "\n" (str/join "\n" xs) "\n")
                               match (str "\n" (str/join "\n" part) "\n")]
                           (= (str/index-of text match) (str/last-index-of text match))))]
           (and (seq edits)
                (every? true?
                        (map (fn [[i n p] [j m q]]
                               (and (= n m) (pos? n) (= j (mapped-start edits i n)) (= (- j i) (- q p))
                                    (let [part (subvec a (dec i) (+ (dec i) n))]
                                      (and (= part (subvec b (dec j) (+ (dec j) n)))
                                           (unique? a part) (unique? b part)))))
                             (:positions old) (:positions new))))))))

(defn- same-change? [repo previous row]
  ;; A missing revision or an incomplete history cannot justify a skip.
  (try
    (git/with-local-reads
      #(when (= "false" (some-> (local-output repo "rev-parse" "--is-shallow-repository") str/trim))
         (let [a (merge-base repo previous) b (merge-base repo row)]
           (when (and a b)
             (if (= a b)
               ;; With the same base only identical trees can be equivalent.
               (some? (local-output repo "diff" "--quiet" "--no-ext-diff" "--no-textconv"
                                    "--ignore-submodules=none" (:sha previous) (:sha row) "--"))
               (when-let [old (change repo a (:sha previous))]
                 (when-let [new (change repo b (:sha row))]
                   (and (= (count old) (count new))
                        (every? true? (map (partial same-file-change? repo) old new))))))))))
    (catch Exception _ false)))

(defn discovery-skip-reason
  "Only discovery can skip equivalent changes. A host revision can stand in
  for a missing checkpoint only when commits are the sole activity."
  [repo baseline {:keys [previous-revision review-reasons request target] :as row}]
  (or (skip-reason baseline row)
      (let [previous (if baseline (:snapshot baseline) previous-revision)]
        (when (and repo previous (not (str/blank? target)) (= target (:target previous))
                   (if baseline
                     (same-activity? previous row)
                     (and (nil? request) (= #{:new-commits} (set (keys review-reasons)))))
                   (same-change? repo previous row))
          :target-only))))

(defn pin-review!
  "Bind the imported snapshot to the live account and both branches.
  The worker must not inherit another reviewer's item after a token change."
  [host pins live]
  (let [{:keys [ref repo reviewer-id]} pins
        key (review-ref/review-key (:host pins) reviewer-id repo (:num ((:parse-ref host) ref)))
        member (:member live)
        field (if member
                {"Review head" (:sha member) "Review target" (:target-sha member)
                 "Review target branch" (:target member) "Review activity" (:activity member)
                 "Review request" (:request member)}
                #(item/field (:doc live) %))]
    (policy/check! (and (= key (item-key live))
                        (= (:sha pins) (field "Review head"))
                        (= (:target-sha pins) (field "Review target"))
                        (= (:target pins) (field "Review target branch"))
                        (or (nil? member) (= (:source pins) (:source member))))
                   "review identity or revisions changed, import reviews again")
    (assoc pins :review-key key :activity (field "Review activity")
           :request (when-not (= "-" (field "Review request")) (field "Review request")))))

(defn current?
  "Check the live request and discussion against the imported snapshot.
  Never advance the baseline to activity the worker hasn't seen."
  [row pins baseline]
  (let [{:keys [sha activity request]} (meta row)]
    (and (#{:requested :re-check :changes-requested :waiting-on-author} (:review-state row))
         (= sha (:sha pins)) activity (= activity (:activity pins))
         (= request (:request pins))
         (nil? (skip-reason baseline (merge row pins))))))

(defn- previous-assessment [{:keys [assessment snapshot]}]
  ;; A missing or edited file invalidates the shortcut, never the current
  ;; review. Do not recover private prose from a worker's scratch directory.
  (try
    (let [{:keys [path digest]} assessment]
      (when (and path (fs/directory? (fs/parent path) {:nofollow-links true}))
        (let [raw (fsx/read-regular-text-nofollow path)]
          (when (= digest (u/text-digest raw))
            (let [doc (json/parse-string raw true)]
              (when (and (= 2 (:version doc)) (:complete doc) (:certain doc)
                         (= (:sha snapshot) (:reviewed-sha doc))
                         ;; Legacy assessments supply concerns for a full
                         ;; review, but lack the snapshot for a shortcut.
                         (or (not (:review-context doc))
                             (= snapshot (get-in doc [:review-context :snapshot]))))
                doc))))))
    (catch Exception _ nil)))

(defn- same-base? [repo target old head]
  (let [base #(git/git-sh repo ["merge-base" "--all" target %])
        a (base old) b (base head)]
    (and (zero? (:exit a)) (zero? (:exit b)) (= (:out a) (:out b)))))

(defn- mode [repo previous {:keys [sha target target-sha]}]
  (let [old (:sha previous)]
    (cond
      (or (not= target (:target previous)) (not= target-sha (:target-sha previous))
          (not (full-sha? old))) "full"
      (= old sha) "discussion"
      ;; Never fetch a missing baseline. Even a fast forward can merge the
      ;; target and change which lines belong to the MR.
      (git/with-local-reads
        #(and (git/descends? repo old sha) (same-base? repo target-sha old sha))) "incremental"
      :else "full")))

(defn- host-id? [id]
  (or (pos-int? id) (and (string? id) (not (str/blank? id)))))

(defn discussion-snapshot
  "Pin the discussions supplied to the worker, including resolution state and
  edited text. The checkpoint needs only a digest, never the messages."
  [threads]
  (let [notes (mapcat :notes threads)]
    (policy/check! (and (vector? threads) (= (count threads) (count (set (map (comp str :id) threads))))
                        (= (count notes) (count (set (map :id notes)))))
                   "incomplete review discussions"))
  (mapv (fn [{:keys [id resolved notes] :as thread}]
          (policy/check! (and (host-id? id) (contains? thread :resolved)
                              (or (nil? resolved) (boolean? resolved)) (seq notes)
                              (every? #(and (host-id? (:id %)) (string? (:text %))
                                            (not (str/blank? (:text %)))) notes))
                         "missing discussion evidence")
          {:id id :resolved resolved :note-ids (mapv :id notes)
           :digest (u/text-digest (pr-str thread))})
        (sort-by (comp str :id) threads)))

(defn- thread-url [{:keys [host repo review-key]} root scheme]
  ;; Build the link from the verified project. Neither prose nor a worker
  ;; supplied URL can redirect the reviewer to a different host.
  (let [github? (= :github (:kind host))
        comment (if github? (:database-id root) (:id root))]
    (when (pos-int? comment)
      (str scheme "://" (review-ref/authority host) (:path-prefix host) "/" repo
           (if github? "/pull/" "/-/merge_requests/") (last review-key)
           (if github? "#discussion_r" "#note_") comment))))

(defn- published-match?
  [pins {:keys [author-id notes original]} sha [finding receipt-id]]
  (let [root (first notes)]
    (case (get-in pins [:host :kind])
      :github (= receipt-id (:database-id root))
      :gitlab
      ;; Draft IDs cannot prove publication. Require the reviewer, exact
      ;; original text and the full original pin, then check uniqueness.
      (let [old? (= "old" (:side finding))]
        (and (= author-id (:reviewer-id pins)) (= sha (:head_sha original))
             (= (:text finding) (:text root))
             (= (:file finding) (if old? (:old_path original) (:new_path original)))
             (= (:line finding) (if old? (:old_line original) (:new_line original)))))
      false)))

(defn- link-threads [pins threads baseline doc scheme]
  (let [prior (into {} (map (juxt :thread-id identity)) (:thread-actions doc))
        roots (into {} (map (juxt :comment-id :thread-id)) (:thread-actions doc))
        receipt (:receipt baseline)
        staged (map vector (:findings doc) (or (:comment-ids receipt) (:draft-ids receipt)))
        matches (into {} (for [t threads :when (boolean? (:resolved t))]
                           [(:id t) (mapv first (filter #(published-match? pins t (:reviewed-sha doc) %) staged))]))
        counts (frequencies (map :id (mapcat val matches)))]
    (mapv
     (fn [{:keys [id notes resolved] :as thread}]
       (if (nil? resolved)
         thread
         (let [root (first notes)
               last-row (prior id)
               same? (= (:id root) (:comment-id last-row))
               candidates (matches id)
               match (first candidates)
               ambiguous? (or (and last-row (not same?))
                              (and (roots (:id root)) (not= id (roots (:id root))))
                              (and match (or (next candidates) (> (counts (:id match)) 1))))]
           (cond-> (assoc thread :url (thread-url pins root scheme))
             same? (assoc :previous last-row)
             ambiguous? (assoc :ambiguous true)
             (and (not ambiguous?) (or match (:finding-id last-row)))
             (assoc :finding-id (or (:finding-id last-row) (:id match)))))))
     threads)))

(defn context
  "Plan an imported review. A full fallback still carries every available
  concern and discussion, even when no old commit can be compared."
  [repo pins {:keys [baseline threads scheme]}]
  (let [doc (previous-assessment baseline)
        previous (:review-context doc)
        concerns (vec (concat (:findings doc) (:local-findings doc) (:prior-concerns doc)))
        ids (distinct (concat (:prior-concern-ids previous) (map :id concerns)))
        old (into {} (map (juxt :id :digest)) (:discussions previous))
        discussions (discussion-snapshot threads)
        current (set (map :id discussions))
        missing (filterv #(and (false? (:resolved %)) (not (current (:id %)))) (:discussions previous))
        ;; A vanished open thread is not evidence that it was resolved.
        incomplete? (or (and baseline (nil? previous)) (seq missing))
        scope (if incomplete? "full" (mode repo (:snapshot previous) pins))
        ;; A later push can regress a resolved concern without any new
        ;; discussion activity. Always check it against the current code.
        changed (for [{:keys [id digest resolved]} discussions
                      :when (or (not= digest (old id)) (boolean? resolved))]
                  id)]
    {:mode scope :snapshot (snapshot pins) :baseline (:snapshot baseline)
     :threads (link-threads pins threads baseline doc (or scheme "https"))
     :discussions discussions :missing-discussions missing
     :prior-concerns concerns :prior-concern-ids (vec ids)
     :required (vec (concat (when incomplete? ["full-diff"])
                            (map #(str "concern:" (:id %)) concerns)
                            (map #(str "thread:" %) (concat changed (map :id missing)))))}))
