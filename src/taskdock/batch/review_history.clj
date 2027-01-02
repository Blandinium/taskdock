(ns taskdock.batch.review-history
  "Match imported reviews to durable batch outcomes. Item fields describe a
  proposed review. Only verified checkpoint facts establish a baseline."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.batch.git :as git]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as store]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn authority
  "Normalized browser host and optional non-default port."
  [{:keys [host port]}]
  (str host (when port (str ":" port))))

(defn review-key
  "Use the target path after adapter alias resolution. Neither number nor
  commit identifies a request across projects or host installations."
  [{:keys [kind path-prefix] :as info} reviewer-id repo number]
  [(authority info) (str (name kind) path-prefix) (str reviewer-id)
   (str/lower-case repo) (str number)])

(defn item-key
  "Only imported items carry review identity. Related alone is insufficient."
  [{:keys [doc]}]
  (when-let [host (item/field doc "Review host")]
    [host (item/field doc "Review instance") (item/field doc "Review reviewer")
     (some-> (item/field doc "Review repo") str/lower-case)
     (item/field doc "Review number")]))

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
        findings (assoc :assessment (select-keys findings [:path :digest]))))))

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
                  facts (vals (:items run))
                  :let [result (or (completing-success ws facts) (saved-success facts))]
                  :when result]
              result))))

(defn skip-reason
  "A known baseline can reveal a new target or reply even when the host still
  says the reviewer is waiting. A first review needs a live request or reason."
  [baseline {:keys [review-state review-reasons] :as row}]
  (cond
    ;; Submitting drafts or withdrawing a request can remove the request.
    ;; Only a new incoming request is a reason to do the same work again.
    (and baseline (= (dissoc (:snapshot baseline) :request) (dissoc (snapshot row) :request))
         (or (nil? (:request row)) (= (:request row) (get-in baseline [:snapshot :request]))))
    :already-reviewed
    baseline nil
    (= :waiting-on-author review-state) :waiting-on-author
    (and (= :changes-requested review-state) (empty? review-reasons)) :no-fresh-activity))

(defn pin-review!
  "Bind the imported snapshot to the live account and both branches.
  The worker must not inherit another reviewer's item after a token change."
  [host pins live]
  (let [{:keys [ref repo reviewer-id]} pins
        key (review-key (:host pins) reviewer-id repo (:num ((:parse-ref host) ref)))
        field #(item/field (:doc live) %)]
    (policy/check! (and (= key (item-key live))
                        (= (:sha pins) (field "Review head"))
                        (= (:target-sha pins) (field "Review target"))
                        (= (:target pins) (field "Review target branch")))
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
          (not (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str old)))) "full"
      (= old sha) "discussion"
      ;; Never fetch a missing baseline. Even a fast forward can merge the
      ;; target and change which lines belong to the MR.
      (git/with-local-reads
        #(and (git/descends? repo old sha) (same-base? repo target-sha old sha))) "incremental"
      :else "full")))

(defn discussion-snapshot
  "Pin the discussions supplied to the worker, including resolution state and
  edited text. The checkpoint needs only a digest, never the messages."
  [threads]
  (policy/check! (and (vector? threads) (= (count threads) (count (set (map :id threads)))))
                 "incomplete review discussions")
  (mapv (fn [{:keys [id resolved notes] :as thread}]
          (policy/check! (and (some? id) (seq notes)
                              (every? #(and (:id %) (string? (:text %))) notes))
                         "missing discussion evidence")
          {:id id :resolved resolved :note-ids (mapv :id notes)
           :digest (u/text-digest (pr-str thread))})
        (sort-by (comp str :id) threads)))

(defn context
  "Plan an imported review. A full fallback still carries every available
  concern and discussion, even when no old commit can be compared."
  [repo pins {:keys [baseline threads]}]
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
        changed (for [{:keys [id digest resolved]} discussions
                      :when (or (not= digest (old id)) (false? resolved))]
                  id)]
    {:mode scope :snapshot (snapshot pins) :baseline (:snapshot baseline)
     :threads threads :discussions discussions :missing-discussions missing
     :prior-concerns concerns :prior-concern-ids (vec ids)
     :required (vec (concat (when incomplete? ["full-diff"])
                            (map #(str "concern:" (:id %)) concerns)
                            (map #(str "thread:" %) (concat changed (map :id missing)))))}))
