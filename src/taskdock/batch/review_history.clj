(ns taskdock.batch.review-history
  "Match imported reviews to durable batch outcomes. Item fields describe a
  proposed review. Only verified checkpoint facts establish a baseline."
  (:require [clojure.string :as str]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.store :as store]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.item :as item]
            [taskdock.store.files :as files]))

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
    {:key (:review-key existing-mr) :snapshot (snapshot existing-mr)
     :at (get-in execution [:ready :reviewed-at])}))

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
                  :let [result (or (completing-success ws facts) (:review-success facts))]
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
  [host pins baseline]
  (let [row ((:review-activity host) (:ref pins))
        {:keys [sha activity request]} (meta row)]
    (and (#{:requested :re-check :changes-requested :waiting-on-author} (:review-state row))
         (= sha (:sha pins)) activity (= activity (:activity pins))
         (= request (:request pins))
         (nil? (skip-reason baseline (merge row pins))))))
