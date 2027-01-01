(ns taskdock.batch.publication
  "Checkpoint-safe diagnostics for runner publication. These describe the failed step.
  Only the publication stage, live checks and grants decide what resume may do."
  (:require [taskdock.batch.policy :as policy]
            [taskdock.util :as u]))

;; Outcome describes the remote write, even when a later local link or read failed.
;; Never infer a successful or rejected write from the failure of a subsequent read.
(def ^:private steps
  ;; step                 operation               outcome    next action           failure and optional cause
  {:check-push          [:check-push            :unknown   :check-remote         "remote branch check failed"]
   :remote-changed      [:check-push            :not-sent  :check-remote         "remote branch changed before push" :conflict]
   :push                [:push                  :unknown   :check-remote         "git push failed"]
   :verify-push         [:verify-push           :unknown   :check-remote         "remote HEAD verification failed"]
   :push-mismatch       [:verify-push           :unknown   :check-remote         "remote HEAD verification failed" :mismatch]
   :plan-mr             [:plan-mr               :not-sent  :review-and-resume    "MR planning failed"]
   :create-mr           [:create-mr             :unknown   :reconcile-mr         "MR creation outcome uncertain"]
   :mr-rejected         [:create-mr             :rejected  :review-and-resume    "MR creation failed" :rejected]
   :link-mr             [:link-mr               :confirmed :check-link           "MR linking failed"]
   :link-changed        [:link-mr               :confirmed :check-link           "item changed while linking MR" :conflict]
   :verify-mr           [:verify-mr             :confirmed :verify-mr            "MR verification failed"]
   :reconcile-mr        [:reconcile-mr          :unknown   :reconcile-mr         "MR reconciliation failed"]
   :no-match            [:reconcile-mr          :unknown   :inspect-host         "MR reconciliation found no match" :no-match]
   :conflict            [:reconcile-mr          :unknown   :resolve-conflict     "MR reconciliation conflict" :conflict]
   :missing-link        [:link-mr               :confirmed :check-link           "MR not linked on closed item" :missing-link]
   :draft-missing       [:plan-ticket-note      :not-sent  :check-draft          "missing ticket note draft" :missing-draft]
   :draft-unreadable    [:plan-ticket-note      :not-sent  :check-draft          "unreadable ticket note draft" :unreadable-draft]
   :verify-draft        [:verify-ticket-note    :confirmed :check-draft          "unreadable ticket note draft" :unreadable-draft]
   :draft-changed       [:verify-ticket-note    :confirmed :check-draft          "ticket note draft changed before verification" :changed-draft]
   :plan-ticket-note    [:plan-ticket-note      :not-sent  :review-and-resume    "ticket note planning failed"]
   :note-gate           [:post-ticket-note      :not-sent  :review-and-resume    "ticket note gate refused" :refused]
   :post-ticket-note    [:post-ticket-note      :unknown   :inspect-ticket       "ticket note outcome uncertain"]
   :note-rejected       [:post-ticket-note      :rejected  :review-and-resume    "ticket note failed" :rejected]
   :verify-ticket-note  [:verify-ticket-note    :confirmed :verify-ticket-note   "ticket note verification failed"]
   :unconfirmed-note    [:reconcile-ticket-note :unknown   :inspect-ticket       "ticket note outcome uncertain" :unconfirmed]
   :closed-before-mr    [:reconcile-mr          :not-sent  :inspect-closed-item  "manual closure before MR open" :closed-item]
   :closed-before-note  [:reconcile-ticket-note :not-sent  :inspect-closed-item  "manual closure before ticket note" :closed-item]
   :closed-during-note  [:reconcile-ticket-note :unknown   :inspect-ticket       "manual closure with uncertain ticket note" :unconfirmed]})

(def ^:private actions
  {:check-remote "Check the remote branch, then resume to verify its tip"
   :review-and-resume "Resolve the failure and resume with the required grants"
   :reconcile-mr "Resume to reconcile against the host before retrying"
   :inspect-host "Check the host. Retry only after confirming no MR was created"
   :resolve-conflict "Resolve the MR conflict manually before resuming"
   :check-link "Inspect the item and MR link before resuming"
   :inspect-closed-item "Check the closed item and resolve publication manually"
   :verify-mr "Check the existing MR and resume verification"
   :check-draft "Check the ticket note draft and tracker before resuming"
   :inspect-ticket "Inspect the ticket and writes.log. Retry only if the note is absent"
   :verify-ticket-note "Check the posted note and resume verification"})

(defn- category [e status]
  (let [data (ex-data e)]
    (cond
      (or (true? (:http/timeout? data))
          (instance? java.net.http.HttpTimeoutException e)
          (instance? java.net.http.HttpTimeoutException (ex-cause e))) :timeout
      (= :unreachable (:http/status data)) :transport
      (true? (:http/refused? data)) :refused
      (true? (:writes/mismatch? data)) :mismatch
      (true? (:writes/audit-failed? data)) :audit-failed
      (and status (<= 500 status)) :server-error
      status :http-error
      :else :unknown)))

(defn data
  "Build failure metadata exclusively from runner constants and typed exception facts."
  ([step] (data step nil))
  ([step e]
   (let [[op outcome action reason cause] (steps step)
         raw (:http/status (ex-data e))
         status (when (and (integer? raw) (<= 100 raw 599)) raw)
         refused? (and (= :rejected outcome) (true? (:http/refused? (ex-data e))))]
     {::policy/safe-reason reason
      ::error (cond-> {:operation op
                       :category (if refused? :refused (or cause (category e status)))
                       :outcome (if refused? :not-sent outcome)
                       :next-action action}
                status (assoc :http-status status))})))

(defn describe
  "One line for the failed step and its safe recovery action, independent of live state."
  [{:keys [operation category http-status outcome next-action]}]
  (str (name operation) "  " (name category) (when http-status (str " HTTP " http-status))
       "  write=" (name outcome) "  " (actions next-action)))

(defn fail!
  "Replace the underlying exception with a safe diagnostic before leaving publication."
  [step e exit]
  (let [{::keys [error] :as facts} (data step e)]
    (u/fail! (or exit (u/exit-code e) u/exit-error)
             (str (::policy/safe-reason facts)
                  (when (= :refused (:category error)) " (authorization changed or write refused)")
                  ". " (describe error))
             facts)))

(defn attempt!
  "Run one publication operation, preserving its exit code unless exit is specified."
  ([step f] (attempt! step nil f))
  ([step exit f]
   (try (f)
        (catch Exception e (fail! step e exit)))))
