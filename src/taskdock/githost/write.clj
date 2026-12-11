(ns taskdock.githost.write
  "Merge-request writes: read the target, show a draft or check gates and apply, then verify."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.githost.core :as host]
            [taskdock.lookups :as lookups]
            [taskdock.util :as u]
            [taskdock.writes :as writes])
  (:import [java.net URI]))

(defn- live!
  "Read fresh adapter data and report a missing or invalid MR."
  [adapter operation ref]
  (let [result ((operation adapter) ref)]
    (cond
      (:error result) (u/fail! u/exit-error (:error result))
      (:missing result) (u/fail! u/exit-error (str "merge request not found: " ref))
      :else result)))

(defn- find-thread
  "Find the thread within the MR, comparing IDs as displayed by the CLI."
  [threads thread]
  (some #(when (= thread (str (:id %))) %) threads))

(defn- url-authority
  "Extract the host and port of a web ref, ignoring case."
  [ref]
  (when (re-find #"^https?://" (str ref))
    (try
      (some-> (URI. ref) .getAuthority str/lower-case)
      (catch java.net.URISyntaxException _ nil))))

(defn- same-host?
  "Shorthand uses the configured host; full URLs must name the live MR's host."
  [ref live-url]
  (or (not (re-find #"^https?://" ref))
      (when-let [authority (url-authority live-url)]
        (= authority (url-authority ref)))))

(defn- plan!
  "Read the MR and check thread membership before building the draft or sending a write."
  [adapter op ctx]
  (let [ref (str/trim (cmd/arg! ctx 0 "REF"))
        thread (when (#{:reply :resolve} op) (cmd/arg! ctx 1 "THREAD"))
        text (when (#{:note :reply} op) (writes/text-input! ctx))
        {:keys [url title]} (live! adapter :mr-info ref)
        _ (when-not (same-host? ref url)
            (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        ;; A GitHub mutation takes a global thread ID, so verify membership on the selected PR.
        target (when thread (find-thread (live! adapter :mr-threads ref) thread))
        desired (not (get-in ctx [:opts :unresolve]))]
    (when (and thread (nil? target))
      (u/fail! u/exit-error (str "thread " thread " not found on " ref)))
    (when (and (= :reply op)
               (or (:individual-note (meta target))
                   (and (= :github (:kind adapter)) (nil? (:resolved target)))))
      (u/fail! u/exit-error "select a review discussion from mr threads"))
    (when (and (= :resolve op) (nil? (:resolved target)))
      (u/fail! u/exit-error "the selected thread cannot be resolved"))
    (cond-> {:op op :ref ref :title title :url url}
      thread (assoc :thread thread)
      (some? text) (assoc :text text)
      (= :resolve op) (assoc :before (:resolved target) :after desired
                             :noop? (= (:resolved target) desired)))))

(defn- named-by-item?
  "Compare canonical MR refs, including project aliases and full URLs on the target host."
  [env it {:keys [ref url]}]
  (let [key (lookups/mr-key env ref)]
    (when it
      (some #(and (same-host? % url) (= key (lookups/mr-key env %)))
            (lookups/mr-refs env (lookups/item-text it))))))

(defn- resolution
  "Render the boolean resolution state."
  [resolved]
  (if resolved "resolved" "unresolved"))

(defn- draft
  "Show the intended change and gate status, or report a no-op."
  [{:keys [op ref title thread before after text noop?] :as plan} checks]
  (let [{:keys [gate granted forbidden]} (first checks)]
    {:text (if noop?
             (str ref " " thread " already " (resolution after) ". Nothing to do.")
             (str "Draft\n" ref " — " title
                  (when thread (str "\nThread: " thread))
                  (case op
                    :resolve (str "\nResolution: " (resolution before) " -> " (resolution after))
                    (str "\nComment:\n" text))
                  "\nGates:\n" (name gate) ": "
                  (cond forbidden "forbidden" granted "granted" :else "not granted")))
     :data {:draft (not noop?) :no-op (boolean noop?)
            :changes [(dissoc plan :url :noop?)] :gates checks}}))

(defn- matching-note?
  "Match the server-issued ID and text, allowing the host to normalize line endings."
  [id text note]
  (let [normalize #(str/replace % #"\r\n?" "\n")]
    (and (= id (:id note))
         (string? (:text note))
         (= (normalize text) (normalize (:text note))))))

(defn- verified?
  "Read back the exact note by ID, or check the intended state on the original thread."
  [adapter {:keys [op ref thread text after]} {:keys [id]}]
  (case op
    :note (when id (matching-note? id text ((:read-note adapter) ref id)))
    :reply (when id
             (let [target (find-thread (live! adapter :mr-threads ref) thread)]
               (some #(matching-note? id text %) (:notes target))))
    :resolve (= after (:resolved (find-thread (live! adapter :mr-threads ref) thread)))))

(defn- apply-plan!
  "Apply, invalidate the old cache and audit the accepted write before verification."
  [{:keys [ws host] :as env} by it approved checks {:keys [op ref thread after] :as plan}]
  (writes/require-gates! checks)
  (let [{:keys [id] :as receipt} ((:apply-write host) plan)
        {:keys [gate basis]} (first checks)]
    (lookups/forget-mr! env ref)
    (try
      (writes/append-audit! ws {:time (str (u/now)) :by by :item (:id it) :ref ref
                               :change (select-keys plan [:op :thread :before :after])
                               :gate gate :basis basis
                               :approval (when (= basis :approval) approved)})
      (catch Exception e
        (u/fail! u/exit-error (str "MR write was made, but writes.log could not be updated: "
                                   (ex-message e)))))
    (writes/verify! (partial verified? host) plan receipt ref)
    {:text (case op
             :note (str ref " comment " id)
             :reply (str ref " " thread " reply " id)
             :resolve (str ref " " thread " " (resolution after)))
     :data (merge (select-keys plan [:op :ref :thread :after]) receipt)}))

(defn run-write
  "Plan an MR comment, reply or resolution. Draft mode only reads live data."
  [op mode {:keys [opts args] :as ctx}]
  (when (and (= :write mode) (not (:apply opts)))
    (u/fail! u/exit-error (str "mr " (name op) " writes only with --apply. To see a draft: taskdock mr draft "
                               (name op))))
  (when (> (count args) (if (= op :note) 1 2))
    (u/fail! u/exit-error (str "too many arguments for mr " (name op))))
  (when (:q opts)
    (u/fail! u/exit-error "MR writes require live merge request data; remove -q"))
  (let [ws (cmd/ws! ctx)
        by (cmd/by! ctx)
        hcfg (get-in ws [:config :git-host])
        adapter (or (host/adapter hcfg)
                    (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
        env {:ws ws :hcfg hcfg :host adapter}
        it (when (contains? opts :item) (writes/claimed-item! ws by (cmd/opt! ctx :item)))
        approved (when (contains? opts :approved) (cmd/opt! ctx :approved))
        plan (plan! adapter op ctx)
        required (when-not (:noop? plan) [:mr-comment])
        checks (writes/gate-checks ws it (named-by-item? env it plan) required approved)]
    (if (and (= :write mode) (not (:noop? plan)))
      (apply-plan! env by it approved checks plan)
      (draft plan checks))))
