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

(defn- same-field?
  "Compare descriptions as hosts store them, including empty bodies and line endings."
  [field a b]
  (if (= :text field)
    (let [normalize #(str/replace (or % "") #"\r\n?" "\n")]
      (= (normalize a) (normalize b)))
    (= a b)))

(defn- field-plan!
  "Plan creation or keep only the fields that differ from the live MR."
  [adapter op {:keys [opts] :as ctx}]
  (let [opening? (= :open op)
        {:keys [draft ready]} opts
        _ (when (and draft ready)
            (u/fail! u/exit-error "give either --draft or --ready"))
        title (when (or opening? (contains? opts :title)) (cmd/opt! ctx :title))
        _ (when-let [validate (and title (:validate-title adapter))] (validate title))
        fields (cond-> {}
                 title (assoc :title title)
                 (or (contains? opts :text) (contains? opts :text-file))
                 (assoc :text (writes/text-input! ctx))
                 (or opening? draft ready) (assoc :draft (boolean draft)))]
    (if opening?
      (let [source (cmd/opt! ctx :source)
            target (when (contains? opts :target) (cmd/opt! ctx :target))
            {:keys [repo target existing]} ((:open-target adapter) (cmd/opt! ctx :repo) source target)]
        (when existing
          (u/fail! u/exit-error (str "an open merge request already exists for these branches: " existing)))
        {:op op :repo repo :source source :target target :fields fields})
      (let [ref (str/trim (cmd/arg! ctx 0 "REF"))
            current (live! adapter :mr-fields ref)
            fields (into {} (remove (fn [[k v]] (same-field? k v (get current k)))) fields)]
        (when-not (same-host? ref (:url current))
          (u/fail! u/exit-error "the MR URL does not match the configured git host"))
        {:op op :ref ref :url (:url current) :title (:title current)
         :current current :fields fields :noop? (empty? fields)}))))

(defn- comment-plan!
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

(defn- field-draft
  "Display the branches on creation and the fields to be written."
  [{:keys [op repo source target fields]}]
  (str (when (= :open op) (str "Open in " repo "\nBranches: " source " -> " target))
       (when (contains? fields :title) (str "\nTitle: " (:title fields)))
       (when (contains? fields :text) (str "\nDescription:\n" (:text fields)))
       (when (contains? fields :draft) (str "\nStatus: " (if (:draft fields) "draft" "ready")))))

(defn- draft
  "Show the intended change and gate status, or report a no-op."
  [{:keys [op ref title thread before after text noop?] :as plan} checks]
  (let [{:keys [gate granted forbidden]} (first checks)]
    {:text (if noop?
             (if (= :edit op)
               (str ref " already has the requested fields. Nothing to do.")
               (str ref " " thread " already " (resolution after) ". Nothing to do."))
             (str "Draft\n" (when ref (str ref " — " title))
                  (when thread (str "\nThread: " thread))
                  (case op
                    (:open :edit) (field-draft plan)
                    :resolve (str "\nResolution: " (resolution before) " -> " (resolution after))
                    (str "\nComment:\n" text))
                  "\nGates:\n" (name gate) ": "
                  (cond forbidden "forbidden" granted "granted" :else "not granted")))
     :data {:draft (not noop?) :no-op (boolean noop?)
            :changes [(dissoc plan :url :noop? :current)] :gates checks}}))

(defn- matching-note?
  "Match the server-issued ID and text, allowing the host to normalize line endings."
  [id text note]
  (let [normalize #(str/replace % #"\r\n?" "\n")]
    (and (= id (:id note))
         (string? (:text note))
         (= (normalize text) (normalize (:text note))))))

(defn- verified?
  "Read back the requested fields, exact note, or resolution of the original thread."
  [adapter {:keys [op ref thread text after fields source target]} {:keys [id] result-ref :ref}]
  (case op
    (:open :edit) (let [actual (live! adapter :mr-fields (or result-ref ref))]
                    (and (every? (fn [[k v]] (same-field? k v (get actual k))) fields)
                         (or (= :edit op)
                             (and (= :opened (:state actual))
                                  (= source (:source actual)) (= target (:target actual))))))
    :note (when id (matching-note? id text ((:read-note adapter) ref id)))
    :reply (when id
             (let [target (find-thread (live! adapter :mr-threads ref) thread)]
               (some #(matching-note? id text %) (:notes target))))
    :resolve (= after (:resolved (find-thread (live! adapter :mr-threads ref) thread)))))

(defn- apply-plan!
  "Apply, invalidate the old cache and audit the accepted write before verification."
  [{:keys [ws host] :as env} by it approved checks {:keys [op thread after fields] :as plan}]
  (writes/require-gates! checks)
  (let [{:keys [id url status-error] :as receipt} ((:apply-write host) plan)
        ref (or (:ref receipt) (:ref plan))
        changed (cond-> fields status-error (dissoc :draft))
        {:keys [gate basis]} (first checks)]
    (lookups/forget-mr! env ref)
    (try
      (writes/append-audit! ws {:time (str (u/now)) :by by :item (:id it) :ref ref
                               :change (cond-> (select-keys plan [:op :thread :before :after :repo :source :target])
                                         (seq changed) (assoc :fields (sort (keys changed))))
                               :gate gate :basis basis
                               :approval (when (= basis :approval) approved)})
      (catch Exception e
        (u/fail! u/exit-error (str "MR write was made, but writes.log could not be updated: "
                                   (ex-message e)))))
    (when status-error
      (writes/verify! (partial verified? host) (assoc plan :fields changed) receipt ref)
      (u/fail! u/exit-error (str ref " fields updated, but draft status change failed: " status-error)))
    (writes/verify! (partial verified? host) plan receipt ref)
    (let [linked (when (and it (= :open op))
                   (try (cmd/add-related! ws (:id it) [ref])
                        (catch Exception e
                          (u/fail! u/exit-error (str "opened " ref " " url ", but linking it to "
                                                     (:id it) " failed: " (ex-message e))))))]
      {:text (str (case op
                    :open (str ref " " url)
                    :edit (str ref " edited: " url)
                    :note (str ref " comment " id)
                    :reply (str ref " " thread " reply " id)
                    :resolve (str ref " " thread " " (resolution after)))
                  (when linked (str "\n" (:path linked))))
       :data (cond-> (merge (select-keys plan [:op :ref :thread :after]) receipt)
               linked (assoc :path (:path linked)))})))

(defn run-write
  "Plan an MR write. Draft mode only reads live data."
  [op mode {:keys [opts args] :as ctx}]
  (when (and (= :write mode) (not (:apply opts)))
    (u/fail! u/exit-error (str "mr " (name op) " writes only with --apply. To see a draft: taskdock mr draft "
                               (name op))))
  (when (> (count args) (case op :open 0 (:edit :note) 1 2))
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
        fields? (#{:open :edit} op)
        plan (if fields? (field-plan! adapter op ctx) (comment-plan! adapter op ctx))
        required (when-not (:noop? plan) [(if fields? :open-mr :mr-comment)])
        checks (writes/gate-checks ws it (or (= :open op) (named-by-item? env it plan)) required approved)]
    (if (and (= :write mode) (not (:noop? plan)))
      (apply-plan! env by it approved checks plan)
      (draft plan checks))))
