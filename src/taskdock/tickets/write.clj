(ns taskdock.tickets.write
  "Ticket write commands: plan and show drafts, check gates, then apply, audit and verify.

  Each write has two commands that share one plan: `ticket draft <verb>` only shows the draft,
  `ticket <verb> --apply` writes. They are separate commands, not one command with a flag, because
  permission rules (Claude Code's, among others) match the start of a command: a rule can allow
  `taskdock ticket draft` and ask before `taskdock ticket`."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.lookups :as lookups]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(def ^:private op-gate
  {:create :ticket-create :note :ticket-note :edit :ticket-update :status :ticket-update
   :assign :ticket-update})

(defn- check-ref! [tcfg ref]
  (when-not (tickets/valid-ref? tcfg ref)
    (u/fail! u/exit-error (str "not a ticket ref: " ref)))
  ref)

(defn- request [ctx tcfg op]
  (if (= :create op)
    (let [{:keys [project type labels]} (:create tcfg)
          opts (:opts ctx)
          project (or (:project opts) project (:repo tcfg) (:project tcfg))
          type (or (:type opts) type)
          related (mapv #(check-ref! tcfg %) (:related opts))
          text (writes/text-input! ctx)]
      (when (str/blank? project)
        (u/fail! u/exit-error "give --project or configure a default ticket project"))
      (when (and type (#{:github :gitlab} (:adapter tcfg)))
        (u/fail! u/exit-error "--type is unavailable for this ticket system"))
      {:op op :title (cmd/opt! ctx :title) :project project :type type
       :labels (vec (or (:label opts) labels))
       :text (if (seq related)
               (str text "\n\nRelated: " (str/join ", " related))
               text)})
    (cond-> {:op op :ref (check-ref! tcfg (cmd/arg! ctx 0 "REF"))}
      (= :note op) (assoc :text (writes/text-input! ctx))
      (= :edit op) (merge (let [{:keys [title text text-file]} (:opts ctx)]
                            (when-not (or title text text-file)
                              (u/fail! u/exit-error "give --title, --text or --text-file"))
                            (cond-> {}
                              title (assoc :new-title (cmd/opt! ctx :title))
                              (or text text-file) (assoc :text (writes/text-input! ctx)))))
      (= :status op) (assoc :target (cmd/arg! ctx 1 "STATUS"))
      (= :assign op) (assoc :target (cmd/arg! ctx 1 "USER")))))

(defn- gate-checks [ws adapter it ref required approved]
  (let [env {:tcfg (get-in ws [:config :tickets]) :tickets adapter}
        named? (or (nil? ref)
                   (and it
                        (some #{(lookups/ticket-key env ref)}
                              (map #(lookups/ticket-key env %)
                                   (lookups/ticket-refs env (lookups/item-text it))))))]
    (writes/gate-checks ws it named? required approved)))

(defn- audit-change [plan]
  (case (:op plan)
    :create (select-keys plan [:op :title])
    :note {:op :note :first-line (or (first (str/split-lines (:text plan))) "")}
    :edit (cond-> {:op :edit}
            (contains? plan :after-title) (assoc :before (:before-title plan)
                                                 :after (:after-title plan))
            (contains? plan :after-text)
            (assoc :description-first-line (or (first (str/split-lines (:after-text plan))) "")))
    (select-keys plan [:op :before :after])))

(defn- apply-plan! [{:keys [ws by approved item adapter]} checks plan]
  (let [receipt ((:apply-write adapter) plan)
        ref (or (:ref receipt) (:ref plan))
        gate (op-gate (:op plan))
        basis (:basis (some #(when (= gate (:gate %)) %) checks))]
    ;; The server has changed now, whatever read-back says below: drop the stale cache entry
    ;; first, so `refs` shows the new state at once rather than after :cache :max-age.
    (lookups/forget-ticket! {:ws ws :tcfg (get-in ws [:config :tickets]) :tickets adapter} ref)
    ;; Log the accepted write before read-back, which can fail or expose a workflow mismatch.
    (try
      (writes/append-audit! ws {:time (str (u/now)) :by by :item (:id item) :ref ref
                               :change (audit-change plan) :gate gate :basis basis
                               :approval (when (= basis :approval) approved)})
      (catch Exception e
        (u/fail! u/exit-error (str "ticket write was made, but writes.log could not be updated: "
                                   (ex-message e)))))
    (writes/verify! (:verify-write adapter) plan receipt ref)))

(defn- display [value]
  (if (nil? value) "none" (str value)))

(defn- draft [plans checks]
  (let [[plan follow-up] plans
        {:keys [op ref title before after project type labels text noop?]} plan
        target (str ref " — " title)
        details (cond
                  noop? (str target "\nAlready at " (display after) ". Nothing to do.")
                  (= op :create) (str "Create: " title "\nProject: " project
                                       "\nType: " (display type)
                                       ;; An adapter without labels (Redmine) leaves
                                       ;; :labels out of its plan; so does the draft.
                                       (when (contains? plan :labels)
                                         (str "\nLabels: "
                                              (display (not-empty (str/join ", " labels)))))
                                       "\nDescription:\n" text)
                  (= op :note) (str target "\nComment:\n" text)
                  (= op :edit) (str target
                                    (when (contains? plan :after-title)
                                      (str "\nTitle: " (:before-title plan) " -> " (:after-title plan)))
                                    (if (contains? plan :after-text)
                                      (str "\nCurrent description:\n" (display (not-empty (:before-text plan)))
                                           "\nNew description:\n" (:after-text plan))
                                      "\nDescription: unchanged"))
                  :else (str target "\n" (if (= op :status) "Status" "Assignee")
                             ": " (display before) " -> " (display after)))]
    {:text (str (when-not noop? "Draft\n") details
                (when follow-up (str "\nComment:\n" (:text follow-up)))
                (when (seq checks)
                  (str "\nGates:\n"
                       (str/join "\n" (map (fn [{:keys [gate granted forbidden]}]
                                             (str (name gate) ": "
                                                  (cond forbidden "forbidden"
                                                        granted "granted"
                                                        :else "not granted")))
                                           checks)))))
     :data {:draft (not noop?) :no-op (boolean noop?) :changes
            (mapv #(select-keys % [:op :ref :title :text :project :type :labels :before :after
                                   :before-title :after-title :before-text :after-text])
                  plans)
            :gates checks}}))

(defn- result-text [op {:keys [ref url status assignee]}]
  (case op
    :create (str ref " " url)
    :note (str "Comment: " url)
    :edit (str ref " edited: " url)
    :status (str ref " status: " (display status))
    :assign (str ref " assignee: " (display assignee))))

(defn- apply-ticket! [{:keys [ws item] :as env} checks [plan follow-up]]
  (writes/require-gates! checks)
  (let [op (:op plan)
        result (apply-plan! env checks plan)
        linked (when (and item (= :create op))
                 (try
                   (cmd/add-related! ws (:id item) [(:ref result)])
                   (catch Exception e
                     (u/fail! u/exit-error (str "created " (:ref result) ", but linking it to "
                                                (:id item) " failed: " (ex-message e))))))
        comment (when follow-up
                  (try
                    (apply-plan! env checks follow-up)
                    (catch Exception e
                      (u/fail! u/exit-error (str (result-text op result)
                                                 " (change was made), but the comment failed: "
                                                 (ex-message e))))))]
    {:text (str (result-text op result)
                (when comment (str "\n" (result-text :note comment)))
                (when linked (str "\n" (:path linked))))
     :data (cond-> result comment (assoc :comment comment) linked (assoc :path (:path linked)))}))

(defn- run-write
  "Plan op from the command line, then show its draft (mode :draft) or apply it (mode :write)."
  [ctx op argc mode]
  ;; Refuse before anything is read or planned: without --apply the write command does nothing.
  (when (and (= :write mode) (not (:apply (:opts ctx))))
    (u/fail! u/exit-error (str "ticket " (name op) " writes only with --apply. To see a draft: taskdock ticket draft "
                               (name op))))
  (let [by (cmd/by! ctx)
        ws (cmd/ws! ctx)
        {:keys [opts args]} ctx
        _ (when (> (count args) argc)
            (u/fail! u/exit-error (str "too many arguments for ticket " (name op))))
        _ (when (:q opts)
            (u/fail! u/exit-error "ticket writes require live ticket data; remove -q"))
        tcfg (get-in ws [:config :tickets])
        req (request ctx tcfg op)
        it (when (contains? opts :item) (writes/claimed-item! ws by (cmd/opt! ctx :item)))
        approved (when (contains? opts :approved) (cmd/opt! ctx :approved))
        adapter (tickets/adapter tcfg)
        _ (when-not (every? #(fn? (get adapter %)) [:plan-write :apply-write :verify-write])
            (u/fail! u/exit-error "the configured ticket adapter does not support writes"))
        ;; Adapters without :ops support the original four writes.
        _ (when-not (contains? (:ops adapter #{:create :note :status :assign}) op)
            (u/fail! u/exit-error (str "ticket " (name op)
                                       " is not available for this ticket system")))
        plan ((:plan-write adapter) req)
        follow-up (when (and (not (:noop? plan)) (contains? opts :note))
                    ((:plan-write adapter) {:op :note :ref (:ref req) :text (cmd/opt! ctx :note)}))
        plans (cond-> [plan] follow-up (conj follow-up))
        required (when-not (:noop? plan) (mapv (comp op-gate :op) plans))
        checks (gate-checks ws adapter it (:ref req) required approved)]
    (if (and (= :write mode) (not (:noop? plan)))
      (apply-ticket! {:ws ws :by by :item it :approved approved :adapter adapter} checks plans)
      (draft plans checks))))

(defn create "Create a ticket (needs --apply), optionally linking it to the current item." [ctx]
  (run-write ctx :create 0 :write))

(defn note "Post a ticket comment (needs --apply)." [ctx]
  (run-write ctx :note 1 :write))

(defn edit "Change a ticket's title or description (needs --apply)." [ctx]
  (run-write ctx :edit 1 :write))

(defn status "Change a ticket's status (needs --apply)." [ctx]
  (run-write ctx :status 2 :write))

(defn assign "Change a ticket's assignee (needs --apply)." [ctx]
  (run-write ctx :assign 2 :write))

(defn draft-create "Show the draft of a new ticket; writes nothing." [ctx]
  (run-write ctx :create 0 :draft))

(defn draft-note "Show the draft of a ticket comment; writes nothing." [ctx]
  (run-write ctx :note 1 :draft))

(defn draft-edit "Show the draft of a title or description change; writes nothing." [ctx]
  (run-write ctx :edit 1 :draft))

(defn draft-status "Show the draft of a status change; writes nothing." [ctx]
  (run-write ctx :status 2 :draft))

(defn draft-assign "Show the draft of an assignee change; writes nothing." [ctx]
  (run-write ctx :assign 2 :draft))
