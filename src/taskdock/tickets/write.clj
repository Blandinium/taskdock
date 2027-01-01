(ns taskdock.tickets.write
  "Ticket write commands: plan and show drafts, check gates, then apply, audit and verify.

  Each write has two commands that share one plan: `ticket draft <verb>` only shows the draft,
  `ticket <verb>` writes. They are separate commands, not one command with a flag, because
  permission rules (Claude Code's, among others) match the start of a command: a rule can allow
  `taskdock ticket draft` and ask before `taskdock ticket`. The write still checks the gates
  (grants on --item, or --approved) before it changes anything. The draft prints a hash of the
  planned change. The write plans again and refuses when --draft-hash names another change."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.fsx :as fsx]
            [taskdock.lookups :as lookups]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(def ^:private op-gate
  {:create :ticket-create :note :ticket-note :edit :ticket-update :status :ticket-update
   :assign :ticket-update :set :ticket-update :link :ticket-update})

(def link-kinds
  "The link types `--link TYPE:REF` and `ticket link` take. The adapter maps each to its own
  link type and direction."
  ["blocks" "blocked-by" "relates"])

(defn- parse-link!
  "`TYPE:REF` -> {:kind \"blocks\" :ref \"IN-28\"}, or exit 1."
  [tcfg s]
  (let [[_ kind ref] (re-matches #"(?s)([^:]+):(.+)" (str/trim (str s)))
        kind (some-> kind str/trim str/lower-case)]
    (when-not (some #{kind} link-kinds)
      (u/fail! u/exit-error (str "a link is TYPE:REF with TYPE one of " (str/join ", " link-kinds)
                                 "; got: " s)))
    {:kind kind :ref (tickets/check-ref! tcfg (str/trim ref))}))

(def set-fields
  "The fields `ticket set` changes, by the names it takes (case is ignored)."
  {"parent" :parent "priority" :priority "labels" :labels
   "fix-versions" :fix-versions "fixversions" :fix-versions
   "component" :components "components" :components})

(defn- parse-changes
  "A labels, fixVersions or components value: a comma list in which `+x` or `x` adds x and `-x` removes it.
  -> {:add [...] :remove [...]}."
  [value]
  (let [entries (remove str/blank? (map str/trim (str/split (str value) #",")))
        strip #(str/trim (subs % 1))
        changes (reduce (fn [m e]
                          (case (first e)
                            \- (update m :remove conj (strip e))
                            \+ (update m :add conj (strip e))
                            (update m :add conj e)))
                        {:add [] :remove []} entries)]
    (when (or (empty? entries) (some str/blank? (concat (:add changes) (:remove changes))))
      (u/fail! u/exit-error (str "give names to add (+x or x) or remove (-x), separated by commas; got: "
                                 (pr-str value))))
    changes))

(defn- custom-field-args [tcfg fields]
  (when (seq fields)
    (when-not (= :redmine (:adapter tcfg))
      (u/fail! u/exit-error "--field is available only for Redmine tickets"))
    {:custom-fields
     (mapv (fn [entry]
             (let [[field value] (str/split entry #"=" 2)]
               (when (or (str/blank? field) (nil? value))
                 (u/fail! u/exit-error "give --field NAME=VALUE"))
               [(str/trim field) value]))
           fields)}))

(defn- set-request [ctx tcfg]
  (let [field-name (str/trim (cmd/arg! ctx 1 "FIELD"))
        field (get set-fields (str/lower-case field-name))
        value (cmd/arg! ctx 2 "VALUE")
        extra-fields (:custom-fields (custom-field-args tcfg (get-in ctx [:opts :field])))]
    (if (= :redmine (:adapter tcfg))
      (if (#{:priority :parent :fix-versions} field)
        {:field field :value (str/trim value) :custom-fields extra-fields}
        {:custom-fields (into [[field-name value]] extra-fields)})
      (do
        (when-not field
          (u/fail! u/exit-error (str "ticket set changes one of: parent, priority, labels, fix-versions, component; got: "
                                     field-name)))
        (cond-> {:field field}
          (#{:labels :fix-versions :components} field) (assoc :changes (parse-changes value))
          (= :parent field) (assoc :value (tickets/check-ref! tcfg (str/trim value)))
          (= :priority field) (assoc :value (str/trim value)))))))

(defn- mention-ref [tcfg project raw-ref]
  (let [ref (tickets/check-ref! tcfg raw-ref)
        default-project (tickets/default-project tcfg)]
    ;; The tracker interprets #N in a description relative to the new ticket's project.
    (if (and default-project (not= default-project project) (re-matches #"#\d+" ref))
      (str default-project ref)
      ref)))

(defn- snapshot [file]
  (let [path (fsx/expand-home file)
        name (fs/file-name path)]
    (when-not (and (fs/regular-file? path) (fs/readable? path))
      (u/fail! u/exit-error (str "cannot read --attach file " file)))
    (when (re-find #"[\p{Cntrl}\\]" name)
      (u/fail! u/exit-error "invalid --attach filename"))
    (let [data (fs/read-all-bytes path)
          digest (.digest (java.security.MessageDigest/getInstance "SHA-256") data)]
      {:name name :size (alength data) :data data
       :sha256 (apply str (map #(format "%02x" %) digest))})))

(defn- request [ctx tcfg op]
  (if (= :create op)
    (let [{:keys [project type labels components]} (:create tcfg)
          opts (:opts ctx)
          project (or (:project opts) project (:repo tcfg) (:project tcfg))
          type (or (:type opts) type)
          mentions (mapv #(mention-ref tcfg project %) (u/split-lists (:mention opts)))
          components (or (not-empty (u/split-lists (:component opts))) (not-empty (vec components)))
          text (writes/text-input! ctx)]
      (when (str/blank? project)
        (u/fail! u/exit-error "give --project or configure a default ticket project"))
      (when (and type (#{:github :gitlab} (:adapter tcfg)))
        (u/fail! u/exit-error "--type is unavailable for this ticket system"))
      (cond-> {:op op :title (cmd/opt! ctx :title) :project project :type type
               :labels (or (not-empty (u/split-lists (:label opts))) (vec labels))
               :text (if (seq mentions)
                       (str text "\n\nRelated: " (str/join ", " mentions))
                       text)}
        (seq (:field opts)) (merge (custom-field-args tcfg (:field opts)))
        components (assoc :components components)
        (contains? opts :parent) (assoc :parent (tickets/check-ref! tcfg (str/trim (cmd/opt! ctx :parent))))
        (seq (:link opts)) (assoc :links (mapv #(parse-link! tcfg %) (u/split-lists (:link opts))))
        (contains? opts :priority) (assoc :priority (str/trim (cmd/opt! ctx :priority)))
        (contains? opts :assignee) (assoc :assignee (str/trim (cmd/opt! ctx :assignee)))))
    (cond-> {:op op :ref (tickets/check-ref! tcfg (cmd/arg! ctx 0 "REF"))}
      (= :note op) (assoc :text (writes/text-input! ctx))
      (= :edit op) (merge (let [{:keys [title text text-file]} (:opts ctx)]
                            (when-not (or title text text-file)
                              (u/fail! u/exit-error "give --title, --text or --text-file"))
                            (cond-> {}
                              title (assoc :new-title (cmd/opt! ctx :title))
                              (or text text-file) (assoc :text (writes/text-input! ctx)))))
      (= :status op) (merge {:target (cmd/arg! ctx 1 "STATUS")}
                            (custom-field-args tcfg (get-in ctx [:opts :field])))
      (= :assign op) (assoc :target (cmd/arg! ctx 1 "USER"))
      (= :set op) (merge (set-request ctx tcfg))
      (= :link op) (assoc :links [(parse-link! tcfg (cmd/arg! ctx 1 "TYPE:REF"))]))))

;; The create options that only some adapters support; an adapter lists its own in :create-opts.
(def ^:private create-opts {:parent "--parent" :links "--link" :priority "--priority"
                            :assignee "--assignee" :components "--component"})

(defn- check-create-opts! [adapter req opts]
  (doseq [[k flag] create-opts]
    (when (and (contains? req k) (not (contains? (:create-opts adapter #{}) k)))
      (u/fail! u/exit-error
               (str (if (and (= :components k) (not (seq (:component opts))))
                      ":tickets :create :components in the config"
                      flag)
                    " is unavailable for this ticket system")))))

(defn- gate-checks [ws adapter it [{:keys [op ref links noop?]} :as plans] approved]
  (if noop?
    []
    (let [env {:tcfg (get-in ws [:config :tickets]) :tickets adapter}
          key-of #(lookups/ticket-key env %)
          named (set (map key-of (when it (lookups/ticket-refs env (lookups/item-text it)))))
          covered? (every? #(contains? named (key-of (:ref %))) links)]
      (if (= :create op)
        ;; The new ticket has no ref yet. Check the existing endpoints separately
        ;; so an approval for the links can supplement a grant for creation.
        (into (writes/gate-checks ws it true [(op-gate :create)] approved)
              (when (seq links)
                (writes/gate-checks ws it covered? [(op-gate :link)] approved)))
        (writes/gate-checks ws it (and covered? (contains? named (key-of ref)))
                            (mapv (comp op-gate :op) plans) approved)))))

(defn- audit-change [plan]
  (case (:op plan)
    ;; Only what was sent: an option that was not given has no key.
    :create (cond-> (select-keys plan [:op :title :project])
              (:type plan) (assoc :type (:type plan))
              (:priority plan) (assoc :priority (:priority plan))
              ;; The resolved name, as in an assign entry; nil is an explicit `none`.
              (contains? plan :assignee) (assoc :assignee (:assignee-display plan))
              (seq (:labels plan)) (assoc :labels (:labels plan))
              (seq (:components plan)) (assoc :components (:components plan))
              (:parent plan) (assoc :parent (:parent plan)))
    :note {:op :note :first-line (or (first (str/split-lines (:text plan))) "")}
    :edit (cond-> {:op :edit}
            (contains? plan :after-title) (assoc :before (:before-title plan)
                                                 :after (:after-title plan))
            (contains? plan :after-text)
            (assoc :description-first-line (or (first (str/split-lines (:after-text plan))) "")))
    :set (select-keys plan [:op :field :before :after])
    :link {:op :link}
    (select-keys plan [:op :before :after])))

(defn- audit-entry
  "The writes.log entry for a plan and the receipt of its write."
  [{:keys [by approved item]} checks plan ref {:keys [accepted-links unconfirmed-links link-error attachment-error unconfirmed]}]
  (let [gate (op-gate (:op plan))
        bases (into {} (map (juxt :gate :basis)) checks)
        basis (bases gate)
        link-basis (when (and (= :create (:op plan)) (or (seq accepted-links) (seq unconfirmed-links)))
                     (bases :ticket-update))]
    (cond-> {:time (u/utc-str) :by by :item (:id item) :ref ref
             :change (cond-> (audit-change plan)
                       (seq accepted-links) (assoc :links accepted-links)
                       (seq unconfirmed-links) (assoc :unconfirmed-links unconfirmed-links)
                       (:attachments plan) (assoc :attachments (:attachments plan))
                       (or link-error attachment-error) (assoc :partial true)
                       unconfirmed (assoc :unconfirmed true)
                       (seq (:custom-fields plan))
                       (assoc :custom-fields (mapv #(select-keys % [:id :name])
                                                   (:custom-fields plan))))
             :gate gate :basis basis
             :approval (when (or (= basis :approval) (= link-basis :approval)) approved)}
      link-basis (assoc :link-basis link-basis))))

(defn- audit! [{:keys [ws] :as env} checks plan ref receipt]
  (try
    (writes/append-audit! ws (audit-entry env checks plan ref receipt))
    (catch Exception e
      (u/fail! u/exit-error (str "ticket write was made, but writes.log could not be updated: "
                                 (ex-message e))))))

(defn- link-created!
  "Add a created ticket to the item's Related field. Returns the rewritten item, or
  {:error message}, so that the caller can still verify the ticket."
  [{:keys [ws item]} ref]
  (try
    (cmd/add-related! ws (:id item) [ref] {:claim item})
    (catch Exception e
      {:error (str "created " ref ", but linking it to " (:id item) " failed: " (ex-message e))})))

(defn plan-note
  "Validate and plan a ticket `:note` write for `ref` and `text` using `adapter`."
  [adapter tcfg ref text]
  (when-not (every? #(fn? (get adapter %)) [:plan-write :apply-write :verify-write])
    (u/fail! u/exit-error "the configured ticket adapter does not support writes"))
  (when-not (contains? (:ops adapter #{:create :note :status :assign}) :note)
    (u/fail! u/exit-error "ticket note is not available for this ticket system"))
  ((:plan-write adapter) {:op :note :ref (tickets/check-ref! tcfg ref) :text text}))

(defn post-note!
  "Execute a `:note` plan through `writes/apply-checked!`, invalidate lookup caches, and
  append the audit entry to `writes.log`, without running read-back verification yet.

  `env` is `{:ws ws :adapter adapter :check-gates (fn [ws it] checks)}`.
  On uncertain remote outcomes (timeouts, connection drops, 5xx responses, or
  `:http/outcome-unknown?` from HTTP retries), records an `:unconfirmed` audit entry in
  `writes.log` and rethrows with `:http/outcome-unknown? true` in `ex-data`.
  Confirmed rejections (e.g. `:http/refused?` or 4xx responses) rethrow with their
  original `ex-data` and write no audit entry.

  Returns `{:ref ref :receipt receipt}`."
  [{:keys [ws adapter check-gates]} by it approved checks plan]
  (let [forget! #(lookups/forget-ticket! {:ws ws :tcfg (get-in ws [:config :tickets]) :tickets adapter} %)
        audit-env {:ws ws :by by :approved approved :item it}
        write! (fn []
                 (try
                   ((:apply-write adapter) plan)
                   (catch clojure.lang.ExceptionInfo e
                     (if (or (:http/outcome-unknown? (ex-data e))
                             (writes/write-refused? e))
                       (throw e)
                       (throw (ex-info (ex-message e)
                                       (assoc (ex-data e) :http/outcome-unknown? true)
                                       e))))
                   (catch Exception e
                     (throw (ex-info (or (ex-message e) (.getName (class e)))
                                     {:taskdock/exit u/exit-error :http/outcome-unknown? true}
                                     e)))))
        receipt (writes/apply-checked!
                 ws it checks check-gates write!
                 (fn []
                   (forget! (:ref plan))
                   (writes/append-audit! ws (audit-entry audit-env checks plan (:ref plan) {:unconfirmed true}))))
        ref (or (:ref receipt) (:ref plan))]
    (try
      (forget! ref)
      (writes/append-audit! ws (audit-entry audit-env checks plan ref receipt))
      (catch Exception e
        ;; The note was already posted; mark outcome-unknown so callers do not blindly retry.
        (u/fail! u/exit-manual
                 (str "ticket write was made, but writes.log could not be updated: "
                      (ex-message e))
                 {:http/outcome-unknown? true :writes/audit-failed? true :ref ref})))
    {:ref ref :receipt receipt}))

(defn verify-note!
  "Read back a posted ticket note from `adapter` using `plan` and `receipt`.
  Fails with exit 4 (`u/exit-manual`) on read-back mismatch."
  [adapter plan receipt]
  (let [plan (assoc plan :op :note)
        ref (or (:ref receipt) (:ref plan))]
    (writes/verify! (:verify-write adapter) plan receipt ref)))

(defn- write-with-files! [{:keys [apply-write upload-file attach-files]} {:keys [files] :as plan}]
  ;; Redmine and GitLab need upload results in the ticket request. Even if that
  ;; request is refused, earlier uploads may already exist and need an audit.
  (let [uploaded (volatile! 0)
        receipt (try
                  (apply-write
                   (cond-> plan
                     upload-file
                     (assoc :uploads (mapv (fn [file]
                                             (let [result (upload-file plan file)]
                                               (vswap! uploaded inc)
                                               result))
                                           files))))
                  (catch Exception e
                    (if (and (zero? @uploaded) (writes/write-refused? e))
                      (throw e)
                      (u/fail! u/exit-manual
                               (str (if upload-file "Files may have been uploaded. " "")
                                    "Check the ticket before retrying. "
                                    (ex-message e))
                               {:http/outcome-unknown? true}))))]
    ;; Jira needs an existing ticket. Keep its receipt so a failed attachment
    ;; still records the ticket on the item and audits the successful write.
    (if (and attach-files (:ref receipt))
      (try
        (attach-files (:ref receipt) files)
        receipt
        (catch Exception e
          ;; The ticket has a receipt even if the upload response was lost.
          ;; Keep the audit uncertain for batch verification unless Jira refused it.
          (cond-> (assoc receipt :attachment-error (or (ex-message e) "Upload failed"))
            (not (writes/write-refused? e)) (assoc :unconfirmed true))))
      receipt)))

(defn- apply-plan! [{:keys [ws adapter item check-gates] :as env} checks plan]
  (let [forget! #(lookups/forget-ticket! {:ws ws :tcfg (get-in ws [:config :tickets]) :tickets adapter} %)
        receipt (writes/apply-checked!
                 ws item checks check-gates #(if (:files plan)
                                               (write-with-files! adapter plan)
                                               ((:apply-write adapter) plan))
                 (fn []
                   (forget! (:ref plan))
                   (writes/append-audit! ws (audit-entry env checks plan (:ref plan) {:unconfirmed true}))))
        ref (or (:ref receipt) (:ref plan))]
    ;; A rejected standalone link changed nothing. A create succeeded even if its
    ;; first link failed. A link that timed out may exist, so it counts as a write too.
    ;; Invalidate and audit these writes before read-back.
    (when (or (not= :link (:op plan)) (seq (:accepted-links receipt))
              (seq (:unconfirmed-links receipt)))
      (forget! ref)
      (audit! env checks plan ref receipt))
    ;; Record a created ticket on the item before read-back, which fails when a ticket link
    ;; did: the item's grants must cover the new ticket for a retry with `ticket link`.
    (let [{:keys [error path]} (when (and item ref (= :create (:op plan)))
                                 (link-created! env ref))
          result (try
                   (when-let [failure (:attachment-error receipt)]
                     (u/fail! u/exit-manual
                              (str ref (if (= :create (:op plan)) " was created" " comment was posted")
                                   ", but attachments could not be confirmed. Check before retrying. " failure
                                   (when-let [link (:link-error receipt)] (str " Link failed: " link)))))
                   (writes/verify! (:verify-write adapter) plan receipt ref)
                   (catch Exception e
                     (if error
                       (u/fail! (or (u/exit-code e) u/exit-error) (str (ex-message e) "; " error))
                       (throw e))))]
      (when error (u/fail! u/exit-error error))
      (cond-> result path (assoc :path path)))))

(defn- display [value]
  (if (nil? value) "none" (str value)))

(def ^:private field-label
  {:parent "Parent" :priority "Priority" :labels "Labels" :fix-versions "Fix versions"
   :components "Components"})

(defn- link-line [{:keys [kind ref title]}]
  (str kind " " ref (when title (str " " title))))

(defn- custom-field-lines [{:keys [op custom-fields]}]
  (apply str (for [{:keys [id name before value source]} custom-fields]
               (str "\n" name " (" id "): "
                    (when-not (= :create op) (str (pr-str before) " -> "))
                    (pr-str value) (when (= :default source) " (workspace default)")))))

(defn- create-details
  "The draft of a new ticket: each field it sets, then the description."
  [{:keys [title project type labels components parent parent-title priority assignee assignee-display
           assignee-default links duplicates text] :as plan}]
  (str "Create: " title "\nProject: " project
       "\nType: " (display type)
       ;; An adapter without labels (Redmine) leaves :labels out of its plan; so does the draft.
       (when (contains? plan :labels)
         (str "\nLabels: " (display (not-empty (str/join ", " labels)))))
       (when (seq components) (str "\nComponents: " (str/join ", " components)))
       (when parent (str "\nParent: " parent (when parent-title (str " " parent-title))))
       (when priority (str "\nPriority: " priority))
       ;; Not given is not the same as `none`: the server may then assign someone by itself.
       "\nAssignee: " (if (contains? plan :assignee)
                        (display (or assignee-display assignee))
                        (str "not set (" (or assignee-default "the server applies its default") ")"))
       (when (seq links) (str "\nLinks:\n" (str/join "\n" (map #(str "- " (link-line %)) links))))
       (custom-field-lines plan)
       (when (seq duplicates)
         (str "\nOpen tickets with the same title (the write refuses unless --allow-duplicate):\n"
              (str/join "\n" (map (fn [{:keys [id title status]}]
                                    (str "- " id " " title (when status (str " (" status ")"))))
                                  duplicates))))
       "\nDescription:\n" text))

(defn- hashed-change
  "The part of a plan that --draft-hash covers: the operation, the target, what is sent and,
  for a change, the old values. Names and rendered text can stand for more than one thing, so
  the ids and documents behind them count too. Left out are warnings, duplicates, defaults that
  the server applies, and the titles of the ticket and its links."
  [adapter {:keys [op] :as plan}]
  (let [;; #12 means another ticket once the default project in the config changes.
        canonical #(lookups/ticket-key {:tickets adapter} %)
        fields (case op
                 ;; A nil assignee is an explicit `none`; without the key the server chooses.
                 :create [:title :project :type :labels :components :text :parent :priority
                          ;; :text-format decides what Jira makes of the same text.
                          :jira-description :assignee-display :jira-assignee-id :jira-type-id
                          :project-id :tracker-id :priority-id]
                 :note [:text :jira-comment]
                 ;; Jira's texts are rendered from documents, and the rendering leaves things out,
                 ;; such as which file is embedded. So cover the text given and both documents.
                 :edit (cond-> []
                         (contains? plan :after-title) (into [:before-title :after-title])
                         (contains? plan :after-text) (into [:before-text :after-text :text
                                                             :jira-before-description
                                                             :jira-description]))
                 :link []
                 ;; Two users can share a display name, two Jira transitions can reach one status,
                 ;; and a status change can replace more labels than :before names.
                 [:field :before :before-id :after :jira-transition-id :jira-resolution
                  :jira-assignee-id :assignee-id :status-id :field-id :label-changes])]
    (cond-> (select-keys plan (into [:op :ref :attachments] fields))
      (:ref plan) (update :ref canonical)
      (:parent plan) (update :parent canonical)
      (seq (:links plan)) (assoc :links (mapv #(update (select-keys % [:kind :ref]) :ref canonical)
                                              (:links plan)))
      (seq (:custom-fields plan))
      (assoc :custom-fields
             (mapv (fn [{:keys [id before value]}]
                     ;; Redmine can return the values of a multiselect in any order.
                     {:id id :before (if (sequential? before) (sort before) before) :value value})
                   (:custom-fields plan))))))

(defn- label-line
  "The labels that a status change adds and removes, or nil when it touches none."
  [{:keys [add remove]}]
  (when (or (seq add) (seq remove))
    (str "\nLabels: " (str/join "; " (cond-> []
                                       (seq add) (conj (str "add " (str/join ", " add)))
                                       (seq remove) (conj (str "remove " (str/join ", " remove))))))))

(defn- draft [plans checks draft-hash]
  (let [[plan follow-up] plans
        {:keys [op ref title before after text noop? field links]} plan
        target (str ref " — " title)
        details (cond
                  noop? (str target "\nAlready at " (display after) ". Nothing to do.")
                  (= op :create) (create-details plan)
                  (= op :note) (str target "\nComment:\n" text)
                  (= op :edit) (str target
                                    (when (contains? plan :after-title)
                                      (str "\nTitle: " (:before-title plan) " -> " (:after-title plan)))
                                    (if (contains? plan :after-text)
                                      (str "\nCurrent description:\n" (display (not-empty (:before-text plan)))
                                           "\nNew description:\n" (:after-text plan))
                                      "\nDescription: unchanged"))
                  (= op :set) (if field
                                (str target "\n" (field-label field) ": " (display before)
                                     " -> " (display after))
                                target)
                  (= op :link) (str target "\nLink: " (str/join "\nLink: " (map link-line links)))
                  :else (str target "\n" (if (= op :status) "Status" "Assignee")
                             ": " (display before) " -> " (display after)
                             (label-line (:label-changes plan))))]
    {:text (str (when-not noop? "Draft\n") details
                (when (and (not noop?) (not= op :create)) (custom-field-lines plan))
                (apply str (map #(str "\nWarning: " %) (:warnings plan)))
                (when follow-up (str "\nComment:\n" (:text follow-up)))
                (apply str (for [{:keys [name size sha256]} (:attachments plan)]
                             (str "\nAttachment: " name " (" size " bytes, SHA-256 " sha256 ")")))
                (when (seq checks)
                  (str "\nGates:\n"
                       (str/join "\n" (map (fn [{:keys [gate granted forbidden]}]
                                             (str (name gate) ": "
                                                  (cond forbidden "forbidden"
                                                        granted "granted"
                                                        :else "not granted")))
                                           checks))))
                (when draft-hash (str "\nDraft hash: " draft-hash)))
     :data {:draft (not noop?) :no-op (boolean noop?) :draft-hash draft-hash :changes
            (mapv #(select-keys % [:op :ref :title :text :project :type :labels :components
                                   :before :after :label-changes
                                   :before-title :after-title :before-text :after-text
                                   :parent :parent-title :priority :assignee :assignee-display :assignee-default
                                   :attachments :links :duplicates :field :custom-fields :missing-fields :warnings])
                  plans)
            :gates checks}}))

(defn- result-text [op {:keys [ref url status assignee field value fields links]}]
  (case op
    :create (str ref " " url)
    :note (str "Comment: " url)
    :edit (str ref " edited: " url)
    :status (str ref " status: " (display status))
    :assign (str ref " assignee: " (display assignee))
    :set (str/join "\n" (for [{:keys [field value]} (or fields [{:field field :value value}])]
                          (str ref " " (name field) ": " (display value))))
    :link (str ref " links: " (str/join ", " (map link-line links)))))

(defn- apply-ticket! [{:keys [adapter approved] :as env} checks [plan follow-up :as plans]]
  (let [env (assoc env :check-gates #(gate-checks %1 adapter %2 plans approved))
        op (:op plan)
        result (apply-plan! env checks plan)
        comment (when follow-up
                  (try
                    (apply-plan! env checks follow-up)
                    (catch Exception e
                      (u/fail! u/exit-error (str (result-text op result)
                                                 " (change was made), but the comment failed: "
                                                 (ex-message e))))))]
    {:text (str (result-text op result)
                (apply str (map #(str "\nWarning: " %) (:warnings result)))
                (when comment (str "\n" (result-text :note comment)))
                (when (:path result) (str "\n" (:path result))))
     :data (cond-> result comment (assoc :comment comment))}))

(defn- run-write
  "Plan op from the command line, then show its draft (mode :draft) or apply it (mode :write)."
  [ctx op mode]
  (let [ws (cmd/ws! ctx)
        ;; A draft changes nothing, so it does not record the session.
        by (if (= :write mode) (cmd/session! ctx) (cmd/by! ctx))
        {:keys [opts]} ctx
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
        _ (when (= :create op) (check-create-opts! adapter req opts))
        files (when (seq (:attach opts))
                (when-not (or (:upload-file adapter) (:attach-files adapter))
                  (u/fail! u/exit-error (str "--attach is unavailable for "
                                             (if (= :github (:adapter tcfg)) "GitHub issues" "this ticket system"))))
                (mapv snapshot (:attach opts)))
        plan (cond-> ((:plan-write adapter) req)
               files (assoc :files files :attachments (mapv #(dissoc % :data) files)))
        ;; Refuse a duplicate before the gates: a granted gate must not create it either.
        _ (when (and (= :write mode) (seq (:duplicates plan)) (not (:allow-duplicate opts)))
            (u/fail! u/exit-error (str "an open ticket has the same title: "
                                       (str/join ", " (map :id (:duplicates plan)))
                                       "; give --allow-duplicate to create it anyway")))
        follow-up (when (and (not (:noop? plan)) (contains? opts :note))
                    ((:plan-write adapter) {:op :note :ref (:ref req) :text (cmd/opt! ctx :note)}))
        plans (cond-> [plan] follow-up (conj follow-up))
        checks (gate-checks ws adapter it plans approved)
        draft-hash (when-not (:noop? plan)
                     (writes/draft-hash (:base-url tcfg) (mapv #(hashed-change adapter %) plans)))]
    ;; Also when there is nothing to do any more: a --note would be dropped without a word.
    (when (= :write mode)
      (writes/require-draft! checks draft-hash
                             (when (contains? opts :draft-hash) (cmd/opt! ctx :draft-hash))))
    (if (and (= :write mode) (not (:noop? plan)))
      (apply-ticket! {:ws ws :by by :item it :approved approved :adapter adapter} checks plans)
      (draft plans checks draft-hash))))

(defn create "Create a ticket, optionally linking it to the current item." [ctx]
  (run-write ctx :create :write))

(defn note "Post a ticket comment." [ctx]
  (run-write ctx :note :write))

(defn edit "Change a ticket's title or description." [ctx]
  (run-write ctx :edit :write))

(defn status "Change a ticket's status." [ctx]
  (run-write ctx :status :write))

(defn assign "Change a ticket's assignee." [ctx]
  (run-write ctx :assign :write))

(defn set-field "Change Jira or Redmine ticket fields."
  [ctx]
  (run-write ctx :set :write))

(defn link "Link a ticket to another ticket." [ctx]
  (run-write ctx :link :write))

(defn draft-set "Show the draft of a field change; writes nothing." [ctx]
  (run-write ctx :set :draft))

(defn draft-link "Show the draft of a new ticket link; writes nothing." [ctx]
  (run-write ctx :link :draft))

(defn draft-create "Show the draft of a new ticket; writes nothing." [ctx]
  (run-write ctx :create :draft))

(defn draft-note "Show the draft of a ticket comment; writes nothing." [ctx]
  (run-write ctx :note :draft))

(defn draft-edit "Show the draft of a title or description change; writes nothing." [ctx]
  (run-write ctx :edit :draft))

(defn draft-status "Show the draft of a status change; writes nothing." [ctx]
  (run-write ctx :status :draft))

(defn draft-assign "Show the draft of an assignee change; writes nothing." [ctx]
  (run-write ctx :assign :draft))
