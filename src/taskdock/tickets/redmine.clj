(ns taskdock.tickets.redmine
  "Redmine adapter: issue queries, journals, identity, and verified ticket writes (create, note,
  edit, status, assign, set, link). Auth: the `X-Redmine-API-Key` header.

  `:query` is a map of `/issues.json` parameters, such as
  `{\"project_id\" \"proj\" \"status_id\" \"open\" \"sort\" \"priority:desc,id\"}`, or
  `{\"query_id\" 12}` for a saved query. Results are paged with `offset` and `limit`.

  Redmine has no status category. A status is :done when Redmine says it is closed
  (`is_closed`), :in-progress when its name is in `:in-progress-statuses` (default
  [\"In Progress\"], case ignored), else :todo."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]
            [taskdock.util :as u]))

(defn client
  "The HTTP client for cfg (`:tickets` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)]
    (http/client {:name "redmine" :base (:base-url cfg)
                  :headers (cond-> {} token (assoc "X-Redmine-API-Key" token))
                  :secrets [token]})))

(defn- in-progress-names [cfg]
  (set (map str/lower-case (or (:in-progress-statuses cfg) ["In Progress"]))))

(defn- issue-statuses [c]
  (mapv (fn [{:keys [id name is_closed]}]
          {:id id :name name :closed is_closed})
        (:issue_statuses (http/json! c {:path "/issue_statuses.json"}))))

(defn- closed-status-ids
  "Ids of the closed statuses, from `/issue_statuses.json`. Older Redmine versions do not put
  `is_closed` on the status of an issue, so this list fills the gap."
  [c]
  (set (keep #(when (:closed %) (:id %)) (issue-statuses c))))

(defn ->ticket
  "One Redmine issue as a ticket map (see taskdock.tickets.core). closed-ids: see
  closed-status-ids."
  [cfg closed-ids issue]
  (let [st (:status issue)
        closed (if (contains? st :is_closed) (:is_closed st) (contains? closed-ids (:id st)))
        last-j (some->> (:journals issue) (filter #(not (str/blank? (:notes %)))) last)]
    {:id (str "#" (:id issue))
     :title (:subject issue)
     :status (:name st)
     :status-category (cond closed :done
                            ((in-progress-names cfg) (str/lower-case (str (:name st)))) :in-progress
                            :else :todo)
     :assignee (get-in issue [:assigned_to :name])
     :version (get-in issue [:fixed_version :name])
     :project (get-in issue [:project :name])
     :updated (:updated_on issue)
     :url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/issues/" (:id issue))
     :last-note (when last-j {:author (get-in last-j [:user :name]) :at (:created_on last-j)})}))

(defn- all-issues
  "Every issue for the given /issues.json parameters, page by page."
  [c params]
  (loop [offset 0 acc []]
    (let [b (http/json! c {:path "/issues.json" :query (merge params {"limit" 100 "offset" offset})})
          issues (:issues b)
          acc (into acc issues)]
      (if (or (empty? issues) (>= (count acc) (or (:total_count b) 0)))
        acc
        (recur (count acc) acc)))))

(defn- search-ids
  "Issue ids from the search, starting at offset and reading pages until there are `limit` of
  them. Returns {:ids :offset}; :offset is where to continue, nil when the search is done."
  [c text project open? offset limit]
  (loop [offset offset ids []]
    (let [params (cond-> {"issues" 1 "q" text "limit" 100 "offset" offset}
                   project (assoc "id" project "scope" "")
                   open? (assoc "open_issues" 1))
          {:keys [results total_count]} (http/json! c {:path "/search.json" :query params})
          ids (into ids (map :id) results)
          offset (+ offset (count results))]
      (cond
        (or (empty? results) (>= offset (or total_count 0))) {:ids ids}
        (>= (count ids) limit) {:ids ids :offset offset}
        :else (recur offset ids)))))

(defn- fetch-in-order
  "The issues with these ids, in this order: /issues.json sorts by its own criteria."
  [c ids project open?]
  (let [params (cond-> {"issue_id" (str/join "," ids) "status_id" (if open? "open" "*")}
                 project (assoc "project_id" project "subproject_id" "!*"))
        by-id (into {} (map (juxt :id identity)) (all-issues c params))]
    (keep by-id ids)))

(defn- find-issues
  "Issues matching text, in search order. Stops once there are `limit` of them; the metadata
  then says :truncated? when the search had more."
  [c text project open? limit]
  ;; Search returns formatted titles without project or status, so fetch the issue fields in
  ;; batches. The fetch can drop hits, such as those of a subproject: then search further.
  (loop [offset 0 seen #{} acc []]
    (let [{:keys [ids offset]} (search-ids c text project open? offset limit)
          fresh (remove seen (distinct ids))
          acc (into acc (mapcat #(fetch-in-order c % project open?)) (partition-all 100 fresh))]
      (cond
        (nil? offset) acc
        (>= (count acc) limit) (with-meta acc {:truncated? true})
        :else (recur offset (into seen fresh) acc)))))

(defn- num-of
  "The number in a Redmine ref (`#123` -> 123), or nil."
  [ref]
  (some->> (str ref) (re-find #"\d+") parse-long))

(defn- with-notes
  "The issues again with their journals, one request each, in parallel (the list call cannot
  include journals). Issues that fail to load keep their list data."
  [c issues]
  (mapv (fn [is r] (if (http/failed? r) is r))
        issues
        (http/pmap-pool #(:issue (http/json! c {:path (str "/issues/" (:id %) ".json") :query {"include" "journals"}}))
                        issues)))

(defn- issue-url [cfg id]
  (str (str/replace (str (:base-url cfg)) #"/+$" "") "/issues/" (num-of id)))

(defn- issue-path [ref]
  (str "/issues/" (num-of ref) ".json"))

(defn- issue! [c ref include]
  (:issue (http/json! c (cond-> {:path (issue-path ref)}
                          include (assoc :query {"include" include})))))

(defn- blank-field? [value]
  (every? #(str/blank? (str %)) (if (sequential? value) value [value])))

(defn- journal-change [{:keys [property name old_value new_value]} field-names]
  {:field (case property
            "cf" (get field-names (str name) (str "custom field " name))
            "attr" name
            (str property " " name))
   :from old_value :to new_value})

(defn- show-issue [cfg c closed ref]
  (let [issue (:issue (http/json! c {:path (issue-path ref)
                                     :query {:include "journals,attachments,relations,children"}}))
        id (:id issue)
        custom-fields (:custom_fields issue)
        field-names (into {} (map (juxt (comp str :id) :name)) custom-fields)]
    (assoc (dissoc (->ticket cfg (when-not (contains? (:status issue) :is_closed) @closed) issue)
                   :last-note)
           :description (:description issue)
           :assignees (vec (keep :name [(:assigned_to issue)]))
           :versions (vec (keep :name [(:fixed_version issue)]))
           :type (get-in issue [:tracker :name])
           :priority (get-in issue [:priority :name])
           :custom-fields (into [] (comp (remove (comp blank-field? :value))
                                         (map #(select-keys % [:id :name :value])))
                                custom-fields)
           :attachments (mapv :filename (:attachments issue))
           :related (vec (concat
                          (when-let [parent (get-in issue [:parent :id])]
                            [{:ref (str "#" parent) :type "parent"}])
                          (for [child (:children issue)]
                            {:ref (str "#" (:id child)) :type "child"})
                          (for [{:keys [issue_id issue_to_id relation_type]} (:relations issue)]
                            (if (= id issue_id)
                              {:ref (str "#" issue_to_id) :type relation_type}
                              {:ref (str "#" issue_id) :type relation_type :direction "incoming"}))))
           :notes (vec (for [{:keys [id user created_on notes details]} (:journals issue)
                             :when (or (seq details) (not (str/blank? notes)))]
                         {:id id :author (:name user) :at created_on :text notes
                          :changes (mapv #(journal-change % field-names) details)})))))

(defn- current-user [c]
  (:user (http/json! c {:path "/users/current.json"})))

(defn- ci [value]
  (str/lower-case (str value)))

(defn- resolve-alias [aliases target]
  (let [target (str/trim target)]
    (str/trim (str (or (some (fn [[k v]] (when (= (ci k) (ci target)) v)) aliases)
                       target)))))

(defn- project! [c project includes]
  (:project (http/json! c {:path (str "/projects/" (http/enc project) ".json")
                           :query {"include" includes}})))

(defn- field-definitions [c]
  ;; Standard Redmine restricts field definitions to admins. Project and issue data
  ;; still give ordinary users field IDs and names.
  (try
    (:custom_fields (http/json! c {:path "/custom_fields.json"}))
    (catch Exception e
      (when-not (#{403 404} (http/status-of e))
        (throw e)))))

(defn- matching-fields [fields target]
  (let [id (parse-long target)
        target (ci target)]
    (filterv #(if id (= id (:id %)) (= target (ci (:name %)))) fields)))

(defn- resolve-field [fields target]
  (let [matches (matching-fields fields target)]
    (when-not (= 1 (count matches))
      (u/fail! u/exit-error
               (str (if (seq matches) "ambiguous" "unknown") " Redmine custom field: " target
                    "; available fields: "
                    (or (not-empty (str/join ", " (for [{:keys [id name]} fields]
                                                    (str name " (" id ")"))))
                        "none"))))
    (:id (first matches))))

(defn- field-values [value]
  ;; Redmine can return nil for an empty field and can reorder a multiselect.
  (into #{} (comp (map #(str/replace (str %) #"\r\n?" "\n")) (remove empty?))
        (if (sequential? value) value [value])))

(defn- plan-fields [fields requests]
  (let [by-id (into {} (map (juxt :id identity)) fields)
        values (group-by first requests)]
    (mapv (fn [id]
            (let [{:keys [name value multiple possible_values]}
                  (by-id id)
                  requested-values (mapv second (values id))
                  allowed (set (map #(if (map? %) (str (:value %)) %) possible_values))]
              (when (and (false? multiple) (< 1 (count requested-values)))
                (u/fail! u/exit-error (str "Redmine custom field " name " takes one value")))
              (when (and (seq allowed)
                         (some #(and (not= "" %) (not (allowed %))) requested-values))
                (u/fail! u/exit-error (str "invalid value for Redmine custom field " name
                                           "; valid values: " (str/join ", " (sort allowed)))))
              {:id id :name name :before value
               :value (if (or multiple (< 1 (count requested-values)))
                        ;; An explicit blank clears a multiselect even if Redmine drops empty arrays.
                        (or (not-empty (vec (distinct (remove empty? requested-values)))) [""])
                        (first requested-values))}))
          (distinct (map first requests)))))

(defn- retry-field [name]
  (str "--field '" (str/replace name "'" "'\\''") "=VALUE'"))

(defn- missing-field-message [fields]
  (str "Required Redmine custom fields are blank: " (str/join ", " fields)
       ". Add " (str/join " " (map retry-field fields)) "."))

(defn- defaults-by-id [fields defaults]
  (into {}
        (keep (fn [[target value]]
                ;; A shared project default may name a field on a different tracker.
                (when (seq (matching-fields fields target))
                  [(resolve-field fields target) value])))
        (sort-by key defaults)))

(defn- with-field-definitions [fields definitions]
  (let [by-id (into {} (map (juxt :id identity)) definitions)]
    (map #(merge (by-id (:id %)) %) fields)))

(defn- required-cache [c project tracker]
  ;; Workflow rules can depend on the caller's role. Keep hints in user state, outside
  ;; the shared workspace. Only numeric field IDs go on disk, never the error body.
  (let [scope (pr-str [(:base c) (:id project) (:id tracker)])]
    (fs/path (config/state-dir) "redmine-required"
             (str (java.util.UUID/nameUUIDFromBytes (.getBytes scope "UTF-8")) ".edn"))))

(defn- cached-ids [path]
  (try
    (let [ids (config/read-edn-file path)]
      (if (set? ids) (set (filter integer? ids)) #{}))
    (catch Exception _ #{})))

(defn- update-required! [path f fields]
  ;; A cache failure must never hide the result of the POST.
  (try
    (let [ids (filter integer? (map :id fields))]
      (fsx/atomic-write! path (pr-str (reduce f (cached-ids path) ids))))
    (catch Exception _ nil)))

(defn- field-plan [fields requested defaults-by-field {:keys [create? check-required? cached]}]
  (let [fields (sort-by (juxt :name :id) fields)
        explicit (mapv (fn [[target value]] [(resolve-field fields target) value]) requested)
        explicit-ids (set (map first explicit))
        defaults (for [{:keys [id]} fields
                       :let [v (defaults-by-field id)]
                       :when (and (some? v) (not (explicit-ids id)))
                       value (if (vector? v) v [v])]
                   [id value])
        default-ids (set (map first defaults))
        planned (mapv #(cond-> % (default-ids (:id %)) (assoc :source :default))
                      (plan-fields fields (into explicit defaults)))
        ;; Redmine supplies its own defaults on create for fields we don't send.
        effective (merge (into {} (map (juxt :id (if create? :default_value :value))) fields)
                         (into {} (map (juxt :id :value)) planned))
        blank (when check-required? (filter #(blank-field? (effective (:id %))) fields))
        ;; A false is_required rules out a global requirement, but a workflow may
        ;; still require the field. Only show hints for fields still in scope.
        {:keys [required previous other]}
        (group-by #(cond (:is_required %) :required
                         (contains? cached (:id %)) :previous
                         :else :other) blank)
        missing (mapv :name required)
        remembered (mapv :name previous)
        unknown? #(nil? (:is_required %))
        uncertain? (and create? (some unknown? other))]
    {:custom-fields planned
     :field-info (mapv #(select-keys % [:id :name]) fields)
     :cached-blank previous
     :missing-fields (when check-required? (into missing remembered))
     :warnings (cond-> []
                 (seq missing)
                 (conj (str "Blank custom fields marked required: " (str/join ", " missing)
                            ". Redmine checks whether your workflow requires them on save."
                            ;; A create draft is where the caller fills in the ticket, so it
                            ;; shows the flags to add. An update leaves other fields alone.
                            (when create?
                              (str " To set them, add " (str/join " " (map retry-field missing)) "."))))
                 (seq previous)
                 (conj (str "Blank custom fields required last time: " (str/join ", " remembered)
                            ". To set them, add " (str/join " " (map retry-field remembered)) "."))
                 uncertain?
                 (conj (str "Redmine did not report all custom field requirements."
                            " If a blank field is required, Redmine may reject the write and name it in HTTP 422."))
                 (and (not create?) check-required? (some unknown? fields))
                 (conj "Redmine did not report which custom fields are required for all issues on this tracker.")
                 (and (seq other) (not uncertain?) (or (not create?) (seq explicit)))
                 (conj "Redmine checks workflow rules for other blank custom fields on save."))}))

(defn- plan-create-fields [cfg c project tracker requested]
  (let [project-fields (:issue_custom_fields project)
        ;; An empty project field list needs no metadata lookup.
        fields (with-field-definitions project-fields (when (seq project-fields) (field-definitions c)))
        on-tracker? #(some (fn [t] (= (:id tracker) (:id t))) (:trackers %))
        available (filter #(or (on-tracker? %) (not (contains? % :trackers))) fields)
        project-defaults (get-in cfg [:create :fields (:identifier project)])
        shared (dissoc project-defaults :trackers)
        overrides (get-in project-defaults [:trackers (:name tracker)])
        ;; Resolve both layers by ID so an override can use a name or an ID.
        defaults (merge (defaults-by-id available shared) (defaults-by-id available overrides))
        cache (required-cache c project tracker)
        plan (field-plan available requested defaults {:create? true :check-required? true
                                                       :cached (cached-ids cache)})
        unlisted (sort (remove #(seq (matching-fields fields %)) (keys (merge shared overrides))))
        unknown-scope (set (keep #(when-not (contains? % :trackers) (:id %)) available))
        unverified (filter #(and (not= :default (:source %)) (unknown-scope (:id %)))
                           (:custom-fields plan))]
    (cond-> (assoc plan :required-cache cache)
      (seq unlisted)
      (update :warnings conj (str "Skipped workspace defaults for fields Redmine did not list in project "
                                  (:identifier project) ": " (str/join ", " unlisted) "."))
      (seq unverified)
      (update :warnings conj (str "Redmine did not report whether tracker " (:name tracker)
                                  " uses these fields: " (str/join ", " (map :name unverified))
                                  ". Redmine may create the ticket without them.")))))

(defn- fields-unchanged? [fields current]
  (let [by-id (into {} (map (juxt :id :value)) current)]
    (every? (fn [{:keys [id value]}]
              (and (contains? by-id id) (= (field-values value) (field-values (by-id id)))))
            fields)))

(def ^:private project-field-includes "trackers,issue_custom_fields")

(defn- plan-links [c links]
  ;; #42 and #042 address the same issue. Compare numeric IDs before both
  ;; the target lookup and the POST, keeping different relation kinds distinct.
  (mapv (fn [{:keys [ref] :as link}]
          (let [target (issue! c ref nil)]
            (assoc link :title (:subject target) :ref (str "#" (:id target)))))
        (distinct (map #(update % :ref num-of) links))))

(defn- linked? [{:keys [id relations]} {:keys [kind ref]}]
  ;; Redmine can store "blocked" as "blocks" with the endpoints swapped.
  (let [other (num-of ref)
        blocking (case kind
                   "blocks" [id other]
                   "blocked-by" [other id]
                   nil)]
    (some (fn [{:keys [issue_id issue_to_id relation_type]}]
            (let [ends [issue_id issue_to_id]]
              (case relation_type
                "relates" (and (= kind "relates") (= (set [id other]) (set ends)))
                "blocks" (= blocking ends)
                "blocked" (= blocking [issue_to_id issue_id])
                false)))
          relations)))

(defn- named-choice [kind choices target]
  (let [matches (filter #(= (ci target) (ci (:name %))) choices)]
    (when-not (= 1 (count matches))
      (u/fail! u/exit-error
               (str (if (seq matches) "ambiguous" "unknown") " Redmine " kind ": " target
                    "; valid names: " (or (not-empty (str/join ", " (map :name choices))) "none"))))
    (first matches)))

(defn- priority! [c target]
  (let [choices (:issue_priorities (http/json! c {:path "/enumerations/issue_priorities.json"}))]
    (named-choice "priority" (remove #(false? (:active %)) choices) target)))

(defn- parent! [c ref]
  (try (issue! c ref nil)
       (catch Exception e
         (if (http/not-found? e)
           (u/fail! u/exit-error (str "Redmine issue not found: " ref))
           (throw e)))))

(defn- plan-create [cfg c {:keys [project type labels custom-fields priority] :as req}]
  (when (seq labels)
    (u/fail! u/exit-error "Redmine does not support issue labels"))
  (let [live (project! c project project-field-includes)
        trackers (:trackers live)
        tracker (some #(when (= (ci type) (ci (:name %))) %) trackers)]
    (when-not (= project (:identifier live))
      (u/fail! u/exit-error (str "unknown Redmine project identifier: " project)))
    (when-not tracker
      (u/fail! u/exit-error
               (str (if type (str "unknown Redmine tracker: " type) "Redmine tracker is required")
                    ": give --type NAME; valid trackers: " (str/join ", " (map :name trackers)))))
    ;; Redmine has no labels: drop the key so the draft leaves out its Labels line.
    (cond-> (-> (dissoc req :labels)
                (assoc :type (:name tracker) :project-id (:id live) :tracker-id (:id tracker))
                (merge (plan-create-fields cfg c live tracker custom-fields)))
      (seq (:links req)) (update :links #(plan-links c %))
      priority (merge (let [p (priority! c priority)]
                        {:priority (:name p) :priority-id (:id p)}))
      (:parent req) (merge (let [p (parent! c (:parent req))]
                             {:parent (str "#" (:id p)) :parent-title (:subject p)
                              :parent-id (:id p)})))))

(defn- plan-status [cfg c req issue]
  (let [statuses (issue-statuses c)
        target (resolve-alias (:statuses cfg) (:target req))
        status (some #(when (= (ci target) (ci (:name %))) %) statuses)]
    (when-not status
      (u/fail! u/exit-error (str "unknown Redmine status: " target
                                 "; valid statuses: " (str/join ", " (map :name statuses)))))
    (let [same-status? (= (:id status) (get-in issue [:status :id]))]
      (assoc req :before (get-in issue [:status :name]) :after (:name status)
             :status-id (:id status) :same-status? same-status?
             :noop? (and same-status? (fields-unchanged? (:custom-fields req) (:custom_fields issue)))))))

(defn- project-members
  "Return the project's users, excluding group memberships and deduplicating by user ID."
  [c project-id]
  (let [path (str "/projects/" project-id "/memberships.json")]
    (loop [offset 0 users []]
      (let [{:keys [memberships total_count]}
            (http/json! c {:path path :query {"limit" 100 "offset" offset}})
            next-offset (+ offset (count memberships))
            users (into users (keep :user) memberships)]
        (if (or (empty? memberships) (>= next-offset (or total_count next-offset)))
          (into [] (vals (into (sorted-map) (map (juxt :id identity)) users)))
          (recur next-offset users))))))

(defn- with-login [c member]
  ;; Memberships normally expose only the display name. User profiles may hide the login
  ;; or be inaccessible to ordinary accounts, so retain the membership in those cases.
  (if (:login member)
    member
    (try
      (let [login (get-in (http/json! c {:path (str "/users/" (:id member) ".json")}) [:user :login])]
        (assoc member :login login))
      (catch Exception e
        (if (#{403 404} (:http/status (ex-data e))) member (throw e))))))

(defn- candidate-name [{:keys [id name login]}]
  (str name " (" (or login (str "user #" id)) ")"))

(defn- find-member [c project-id target]
  (let [users (http/pmap-pool #(with-login c %) (project-members c project-id))
        ;; Surface a failed profile query rather than silently treating that login as absent.
        _ (when-let [failed (first (filter http/failed? users))]
            (u/fail! u/exit-error (:error failed)))
        match (fn [pred] (filterv #(some (fn [value] (pred (ci value) (ci target)))
                                         (keep % [:name :login])) users))
        exact (match =)
        matches (if (seq exact) exact (match str/includes?))]
    (if (= 1 (count matches))
      (first matches)
      (u/fail! u/exit-error
               (str (if (seq matches) "ambiguous Redmine assignee: " "unknown Redmine assignee: ")
                    target "; candidates: "
                    (or (not-empty (str/join ", " (map candidate-name (take 10 (or (seq matches) users)))))
                        "none"))))))

(defn- plan-assign [cfg c req issue]
  (let [target (str/trim (:target req))
        current (:assigned_to issue)
        user (case (ci target)
               "none" nil
               "me" (let [{:keys [id firstname lastname login]} (current-user c)]
                      (when-not id
                        (u/fail! u/exit-error "Redmine current user has no ID"))
                      {:id id :name (or (not-empty (str/trim (str firstname " " lastname))) login)})
               (do
                 (when (str/blank? target)
                   (u/fail! u/exit-error "assignee is required"))
                 (find-member c (get-in issue [:project :id]) (resolve-alias (:users cfg) target))))]
    (assoc req :before (:name current) :before-id (:id current) :after (:name user) :assignee-id (:id user)
           :noop? (= (:id current) (:id user)))))

(defn- lf
  "s with LF line breaks. Redmine stores the line breaks of a description as CRLF."
  [s]
  (str/replace (str s) #"\r\n?" "\n"))

(defn- same-text?
  "true when two descriptions differ at most in their line endings (see lf)."
  [a b]
  (= (lf a) (lf b)))

(defn- plan-edit
  "Plan a new subject (new-title) and/or a new description (text), sent as it is. A field that
  is not given, or already has that value, does not change; with no change the plan is a no-op."
  [req issue]
  (let [{:keys [new-title text]} req
        title (:subject issue)
        current (str (:description issue))
        title? (and new-title (not= new-title title))
        text? (and text (not (same-text? text current)))]
    (cond-> (assoc req :before-title title :before-text (lf current))
      title? (assoc :after-title new-title)
      text? (assoc :after-text text)
      (not (or title? text?)) (assoc :noop? true))))

(defn- parent-choice [cfg c issue target]
  (when (str/blank? target)
    (u/fail! u/exit-error "give a Redmine parent issue number or subject"))
  (let [parent (if (re-matches #"#?\d+" target)
                 (parent! c (core/check-ref! cfg target))
                 (let [issues (all-issues c {"project_id" (get-in issue [:project :id])
                                             "subproject_id" "!*" "status_id" "*"
                                             "subject" (str "~" target)})]
                   (named-choice "parent" (map #(assoc % :name (:subject %)) issues) target)))]
    (when (= (:id issue) (:id parent))
      (u/fail! u/exit-error "a Redmine issue cannot be its own parent"))
    {:id (:id parent) :name (str "#" (:id parent))}))

(defn- version-choice [c issue target]
  (when (str/includes? target ",")
    (u/fail! u/exit-error "Redmine takes one target version"))
  (let [path (str "/projects/" (get-in issue [:project :id]) "/versions.json")
        versions (:versions (http/json! c {:path path}))]
    (named-choice "target version" versions target)))

(defn- plan-set [cfg c {:keys [field value custom-fields] :as req} issue]
  (let [same-custom? (fields-unchanged? custom-fields (:custom_fields issue))]
    (if-not field
      (assoc req :after (:value (first custom-fields)) :noop? same-custom?)
      ;; Redmine accepts scalar IDs but returns nested objects on read-back.
      (let [[read-key write-key choice]
            (case field
              :priority [:priority :priority_id (priority! c value)]
              :fix-versions [:fixed_version :fixed_version_id (version-choice c issue value)]
              :parent [:parent :parent_issue_id (parent-choice cfg c issue value)])
            current (read-key issue)
            before (if (= field :parent) (some->> (:id current) (str "#")) (:name current))]
        (assoc req :before before :before-id (:id current) :after (:name choice)
               :read-key read-key :field-id (:id choice)
               :issue-fields {write-key (:id choice)}
               :noop? (and same-custom? (= (:id current) (:id choice))))))))

(defn- plan-write [cfg c {:keys [op ref custom-fields] :as req}]
  (if (= :create op)
    (plan-create cfg c req)
    (let [issue (issue! c ref (when (= op :link) "relations"))
          current (:custom_fields issue)
          req (cond-> (assoc req :ref (str "#" (:id issue)) :title (:subject issue))
                (#{:status :set} op)
                (merge (let [;; An issue lists the fields in scope, not which ones are required.
                             ;; Fetch definitions only for a requested field change.
                             definitions (when (seq custom-fields) (field-definitions c))]
                         (field-plan (with-field-definitions current definitions)
                                     custom-fields {} {:check-required? (seq definitions)}))))]
      (case op
        :link (let [[link :as links] (plan-links c (:links req))]
                (cond-> (assoc req :links links)
                  (linked? issue link) (assoc :noop? true :after (str (:kind link) " " (:ref link)))))
        :note req
        :edit (plan-edit req issue)
        :status (plan-status cfg c req issue)
        :set (plan-set cfg c req issue)
        :assign (plan-assign cfg c req issue)))))

(defn- blank-field-hint [{:keys [field-info required-cache]} status body]
  ;; The REST API omits role- and status-specific workflow rules. A failed save can
  ;; report their field names in its validation messages. Match English messages only;
  ;; Redmine localizes the text and does not send a separate error code for a blank field.
  (when (and (= 422 status) (sequential? (:errors body)))
    (let [by-name (into {} (map (juxt (comp ci :name) identity)) field-info)
          missing (->> (:errors body)
                       (keep #(when (string? %)
                                (second (re-matches #"(?i)^(.+?) (?:cannot|can't) be blank\.?$" %))))
                       (keep #(by-name (ci %)))
                       distinct
                       seq)]
      (when missing
        (when required-cache
          (update-required! required-cache conj missing))
        (missing-field-message (map :name missing))))))

(defn- post-links! [c source links]
  (core/post-links!
   source links
   (fn [{:keys [kind ref]}]
     (http/json! c {:method :post :path (str "/issues/" (num-of source) "/relations.json")
                    :body {:relation {:issue_to_id (num-of ref)
                                      :relation_type (if (= kind "blocked-by") "blocked" kind)}}}))))

(defn- upload-file [c {:keys [name data]}]
  (let [response (http/upload! c {:path "/uploads.json" :query {:filename name}}
                               data "application/octet-stream")
        token (get-in response [:upload :token])]
    (when (str/blank? token)
      (u/fail! u/exit-manual "Redmine returned no upload token"))
    {:token token :filename name}))

(defn- apply-write [c {:keys [op ref project-id tracker-id title text status-id assignee-id links
                              after-title after-text parent-id same-status? custom-fields uploads] :as plan}]
  (let [;; An issue validation error might echo a temporary upload token.
        c (cond-> c uploads (update :secrets into (map :token uploads)))
        custom (when (seq custom-fields)
                 {:custom_fields (mapv #(select-keys % [:id :value]) custom-fields)})
        hint (partial blank-field-hint plan)]
    (case op
      :link (post-links! c ref links)
      :create
      (let [fields (cond-> {:project_id project-id :tracker_id tracker-id
                            :subject title :description text}
                     uploads (assoc :uploads uploads)
                     parent-id (assoc :parent_issue_id parent-id)
                     (:priority-id plan) (assoc :priority_id (:priority-id plan)))
            id (get-in (http/json! c {:method :post :path "/issues.json" :error-hint hint
                                      :body {:issue (merge fields custom)}})
                       [:issue :id])]
        ;; A successful create with a previously required field left blank is
        ;; evidence that the rule changed. A supplied value tells us nothing.
        (when (and id (seq (:cached-blank plan)))
          (update-required! (:required-cache plan) disj (:cached-blank plan)))
        (post-links! c (when id (str "#" id)) links))
      ;; PUT returns no journal ID. Snapshot IDs immediately before posting so a pre-existing
      ;; note with the same text cannot satisfy verification, even after a secondary write.
      (let [before (when (= :note op) (issue! c ref (if uploads "journals,attachments" "journals")))
            journal-ids (set (map :id (:journals before)))
            fields (case op
                     :note (cond-> {:notes text} uploads (assoc :uploads uploads))
                     ;; Only the fields that change, so an unchanged one is not rewritten.
                     :edit (cond-> {}
                             (contains? plan :after-title) (assoc :subject after-title)
                             (contains? plan :after-text) (assoc :description after-text))
                     :status (when-not same-status? {:status_id status-id})
                     :set (:issue-fields plan)
                     :assign {:assigned_to_id assignee-id})]
        ;; Redmine appends a journal entry on every PUT with :notes, so retrying a 503 could
        ;; create a duplicate note even though the HTTP method is PUT.
        (http/json! c (cond-> {:method :put :path (issue-path ref) :error-hint hint
                               :body {:issue (merge fields custom)}}
                        (= :note op) (assoc :retry-503? false)))
        {:ref ref :journal-ids journal-ids :attachment-ids (set (map :id (:attachments before)))}))))

(defn- unsaved-defaults [defaults current]
  ;; The created issue lists the fields in scope and visible to the caller. A default
  ;; for an absent field is harmless. Redmine can also ignore defaults on read-only fields.
  (let [by-id (into {} (map (juxt :id :value)) current)]
    (keep (fn [{:keys [id name value]}]
            (when (and (contains? by-id id) (not= (field-values value) (field-values (by-id id))))
              name))
          defaults)))

(defn- verify-links! [c op ref links link-error]
  (try
    (when link-error (u/fail! u/exit-manual (str "a link failed: " link-error)))
    (let [issue (issue! c ref "relations")]
      (when-let [missing (first (remove #(linked? issue %) links))]
        (u/fail! u/exit-manual (str "read-back did not show link " (:kind missing) ":" (:ref missing))))
      issue)
    (catch Exception e
      (u/fail! u/exit-manual (str ref (if (= op :create) " was created, but " ": ") (ex-message e))))))

(defn- verify-write [cfg c {:keys [op text status-id assignee-id after-title after-text parent-id custom-fields links]
                            :as plan}
                     {:keys [ref journal-ids link-error attachment-ids]}]
  (when ref
    (let [issue (if (seq links)
                  (verify-links! c op ref links link-error)
                  (issue! c ref (when (= op :note) "journals")))
          url (issue-url cfg ref)
          current (:custom_fields issue)
          {defaults true explicit false} (group-by #(= :default (:source %)) custom-fields)
          result {:ref ref :url url}]
      ;; Ignore files already present before a note, even with the same name and size.
      (when (seq (:attachments plan))
        (let [saved (remove #(contains? attachment-ids (:id %)) (:attachments (issue! c ref "attachments")))
              counts (frequencies (map (juxt :filename :filesize) saved))]
          (doseq [[file n] (frequencies (map (juxt :name :size) (:attachments plan)))]
            (when (< (get counts file 0) n)
              (u/fail! u/exit-manual (str ref " read-back did not show attachment " (first file)))))))
      (when (and (fields-unchanged? explicit current)
                 (or (nil? (:read-key plan))
                     (= (:field-id plan) (get-in issue [(:read-key plan) :id]))))
        (case op
          :link (assoc result :links links)
          :create (when (and (= (num-of ref) (:id issue))
                             (or (nil? parent-id) (= parent-id (get-in issue [:parent :id])))
                             (or (nil? (:priority-id plan))
                                 (= (:priority-id plan) (get-in issue [:priority :id]))))
                    (let [unsaved (seq (unsaved-defaults defaults current))]
                      (cond-> result
                        unsaved (assoc :warnings
                                       [(str "Redmine did not save workspace defaults for: "
                                             (str/join ", " unsaved) ".")]))))
          :note (when-let [journal (some #(when (and (:id %) (not (journal-ids (:id %)))
                                                     (= text (:notes %))) %)
                                         (:journals issue))]
                  (assoc result :comment-id (:id journal) :url (str url "#change-" (:id journal))))
          :edit (when (and (or (not (contains? plan :after-title)) (= after-title (:subject issue)))
                           (or (not (contains? plan :after-text))
                               (same-text? after-text (:description issue))))
                  result)
          ;; Redmine may accept a PUT and silently ignore a disallowed workflow transition.
          :status (when (= status-id (get-in issue [:status :id]))
                    (assoc result :status (get-in issue [:status :name])))
          :set (let [fields (into (if-let [field (:field plan)]
                                    [{:field field :value (:after plan)}] [])
                                  (map (fn [{:keys [name value]}] {:field name :value value}))
                                  custom-fields)]
                 (cond-> (merge result (first fields))
                   (< 1 (count fields)) (assoc :fields fields)))
          :assign (when (= assignee-id (get-in issue [:assigned_to :id]))
                    (assoc result :assignee (get-in issue [:assigned_to :name]))))))))

(defn adapter
  "The Redmine adapter for cfg: read functions and create, note, edit, status, assign, set and link writes."
  [cfg]
  (let [c (delay (client cfg))
        closed (delay (try (closed-status-ids @c) (catch Exception _ #{})))
        tickets (fn [issues] (mapv #(->ticket cfg @closed %) issues))]
    {:kind :redmine
     :ops #{:create :note :edit :status :assign :set :link}
     :create-opts #{:parent :links :priority}
     :show (fn [ref] (show-issue cfg @c closed ref))
     :statuses (fn [] (issue-statuses @c))
     :find (fn [text project open? limit]
             (let [issues (find-issues @c text project open? limit)]
               (with-meta (tickets issues) (meta issues))))
     :search (fn [q opts]
               (let [q (core/query-map q)]
                 (tickets (cond->> (all-issues @c (into {} (map (fn [[k v]] [(name k) v]) q)))
                            (:notes? opts) (with-notes @c)))))
     :mine (fn [opts] (tickets (cond->> (all-issues @c {"assigned_to_id" "me" "status_id" "open"})
                                 (:notes? opts) (with-notes @c))))
     :get-tickets (fn [ids]
                    (let [nums (vec (distinct (keep num-of ids)))
                          ;; status_id=* also returns closed issues; the list call is batched
                          ;; 100 numbers at a time.
                          found (vec (mapcat #(all-issues @c {"issue_id" (str/join "," %) "status_id" "*"})
                                             (partition-all 100 nums)))
                          by-num (into {} (map (juxt :id identity) (with-notes @c found)))]
                      ;; One answer per ref, in the order given (the contract of :get-tickets).
                      (mapv (fn [id] (let [n (num-of id)]
                                       (cond
                                         (nil? n) {:id id :missing true :error "not a Redmine issue ref"}
                                         (by-num n) (->ticket cfg @closed (by-num n))
                                         :else {:id (str "#" n) :missing true})))
                            ids)))
     :url (fn [id] (issue-url cfg id))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (some->> (num-of ref) (str "#")))
     :plan-write (fn [req] (plan-write cfg @c req))
     :upload-file (fn [_ file] (upload-file @c file))
     :apply-write (fn [plan] (apply-write @c plan))
     :verify-write (fn [plan receipt] (verify-write cfg @c plan receipt))
     :whoami (fn [] (:id (current-user @c)))}))
