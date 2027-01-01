(ns taskdock.tickets.jira
  "Jira adapter: ticket reads and writes (create, note, edit, status transitions, assign, field
  changes, and typed links).

  Jira Cloud and Jira Data Center differ in auth, search, and user fields:
  - Cloud: Basic auth `email:api-token`; search is `POST /rest/api/3/search/jql`, paged with
    `nextPageToken` (the old `/rest/api/3/search` with `startAt` is gone from Cloud). Users are
    identified by `accountId` and searched via `query=` (displayName and email prefixes) or
    `accountId=` (exact).
  - Data Center: a bearer token (personal access token); search is `POST /rest/api/2/search`,
    paged with `startAt` and `total`. Users are identified by `name` and searched via
    `username=`.
  `:deployment :cloud | :datacenter` in `:tickets` picks one; without it, an email (or
  `:email-cmd`) or an `*.atlassian.net` URL means Cloud.

  Text (descriptions and comments): Data Center takes it as it is (wiki markup). Cloud takes ADF:
  plain paragraphs by default, or converted from Markdown with `:text-format :markdown`."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.adf :as adf]
            [taskdock.tickets.core :as core]
            [taskdock.util :as u]))

(defn cloud?
  "true when cfg describes Jira Cloud (see the ns docstring)."
  [{:keys [deployment email email-cmd base-url]}]
  (case deployment
    :cloud true
    :datacenter false
    (boolean (or email (seq email-cmd) (re-find #"\.atlassian\.net/?$" (str base-url))))))

(defn- api [cfg] (if (cloud? cfg) "/rest/api/3" "/rest/api/2"))

(defn jql-str
  "s as a quoted JQL string. Always quote values: a bare project key or issue key that is a JQL
  reserved word (`IN`, `AND`, `ORDER`, ...) makes the whole query fail with HTTP 400."
  [s]
  (str "\"" (str/replace (str s) #"[\\\"]" #(str "\\" %)) "\""))

(defn client
  "The HTTP client for cfg (`:tickets` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)
        cloud (cloud? cfg)
        email (when cloud (http/read-email cfg))
        auth (cond
               (and cloud token email) (http/basic-auth email token)
               (and cloud token) (u/fail! u/exit-error "Jira Cloud needs :email or :email-cmd in :tickets")
               token (str "Bearer " token))]
    (http/client {:name "jira" :base (:base-url cfg)
                  :headers (cond-> {} auth (assoc "Authorization" auth))
                  :secrets [token email auth]})))

;; The fields every read asks for. `comment` gives the last note; Jira returns the comments
;; oldest first.
(def fields ["summary" "status" "assignee" "fixVersions" "project" "updated" "comment" "issuetype"])

(def ^:private category
  {"new" :todo "indeterminate" :in-progress "done" :done})

(defn- issue-statuses [cfg c]
  (mapv (fn [{:keys [id name statusCategory]}]
          (let [key (:key statusCategory)]
            {:id id :name name :category key :closed (= :done (category key))}))
        (http/json! c {:path (str (api cfg) "/status")})))

(defn ->ticket
  "One Jira issue (search or get result) as a ticket map (see taskdock.tickets.core)."
  [cfg issue]
  (let [f (:fields issue)
        last-c (some-> f :comment :comments last)]
    {:id (:key issue)
     :title (:summary f)
     :status (get-in f [:status :name])
     :status-category (get category (get-in f [:status :statusCategory :key]) :todo)
     :assignee (or (get-in f [:assignee :displayName]) (get-in f [:assignee :name]))
     :version (some-> f :fixVersions first :name)
     :project (get-in f [:project :key])
     :updated (:updated f)
     :url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" (:key issue))
     :last-note (when last-c
                  {:author (or (get-in last-c [:author :displayName]) (get-in last-c [:author :name]))
                   :at (or (:updated last-c) (:created last-c))})}))

(defn- search-cloud
  "All issues of jql on Cloud, following nextPageToken. Stops when a token repeats: some Cloud
  sites have been seen to hand back the same token forever. With a limit, see search*."
  [c jql limit]
  (loop [token nil seen #{} acc []]
    (let [b (http/json! c {:method :post :path "/rest/api/3/search/jql"
                           :body (cond-> {:jql jql :fields fields :maxResults 100}
                                   token (assoc :nextPageToken token))})
          acc (into acc (:issues b))
          nt (:nextPageToken b)]
      (cond
        (or (nil? nt) (:isLast b) (seen nt) (empty? (:issues b))) acc
        (and limit (>= (count acc) limit)) (with-meta acc {:truncated? true})
        :else (recur nt (conj seen nt) acc)))))

(defn- search-dc
  "All issues of jql on Data Center, page by page with startAt. With a limit, see search*."
  [c jql limit]
  (loop [start 0 acc []]
    (let [b (http/json! c {:method :post :path "/rest/api/2/search"
                           :body {:jql jql :fields fields :maxResults 100 :startAt start}})
          issues (:issues b)
          acc (into acc issues)]
      (cond
        (or (empty? issues) (>= (count acc) (or (:total b) 0))) acc
        (and limit (>= (count acc) limit)) (with-meta acc {:truncated? true})
        :else (recur (count acc) acc)))))

(defn- search*
  "Tickets matching jql. With a limit, stop at the page that reaches it; the metadata then says
  :truncated? when there was more."
  [cfg c jql & [limit]]
  (let [issues ((if (cloud? cfg) search-cloud search-dc) c jql limit)]
    (with-meta (mapv #(->ticket cfg %) issues) (meta issues))))

(defn- get-one
  "One issue by key, or {:id key :missing true} when Jira says it does not exist."
  [cfg c k]
  (try
    (->ticket cfg (http/json! c {:path (str (api cfg) "/issue/" (http/enc k))
                                 :query {:fields (str/join "," fields)}}))
    (catch Exception e
      (if (http/not-found? e) {:id k :missing true} (throw e)))))

(defn- get-tickets*
  "Tickets by key: one JQL `key in (...)` per 50 keys, in parallel. JQL refuses the whole
  query when one key does not exist (HTTP 400), so such a batch falls back to one read per key."
  [cfg c ks]
  (let [ks (vec ks)
        batches (partition-all 50 (distinct ks))
        results (http/pmap-pool
                 (fn [batch]
                   (try
                     (search* cfg c (str "key in (" (str/join "," (map jql-str batch)) ")"))
                     (catch Exception e
                       (if (= 400 (http/status-of e))
                         (http/pmap-pool #(get-one cfg c %) batch)
                         (throw e)))))
                 batches)]
    ;; A failed batch (server down) re-throws: the caller reports it once.
    (doseq [r results] (when (http/failed? r) (throw (:ex r))))
    (let [by-key (into {} (map (juxt :id identity) (remove http/failed? (apply concat results))))]
      (mapv #(or (by-key %) {:id % :missing true}) ks))))

(defn text->adf
  "Convert plain text to an ADF document, preserving single newlines as hard breaks."
  [text]
  {:type "doc" :version 1
   :content (mapv (fn [paragraph]
                    (let [content (->> (str/split paragraph #"\r?\n" -1)
                                       (map (fn [line]
                                              (if (empty? line) [] [{:type "text" :text line}])))
                                       (interpose [{:type "hardBreak"}])
                                       (apply concat)
                                       vec)]
                      (cond-> {:type "paragraph"}
                        (seq content) (assoc :content content))))
                  (str/split (str text) #"\r?\n\r?\n" -1))})

(defn- adf->text
  "Read back the plain text of a Jira comment, regardless of how its text nodes are split."
  [doc]
  (when (= "doc" (:type doc))
    (str/join "\n\n"
              (for [paragraph (:content doc)]
                (apply str (for [{:keys [type text]} (:content paragraph)]
                             (case type
                               "text" text
                               "hardBreak" "\n"
                               nil)))))))

(defn- issue-types
  "List all creatable issue types for a project, using either Jira pagination shape."
  [cfg c project]
  (let [path (str (api cfg) "/issue/createmeta/" (http/enc project) "/issuetypes")]
    (loop [start 0 types []]
      (let [page (http/json! c {:path path
                                :query {:startAt start :maxResults 50}})
            values (or (:issueTypes page) (:values page))
            types (into types values)
            ;; The server can cap the page size below what we requested.
            next-start (+ (or (:startAt page) start) (count values))]
        (if (or (:isLast page) (empty? values)
                (<= next-start start)
                (and (:total page) (>= next-start (:total page))))
          types
          (recur next-start types))))))

(defn- get-issue!
  "Fetch one raw Jira issue by key, failing with exit 1 if Jira says it does not exist."
  [cfg c k]
  (try
    (http/json! c {:path (str (api cfg) "/issue/" (http/enc k))
                   :query {:fields (str/join "," (conj fields "project"))}})
    (catch Exception e
      (if (http/not-found? e)
        (u/fail! u/exit-error (str "Jira ticket not found: " k))
        (throw e)))))

(defn- ci-get
  "Look up k in m matching keys case-insensitively (strings or keywords)."
  [m k]
  (when (and (map? m) k)
    (let [needle (str/lower-case (str/trim (str k)))]
      (some (fn [[mk mv]]
              (when (= needle (str/lower-case (if (keyword? mk) (name mk) (str mk))))
                mv))
            m))))

(defn- issue-transitions
  "Transitions currently available for Jira issue ref, including field metadata."
  [cfg c ref]
  (:transitions (http/json! c {:path (str (api cfg) "/issue/" (http/enc ref) "/transitions")
                               :query {:expand "transitions.fields"}})))

(defn- project-status-names
  "All status names configured across issue types in project."
  [cfg c project]
  (->> (http/json! c {:path (str (api cfg) "/project/" (http/enc project) "/statuses")})
       (mapcat :statuses)
       (keep :name)
       distinct
       vec))

(defn- plan-status
  "Validate and plan a Jira status transition, checking aliases, reachability, and resolutions."
  [cfg c ref target]
  (when (str/blank? (str target))
    (u/fail! u/exit-error "status name is required"))
  (let [issue (get-issue! cfg c ref)
        title (get-in issue [:fields :summary])
        current (get-in issue [:fields :status :name])
        desired (str/trim (str (or (ci-get (:statuses cfg) target) target)))
        project (or (get-in issue [:fields :project :key])
                    (first (str/split (or (:key issue) ref) #"-")))]
    ;; Check current status before /transitions: Jira workflows normally omit self-transitions.
    (if (and current (= (str/lower-case current) (str/lower-case desired)))
      {:op :status :ref ref :title title :before current :after current :noop? true}
      (let [transitions (issue-transitions cfg c ref)
            reachable (->> transitions (keep #(get-in % [:to :name])) distinct vec)
            tr (some #(when (= (str/lower-case desired)
                               (str/lower-case (str (get-in % [:to :name]))))
                        %)
                     transitions)]
        (when-not tr
          ;; Query project statuses only when no transition matches, to distinguish an
          ;; unreachable real status (exit 4) from an unknown status name (exit 1).
          (let [known? (some #(= (str/lower-case desired) (str/lower-case %))
                             (project-status-names cfg c project))
                avail (if (seq reachable) (str/join ", " reachable) "none")]
            (if known?
              (u/fail! u/exit-manual
                       (str "no Jira transition from " current " to " desired
                            "; reachable statuses: " avail))
              (u/fail! u/exit-error
                       (str "unknown Jira status: " desired
                            "; reachable statuses: " avail)))))
        (let [target-name (get-in tr [:to :name])
              req-fields (filter (fn [[_ meta]] (:required meta)) (:fields tr))
              other-req (remove (fn [[k _]] (= :resolution k)) req-fields)]
          (when (seq other-req)
            (let [names (map (fn [[k meta]] (or (:name meta) (name k))) other-req)]
              (u/fail! u/exit-manual
                       (str "Jira transition to " target-name " requires fields ("
                            (str/join ", " names) "); make the change by hand"))))
          (let [needs-res? (boolean (some (fn [[k _]] (= :resolution k)) req-fields))
                resolution (when needs-res? (ci-get (:resolutions cfg) target-name))]
            (when (and needs-res? (str/blank? (str resolution)))
              (let [allowed (->> (get-in tr [:fields :resolution :allowedValues])
                                 (keep :name)
                                 vec)]
                (u/fail! u/exit-manual
                         (str "Jira transition to " target-name " requires a resolution; "
                              "add " (pr-str target-name) " to :tickets :resolutions in config "
                              "(allowed: " (if (seq allowed) (str/join ", " allowed) "none") ") "
                              "or make the change by hand"))))
            (cond-> {:op :status :ref ref :title title :before current :after target-name
                     :jira-transition-id (:id tr)}
              resolution (assoc :jira-resolution resolution))))))))

(defn- jira-user-id
  "The identifier Jira expects when assigning an issue (accountId on Cloud, name on DC)."
  [cfg u]
  (when u
    (if (cloud? cfg) (:accountId u) (or (:name u) (:key u)))))

(defn- jira-user-display [cfg u]
  (when u
    (or (not-empty (:displayName u))
        (not-empty (:name u))
        (jira-user-id cfg u))))

(defn- user-login
  "Login shown in candidate lists: name on DC, else emailAddress or accountId on Cloud."
  [cfg u]
  (if (cloud? cfg)
    (or (not-empty (:emailAddress u)) (:accountId u))
    (or (not-empty (:name u)) (:key u))))

(defn- format-candidate [cfg u]
  (let [login (user-login cfg u)
        dn (:displayName u)]
    (cond
      (and dn login (not= dn login)) (str dn " (" login ")")
      dn dn
      :else (str login))))

(defn- scope-params
  "The query parameters that limit a user search to scope: an issue key (an existing ticket) or
  {:project KEY} (a new ticket)."
  [scope]
  (if (map? scope) {:project (:project scope)} {:issueKey scope}))

(defn- scope-name [scope]
  (if (map? scope) (str "project " (:project scope)) scope))

(defn- assignable-users
  "Search users assignable in scope (see scope-params) using query= on Cloud or username= on
  Data Center. With by-account-id? (Cloud only) search with accountId= instead, an exact match."
  ([cfg c scope q] (assignable-users cfg c scope q false))
  ([cfg c scope q by-account-id?]
   (let [params (merge (scope-params scope)
                       (cond
                         by-account-id? {:accountId q}
                         (cloud? cfg) {:query q}
                         :else {:username q}))]
     (vec (http/json! c {:path (str (api cfg) "/user/assignable/search") :query params})))))

(defn- match-ci-eq [s field u]
  (when-let [v (not-empty (str (get u field)))]
    (= s (str/lower-case v))))

(defn- match-ci-sub [s field u]
  (when-let [v (not-empty (str (get u field)))]
    (str/includes? (str/lower-case v) s)))

(defn- resolve-assign-user
  "Resolve USER (alias value or free-text name/email) to a single user assignable in scope (an
  issue key, or {:project KEY})."
  [cfg c scope needle alias?]
  (let [s (str/lower-case needle)
        exact? #(or (match-ci-eq s :accountId %)
                    (match-ci-eq s :name %)
                    (match-ci-eq s :emailAddress %))
        ref (scope-name scope)
        found (assignable-users cfg c scope needle)
        ;; On Cloud, query= matches only displayName and email, so an alias that holds an
        ;; accountId finds nobody there. Then search again with accountId= (exact). Skip it for
        ;; values with @ or spaces: those are emails or names, never accountIds.
        users (if (and alias? (cloud? cfg)
                       (not-any? exact? found)
                       (not (re-find #"[@\s]" needle)))
                (into found (remove (set found)) (assignable-users cfg c scope needle true))
                found)
        matches (if alias?
                  (or (seq (filter exact? users))
                      (seq (filter #(match-ci-eq s :displayName %) users))
                      (seq (filter #(match-ci-sub s :displayName %) users)))
                  (or (seq (filter #(or (match-ci-eq s :displayName %)
                                        (match-ci-eq s :emailAddress %))
                                   users))
                      (seq (filter #(or (match-ci-sub s :displayName %)
                                        (match-ci-sub s :emailAddress %))
                                   users))))]
    (cond
      (= 1 (count matches)) (first matches)
      (empty? matches) (u/fail! u/exit-error
                                (str "no assignable Jira user matching " (pr-str needle) " for " ref
                                     (when (seq users)
                                       (str "; candidates: "
                                            (str/join ", " (map #(format-candidate cfg %) (take 10 users)))))))
      :else (u/fail! u/exit-error
                     (str "ambiguous Jira user " (pr-str needle) " for " ref "; candidates: "
                          (str/join ", " (map #(format-candidate cfg %) (take 10 matches)))
                          (when (> (count matches) 10)
                            (str " (" (count matches) " total)")))))))

(defn- choose-user
  "The Jira user that target names in scope (an issue key, or {:project KEY}): me, an alias from
  :users, or a name or email to search for. `none` is handled by the caller."
  [cfg c scope target]
  (let [trimmed (str/trim (str target))]
    (if (= "me" (str/lower-case trimmed))
      (http/json! c {:path (str (api cfg) "/myself")})
      (if-let [alias-val (ci-get (:users cfg) trimmed)]
        (resolve-assign-user cfg c scope (str/trim (str alias-val)) true)
        (resolve-assign-user cfg c scope trimmed false)))))

(defn- plan-assign
  "Validate and plan a Jira assignee change for none, me, alias, or user search."
  [cfg c ref target]
  (when (str/blank? (str target))
    (u/fail! u/exit-error "assignee is required"))
  (let [issue (get-issue! cfg c ref)
        title (get-in issue [:fields :summary])
        cur-user (get-in issue [:fields :assignee])
        cur-id (jira-user-id cfg cur-user)
        cur-display (jira-user-display cfg cur-user)
        trimmed (str/trim (str target))
        lower (str/lower-case trimmed)]
    (if (= "none" lower)
      (if (nil? cur-user)
        {:op :assign :ref ref :title title :before nil :after nil :noop? true}
        {:op :assign :ref ref :title title :before cur-display :before-id cur-id
         :after nil :jira-assignee-id nil})
      (let [chosen (choose-user cfg c ref trimmed)
            next-id (jira-user-id cfg chosen)
            next-display (jira-user-display cfg chosen)]
        (when (str/blank? (str next-id))
          (u/fail! u/exit-error (str "Jira user has no assignable id for " ref)))
        (if (= cur-id next-id)
          {:op :assign :ref ref :title title :before cur-display :after cur-display :noop? true}
          {:op :assign :ref ref :title title :before cur-display :before-id cur-id
           :after next-display :jira-assignee-id next-id})))))

(defn- markdown? [cfg] (= :markdown (:text-format cfg)))

(defn- jira-text
  "text as Jira takes it: as it is on Data Center, ADF on Cloud (see the ns docstring)."
  [cfg text]
  (cond
    (not (cloud? cfg)) text
    (markdown? cfg) (adf/markdown->adf text)
    :else (text->adf text)))

(defn- shown-text
  "A description or comment as text, to show in a draft and to compare after a write: the ADF
  rendered as Markdown-like text on Cloud, the stored string on Data Center."
  [cfg v]
  (if (cloud? cfg) (or (adf/->text v) "") (str v)))

(defn- same-text?
  "true when the text sent and the value read back say the same thing. Jira Cloud may split
  and join text nodes, so documents are compared by their text."
  [cfg sent got]
  (= (str/trim (shown-text cfg sent)) (str/trim (shown-text cfg got))))

(defn- plan-edit
  "Plan a new summary (new-title) and/or a new description (text). A field that is not given,
  or already has that value, does not change; with no change at all the plan is a no-op."
  [cfg c {:keys [ref new-title text] :as req}]
  (let [issue (try
                (http/json! c {:path (str (api cfg) "/issue/" (http/enc ref))
                               :query {:fields "summary,description"}})
                (catch Exception e
                  (if (http/not-found? e)
                    (u/fail! u/exit-error (str "Jira ticket not found: " ref))
                    (throw e))))
        title (get-in issue [:fields :summary])
        current (get-in issue [:fields :description])
        doc (when text (jira-text cfg text))
        title? (and new-title (not= new-title title))
        text? (and text (not (same-text? cfg doc current)))]
    (cond-> (assoc req :title title :before-title title
                   :before-text (shown-text cfg current))
      title? (assoc :after-title new-title)
      text? (assoc :after-text (shown-text cfg doc) :jira-description doc
                   :jira-before-description current)
      (not (or title? text?)) (assoc :noop? true))))

;; ---- Parent, priority, labels, fix versions, components, links and duplicates ----

(defn- raw-issue!
  "One raw issue with the fields fs, failing with exit 1 if Jira says it does not exist."
  [cfg c k fs & [query]]
  (try
    (http/json! c {:path (str (api cfg) "/issue/" (http/enc k))
                   :query (assoc query :fields (str/join "," fs))})
    (catch Exception e
      (if (http/not-found? e)
        (u/fail! u/exit-error (str "Jira ticket not found: " k))
        (throw e)))))

(defn- issue-comments [c path]
  (loop [comments []]
    (let [{page :comments :keys [total]} (http/json! c {:path (str path "/comment")
                                                        :query {:startAt (count comments)
                                                                :maxResults 100 :orderBy "created"}})
          all (into comments page)]
      (if (and (seq page) (< (count all) (or total 0)))
        (recur all)
        all))))

(defn- show-issue [cfg c ref]
  (let [{:keys [fields names] :as issue} (raw-issue! cfg c ref ["*all" "-comment"] {:expand "names"})
        ticket (->ticket cfg issue)
        path (str (api cfg) "/issue/" (http/enc (:key issue)))]
    (assoc (dissoc ticket :last-note)
           :description (:description fields)
           :assignees (vec (keep identity [(:assignee ticket)]))
           :versions (mapv :name (:fixVersions fields))
           :type (get-in fields [:issuetype :name])
           :priority (get-in fields [:priority :name])
           :labels (vec (:labels fields))
           :components (mapv :name (:components fields))
           :custom-fields (vec (for [[id value] (sort-by key fields)
                                     :when (and (str/starts-with? (name id) "customfield_")
                                                (some? value)
                                                (not (and (string? value) (str/blank? value)))
                                                (not (and (coll? value) (empty? value))))]
                                 {:id (name id) :name (get names id (name id)) :value value}))
           :attachments (mapv :filename (:attachment fields))
           :related (vec (concat
                          (when-let [parent (get-in fields [:parent :key])]
                            [{:ref parent :type "parent"}])
                          (for [child (:subtasks fields)] {:ref (:key child) :type "child"})
                          (for [{:keys [inwardIssue outwardIssue type]} (:issuelinks fields)]
                            (if inwardIssue
                              {:ref (:key inwardIssue) :type (:inward type)}
                              {:ref (:key outwardIssue) :type (:outward type)}))))
           :notes (mapv (fn [{:keys [id body author created]}]
                          {:id id :text body :at created :author (or (:displayName author) (:name author))})
                        (issue-comments c path)))))

(defn- epic-link-field
  "The id of the Epic Link custom field on Data Center (e.g. customfield_10008), or nil."
  [cfg c]
  (some #(when (= "com.pyxis.greenhopper.jira:gh-epic-link" (get-in % [:schema :custom])) (:id %))
        (http/json! c {:path (str (api cfg) "/field")})))

(defn- parent-field
  "The field that holds the parent of a child issue: `parent` on Cloud (every project type) and
  for a sub-task; on Data Center a standard issue under an epic uses the Epic Link custom field
  instead. Not tested against a live Data Center server."
  [cfg c child-subtask? parent-type]
  (cond
    (or (cloud? cfg) child-subtask?) "parent"
    (= "epic" (str/lower-case (str parent-type)))
    (or (epic-link-field cfg c)
        (u/fail! u/exit-error "Jira has no Epic Link field; set the parent by hand"))
    :else (u/fail! u/exit-error
                   "Jira Data Center sets a parent only for a sub-task or under an epic")))

(defn- parent-value
  "The fields map that sets field (see parent-field) to parent key k."
  [field k]
  {(keyword field) (if (= "parent" field) {:key k} k)})

(defn- read-parent
  "The parent key in raw issue fields f, read from field (see parent-field)."
  [f field]
  (let [v (get f (keyword field))]
    (if (map? v) (:key v) v)))

(defn- plan-parent
  "Check that parent ref exists. -> {:parent KEY :parent-title SUMMARY :jira-parent-field F}."
  [cfg c ref child-subtask?]
  (let [issue (raw-issue! cfg c ref ["summary" "issuetype"])]
    {:parent (:key issue) :parent-title (get-in issue [:fields :summary])
     :jira-parent-field (parent-field cfg c child-subtask? (get-in issue [:fields :issuetype :name]))}))

(defn- priority-names
  "All priority names. Cloud pages them under /priority/search; Data Center returns a list."
  [cfg c]
  (let [b (http/json! c (if (cloud? cfg)
                          {:path "/rest/api/3/priority/search" :query {:maxResults 100}}
                          {:path "/rest/api/2/priority"}))]
    (mapv :name (if (sequential? b) b (:values b)))))

(defn- plan-priority
  "The priority name as Jira has it, matched without case, or exit 1 with the valid names."
  [cfg c wanted]
  (let [names (priority-names cfg c)]
    (or (some #(when (= (str/lower-case wanted) (str/lower-case %)) %) names)
        (u/fail! u/exit-error (str "unknown Jira priority: " wanted
                                   "; valid priorities: " (str/join ", " names))))))

(defn- project-versions
  "All version names of project."
  [cfg c project]
  (mapv :name (http/json! c {:path (str (api cfg) "/project/" (http/enc project) "/versions")})))

(defn- project-components
  "All components of project. Cloud (API 3) and Data Center (API 2) both return a list."
  [cfg c project]
  (http/json! c {:path (str (api cfg) "/project/" (http/enc project) "/components")}))

(defn- known-name
  "The name in known that matches wanted without case, or exit 1 with the known names. what is
  the singular and plural noun for the message, e.g. [\"version\" \"versions\"]."
  [[one many] project known wanted]
  (or (some #(when (= (str/lower-case wanted) (str/lower-case %)) %) known)
      (u/fail! u/exit-error (str "unknown " one " in " project ": " wanted
                                 "; " many ": " (or (not-empty (str/join ", " known)) "none")))))

(defn- plan-components
  "The component names as project has them, without repeats, or exit 1 on an unknown name.
  known: the project's components (see project-components)."
  [project known names]
  (vec (distinct (map #(known-name ["component" "components"] project (map :name known) %) names))))

(defn- default-assignee
  "What Jira does with a new issue in project that names no assignee, as a phrase for the draft,
  or nil when that is not certain. components: the chosen components, as Jira returns them."
  [cfg c project components]
  ;; A component can have a default assignee of its own, which wins over the project's. Only
  ;; PROJECT_DEFAULT leaves the choice to the project.
  (when (every? #(= "PROJECT_DEFAULT" (:assigneeType %)) components)
    (let [{:keys [assigneeType lead]}
          (try
            (http/json! c {:path (str (api cfg) "/project/" (http/enc project))})
            ;; This read only informs: a refused or failed request must not stop the draft.
            (catch Exception e
              (when-not (http/status-of e) (throw e))))
          lead-name (jira-user-display cfg lead)]
      (case assigneeType
        "UNASSIGNED" "the project's default is unassigned"
        ;; Jira cannot assign to a deactivated lead, so do not promise that.
        "PROJECT_LEAD" (when (and lead-name (not (false? (:active lead))))
                         (str "the project's default is its lead, " lead-name))
        nil))))

(def ^:private link-kinds
  "How taskdock's link types map to Jira. Jira's POST /issueLink takes the blocker as
  inwardIssue and the blocked issue as outwardIssue for type Blocks (checked on Jira Cloud in
  2026-11), the reverse of how an issue shows its links: there, `outwardIssue: X` with type
  Blocks means `this issue blocks X`. :out means this issue is the blocker."
  {"blocks" {:type "Blocks" :dir :out}
   "blocked-by" {:type "Blocks" :dir :in}
   "relates" {:type "Relates" :dir :out}})

(defn- link-type-name
  "The name of Jira's link type that matches wanted (case is ignored), or exit 1."
  [cfg c wanted]
  (let [names (keep :name (:issueLinkTypes (http/json! c {:path (str (api cfg) "/issueLinkType")})))]
    (or (some #(when (= (str/lower-case wanted) (str/lower-case %)) %) names)
        (u/fail! u/exit-error (str "Jira has no link type " wanted
                                   "; link types: " (str/join ", " names))))))

(defn- has-link?
  "true when issuelinks (as an issue shows them) hold a link of kind to other-key."
  [issuelinks type-name {:keys [kind ref]}]
  (let [{:keys [dir]} (get link-kinds kind)
        side (if (= dir :out) :outwardIssue :inwardIssue)]
    (boolean (some #(and (= (str/lower-case type-name) (str/lower-case (str (get-in % [:type :name]))))
                         (or (= ref (get-in % [side :key]))
                             ;; Relates has no direction: either side counts.
                             (and (= "relates" kind)
                                  (= ref (get-in % [:inwardIssue :key])))))
                   issuelinks))))

(defn- plan-links
  "Check each link target and the link types. -> the links with :title and :jira-type."
  [cfg c links]
  (let [types (into {} (map (fn [t] [t (link-type-name cfg c t)]))
                    (distinct (map #(:type (get link-kinds (:kind %))) links)))]
    (mapv (fn [{:keys [kind ref] :as l}]
            (let [issue (raw-issue! cfg c ref ["summary"])]
              (assoc l :ref (:key issue) :title (get-in issue [:fields :summary])
                     :jira-type (types (:type (get link-kinds kind))))))
          links)))

(defn- link-body
  "The POST /issueLink body that links issue k by l (see link-kinds)."
  [k {:keys [kind ref jira-type]}]
  (let [[in out] (if (= :out (:dir (get link-kinds kind))) [k ref] [ref k])]
    {:type {:name jira-type} :inwardIssue {:key in} :outwardIssue {:key out}}))

(defn- norm-title [s]
  (str/lower-case (str/join " " (str/split (str/trim (str s)) #"\s+"))))

(defn- duplicates
  "Open issues in project whose summary equals title (case and spaces aside). The JQL text search
  only narrows the search; its special characters are dropped, and the exact check is here."
  [cfg c project title]
  (let [words (norm-title (str/replace (str title) #"[^\p{L}\p{N}\s]" " "))]
    (when-not (str/blank? words)
      (->> (search* cfg c (str "project = " (jql-str project) " AND statusCategory != Done"
                               " AND summary ~ " (jql-str (str "\"" words "\""))))
           (filter #(= (norm-title title) (norm-title (:title %))))
           (mapv #(select-keys % [:id :title :status]))))))

(defn- text-clause
  "JQL text search for all words of s. Inside its quotes `text ~` has a query syntax of its own,
  where a stray bracket, quote or colon fails the search with HTTP 400 and escapes are not
  reliable. Jira does not index those characters, so drop them. Lower case keeps AND, OR and
  NOT plain words."
  [s]
  (let [words (norm-title (str/replace (str s) #"[-+&|!(){}\[\]^\"~*?\\/:;<>=]" " "))]
    (when-not (re-find #"[\p{L}\p{N}]" words)
      (u/fail! u/exit-error (str "Jira cannot search for punctuation only: " s)))
    (str "text ~ " (jql-str words))))

(defn- plan-create [cfg c {:keys [project type parent priority assignee links title text components]
                           :as req}]
  (let [types (issue-types cfg c project)
        names (mapv :name types)
        chosen (some #(when (= (str/lower-case (str type))
                               (str/lower-case (str (:name %)))) %) types)]
    (when-not chosen
      (u/fail! u/exit-error
               (str (if type (str "unknown Jira issue type: " type)
                        "Jira issue type is required: pass --type or set :tickets :create :type in the config")
                    "; valid types: " (if (seq names) (str/join ", " names) "none"))))
    (let [user (when (and assignee (not= "none" (str/lower-case assignee)))
                 (choose-user cfg c {:project project} assignee))
          known (when (seq components) (project-components cfg c project))
          component-names (plan-components project known components)]
      (when (and user (str/blank? (str (jira-user-id cfg user))))
        (u/fail! u/exit-error (str "Jira user has no assignable id: " assignee)))
      (cond-> (assoc req :type (:name chosen) :jira-type-id (:id chosen)
                     :jira-description (jira-text cfg text)
                     :duplicates (duplicates cfg c project title))
        parent (merge (plan-parent cfg c parent (boolean (:subtask chosen))))
        priority (assoc :priority (plan-priority cfg c priority))
        (seq components) (assoc :components component-names)
        assignee (assoc :assignee-display (jira-user-display cfg user)
                        :jira-assignee-id (jira-user-id cfg user))
        (nil? assignee) (assoc :assignee-default
                               (default-assignee cfg c project
                                                 (filter #(some #{(:name %)} component-names) known)))
        (seq links) (assoc :links (plan-links cfg c links))))))

(defn- show-list [xs] (not-empty (str/join ", " xs)))

(defn- apply-changes
  "names after adding and removing changes, in their order, new names last."
  [names {added :add removed :remove}]
  (let [gone (set (map str/lower-case removed))
        kept (vec (remove #(gone (str/lower-case %)) names))
        have (set (map str/lower-case kept))]
    (into kept (comp (remove #(have (str/lower-case %))) (distinct)) added)))

(defn- plan-set
  "Plan a change of one field of ref: the old and the new value, and what to send."
  [cfg c {:keys [ref field value changes] :as req}]
  (let [epic (when (and (= :parent field) (not (cloud? cfg))) (epic-link-field cfg c))
        issue (raw-issue! cfg c ref (cond-> ["summary" "issuetype" "project" "parent" "priority"
                                             "labels" "fixVersions" "components"]
                                      epic (conj epic)))
        f (:fields issue)
        base (assoc req :title (:summary f))
        noop (fn [plan] (cond-> plan (= (:before plan) (:after plan)) (assoc :noop? true)))]
    (case field
      :parent (let [{:keys [parent parent-title jira-parent-field]}
                    (plan-parent cfg c value (boolean (get-in f [:issuetype :subtask])))
                    cur (or (read-parent f "parent") (when epic (read-parent f epic)))
                    cur-title (when cur (get-in (raw-issue! cfg c cur ["summary"]) [:fields :summary]))]
                (noop (assoc base :before (when cur (str cur " " cur-title))
                             :after (str parent " " parent-title)
                             :value parent :jira-parent-field jira-parent-field
                             :jira-fields (parent-value jira-parent-field parent))))
      :priority (let [p (plan-priority cfg c value)]
                  (noop (assoc base :before (get-in f [:priority :name]) :after p :value p
                               :jira-fields {:priority {:name p}})))
      :labels (let [cur (vec (:labels f))
                    after (apply-changes cur changes)]
                (noop (assoc base :before (show-list cur) :after (show-list after) :value (show-list after)
                             :jira-after after
                             :jira-update {:labels (vec (concat (map (fn [l] {:add l}) (remove (set cur) after))
                                                                (map (fn [l] {:remove l}) (remove (set after) cur))))})))
      :fix-versions (let [project (get-in f [:project :key])
                          known (project-versions cfg c project)
                          canon #(known-name ["version" "versions"] project known %)
                          cur (mapv :name (:fixVersions f))
                          after (apply-changes cur {:add (mapv canon (:add changes)) :remove (:remove changes)})]
                      (noop (assoc base :before (show-list cur) :after (show-list after) :value (show-list after)
                                   :jira-after after
                                   :jira-update {:fixVersions (vec (concat (map (fn [v] {:add {:name v}}) (remove (set cur) after))
                                                                           (map (fn [v] {:remove {:name v}}) (remove (set after) cur))))})))
      :components (let [project (get-in f [:project :key])
                        cur (mapv :name (:components f))
                        ;; Only the added names need checking: a removed one may be gone already.
                        added (plan-components project (project-components cfg c project) (:add changes))
                        after (apply-changes cur {:add added :remove (:remove changes)})]
                    (noop (assoc base :before (show-list cur) :after (show-list after) :value (show-list after)
                                 :jira-after after
                                 :jira-update {:components (vec (concat (map (fn [n] {:add {:name n}}) (remove (set cur) after))
                                                                        (map (fn [n] {:remove {:name n}}) (remove (set after) cur))))}))))))

(defn- plan-link
  "Plan new links of ref; a link that is already there is a no-op."
  [cfg c {:keys [ref links] :as req}]
  (let [issue (raw-issue! cfg c ref ["summary" "issuelinks"])
        planned (plan-links cfg c links)
        new (remove #(has-link? (get-in issue [:fields :issuelinks]) (:jira-type %) %) planned)]
    (cond-> (assoc req :ref (:key issue) :title (get-in issue [:fields :summary]) :links (vec new))
      (empty? new) (assoc :noop? true :links planned
                          :after (str/join ", " (map #(str (:kind %) " " (:ref %)) planned))))))

(defn- plan-write [cfg c {:keys [op ref target text] :as req}]
  (case op
    :note (let [ticket (get-one cfg c ref)]
            (when (:missing ticket)
              (u/fail! u/exit-error (str "Jira ticket not found: " ref)))
            (assoc req :title (:title ticket) :jira-comment (jira-text cfg text)))
    :create (plan-create cfg c req)
    :edit (plan-edit cfg c req)
    :status (plan-status cfg c ref target)
    :assign (plan-assign cfg c ref target)
    :set (plan-set cfg c req)
    :link (plan-link cfg c req)
    (u/fail! u/exit-error (str "Jira does not support " (name op)))))

(defn- post-links! [cfg c k links]
  (core/post-links! k links
                    #(http/json! c {:method :post :path (str (api cfg) "/issueLink")
                                    :body (link-body k %)})))

(defn- attach-files! [cfg c ref files]
  (let [saved (http/multipart! c {:path (str (api cfg) "/issue/" (http/enc ref) "/attachments")
                                  :headers {"X-Atlassian-Token" "no-check"}} files)]
    (when-not (= (frequencies (map (juxt :name :size) files))
                 (frequencies (map (juxt :filename :size) saved)))
      (u/fail! u/exit-manual "Jira did not return all requested attachments"))))

(defn- apply-write [cfg c {:keys [op ref project title labels components jira-type-id jira-comment
                                  jira-transition-id jira-resolution jira-assignee-id
                                  after-title jira-description parent jira-parent-field priority
                                  links jira-fields jira-update] :as plan}]
  (case op
    :set (do
           (http/json! c {:method :put
                          :path (str (api cfg) "/issue/" (http/enc ref))
                          :body (cond-> {}
                                  jira-fields (assoc :fields jira-fields)
                                  jira-update (assoc :update jira-update))})
           {:ref ref})
    :link (post-links! cfg c ref links)
    :edit (do
            (http/json! c {:method :put
                           :path (str (api cfg) "/issue/" (http/enc ref))
                           :body {:fields (cond-> {}
                                            (contains? plan :after-title) (assoc :summary after-title)
                                            (contains? plan :jira-description)
                                            (assoc :description jira-description))}})
            {:ref ref})
    :note (let [comment (http/json! c {:method :post
                                       :path (str (api cfg) "/issue/" (http/enc ref) "/comment")
                                       :body {:body jira-comment}})]
            {:ref ref :comment-id (:id comment)})
    :create (let [issue (http/json! c {:method :post :path (str (api cfg) "/issue")
                                       :body {:fields (cond-> {:project {:key project}
                                                               :issuetype {:id jira-type-id}
                                                               :summary title
                                                               :description jira-description}
                                                        (seq labels) (assoc :labels labels)
                                                        (seq components)
                                                        (assoc :components (mapv #(hash-map :name %) components))
                                                        parent (merge (parent-value jira-parent-field parent))
                                                        priority (assoc :priority {:name priority})
                                                        (contains? plan :jira-assignee-id)
                                                        (assoc :assignee
                                                               (when jira-assignee-id
                                                                 (if (cloud? cfg)
                                                                   {:accountId jira-assignee-id}
                                                                   {:name jira-assignee-id}))))}})
                  k (:key issue)]
              (post-links! cfg c k links))
    :status (do
              (http/json! c {:method :post
                             :path (str (api cfg) "/issue/" (http/enc ref) "/transitions")
                             :body (cond-> {:transition {:id jira-transition-id}}
                                     jira-resolution (assoc :fields {:resolution {:name jira-resolution}}))})
              {:ref ref})
    :assign (do
              (http/json! c {:method :put
                             :path (str (api cfg) "/issue/" (http/enc ref) "/assignee")
                             :body (if (cloud? cfg)
                                     {:accountId jira-assignee-id}
                                     {:name jira-assignee-id})})
              {:ref ref})))

(defn- links-there?
  "true when issue ref shows every link of links, in its direction."
  [cfg c ref links]
  (let [issuelinks (get-in (raw-issue! cfg c ref ["issuelinks"]) [:fields :issuelinks])]
    (every? #(has-link? issuelinks (:jira-type %) %) links)))

(defn- created-ok?
  "true when the new issue ref shows the parent, priority, assignee and components of plan."
  [cfg c ref {:keys [parent jira-parent-field priority jira-assignee-id components] :as plan}]
  (let [f (:fields (raw-issue! cfg c ref (cond-> ["summary" "priority" "assignee" "components"]
                                           parent (conj jira-parent-field))))]
    (and (or (nil? parent) (= parent (read-parent f jira-parent-field)))
         (or (empty? components) (= (set components) (set (map :name (:components f)))))
         (or (nil? priority) (= priority (get-in f [:priority :name])))
         (or (not (contains? plan :jira-assignee-id))
             (= jira-assignee-id (jira-user-id cfg (:assignee f)))))))

(defn- set-ok?
  "true when ref shows the new value of the field that plan changes."
  [cfg c ref {:keys [field value jira-parent-field jira-after]}]
  (let [f (:fields (raw-issue! cfg c ref [(case field
                                            :parent jira-parent-field
                                            :priority "priority"
                                            :labels "labels"
                                            :fix-versions "fixVersions"
                                            :components "components")]))]
    (case field
      :parent (= value (read-parent f jira-parent-field))
      :priority (= value (get-in f [:priority :name]))
      :labels (= (set jira-after) (set (:labels f)))
      :fix-versions (= (set jira-after) (set (map :name (:fixVersions f))))
      :components (= (set jira-after) (set (map :name (:components f)))))))

(defn- verify-write [cfg c {:keys [op text after jira-assignee-id after-title jira-description
                                   links field value] :as plan}
                     {:keys [ref comment-id link-error]}]
  (when link-error
    (u/fail! u/exit-manual (str ref (if (= :create op) " was created, but " ": ")
                                "a link failed: " link-error)))
  (when (and ref (or (not= op :note) comment-id))
    (let [url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" ref)]
      (case op
        :create (let [issue (get-one cfg c ref)]
                  (when (and (not (:missing issue)) (= ref (:id issue))
                             (created-ok? cfg c ref plan)
                             (or (empty? links) (links-there? cfg c ref links)))
                    {:ref ref :url url}))
        :set (when (set-ok? cfg c ref plan)
               {:ref ref :url url :field field :value value})
        :link (when (links-there? cfg c ref links)
                {:ref ref :url url :links (mapv #(select-keys % [:kind :ref :title]) links)})
        :note (let [comment (http/json! c {:path (str (api cfg) "/issue/" (http/enc ref)
                                                      "/comment/" (http/enc comment-id))})
                    body (:body comment)]
                (when (and (= (str comment-id) (str (:id comment)))
                           ;; Jira Cloud can normalize the ADF without changing the saved text.
                           (cond
                             (not (cloud? cfg)) (= text body)
                             (markdown? cfg) (same-text? cfg (jira-text cfg text) body)
                             :else (= (str/replace text "\r\n" "\n") (adf->text body))))
                  {:ref ref :comment-id comment-id
                   :url (str url "?focusedCommentId=" (http/enc comment-id)
                             "#comment-" (http/enc comment-id))}))
        :edit (let [f (:fields (http/json! c {:path (str (api cfg) "/issue/" (http/enc ref))
                                              :query {:fields "summary,description"}}))]
                (when (and (or (not (contains? plan :after-title)) (= after-title (:summary f)))
                           (or (not (contains? plan :jira-description))
                               (same-text? cfg jira-description (:description f))))
                  {:ref ref :url url}))
        :status (let [issue (get-issue! cfg c ref)
                      live (get-in issue [:fields :status :name])]
                  (when (and live (= (str/lower-case (str after)) (str/lower-case (str live))))
                    {:ref ref :url url :status live}))
        :assign (let [issue (get-issue! cfg c ref)
                      cur-user (get-in issue [:fields :assignee])
                      cur-id (jira-user-id cfg cur-user)]
                  (when (= cur-id jira-assignee-id)
                    {:ref ref :url url :assignee (jira-user-display cfg cur-user)}))))))

(defn adapter
  "The Jira adapter for cfg: read functions and create, comment, edit, status, assign, set (parent,
  priority, labels, fix versions, components) and link writes."
  [cfg]
  (let [c (delay (client cfg))]
    {:kind :jira
     :ops #{:create :note :edit :status :assign :set :link}
     :create-opts #{:parent :links :priority :assignee :components}
     :show (fn [ref] (show-issue cfg @c ref))
     :statuses (fn [] (issue-statuses cfg @c))
     :find (fn [text project open? limit]
             (search* cfg @c (str (text-clause text)
                                  (when project (str " AND project = " (jql-str project)))
                                  (when open? " AND statusCategory != Done")
                                  " ORDER BY updated DESC")
                      limit))
     :search (fn [jql _opts] (search* cfg @c jql))
     :mine (fn [_opts] (search* cfg @c "assignee = currentUser() AND statusCategory != Done ORDER BY updated DESC"))
     :get-tickets (fn [ids] (get-tickets* cfg @c (map str/upper-case ids)))
     :url (fn [id] (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" id))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (str/upper-case (str/trim ref)))
     :plan-write (fn [req] (plan-write cfg @c req))
     :attach-files (fn [ref files] (attach-files! cfg @c ref files))
     :apply-write (fn [plan] (apply-write cfg @c plan))
     :verify-write (fn [plan receipt] (verify-write cfg @c plan receipt))
     :whoami (fn [] (let [m (http/json! @c {:path (str (api cfg) "/myself")})]
                      (or (:accountId m) (:name m) (:key m))))}))
