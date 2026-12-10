(ns taskdock.tickets.jira
  "Jira adapter: ticket reads and writes (create, note, edit, status transitions, and assign).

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
(def fields ["summary" "status" "assignee" "fixVersions" "updated" "comment" "issuetype"])

(def ^:private category
  {"new" :todo "indeterminate" :in-progress "done" :done})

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
     :updated (:updated f)
     :url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" (:key issue))
     :last-note (when last-c
                  {:author (or (get-in last-c [:author :displayName]) (get-in last-c [:author :name]))
                   :at (or (:updated last-c) (:created last-c))})}))

(defn- search-cloud
  "All issues of jql on Cloud, following nextPageToken. Stops when a token repeats: some Cloud
  sites have been seen to hand back the same token forever."
  [c jql]
  (loop [token nil seen #{} acc []]
    (let [b (http/json! c {:method :post :path "/rest/api/3/search/jql"
                           :body (cond-> {:jql jql :fields fields :maxResults 100}
                                   token (assoc :nextPageToken token))})
          acc (into acc (:issues b))
          nt (:nextPageToken b)]
      (if (or (nil? nt) (:isLast b) (seen nt) (empty? (:issues b)))
        acc
        (recur nt (conj seen nt) acc)))))

(defn- search-dc
  "All issues of jql on Data Center, page by page with startAt."
  [c jql]
  (loop [start 0 acc []]
    (let [b (http/json! c {:method :post :path "/rest/api/2/search"
                           :body {:jql jql :fields fields :maxResults 100 :startAt start}})
          issues (:issues b)
          acc (into acc issues)]
      (if (or (empty? issues) (>= (count acc) (or (:total b) 0)))
        acc
        (recur (count acc) acc)))))

(defn- search* [cfg c jql]
  (mapv #(->ticket cfg %) ((if (cloud? cfg) search-cloud search-dc) c jql)))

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

(defn- assignable-users
  "Search assignable Jira users for ref using query= on Cloud or username= on Data Center.
  With by-account-id? (Cloud only) search with accountId= instead, an exact match."
  ([cfg c ref q] (assignable-users cfg c ref q false))
  ([cfg c ref q by-account-id?]
   (let [params (cond
                  by-account-id? {:issueKey ref :accountId q}
                  (cloud? cfg) {:issueKey ref :query q}
                  :else {:issueKey ref :username q})]
     (vec (http/json! c {:path (str (api cfg) "/user/assignable/search") :query params})))))

(defn- match-ci-eq [s field u]
  (when-let [v (not-empty (str (get u field)))]
    (= s (str/lower-case v))))

(defn- match-ci-sub [s field u]
  (when-let [v (not-empty (str (get u field)))]
    (str/includes? (str/lower-case v) s)))

(defn- resolve-assign-user
  "Resolve USER (alias value or free-text name/email) to a single assignable Jira user."
  [cfg c ref needle alias?]
  (let [s (str/lower-case needle)
        exact? #(or (match-ci-eq s :accountId %)
                    (match-ci-eq s :name %)
                    (match-ci-eq s :emailAddress %))
        found (assignable-users cfg c ref needle)
        ;; On Cloud, query= matches only displayName and email, so an alias that holds an
        ;; accountId finds nobody there. Then search again with accountId= (exact). Skip it for
        ;; values with @ or spaces: those are emails or names, never accountIds.
        users (if (and alias? (cloud? cfg)
                       (not-any? exact? found)
                       (not (re-find #"[@\s]" needle)))
                (into found (remove (set found)) (assignable-users cfg c ref needle true))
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
        {:op :assign :ref ref :title title :before cur-display :after nil :jira-assignee-id nil})
      (let [chosen (if (= "me" lower)
                     (http/json! c {:path (str (api cfg) "/myself")})
                     (if-let [alias-val (ci-get (:users cfg) trimmed)]
                       (resolve-assign-user cfg c ref (str/trim (str alias-val)) true)
                       (resolve-assign-user cfg c ref trimmed false)))
            next-id (jira-user-id cfg chosen)
            next-display (jira-user-display cfg chosen)]
        (when (str/blank? (str next-id))
          (u/fail! u/exit-error (str "Jira user has no assignable id for " ref)))
        (if (= cur-id next-id)
          {:op :assign :ref ref :title title :before cur-display :after cur-display :noop? true}
          {:op :assign :ref ref :title title :before cur-display :after next-display
           :jira-assignee-id next-id})))))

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
      text? (assoc :after-text (shown-text cfg doc) :jira-description doc)
      (not (or title? text?)) (assoc :noop? true))))

(defn- plan-write [cfg c {:keys [op ref project type target] :as req}]
  (case op
    :note (let [ticket (get-one cfg c ref)]
            (when (:missing ticket)
              (u/fail! u/exit-error (str "Jira ticket not found: " ref)))
            (assoc req :title (:title ticket)))
    :create (let [types (issue-types cfg c project)
                  names (mapv :name types)
                  chosen (some #(when (= (str/lower-case (str type))
                                         (str/lower-case (str (:name %)))) %) types)]
              (when-not chosen
                (u/fail! u/exit-error
                         (str (if type (str "unknown Jira issue type: " type)
                                   "Jira issue type is required: pass --type or set :tickets :create :type in the config")
                              "; valid types: " (if (seq names) (str/join ", " names) "none"))))
              (assoc req :type (:name chosen) :jira-type-id (:id chosen)))
    :edit (plan-edit cfg c req)
    :status (plan-status cfg c ref target)
    :assign (plan-assign cfg c ref target)
    (u/fail! u/exit-error (str "Jira does not support " (name op)))))

(defn- apply-write [cfg c {:keys [op ref text project title labels jira-type-id
                                  jira-transition-id jira-resolution jira-assignee-id
                                  after-title jira-description] :as plan}]
  (case op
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
                                       :body {:body (jira-text cfg text)}})]
            {:ref ref :comment-id (:id comment)})
    :create (let [issue (http/json! c {:method :post :path (str (api cfg) "/issue")
                                       :body {:fields (cond-> {:project {:key project}
                                                               :issuetype {:id jira-type-id}
                                                               :summary title
                                                               :description (jira-text cfg text)}
                                                        (seq labels) (assoc :labels labels))}})]
              {:ref (:key issue)})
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

(defn- verify-write [cfg c {:keys [op text after jira-assignee-id after-title jira-description] :as plan}
                     {:keys [ref comment-id]}]
  (when (and ref (or (not= op :note) comment-id))
    (let [url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" ref)]
      (case op
        :create (let [issue (get-one cfg c ref)]
                  (when (and (not (:missing issue)) (= ref (:id issue)))
                    {:ref ref :url url}))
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
  "The Jira adapter for cfg: read functions and create, comment, edit, status, and assign writes."
  [cfg]
  (let [c (delay (client cfg))]
    {:kind :jira
     :ops #{:create :note :edit :status :assign}
     :search (fn [jql _opts] (search* cfg @c jql))
     :mine (fn [_opts] (search* cfg @c "assignee = currentUser() AND statusCategory != Done ORDER BY updated DESC"))
     :get-tickets (fn [ids] (get-tickets* cfg @c (map str/upper-case ids)))
     :url (fn [id] (str (str/replace (str (:base-url cfg)) #"/+$" "") "/browse/" id))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (str/upper-case (str/trim ref)))
     :plan-write (fn [req] (plan-write cfg @c req))
     :apply-write (fn [plan] (apply-write cfg @c plan))
     :verify-write (fn [plan receipt] (verify-write cfg @c plan receipt))
     :whoami (fn [] (let [m (http/json! @c {:path (str (api cfg) "/myself")})]
                      (or (:accountId m) (:name m) (:key m))))}))
