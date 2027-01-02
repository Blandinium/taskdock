(ns taskdock.tickets.gitlab
  "GitLab issues adapter for reading issues and planning, applying and verifying ticket writes
  (create, note, edit, status, assign). Auth: the `PRIVATE-TOKEN` header.

  `:base-url` is the GitLab web root (`https://gitlab.example.com`); the API is under `/api/v4`.
  `:query` is a map of `/issues` parameters. With `\"project_id\"` it reads that project's
  issues, with `\"group_id\"` a group's, else the instance-wide `/issues` (which defaults to
  the issues you created). Pages follow `X-Next-Page`.

  Refs are `group/project#12`, or `#12` in the project `:project` names. GitLab has no
  in-progress state: open issues are :todo, closed ones :done."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]
            [taskdock.util :as u])
  (:import [java.net URI URISyntaxException]))

(defn web-base
  "The configured GitLab web root without a trailing slash."
  [cfg]
  (str/replace (str (:base-url cfg)) #"/+$" ""))

(defn client
  "The HTTP client for cfg (`:tickets` or `:git-host` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)
        base (web-base cfg)]
    (assoc (http/client {:name "gitlab" :base (str base "/api/v4")
                         :headers (cond-> {} token (assoc "PRIVATE-TOKEN" token))
                         :secrets [token]})
           :web-base (URI. base))))

(defn web-url
  "GitLab behind a TLS proxy can report HTTP links. Use the configured HTTPS host
  and port for its own links, preserving the original path, query and fragment."
  [{:keys [web-base]} url]
  (if (and (string? url) (= "https" (some-> web-base .getScheme str/lower-case)))
    (let [link (try (URI. url) (catch URISyntaxException _ nil))]
      (if (and (some-> link .getHost)
               (#{"http" "https"} (some-> link .getScheme str/lower-case))
               (.equalsIgnoreCase (.getHost link) (.getHost web-base)))
        (str "https://" (.getHost web-base)
             (when (pos? (.getPort web-base)) (str ":" (.getPort web-base)))
             (.getRawPath link)
             (when-let [q (.getRawQuery link)] (str "?" q))
             (when-let [f (.getRawFragment link)] (str "#" f)))
        url))
    url))

(defn paged
  "Every element of a GitLab list endpoint, following X-Next-Page. Accepts extra request options.
  With :max-pages, stop there; the metadata then says :truncated? when there was more.
  Use :require-list? when an empty list authorizes a write. Null or a missing page must fail."
  [c path params & [{:keys [max-pages require-list?] :as opts}]]
  (loop [page 1 acc []]
    (let [r (http/request! c (assoc (dissoc opts :max-pages :require-list?)
                                    :path path :query (merge params {"per_page" 100 "page" page})))
          _ (when (and require-list? (not (sequential? (:body r))))
              (u/fail! u/exit-error "GitLab did not return a list"))
          acc (into acc (:body r))
          header #(some-> (get-in r [:headers %]) str/trim not-empty)
          next-page (header "x-next-page")
          nxt (some-> next-page parse-long)
          total (some-> (header "x-total-pages") parse-long)]
      ;; A skipped page or a broken continuation can hide a reply or a
      ;; pending draft. Never follow a cycle, even for display-only reads.
      (when (or (and nxt (<= nxt page))
                (and require-list?
                     (or (and next-page (not= nxt (inc page)))
                         (and (header "x-page") (not= page (parse-long (header "x-page"))))
                         (and total (< page total) (nil? nxt))
                         (and (or next-page (> page 1)) (empty? (:body r))))))
        (u/fail! u/exit-error "incomplete GitLab page"))
      (cond
        (nil? nxt) acc
        (= page max-pages) (with-meta acc {:truncated? true})
        :else (recur nxt acc)))))

(defn parse-ref
  "`group/sub/project#12` (or `#12` with default-project) -> {:project :num}, else nil."
  [default-project ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ p n] (re-matches #"([\w.-]+(?:/[\w.-]+)+)#(\d+)" ref)] {:project p :num (parse-long n)})
        (when-let [[_ n] (re-matches #"#(\d+)" ref)]
          (when default-project {:project default-project :num (parse-long n)})))))

(defn ->ticket
  "One GitLab issue as a ticket map (see taskdock.tickets.core)."
  [issue & [c]]
  (let [ref (get-in issue [:references :full])]
    {:id (or ref (str "#" (:iid issue)))
     :title (:title issue)
     :status (:state issue)
     :status-category (if (= "closed" (:state issue)) :done :todo)
     :assignee (or (some-> issue :assignees first :username) (get-in issue [:assignee :username]))
     :version (get-in issue [:milestone :title])
     :project (or (:project (parse-ref nil ref)) (some-> (:project_id issue) str))
     :updated (:updated_at issue)
     :url (web-url c (:web_url issue))}))

(defn- issues-path [project]
  (str "/projects/" (http/enc project) "/issues"))

(defn- issue-path [{:keys [project num]}]
  (str (issues-path project) "/" num))

(defn- last-note
  "The newest note on an issue that a person wrote (system notes such as `changed the
  description` are skipped)."
  [c path]
  (let [ns (http/json! c {:path (str path "/notes")
                          :query {"sort" "desc" "order_by" "created_at" "per_page" 20}})]
    (when-let [n (first (remove :system ns))]
      {:author (get-in n [:author :username]) :at (:created_at n)})))

(defn- get-issue [c {:keys [project num] :as parsed}]
  (try
    (let [path (issue-path parsed)
          is (http/json! c {:path path})]
      (assoc (->ticket is c) :last-note (last-note c path)))
    (catch Exception e
      (if (http/not-found? e) {:id (str project "#" num) :missing true} (throw e)))))

(defn- related-ref [c {:keys [references iid web_url]}]
  ;; The links endpoint can omit references, even for an issue in a different project.
  (or (:full references)
      (let [url (web-url c web_url)
            prefix (str (:web-base c) "/")]
        (or (when (str/starts-with? (str url) prefix)
              (when-let [[_ project] (re-matches #"(.+?)/(?:-/)?issues/\d+" (subs url (count prefix)))]
                (str project "#" iid)))
            url))))

(defn- show-issue [cfg c ref]
  (let [{:keys [num] :as parsed} (parse-ref (:project cfg) ref)
        _ (when-not num (u/fail! u/exit-error (str "invalid GitLab issue ref: " ref)))
        path (issue-path parsed)
        issue (http/json! c {:path path})
        ticket (->ticket issue c)]
    (assoc ticket
           :description (:description issue)
           :assignees (if (seq (:assignees issue))
                        (mapv :username (:assignees issue))
                        (vec (keep identity [(:assignee ticket)])))
           :versions (vec (keep identity [(:version ticket)]))
           :labels (vec (:labels issue))
           :custom-fields [] :attachments []
           :related (mapv (fn [related]
                            {:ref (related-ref c related) :type (:link_type related)})
                          (paged c (str path "/links") {}))
           :notes (mapv (fn [{:keys [id body author created_at system]}]
                          {:id id :text body :at created_at :author (:username author)
                           :system (boolean system)})
                        (paged c (str path "/notes") {"order_by" "created_at" "sort" "asc"})))))

(defn search*
  "Issues for a query map (see the ns docstring). opts: see paged, whose metadata is kept."
  [c q & [opts]]
  (let [q (into {} (map (fn [[k v]] [(name k) v]) q))
        [path params] (cond
                        (q "project_id") [(issues-path (q "project_id")) (dissoc q "project_id")]
                        (q "group_id") [(str "/groups/" (http/enc (q "group_id")) "/issues") (dissoc q "group_id")]
                        :else ["/issues" q])
        issues (paged c path params opts)]
    (with-meta (mapv #(->ticket % c) issues) (meta issues))))

(defn- ci [value]
  (str/lower-case (str/trim (str value))))

(defn- resolve-alias [aliases target]
  (or (some (fn [[k v]] (when (= (ci k) (ci target)) v)) aliases) target))

(defn- status-labels [cfg labels]
  (let [configured (set (map ci (:status-labels cfg)))]
    (filterv #(configured (ci %)) labels)))

(defn- active-status [{:keys [state labels]} cfg]
  (if (= "closed" state) "closed" (or (first (status-labels cfg labels)) "open")))

(defn- status-plan [cfg issue target]
  (let [targets (into ["open" "closed"] (:status-labels cfg))
        after (some #(when (= (ci %) (ci (resolve-alias (:statuses cfg) target))) %) targets)]
    (when-not after
      (u/fail! u/exit-error (str "unknown GitLab status: " target
                                 ". Available statuses: " (str/join ", " targets))))
    (let [label? (not (#{"open" "closed"} after))
          state (if (= "closed" after) "closed" "opened")
          current-labels (status-labels cfg (:labels issue))
          remove-labels (if label? (remove #(= after %) current-labels) current-labels)
          add-label? (and label? (not (some #{after} current-labels)))
          ;; Send a label delta so a concurrent change to an unrelated label survives.
          body (cond-> {}
                 (not= state (:state issue)) (assoc :state_event (if (= "closed" state) "close" "reopen"))
                 add-label? (assoc :add_labels after)
                 (seq remove-labels) (assoc :remove_labels (str/join "," remove-labels)))]
      {:before (active-status issue cfg) :after after :noop? (empty? body)
       :label-changes {:add (if add-label? [after] []) :remove (vec (sort remove-labels))}
       :body body :gitlab-state state :gitlab-status-labels (if label? #{after} #{})})))

(defn- assignees [issue]
  (or (:assignees issue) (when-let [user (:assignee issue)] [user])))

(defn users-by-username
  "Look up a GitLab username without searching display names or emails."
  [c username]
  (http/json! c {:path "/users" :query {:username username}}))

(defn- find-user! [c username]
  (let [target (str/trim (str username))
        _ (when (str/blank? target)
            (u/fail! u/exit-error "assignee is required"))
        exact (users-by-username c target)
        matches (if (seq exact)
                  exact
                  ;; GitLab's search also matches display names and emails. Only usernames qualify.
                  (filter #(str/includes? (ci (:username %)) (ci target))
                          (paged c "/users" {"search" target})))]
    (when-not (= 1 (count matches))
      (u/fail! u/exit-error (str "expected one GitLab user for " target ". Matches: "
                                 (or (not-empty (str/join ", " (take 10 (map :username matches))))
                                     "none"))))
    (first matches)))

(defn- assignee-plan [cfg c issue target]
  (let [user (case (ci target)
               "none" nil
               "me" (http/json! c {:path "/user"})
               (find-user! c (resolve-alias (:users cfg) target)))
        ids (if user [(:id user)] [])
        current (assignees issue)]
    {:before (not-empty (str/join ", " (map :username current))) :before-id (mapv :id current)
     :after (:username user) :assignee-id (:id user)
     :noop? (= ids (mapv :id current)) :body {:assignee_ids ids}}))

(defn- lf
  "s with LF line breaks. A description saved from a browser form can hold CRLF."
  [s]
  (str/replace (str s) #"\r\n?" "\n"))

(defn validate-text
  "Refuse GitLab note or description text containing a quick-action line."
  [text]
  ;; Quick actions can change issues or MRs outside the gates for those operations.
  ;; Refuse any /word line because the set of commands grows with GitLab releases.
  (when (re-find #"(?m)^\h*/[A-Za-z_]+(?=\h|$)" text)
    (u/fail! u/exit-error (str "GitLab would run a line starting with /command as a quick action; "
                               "reword it"))))

(defn- edit-plan
  "Plan a new title (new-title) and/or a new description (text), sent as it is. A field that is
  not given, or already has that value, is not sent; with neither to send the plan is a no-op.
  Line endings do not count as a change (see lf)."
  [{:keys [new-title text]} issue]
  (let [title? (and new-title (not= new-title (:title issue)))
        text? (and text (not= (lf text) (lf (:description issue))))
        body (cond-> {}
               title? (assoc :title new-title)
               text? (assoc :description text))]
    (cond-> {:before-title (:title issue) :before-text (lf (:description issue))
             :body body :noop? (empty? body)}
      title? (assoc :after-title new-title)
      text? (assoc :after-text text))))

(defn- plan-write [cfg c {:keys [op ref project type target text] :as req}]
  (when (some? text)
    (validate-text text))
  (if (= :create op)
    (do
      (when type (u/fail! u/exit-error "--type is unavailable for GitLab"))
      (let [project (or project (get-in cfg [:create :project]) (:project cfg))]
        (when (str/blank? project)
          (u/fail! u/exit-error "give --project or configure a default GitLab project"))
        (assoc req :project project)))
    (let [parsed (or (parse-ref (:project cfg) ref)
                     (u/fail! u/exit-error (str "invalid GitLab issue ref: " ref)))
          issue (http/json! c {:path (issue-path parsed)})
          plan (assoc req :title (:title issue))]
      (case op
        :note plan
        :edit (merge plan (edit-plan req issue))
        :status (merge plan (status-plan cfg issue target))
        :assign (merge plan (assignee-plan cfg c issue target))))))

(defn- upload-file [cfg c {:keys [project ref]} file]
  (let [target (or project (:project (parse-ref (:project cfg) ref)))
        path (str "/projects/" (http/enc target) "/uploads")
        markdown (:markdown (http/multipart! c {:path path} [file]))]
    (when (str/blank? markdown)
      (u/fail! u/exit-manual "GitLab returned no upload link"))
    (validate-text markdown)
    markdown))

(defn- post-write [cfg c {:keys [op ref project title text labels body]}]
  (if (= :create op)
    (let [issue (http/json! c {:method :post :path (issues-path project)
                               :body (cond-> {:title title :description text}
                                       (seq labels) (assoc :labels (str/join "," labels)))})]
      {:ref (or (get-in issue [:references :full])
                (when-let [iid (:iid issue)] (str project "#" iid)))})
    (let [path (issue-path (parse-ref (:project cfg) ref))]
      (if (= :note op)
        (let [note (http/json! c {:method :post :path (str path "/notes") :body {:body text}})]
          {:ref ref :comment-id (:id note)})
        (do (http/json! c {:method :put :path path :body body})
            {:ref ref})))))

(defn- apply-write [cfg c {:keys [text uploads] :as plan}]
  (if (seq uploads)
    (let [posted (str text "\n\n" (str/join "\n\n" uploads))]
      (assoc (post-write cfg c (assoc plan :text posted)) :posted-text posted))
    (post-write cfg c plan)))

(defn- verify-write [cfg c {:keys [op text after body gitlab-state gitlab-status-labels]}
                     {:keys [ref comment-id posted-text]}]
  (when-let [{:keys [project num] :as parsed} (and ref (parse-ref (:project cfg) ref))]
    (let [path (issue-path parsed)]
      (if (= :note op)
        (when comment-id
          (let [note (http/json! c {:path (str path "/notes/" comment-id)})]
            (when (and (= comment-id (:id note)) (= (or posted-text text) (:body note)))
              {:ref ref :comment-id comment-id
               :url (str (web-base cfg) "/" project "/-/issues/" num "#note_" comment-id)})))
        (let [issue (http/json! c {:path path})
              result {:ref ref :url (web-url c (:web_url issue))}]
          (case op
            :create (when (and (= num (:iid issue))
                               (or (nil? posted-text) (= (lf posted-text) (lf (:description issue)))))
                      result)
            ;; Only the fields sent are checked; the description compares without line endings.
            :edit (when (and (or (not (contains? body :title)) (= (:title body) (:title issue)))
                             (or (not (contains? body :description))
                                 (= (lf (:description body)) (lf (:description issue)))))
                    result)
            :status (when (and (= gitlab-state (:state issue))
                               (= gitlab-status-labels (set (status-labels cfg (:labels issue)))))
                      (assoc result :status after))
            :assign (when (= (:assignee_ids body) (mapv :id (assignees issue)))
                      (assoc result :assignee (some-> issue assignees first :username)))))))))

(defn adapter
  "The GitLab issues adapter for cfg: a map of read and write functions (see taskdock.tickets.core)."
  [cfg]
  (let [c (delay (client cfg))
        dp (:project cfg)]
    {:kind :gitlab
     :ops #{:create :note :edit :status :assign}
     :show (fn [ref] (show-issue cfg @c ref))
     :plan-write (fn [req] (plan-write cfg @c req))
     :upload-file (fn [plan file] (upload-file cfg @c plan file))
     :apply-write (fn [plan] (apply-write cfg @c plan))
     :verify-write (fn [plan receipt] (verify-write cfg @c plan receipt))
     :search (fn [q _opts] (search* @c (core/query-map q)))
     :find (fn [text project open? limit]
             (search* @c (cond-> {"scope" "all" "search" text "in" "title,description"
                                  "state" (if open? "opened" "all")}
                           project (assoc "project_id" project))
                      ;; paged reads 100 issues a page.
                      {:max-pages (inc (quot (dec limit) 100))}))
     :mine (fn [_opts] (search* @c {"scope" "assigned_to_me" "state" "opened"}))
     :get-tickets (fn [ids]
                    (let [rs (mapv #(parse-ref dp %) ids)
                          got (http/pmap-pool #(when % (get-issue @c %)) rs)]
                      (doseq [g got] (when (http/failed? g) (throw (:ex g))))
                      (mapv (fn [id g] (or g {:id id :missing true :error "no :project for a bare #N ref"})) ids got)))
     :url (fn [id] (when-let [{:keys [project num]} (parse-ref dp id)]
                     (str (web-base cfg) "/" project "/-/issues/" num)))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (when-let [{:keys [project num]} (parse-ref dp ref)] (str project "#" num)))
     :whoami (fn [] (:username (http/json! @c {:path "/user"})))}))
