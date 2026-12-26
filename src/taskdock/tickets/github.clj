(ns taskdock.tickets.github
  "GitHub issues adapter for reading issues and planning, applying and verifying issue writes
  (create, note, edit, status, assign). A new issue can become a sub-issue of a parent issue.
  Auth: a bearer token (a fine-grained or classic personal access token);
  without one, public repos are read anonymously, with GitHub's low rate limit.

  `:query` is search qualifiers (`repo:owner/repo is:issue is:open label:taskdock`), sent to
  `GET /search/issues` with `advanced_search=true`. Refs are `owner/repo#123`, or `#123` in the
  repo `:repo` names. On GitHub issues and pull requests share numbers: a ref that turns out to
  be a pull request comes back with `:pull-request true`, and the views treat it as a merge
  request.

  GitHub has no in-progress state: open issues are :todo, closed ones :done."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]
            [taskdock.util :as u]))

(def default-base "https://api.github.com")

(defn html-base
  "The web root for links: github.com, or a GitHub Enterprise host whose API is `<host>/api/v3`."
  [cfg]
  (if-let [b (:base-url cfg)]
    (str/replace (str/replace b #"/+$" "") #"/api/v3$" "")
    "https://github.com"))

(defn client
  "The HTTP client for cfg (`:tickets` or `:git-host` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)]
    (http/client {:name "github" :base (or (:base-url cfg) default-base)
                  :headers (cond-> {"Accept" "application/vnd.github+json"
                                    "X-GitHub-Api-Version" "2022-11-28"}
                             token (assoc "Authorization" (str "Bearer " token)))
                  :secrets [token]})))

(defn parse-ref
  "`owner/repo#12` (or `#12` with default-repo) -> {:repo \"owner/repo\" :num 12}, else nil."
  [default-repo ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ r n] (re-matches #"([\w.-]+/[\w.-]+)#(\d+)" ref)] {:repo r :num (parse-long n)})
        (when-let [[_ n] (re-matches #"#(\d+)" ref)]
          (when default-repo {:repo default-repo :num (parse-long n)})))))

(defn- repo-of
  "owner/repo from an issue's repository_url (`.../repos/owner/repo`)."
  [issue]
  (second (re-find #"/repos/([^/]+/[^/]+)$" (str (:repository_url issue)))))

(defn ->ticket
  "One GitHub issue (or pull request, as the issues API returns them) as a ticket map."
  [issue]
  (let [repo (repo-of issue)]
    {:id (str repo "#" (:number issue))
     :title (:title issue)
     :status (:state issue)
     :status-category (if (= "closed" (:state issue)) :done :todo)
     :assignee (get-in issue [:assignee :login])
     :version (get-in issue [:milestone :title])
     :project repo
     :updated (:updated_at issue)
     :url (:html_url issue)
     :pull-request (boolean (:pull_request issue))}))

(defn search-issues
  "Every issue the search q finds, in its order. GitHub's search returns at most 1000 results,
  100 a page. With :limit, stop at the page that reaches it. Mark a result cut short by either
  as truncated. With :require-complete? reject a timeout on any page read."
  [c q & [{:keys [require-complete? limit]}]]
  (loop [page 1 acc []]
    (let [b (http/json! c {:path "/search/issues"
                           :query {"q" q "per_page" 100 "page" page "advanced_search" "true"}})
          total (or (:total_count b) 0)
          items (:items b)
          acc (into acc items)]
      (when (and require-complete? (:incomplete_results b))
        (u/fail! u/exit-error "GitHub returned incomplete search results. Retry or narrow the search."))
      (if (or (< (count items) 100) (>= (count acc) (min 1000 total (or limit 1000))))
        (cond-> acc (< (count acc) total) (with-meta {:truncated? true}))
        (recur (inc page) acc)))))

(defn- last-comment
  "The last comment of an issue with n comments: page n of size 1 (comments come oldest first)."
  [c repo num n]
  (when (pos? (or n 0))
    (when-let [cm (first (http/json! c {:path (str "/repos/" repo "/issues/" num "/comments")
                                        :query {"per_page" 1 "page" n}}))]
      {:author (get-in cm [:user :login]) :at (:created_at cm)})))

(defn get-issue
  "One issue or pull request by {:repo :num}, with its last comment; {:missing true} on 404."
  [c {:keys [repo num]}]
  (try
    (let [is (http/json! c {:path (str "/repos/" repo "/issues/" num)})]
      (assoc (->ticket is) :last-note (last-comment c repo num (:comments is))))
    (catch Exception e
      (if (http/not-found? e) {:id (str repo "#" num) :missing true} (throw e)))))

(defn- issue-path [{:keys [repo num]}]
  (str "/repos/" repo "/issues/" num))

(defn paged
  "Read every page of a REST collection on the configured API host. `rows` extracts the
  collection from a wrapped response; by default the body is the collection."
  [c path & [params rows]]
  (loop [page 1 acc []]
    (let [r (http/request! c {:path path :query (assoc params :per_page 100 :page page)})
          acc (into acc ((or rows identity) (:body r)))]
      ;; Use Link to detect more pages and keep requests on the configured API host.
      (if (str/includes? (get-in r [:headers "link"] "") "rel=\"next\"")
        (recur (inc page) acc)
        acc))))

(defn- login [c]
  (:login (http/json! c {:path "/user"})))

(defn- fold [s]
  (some-> s str/trim str/lower-case))

(defn- target-name [aliases target]
  (or (some (fn [[k v]] (when (= (fold (name k)) (fold target)) v)) aliases)
      target))

(def ^:private close-reasons {"closed" "completed" "not planned" "not_planned"})

(defn- label-names [issue]
  (mapv :name (:labels issue)))

(defn- issue-status [issue managed]
  (if (= "closed" (:state issue))
    (if (= "not_planned" (:state_reason issue)) "not planned" "closed")
    (or (some managed (map fold (label-names issue))) "open")))

(defn- status-plan [cfg issue target]
  (let [managed (into {} (map (juxt fold identity)) (:status-labels cfg))
        target (fold (target-name (:statuses cfg) target))
        reason (close-reasons target)
        label (managed target)
        _ (when-not (or reason label (= "open" target))
            (u/fail! u/exit-error
                     (str "Unknown GitHub status. Choose: "
                          (str/join ", " (into ["open" "closed" "not planned"] (:status-labels cfg))))))
        state (if reason "closed" "open")
        labels (label-names issue)
        next-labels (cond-> (filterv #(not (managed (fold %))) labels)
                      (and label (not reason)) (conj label))
        ;; The write sends the whole list, but only these differ from the live labels.
        changed (fn [from to] (vec (sort (remove (comp (set (map fold to)) fold) from))))
        state-change? (or (not= state (:state issue))
                          (and reason (not= reason (:state_reason issue))))
        body (cond-> {}
               state-change? (assoc :state state)
               (and state-change? reason) (assoc :state_reason reason)
               (not= (set (map fold labels)) (set (map fold next-labels))) (assoc :labels next-labels))]
    {:before (issue-status issue managed) :after (or label target) :noop? (empty? body)
     :label-changes {:add (changed next-labels labels) :remove (changed labels next-labels)}
     :body body :expected-state state :expected-reason reason
     :managed-labels (set (keys managed))
     :expected-labels (if (and label (not reason)) #{(fold label)} #{})}))

(defn- assignees [issue]
  (mapv :login (:assignees issue)))

(defn- assign-plan [cfg c repo issue target]
  (let [user (target-name (:users cfg) target)
        next-users (case (fold user)
                     "none" []
                     "me" (if-let [me (login c)] [me]
                                  (u/fail! u/exit-error "GitHub did not return the token's login"))
                     [user])
        current (assignees issue)
        noop? (= (mapv fold current) (mapv fold next-users))]
    (when (and (seq next-users) (not noop?))
      (try
        (http/request! c {:path (str "/repos/" repo "/assignees/" (http/enc (first next-users)))})
        (catch Exception e
          (if (http/not-found? e)
            (u/fail! u/exit-error (str "Not assignable in " repo ": " (first next-users)))
            (throw e)))))
    {:before (not-empty (str/join ", " current)) :after (first next-users) :noop? noop?
     :body {:assignees next-users}}))

(defn- lf
  "s with LF line breaks. Issue bodies edited in GitHub's web UI are stored with CRLF."
  [s]
  (str/replace (str s) #"\r\n?" "\n"))

(defn- edit-plan
  "Plan a new title (new-title) and/or a new body (text), sent as it is. A field that is not
  given, or already has that value, is not sent; with neither to send the plan is a no-op. Line
  endings do not count as a change (see lf)."
  [{:keys [new-title text]} issue]
  (let [title? (and new-title (not= new-title (:title issue)))
        text? (and text (not= (lf text) (lf (:body issue))))
        body (cond-> {}
               title? (assoc :title new-title)
               text? (assoc :body text))]
    (cond-> {:before-title (:title issue) :before-text (lf (:body issue))
             :body body :noop? (empty? body)}
      title? (assoc :after-title new-title)
      text? (assoc :after-text text))))

(defn- plan-parent
  "Check the parent of a new issue: an issue (not a pull request), in repo when the ref is #N.
  -> {:parent \"owner/repo#N\" :parent-title T :github-parent {:repo :num}}."
  [c repo ref]
  (let [{prepo :repo pnum :num :as parsed}
        (or (parse-ref repo ref) (u/fail! u/exit-error (str "Invalid GitHub issue ref: " ref)))
        issue (try (http/json! c {:path (issue-path parsed)})
                   (catch Exception e
                     (if (http/not-found? e)
                       (u/fail! u/exit-error (str "GitHub issue not found: " ref))
                       (throw e))))]
    (when (:pull_request issue)
      (u/fail! u/exit-error (str "GitHub parent is a pull request: " ref)))
    {:parent (str prepo "#" pnum) :parent-title (:title issue) :github-parent parsed}))

(defn- sub-issue-ids
  "The ids of all sub-issues of the issue parsed, page by page."
  [c parsed]
  (loop [page 1 acc #{}]
    (let [items (http/json! c {:path (str (issue-path parsed) "/sub_issues")
                               :query {:per_page 100 :page page}})
          acc (into acc (map :id) items)]
      (if (< (count items) 100) acc (recur (inc page) acc)))))

(defn- issue-relations [c path issue]
  (let [parent (try
                 (http/json! c {:path (str path "/parent")})
                 (catch Exception e
                   ;; GitHub returns 404 when an issue has no parent.
                   (when-not (http/not-found? e) (throw e))))
        child-count (get-in issue [:sub_issues_summary :total])
        {:keys [total_blocked_by total_blocking]} (:issue_dependencies_summary issue)]
    (vec (concat
          (when parent [{:ref (:id (->ticket parent)) :type "parent"}])
          (for [[total endpoint type] [[child-count "/sub_issues" "child"]
                                       [total_blocked_by "/dependencies/blocked_by" "blocked by"]
                                       [total_blocking "/dependencies/blocking" "blocks"]]
                :when (pos? (or total 0))
                related (paged c (str path endpoint))]
            {:ref (:id (->ticket related)) :type type})))))

(defn- show-issue [cfg c ref]
  (let [{:keys [num] :as parsed} (parse-ref (:repo cfg) ref)
        _ (when-not num (u/fail! u/exit-error (str "invalid GitHub issue ref: " ref)))
        path (issue-path parsed)
        issue (http/json! c {:path path})
        ticket (->ticket issue)]
    (when (:pull-request ticket)
      (u/fail! u/exit-error (str ref " is a pull request; use mr show")))
    (assoc ticket
           :description (:body issue)
           :assignees (or (not-empty (assignees issue)) (vec (keep identity [(:assignee ticket)])))
           :versions (vec (keep identity [(:version ticket)]))
           :labels (label-names issue)
           :custom-fields [] :attachments []
           :related (issue-relations c path issue)
           :notes (mapv (fn [{:keys [id body user created_at]}]
                          {:id id :text body :at created_at :author (:login user)})
                        (paged c (str path "/comments"))))))

(defn- plan-write [cfg c {:keys [op ref project type labels target] :as req}]
  (if (= :create op)
    (let [repo (or project (get-in cfg [:create :project]) (:repo cfg))]
      (when (or type (get-in cfg [:create :type]))
        (u/fail! u/exit-error "GitHub issues do not support --type"))
      (when-not (and repo (re-matches #"[\w.-]+/[\w.-]+" repo))
        (u/fail! u/exit-error "GitHub issue creation requires a project in owner/repo form"))
      (cond-> (assoc req :project repo :labels (vec (or labels (get-in cfg [:create :labels]))))
        (:parent req) (merge (plan-parent c repo (:parent req)))))
    (let [{:keys [repo num] :as parsed} (or (parse-ref (:repo cfg) ref)
                                            (u/fail! u/exit-error (str "Invalid GitHub issue ref: " ref)))
          issue (http/json! c {:path (issue-path parsed)})]
      ;; GitHub exposes PRs through the issues API too. Ticket writes only target issues.
      (when (:pull_request issue)
        (u/fail! u/exit-error (str "GitHub ref is a pull request: " ref)))
      (merge req {:ref (str repo "#" num) :title (:title issue) :issue parsed}
             (case op
               :note {}
               :edit (edit-plan req issue)
               :status (status-plan cfg issue target)
               :assign (assign-plan cfg c repo issue target))))))

(defn- apply-write [c {:keys [op ref project title text labels issue body github-parent]}]
  (case op
    :create (let [created (http/json! c {:method :post :path (str "/repos/" project "/issues")
                                         :body {:title title :body text :labels labels}})
                  ;; A sub-issue is linked by the issue's id, not its number. The issue exists
                  ;; by now, so an error must not hide its ref: verify-write reports it.
                  parent-error (when github-parent
                                 (try
                                   (http/json! c {:method :post
                                                  :path (str (issue-path github-parent) "/sub_issues")
                                                  :body {:sub_issue_id (:id created)}})
                                   nil
                                   (catch Exception e (ex-message e))))]
              {:ref (str project "#" (:number created)) :url (:html_url created)
               :github-id (:id created) :parent-error parent-error})
    :note (let [comment (http/json! c {:method :post :path (str (issue-path issue) "/comments")
                                       :body {:body text}})]
            {:ref ref :comment-id (:id comment)})
    (do (http/json! c {:method :patch :path (issue-path issue) :body body})
        {:ref ref})))

(defn- verify-write [c {:keys [op title text labels after body expected-state expected-reason
                               managed-labels expected-labels parent github-parent]}
                     {:keys [ref comment-id github-id parent-error]}]
  (when parent-error
    (u/fail! u/exit-manual (str ref " was created, but making it a sub-issue of " parent
                                " failed: " parent-error)))
  (let [{:keys [repo] :as parsed} (parse-ref nil ref)]
    (if (= op :note)
      (let [comment (http/json! c {:path (str "/repos/" repo "/issues/comments/" comment-id)})]
        (when (= text (:body comment)) {:ref ref :url (:html_url comment)}))
      (let [issue (http/json! c {:path (issue-path parsed)})
            result {:ref ref :url (:html_url issue)}]
        (case op
          :create (when (and (= title (:title issue)) (= (or text "") (or (:body issue) ""))
                             (set/subset? (set (map fold labels)) (set (map fold (label-names issue))))
                             (or (nil? github-parent)
                                 (contains? (sub-issue-ids c github-parent) github-id)))
                    result)
          ;; Only the fields sent are checked; the body compares without line endings.
          :edit (when (and (or (not (contains? body :title)) (= (:title body) (:title issue)))
                           (or (not (contains? body :body)) (= (lf (:body body)) (lf (:body issue)))))
                  result)
          :assign (when (= (mapv fold (:assignees body)) (mapv fold (assignees issue)))
                    (assoc result :assignee (first (assignees issue))))
          :status (when (and (= expected-state (:state issue))
                             (or (nil? expected-reason) (= expected-reason (:state_reason issue)))
                             (= expected-labels (into #{} (filter managed-labels) (map fold (label-names issue)))))
                    (assoc result :status after)))))))

(defn adapter
  "The GitHub issues adapter for cfg, implementing the read and write contract in tickets.core."
  [cfg]
  (let [c (delay (client cfg))
        default-repo (:repo cfg)]
    {:kind :github
     :ops #{:create :note :edit :status :assign}
     :create-opts #{:parent}
     :show (fn [ref] (show-issue cfg @c ref))
     :search (fn [q _opts] (mapv ->ticket (search-issues @c (str q))))
     :find (fn [text project open? limit]
             ;; GitHub allows only about 30 searches a minute, so read no more pages than needed.
             (when (and project (not (re-matches #"[\w.-]+/[\w.-]+" project)))
               (u/fail! u/exit-error "GitHub --project must be OWNER/REPO"))
             (let [q (str "is:issue in:title,body "
                          (when project (str "repo:" project " "))
                          (when open? "is:open ")
                          (pr-str text))
                   issues (search-issues @c q {:require-complete? true :limit limit})]
               (with-meta (mapv ->ticket issues) (meta issues))))
     :mine (fn [_opts] (mapv ->ticket (search-issues @c "is:issue is:open assignee:@me")))
     :get-tickets (fn [ids]
                    (let [rs (mapv #(parse-ref default-repo %) ids)
                          got (http/pmap-pool #(if % (get-issue @c %) nil) rs)]
                      (doseq [g got] (when (http/failed? g) (throw (:ex g))))
                      (mapv (fn [id g] (or g {:id id :missing true :error "no :repo for a bare #N ref"})) ids got)))
     :url (fn [id] (when-let [{:keys [repo num]} (parse-ref default-repo id)]
                     (str (html-base cfg) "/" repo "/issues/" num)))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (when-let [{:keys [repo num]} (parse-ref default-repo ref)] (str repo "#" num)))
     :whoami (fn [] (login @c))
     :plan-write (fn [req] (plan-write cfg @c req))
     :apply-write (fn [plan] (apply-write @c plan))
     :verify-write (fn [plan receipt] (verify-write @c plan receipt))}))
