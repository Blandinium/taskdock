(ns taskdock.githost.github
  "GitHub pull requests: live state, review threads and writes.

  Refs: `owner/repo/pull/123` or a full PR URL. `owner/repo#123` may be an issue or a PR (they
  share numbers); the views ask the issues API, and a ref that turns out to be a PR is looked up
  here (see taskdock.lookups).

  GraphQL supplies review thread IDs and resolution state, which REST review comments do not
  expose. Plain PR conversation comments come from the REST issue comments endpoint."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.githost.diff :as diff]
            [taskdock.githost.review :as review]
            [taskdock.githost.review-ref :as refs]
            [taskdock.http :as http]
            [taskdock.tickets.github :as tg]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(defn parse-ref
  "A PR ref -> {:repo \"owner/repo\" :num 123}, or {:error why}."
  [ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ r n] (re-matches #"(?:https?://[^/]+/)?([\w.-]+/[\w.-]+)/pull/(\d+)/?" ref)]
          {:repo r :num (parse-long n)})
        (when-let [[_ r n] (re-matches #"([\w.-]+/[\w.-]+)#(\d+)" ref)]
          {:repo r :num (parse-long n)})
        {:error (str "not a GitHub pull request ref: " ref)})))

(defn ref-key
  "The canonical form of a PR ref, `owner/repo/pull/123`, so the URL and the short forms match."
  [ref]
  (let [{:keys [repo num]} (parse-ref ref)]
    (when repo (refs/format-ref :github repo num))))

(defn ->mr
  "One GitHub pull request (from the pulls API) as the map `:mr-info`
  returns (see taskdock.githost.core)."
  [pr]
  (with-meta
    {:ref (refs/format-ref :github (get-in pr [:base :repo :full_name]) (:number pr))
     :state (cond (or (:merged pr) (:merged_at pr)) :merged (= "closed" (:state pr)) :closed :else :opened)
     :merged-at (:merged_at pr)
     :title (:title pr)
     :url (:html_url pr)
     :draft (boolean (:draft pr))
     :updated (:updated_at pr)}
    {:sha (get-in pr [:head :sha])
     :author-id (get-in pr [:user :id]) :author (get-in pr [:user :login])
     :source (get-in pr [:head :ref]) :target (get-in pr [:base :ref])
     :conflicts (or (false? (:mergeable pr)) (= "dirty" (:mergeable_state pr)))}))

(defn- list-mrs
  "Read the PR titles, bodies and branches from the paged pulls endpoint."
  [c repo state]
  (when-not (re-matches #"[\w.-]+/[\w.-]+" repo)
    (u/fail! u/exit-error "give --repo as owner/repo"))
  (mapv (fn [pr]
          (assoc (select-keys (->mr pr) [:state :title])
                 :ref (refs/format-ref :github (get-in pr [:base :repo :full_name] repo) (:number pr))
                 :target (get-in pr [:base :ref])
                 :source (get-in pr [:head :ref])
                 :description (:body pr)))
        (tg/paged c (str "/repos/" repo "/pulls")
                  {:state (if (= state :opened) "open" "all")})))

(defn- graphql!
  "Run GraphQL against GitHub or GitHub Enterprise, keeping variables out of errors."
  [c query variables]
  (when-not (get-in c [:headers "Authorization"])
    (u/fail! u/exit-error "GitHub merge request GraphQL requests require a token"))
  (let [base (str/replace (:base c) #"/api/v3$" "/api")
        result (http/json! c {:method :post :url (str base "/graphql")
                              :headers {"Accept" "application/json"} :omit-error-detail? true
                              :body {:query query :variables variables}})
        errors (:errors result)]
    (cond
      (empty? errors) (:data result)
      (every? #(= "NOT_FOUND" (:type %)) errors) nil
      ;; A smaller selection cannot recover a rate-limited query. Keep this
      ;; separate from the permission errors that allow a fallback.
      (some #(#{"RATE_LIMITED" "RATE_LIMIT"} (:type %)) errors)
      (u/fail! u/exit-error "GitHub GraphQL rate limit reached. Try again later."
               {:github/error-type "RATE_LIMITED" :rate-limited true})
      ;; GraphQL can return errors in HTTP 200. Keep request text out of diagnostics.
      :else (u/fail! u/exit-error
                     "GitHub GraphQL query failed (check the token rights and server API version)"
                     {:github/graphql-error true}))))

(defn- pr-page
  "Fetch a pull request and the requested fields using cursor variables."
  [c {:keys [repo num]} selection cursor]
  (let [[owner project] (str/split repo #"/")
        query (str "query($owner:String!,$repo:String!,$number:Int!,$after:String) {
                      repository(owner:$owner,name:$repo) { pullRequest(number:$number) {"
                   selection "} } }")]
    (get-in (graphql! c query {:owner owner :repo project :number num :after cursor})
            [:repository :pullRequest])))

(defn- collect-pages
  "Collect a GraphQL connection, resuming after each returned end cursor."
  [initial more & [strict?]]
  (loop [{:keys [nodes pageInfo]} initial acc [] seen #{}]
    ;; A missing connection must never look like an empty review history.
    (when (and strict? (not (and (vector? nodes) (every? map? nodes)
                                 (or (empty? seen) (seq nodes))
                                 (boolean? (:hasNextPage pageInfo))
                                 (or (not (:hasNextPage pageInfo))
                                     (and (seq nodes) (string? (:endCursor pageInfo))
                                          (not (str/blank? (:endCursor pageInfo))))))))
      (u/fail! u/exit-error "incomplete GitHub review page"))
    (let [acc (into acc nodes)]
      (if (:hasNextPage pageInfo)
        (let [cursor (:endCursor pageInfo)]
          (when (contains? seen cursor) (u/fail! u/exit-error "repeated GitHub page cursor"))
          (recur (more cursor) acc (conj seen cursor)))
        acc))))

(defn- pr-row
  "The common result columns for both GraphQL searches."
  [repo {:keys [number state title baseRefName]}]
  {:ref (refs/format-ref :github repo number)
   :state (case state "OPEN" :opened "MERGED" :merged "CLOSED" :closed)
   :title title
   :target baseRefName})

(defn- by-text
  "GitHub head: can match a branch prefix, so also check the exact name."
  [c repo source state search]
  (let [[owner project] (str/split repo #"/")
        q (str "is:pr repo:" repo " in:title,body " (pr-str search)
               (case state :opened " is:open" :merged " is:merged" :closed " is:closed is:unmerged" :all "")
               (when source (str " head:" (pr-str source))))
        ;; Search alone can return no hits for an inaccessible repository.
        query "query($owner:String!,$repo:String!,$q:String!,$after:String) {
                 repository(owner:$owner,name:$repo) { nameWithOwner }
                 search(query:$q,type:ISSUE,first:100,after:$after) {
                   issueCount
                   nodes { ... on PullRequest {
                     number state title baseRefName headRefName repository { nameWithOwner }
                   } }
                   pageInfo { hasNextPage endCursor }
                 }
               }"
        fetch (fn [cursor]
                (let [data (graphql! c query {:owner owner :repo project :q q :after cursor})]
                  (when-not (:repository data)
                    (u/fail! u/exit-error (str "repository not found: " repo)))
                  (when-not (:search data)
                    (u/fail! u/exit-error "GitHub pull request search failed"))
                  data))
        {initial :search {current :nameWithOwner} :repository} (fetch nil)]
    (if (not= (str/lower-case repo) (str/lower-case current))
      ;; The lookup follows a rename or transfer, but the search does not: search again
      ;; under the current name.
      (by-text c current source state search)
      (do
        (when (> (:issueCount initial) 1000)
          (u/fail! u/exit-error "GitHub search exceeds 1000 results; narrow the search"))
        (vec (for [pr (collect-pages initial (comp :search fetch))
                   :let [path (get-in pr [:repository :nameWithOwner])]
                   :when (and (= (str/lower-case repo) (str/lower-case path))
                              (or (nil? source) (= source (:headRefName pr))))]
               (pr-row path pr)))))))

(defn- by-branch
  "Read one page of PRs, or all matches for an exact head branch including forks."
  [c repo source state]
  (let [[owner project] (str/split repo #"/")
        query "query($owner:String!,$repo:String!,$source:String,$states:[PullRequestState!],$after:String) {
                 repository(owner:$owner,name:$repo) {
                   nameWithOwner
                   pullRequests(first:100,after:$after,headRefName:$source,states:$states) {
                     nodes { number state title baseRefName }
                     pageInfo { hasNextPage endCursor }
                   }
                 }
               }"
        states (case state :opened ["OPEN"] :merged ["MERGED"] :closed ["CLOSED"] :all nil)
        page (fn [cursor]
               (:repository (graphql! c query {:owner owner :repo project :source source
                                               :states states :after cursor})))
        first-page (or (page nil) (u/fail! u/exit-error (str "repository not found: " repo)))
        prs (:pullRequests first-page)
        nodes (if source (collect-pages prs #(:pullRequests (page %))) (:nodes prs))
        rows (mapv #(pr-row (:nameWithOwner first-page) %) nodes)]
    (if (and (nil? source) (get-in prs [:pageInfo :hasNextPage]))
      (with-meta rows {:truncated? true})
      rows)))

(defn- find-mrs
  "Use the repository's branch index unless text search is needed."
  [c repo source state search]
  (when-not (re-matches #"[\w.-]+/[\w.-]+" repo)
    (u/fail! u/exit-error "give --repo as owner/repo"))
  (if search
    (by-text c repo source state search)
    (by-branch c repo source state)))

(def ^:private reviews-fields
  "latestOpinionatedReviews(first:100,after:$after) {
     nodes { state } pageInfo { hasNextPage endCursor }
   }")

(def ^:private assignee-fields
  "assignees(first:100,after:$after) {
     nodes { login } pageInfo { hasNextPage endCursor }
   }")

(def ^:private latest-reviews-fields
  "latestReviews(first:100,after:$after) {
     nodes { state author { login } } pageInfo { hasNextPage endCursor }
   }")

(def ^:private opinionated-reviewers-fields
  "latestOpinionatedReviews(first:100,after:$after) {
     nodes { state author { login } } pageInfo { hasNextPage endCursor }
   }")

(def ^:private review-request-fields
  "reviewRequests(first:100,after:$after) {
     nodes { requestedReviewer {
       ... on User { login }
       ... on Bot { login }
       ... on Mannequin { login }
       ... on Team { slug organization { login } }
     } }
     pageInfo { hasNextPage endCursor }
   }")

(defn- submitted-states
  "A comment does not supersede an approval or a request for changes."
  [reviews opinionated]
  (into {} (keep (fn [{:keys [author state]}]
                   (when-let [login (:login author)]
                     [login (case state
                              "APPROVED" :approved
                              "CHANGES_REQUESTED" :requested-changes
                              ("COMMENTED" "DISMISSED") :reviewed
                              :unknown)])))
        (concat reviews opinionated)))

(defn- requested-name
  "The user or team asked for a review, or nil when the token cannot read who it is."
  [{:keys [requestedReviewer]}]
  (let [{:keys [login slug organization]} requestedReviewer]
    (or login (when slug (str (:login organization) "/" slug)))))

(defn- requested-states [requests]
  (into {} (keep #(when-let [username (requested-name %)] [username :unreviewed])) requests))

(defn- pr-pages [c parsed pr & [strict?]]
  (fn [connection selection]
    (collect-pages (connection pr)
                   #(or (connection (pr-page c parsed selection %))
                        (u/fail! u/exit-error "GitHub did not return the next page of PR data"
                                 {:github/graphql-error true})) strict?)))

(defn- latest-states [pages request-fields]
  ;; A fresh request calls for another review even if the reviewer already submitted one.
  (merge (submitted-states (pages :latestReviews latest-reviews-fields)
                           (pages :latestOpinionatedReviews opinionated-reviewers-fields))
         (requested-states (pages :reviewRequests request-fields))))

(defn- reviewer-list [states]
  (mapv (fn [[username state]] {:username username :state state}) (sort-by key states)))

(defn- show-people
  "Keep display-only lookups separate from the PR details and merge checks."
  [c parsed]
  (let [unknown {:assignees nil :reviewers nil}]
    (try
      (let [fields (str assignee-fields latest-reviews-fields
                        opinionated-reviewers-fields review-request-fields)]
        (if-let [pr (pr-page c parsed fields nil)]
          (let [pages (pr-pages c parsed pr)
                states (latest-states pages review-request-fields)]
            {:assignees (mapv :login (pages :assignees assignee-fields))
             :reviewers (reviewer-list states)})
          unknown))
      (catch clojure.lang.ExceptionInfo e
        ;; Some GitHub tokens cannot read teams; older servers may lack reviewer types.
        (if (or (:github/graphql-error (ex-data e)) (http/status-of e))
          unknown
          (throw e))))))

(def ^:private pr-fields "title state isDraft baseRefName mergeable ")

(def ^:private status-fields (str pr-fields "statusCheckRollup { state } "))

(defn- pr-status [pr]
  {:title (:title pr)
   :state (case (:state pr)
            "OPEN" (if (:isDraft pr) :draft :opened)
            "CLOSED" :closed
            "MERGED" :merged
            :unknown)
   :target (:baseRefName pr)
   :checks (some-> (get-in pr [:statusCheckRollup :state]) str/lower-case)
   :mergeability (case (:mergeable pr) "MERGEABLE" "mergeable" "CONFLICTING" "conflicts" "unknown")})

(defn- detail
  "Normalize PR detail with the check rollup and latest opinionated review per reviewer."
  [c {:keys [repo num] :as parsed}]
  (let [fields (str status-fields
                    "headRefName author { login } url body
                     headRefOid headRepository { id } isCrossRepository
                     baseRepository { deleteBranchOnMerge }
                     reviewDecision mergeStateStatus
                     baseRef { refUpdateRule { requiredApprovingReviewCount } } "
                    reviews-fields)]
    (when-let [pr (pr-page c parsed fields nil)]
      (let [reviews (collect-pages (:latestOpinionatedReviews pr)
                                   #(:latestOpinionatedReviews (pr-page c parsed reviews-fields %)))
            required (get-in pr [:baseRef :refUpdateRule :requiredApprovingReviewCount])]
        (with-meta
          (assoc (pr-status pr)
                 :ref (refs/format-ref :github repo num)
                 :source (:headRefName pr) :author (get-in pr [:author :login])
                 :approvals {:given (count (filter #(= "APPROVED" (:state %)) reviews))
                             :required required}
                 :url (:url pr) :description (:body pr))
          {:merge {:sha (:headRefOid pr)
                   :no-checks? (and (contains? pr :statusCheckRollup) (nil? (:statusCheckRollup pr)))
                   ;; Counts alone cannot establish code-owner or ruleset approval.
                   :approved? (or (= "APPROVED" (:reviewDecision pr))
                                  (and (contains? pr :reviewDecision) (nil? (:reviewDecision pr))
                                       (zero? (or required 0))))
                   :ready? (and (= "MERGEABLE" (:mergeable pr))
                                (#{"CLEAN" "HAS_HOOKS"} (:mergeStateStatus pr)))
                   :approval-basis (when (= "APPROVED" (:reviewDecision pr)) "review decision APPROVED")
                   :readiness-status (if (= "UNKNOWN" (:mergeable pr))
                                       "UNKNOWN"
                                       (:mergeStateStatus pr))
                   :source-repo (get-in pr [:headRepository :id])
                   :host-deletes-branch? (and (false? (:isCrossRepository pr))
                                              (true? (get-in pr [:baseRepository :deleteBranchOnMerge])))}})))))

(def ^:private comment-fields
  "nodes { id body createdAt author { login } } pageInfo { hasNextPage endCursor }")

(defn- thread-comments
  "Fetch additional comments only for threads that have more pages."
  [c {:keys [id comments]} fields & [strict?]]
  (let [query (str "query($id:ID!,$after:String) { node(id:$id) { ... on PullRequestReviewThread {
                      comments(first:100,after:$after) {" fields "} } } }")]
    (collect-pages comments #(get-in (graphql! c query {:id id :after %}) [:node :comments]) strict?)))

(defn- review-thread
  "Normalize one review thread for `mr threads`."
  [c {:keys [id isResolved path line originalLine] :as thread}]
  (let [notes (thread-comments c thread comment-fields)]
    {:id id :resolved isResolved :file path :line (or line originalLine)
     :notes (mapv (fn [n] {:id (:id n) :author (get-in n [:author :login])
                           :date (:createdAt n) :text (:body n)}) notes)}))

(defn- threads
  "Read review threads and append the plain conversation comments."
  [c parsed]
  (let [fields (str "reviewThreads(first:50,after:$after) {
                      nodes { id isResolved path line originalLine comments(first:20) {"
                    comment-fields "} } pageInfo { hasNextPage endCursor } }")]
    (when-let [pr (pr-page c parsed fields nil)]
      (into (mapv #(review-thread c %)
                  (collect-pages (:reviewThreads pr) #(:reviewThreads (pr-page c parsed fields %))))
            (map (fn [n] {:id (or (:node_id n) (:id n)) :resolved nil :file nil :line nil
                          :notes [{:id (:id n) :author (get-in n [:user :login])
                                   :date (:created_at n) :text (:body n)}]}))
            (tg/paged c (str "/repos/" (:repo parsed) "/issues/" (:num parsed) "/comments"))))))

(defn- fetch
  "Resolve a PR ref before making the request and handle an absent PR."
  [ref f]
  (let [{:keys [error] :as parsed} (parse-ref ref)]
    (if error
      {:ref ref :error error}
      (or (f parsed) {:ref ref :missing true}))))

(defn- mutation-id!
  "Apply a GraphQL mutation and return the ID from its payload."
  [c mutation input-type selection input]
  (let [query (str "mutation($input:" input-type "!) { " mutation "(input:$input) { "
                   (name selection) " { id } } }")
        id (get-in (graphql! c query {:input input}) [(keyword mutation) selection :id])]
    (when-not id
      (u/fail! u/exit-error "GitHub did not confirm the pull request write"))
    {:id id}))

(defn- pull-path
  "Build the REST path for a repository's pulls or a numbered pull."
  [repo num]
  (str "/repos/" repo "/pulls" (when num (str "/" num))))

(defn- rest-pull
  "Read a PR and map HTTP 404 to an absent PR."
  [c {:keys [repo num]}]
  (try (http/json! c {:path (pull-path repo num)})
       (catch Exception e
         (when-not (http/not-found? e) (throw e)))))

(defn- check-run
  "Normalize a GitHub check run. Only the GitHub Actions app can supply an Actions job."
  [repo {:keys [id name status conclusion html_url details_url app output]}]
  (let [job (when (= "github-actions" (:slug app))
              (second (re-find #"/actions/runs/\d+/job/(\d+)(?:[?#].*)?$" (str details_url))))]
    (with-meta {:id (str "check:" id) :name name :state (or conclusion status)
                :url (or details_url html_url)}
      {:output output
       :job (when job (str "/repos/" repo "/actions/jobs/" job "/logs"))})))

(defn- checks
  "List check runs and the latest commit status per context on the PR head."
  [c {:keys [repo] :as parsed}]
  (when-let [pr (rest-pull c parsed)]
    (if-let [sha (get-in pr [:head :sha])]
      (let [commit (str "/repos/" repo "/commits/" (http/enc sha))
            ;; Check runs include free-form output. Keep it out of recorded fixtures.
            runs (binding [http/*recorder* nil]
                   (tg/paged c (str commit "/check-runs") {:filter "latest"} :check_runs))
            statuses (tg/paged c (str commit "/status") {} :statuses)]
        (into (mapv #(check-run repo %) runs)
              (for [{:keys [id context state target_url]} statuses]
                {:id (str "status:" id) :name context :state state :url target_url})))
      [])))

(defn- check-log
  "Read an Actions job log if available, or the check run's own output."
  [c check]
  (let [{:keys [job output]} (meta check)
        {:keys [title summary text]} output
        log (when job (http/log-text! c job))]
    (or (when-not (str/blank? log) log)
        (when output
          (http/clean-log c (str/join "\n" (remove str/blank? [title summary text])))))))

(defn- open-target
  "Resolve the default branch and look for an open PR with the same head and base."
  [c repo source target]
  (when-not (re-matches #"[\w.-]+/[\w.-]+" repo)
    (u/fail! u/exit-error "give --repo as owner/repo"))
  (when (str/includes? source ":")
    (u/fail! u/exit-error "GitHub mr open does not support owner:branch sources; use a branch in --repo"))
  (let [target (or target (:default_branch (http/json! c {:path (str "/repos/" repo)})))
        owner (first (str/split repo #"/"))]
    (when (str/blank? target)
      (u/fail! u/exit-error (str "no default branch for " repo "; give --target")))
    (let [existing (first (http/json! c {:path (pull-path repo nil)
                                         :query {:state "open" :head (str owner ":" source)
                                                 :base target :per_page 1}}))]
      {:repo repo :target target
       :existing (when existing (refs/format-ref :github repo (:number existing)))})))

(defn- same-project-pr?
  "True when a PR originates from the same repository (ignoring case), or when GitHub
  omits head.repo (e.g. after a branch was deleted) so potential conflicts stay visible."
  [repo pr]
  (let [head-repo (get-in pr [:head :repo :full_name])
        base-repo (get-in pr [:base :repo :full_name] repo)]
    (or (nil? head-repo)
        (= (str/lower-case repo) (str/lower-case head-repo))
        (= (str/lower-case base-repo) (str/lower-case head-repo)))))

(defn- find-open-candidates
  "List all same-project PRs across all states for exact source and target branches,
  reading raw API fields (including head SHA) for read-only reconciliation."
  [c repo source target]
  (when-not (re-matches #"[\w.-]+/[\w.-]+" repo)
    (u/fail! u/exit-error "give --repo as owner/repo"))
  (when (str/includes? source ":")
    (u/fail! u/exit-error "GitHub mr open does not support owner:branch sources; use a branch in --repo"))
  (let [owner (first (str/split repo #"/"))]
    (into []
          (comp
           (filter #(same-project-pr? repo %))
           (map (fn [pr]
                  {:ref (refs/format-ref :github (get-in pr [:base :repo :full_name] repo) (:number pr))
                   :url (:html_url pr)
                   :state (cond (:merged_at pr) :merged
                                (= "closed" (:state pr)) :closed
                                (= "open" (:state pr)) :opened
                                :else :unknown)
                   :source (get-in pr [:head :ref])
                   :target (get-in pr [:base :ref])
                   :sha (get-in pr [:head :sha])
                   :title (:title pr)
                   :text (:body pr)
                   :draft (boolean (:draft pr))
                   :assignees (mapv :login (:assignees pr))
                   :reviewers (mapv :login (:requested_reviewers pr))})))
          (tg/paged c (pull-path repo nil)
                    {:state "all" :head (str owner ":" source) :base target}))))

(defn- lookup-user
  "Look up an exact GitHub login and distinguish a missing user from other request errors."
  [c username]
  (try
    (let [{:keys [login id type]} (http/json! c {:path (str "/users/" (http/enc username))})]
      (when (and (= "User" type) login (= (str/lower-case username) (str/lower-case login)))
        {:username login :id id}))
    (catch Exception e
      (when-not (http/not-found? e) (throw e)))))

(defn- reviewer-requests
  "Build the writes that replace individual review requests without changing team requests."
  [path current desired]
  (let [missing (fn [names present]
                  (let [present (into #{} (map str/lower-case) present)]
                    (into [] (remove #(contains? present (str/lower-case %))) names)))
        add (missing desired current)
        remove-users (missing current desired)]
    ;; Request new reviews first so a rejected request does not remove any existing requests.
    (for [[method names] [[:post add] [:delete remove-users]] :when (seq names)]
      [:reviewers {:method method :path path :body {:reviewers names}}])))

(defn- apply-people!
  "Apply the separately routed people fields and retain the receipt if a later call fails."
  [c {:keys [repo num]} {:keys [assignees reviewers]} current receipt wrote?]
  (let [requests (concat
                  (when assignees
                    [[:assignees {:method :patch :path (str "/repos/" repo "/issues/" num)
                                  :body {:assignees assignees}}]])
                  (when reviewers
                    (reviewer-requests (str (pull-path repo num) "/requested_reviewers")
                                       (:reviewers current) reviewers)))]
    (loop [pending (seq requests), wrote? wrote?]
      (if-let [[field request] (first pending)]
        (let [error (try
                      (http/json! c (assoc request :omit-error-detail? true))
                      nil
                      (catch Exception e
                        (if wrote? (ex-message e) (throw e))))]
          (if error
            (assoc receipt :people-error (str "setting " (name field) " failed: " error)
                   :incomplete-fields (mapv first pending))
            (recur (next pending) true)))
        receipt))))

(defn- edit-pull!
  "Patch changed text fields and switch draft status through GraphQL when requested."
  [c {:keys [ref fields current]}]
  (let [{:keys [repo num] :as parsed} (parse-ref ref)
        patch (cond-> (select-keys fields [:title])
                (contains? fields :text) (assoc :body (:text fields)))
        receipt {:ref ref :url (:url current)}
        status? (contains? fields :draft)
        node-id (:node-id current)]
    (when (and status? (or (str/blank? node-id) (not (get-in c [:headers "Authorization"]))))
      (u/fail! u/exit-error "GitHub draft changes require a PR node ID and a token"))
    (when (seq patch)
      (http/json! c {:method :patch :path (pull-path repo num)
                     :body patch :omit-error-detail? true}))
    (let [receipt (if status?
                    (try
                      (let [[mutation input] (if (:draft fields)
                                               ["convertPullRequestToDraft" "ConvertPullRequestToDraftInput"]
                                               ["markPullRequestReadyForReview" "MarkPullRequestReadyForReviewInput"])]
                        (mutation-id! c mutation input :pullRequest {:pullRequestId node-id})
                        receipt)
                      (catch Exception e
                        ;; The REST update may have landed even if GitHub rejects the status change.
                        (if (seq patch)
                          (assoc receipt :status-error (ex-message e)
                                 :incomplete-fields [:draft :assignees :reviewers])
                          (throw e))))
                    receipt)]
      (if (:status-error receipt)
        receipt
        (apply-people! c parsed fields current receipt (or (seq patch) status?))))))

(defn- open-pull!
  "Create a pull request and return its canonical ref and web URL."
  [c {:keys [repo source target fields]}]
  (let [body (cond-> (assoc (select-keys fields [:title :draft]) :head source :base target)
               (contains? fields :text) (assoc :body (:text fields)))
        pr (http/json! c {:method :post :path (pull-path repo nil)
                          :body body :omit-error-detail? true})
        repo (get-in pr [:base :repo :full_name] repo)
        num (:number pr)
        receipt {:ref (refs/format-ref :github repo num) :url (:html_url pr)}
        current {:reviewers (mapv :login (:requested_reviewers pr))}]
    (apply-people! c {:repo repo :num num} fields current receipt true)))

(defn- review-path
  "The REST reviews collection for this pull request."
  [{:keys [repo num]}]
  (str (pull-path repo num) "/reviews"))

(defn- review-user
  "Identify the account making the requests."
  [c]
  (let [user (http/json! c {:path "/user" :omit-error-detail? true})]
    (when-not (:id user)
      (u/fail! u/exit-error "GitHub did not identify the authenticated user"))
    user))

(defn- user-reviews
  "Read all reviews by a user, oldest first as returned by GitHub."
  [c parsed id]
  (filterv #(= id (get-in % [:user :id])) (tg/paged c (review-path parsed))))

(defn- own-reviews
  "Find the authenticated account's reviews."
  [c parsed]
  (user-reviews c parsed (:id (review-user c))))

(defn- activity-comments [context?]
  (str "nodes { id author { login } createdAt publishedAt updatedAt state "
       (when context? "body databaseId url originalCommit { oid }") " } pageInfo { hasNextPage endCursor }"))

;; Only a single batch review needs bodies. Keep list queries lightweight. A
;; continuation query uses just one selection so cursors never cross connections.
(defn- activity-selection [context?]
  (let [body (when context? "id body ")]
    {:reviewRequests "reviewRequests(first:100,after:$after) {
                      nodes { id requestedReviewer { ... on User { login } } }
                      pageInfo { hasNextPage endCursor } }"
     :reviews (str "reviews(first:100,after:$after) {
               nodes { " body "author { login } submittedAt state commit { oid } }
               pageInfo { hasNextPage endCursor } }")
     :comments (str "comments(first:100,after:$after) {
                nodes { " body "author { login } createdAt } pageInfo { hasNextPage endCursor } }")
     :reviewThreads (str "reviewThreads(first:50,after:$after) {
                         nodes { id isResolved " (when context? "isOutdated path line originalLine diffSide ")
                         "resolvedBy { login } comments(first:20) {"
                         (activity-comments context?) "} } pageInfo { hasNextPage endCursor } }")
     :commits "commits(first:100,after:$after) {
               nodes { commit { committedDate } } pageInfo { hasNextPage endCursor } }"}))

(def ^:private activity-fields (activity-selection false))

(defn- brief
  "Fetch status and individual reviews together, without bodies or team permissions."
  [c viewer {:keys [repo num] :as parsed}]
  (let [requests (:reviewRequests activity-fields)
        fields (str status-fields latest-reviews-fields opinionated-reviewers-fields requests)]
    (when-let [pr (pr-page c parsed fields nil)]
      (assoc (pr-status pr)
             :ref (refs/format-ref :github repo num)
             :review-state (if-let [login (:login @viewer)]
                             (get (latest-states (pr-pages c parsed pr) requests) login)
                             :unknown)))))

(defn- comment-id [note]
  ;; The GraphQL ID identifies the note across passes. Its REST ID connects
  ;; it to staging receipts and browser links. Some IDs outgrow databaseId's
  ;; integer range. Extract just the number, never reuse the supplied URL.
  (or (:databaseId note)
      (some->> (:url note) (re-find #"#discussion_r([0-9]+)$") second parse-long)))

(defn- review-discussion
  "Use publication time for comments drafted before a review was submitted."
  [c thread context?]
  (let [comments (thread-comments c thread (activity-comments context?) context?)]
    ;; A pending-only thread can disappear when the reviewer discards a draft.
    ;; An absent comment page or missing resolution is never an empty history.
    (when (and context? (or (empty? comments) (not (boolean? (:isResolved thread)))))
      (u/fail! u/exit-error "incomplete GitHub review thread"))
    {:id (:id thread) :file (:path thread) :line (:line thread)
     :original-line (:originalLine thread) :side (:diffSide thread) :outdated (:isOutdated thread)
     :resolved (:isResolved thread) :resolved-by (get-in thread [:resolvedBy :login])
     :notes (vec (for [n comments
                       :when (not= "PENDING" (:state n))]
                   {:author (get-in n [:author :login]) :date (or (:publishedAt n) (:createdAt n))
                    :id (:id n) :database-id (comment-id n) :original-sha (get-in n [:originalCommit :oid])
                    :updated (:updatedAt n) :text (some->> (:body n) (http/scrub c))}))}))

(defn- conversation [comments]
  (for [n comments]
    {:notes [{:author (get-in n [:author :login]) :date (:createdAt n)}]}))

(defn- review-activity
  "Only submitted reviews count. A later comment leaves the last decision in effect."
  [c login head pages context?]
  (let [reviews (pages :reviews)
        mine (->> reviews
                  (filter #(and (:submittedAt %) (= login (get-in % [:author :login]))))
                  (sort-by :submittedAt))
        latest (last mine)
        decision (last (remove #(= "COMMENTED" (:state %)) mine))
        request (some #(when (= login (get-in % [:requestedReviewer :login])) %) (pages :reviewRequests))
        requested? (some? request)]
    (when (or requested? latest)
      (if (and (= "APPROVED" (:state decision)) (not requested?))
        {:review-state :approved}
        (let [changes? (= "CHANGES_REQUESTED" (:state decision))
              state (if changes? :changes-requested :requested)
              threads (map #(review-discussion c % context?) (pages :reviewThreads))
              ;; Conversation comments set the cutoff but have no thread replies.
              comments (pages :comments)
              plain (conversation comments)
              reasons (review/reasons login (concat threads plain)
                                      {:date (:submittedAt latest) :sha (get-in latest [:commit :oid]) :head head}
                                      #(map (comp :committedDate :commit) (pages :commits)))
              ;; The state keeps the old decision, so the new request needs a reason of its own.
              reasons (cond-> reasons
                        (and changes? requested?) (assoc :review-requested true))]
          ;; Submitting a review clears the request, so one that is open after a review
          ;; is a re-request: the reviewer must act even when nothing else is new.
          ;; An earlier conversation note can establish a cutoff even before
          ;; the first formal review. It does not satisfy a direct request.
          (assoc (review/summary state (if requested? (not-empty reasons) reasons))
                 :activity (review/activity-digest login threads)
                 :threads (when context?
                            (into (filterv (comp seq :notes) threads)
                                  (for [n (concat comments (filter :submittedAt reviews))
                                        :when (or (:createdAt n) (not (str/blank? (:body n))))]
                                    {:id (:id n) :resolved nil
                                     :notes [{:id (:id n) :author (get-in n [:author :login])
                                              :date (or (:createdAt n) (:submittedAt n))
                                              :text (some->> (:body n) (http/scrub c))}]})))
                 :request (when request (u/text-digest (pr-str [(:id request) (:submittedAt latest)])))))))))

(defn- open-pr [ref pr]
  {:ref ref :state :opened :merged-at nil :title (:title pr) :url (:url pr)
   :draft (boolean (:isDraft pr)) :updated (:updatedAt pr)})

(defn- review-mr
  "Check current PR state because GitHub's search index can lag behind a review or close."
  [c login ref context?]
  (let [parsed (parse-ref ref)
        activity-fields (activity-selection context?)
        fields (str "state title url isDraft updatedAt headRefOid " (str/join " " (vals activity-fields)))
        pr (pr-page c parsed fields nil)
        pages (pr-pages c parsed pr context?)]
    (when (= "OPEN" (:state pr))
      (when-let [activity (review-activity c login (:headRefOid pr) #(pages % (activity-fields %)) context?)]
        (with-meta (merge (open-pr ref pr) (dissoc activity :activity :request :threads))
          (assoc (select-keys activity [:activity :request :threads]) :sha (:headRefOid pr)))))))

(def ^:private summary-fields
  "reviews(first:100,after:$after) {
     nodes { author { login } submittedAt state body } pageInfo { hasNextPage endCursor }
   }")

(defn- authored-pr
  "Fetch the rollup, reviewers and conversation together. A submitted review can
  have a summary without any inline comments. Never retain its text in the list.
  base-fields without the rollup give :checks \"unknown\"."
  [c ref base-fields request-fields]
  (let [parsed (parse-ref ref)
        fields (str base-fields "url updatedAt author { login } "
                    summary-fields opinionated-reviewers-fields request-fields
                    (:comments activity-fields) (:reviewThreads activity-fields))
        pr (pr-page c parsed fields nil)]
    (when (= "OPEN" (:state pr))
      (let [me (get-in pr [:author :login])
            pages (pr-pages c parsed pr)
            reviews (sort-by :submittedAt (filter :submittedAt (pages :reviews summary-fields)))
            decisions (pages :latestOpinionatedReviews opinionated-reviewers-fields)
            requests (pages :reviewRequests request-fields)
            hidden (count (remove requested-name requests))
            ;; The author still needs to see an outstanding change request after a re-request.
            states (merge-with #(if (= :requested-changes %1) %1 %2)
                               (submitted-states reviews decisions)
                               (requested-states requests))
            summaries (for [r reviews :when (not (str/blank? (:body r)))]
                        {:notes [{:author (get-in r [:author :login]) :date (:submittedAt r)}]})
            plain (conversation (pages :comments (:comments activity-fields)))
            threads (map #(review-discussion c % false) (pages :reviewThreads (:reviewThreads activity-fields)))]
        (merge (open-pr ref pr)
               (review/author-summary me (reviewer-list (dissoc states me))
                                      (concat threads plain summaries) (pr-status pr))
               ;; Someone was asked, even if the token cannot read who.
               (when (pos? hidden) {:hidden-reviewers hidden})
               ;; Say so: failed checks would otherwise go unnoticed.
               (when-not (contains? pr :statusCheckRollup) {:checks "unknown"}))))))

(defn- search-prs
  "The PRs that any of the searches finds, once each, as rows with what the search knows."
  [c require-complete? & queries]
  (let [rows (for [q queries
                   ;; Check each query before combining hits loses pagination metadata.
                   :let [hits (tg/search-issues c q {:require-complete? require-complete?})]
                   hit (if (and require-complete? (:truncated? (meta hits)))
                         (u/fail! u/exit-error "GitHub truncated the review search")
                         hits)
                   :let [{:keys [id title url updated]} (tg/->ticket hit)]]
               {:ref (ref-key id) :state :opened :merged-at nil :title title :url url
                :draft (boolean (:draft hit)) :updated updated})]
    (map (into {} (map (juxt :ref identity)) rows) (distinct (map :ref rows)))))

(defn- authored-pr-with-rights
  "GraphQL refuses the whole query over one field the token cannot read. Drop the team
  requests, then the check rollup, then both, so the rest of the PR stays visible."
  [c ref]
  (let [people (:reviewRequests activity-fields)]
    (loop [[[base requests] & fallbacks] [[status-fields review-request-fields]
                                          [status-fields people]
                                          [pr-fields review-request-fields]
                                          [pr-fields people]]]
      (let [pr (try
                 (authored-pr c ref base requests)
                 (catch clojure.lang.ExceptionInfo e
                   (if (and (seq fallbacks) (:github/graphql-error (ex-data e))) ::refused (throw e))))]
        (if (= ::refused pr) (recur fallbacks) pr)))))

(defn- my-open-mrs [c]
  (core/open-mrs #(authored-pr-with-rights c (:ref %)) identity
                 (search-prs c false "is:pr is:open author:@me")))

(defn- my-review-mrs
  "Find both direct review requests and PRs already reviewed by the authenticated account."
  [c require-complete?]
  (let [{:keys [login id]} (review-user c)]
    (when (str/blank? login)
      (u/fail! u/exit-error "GitHub did not identify the authenticated user's login"))
    (core/open-mrs #(some-> (review-mr c login (:ref %) false) (vary-meta assoc :reviewer-id id)) identity
                   (search-prs c require-complete? "is:pr is:open user-review-requested:@me"
                               (str "is:pr is:open reviewed-by:" login)))))

(defn- own-approvals
  "Find all approvals the authenticated account can withdraw."
  [c parsed]
  (filterv #(= "APPROVED" (:state %)) (own-reviews c parsed)))

(defn- submit-review!
  "Submit a review immediately using GitHub's review event."
  [c parsed event text sha comments]
  (select-keys (http/json! c {:method :post :path (review-path parsed)
                              :body (cond-> {:event event}
                                      text (assoc :body text)
                                      sha (assoc :commit_id sha)
                                      (seq comments) (assoc :comments comments))
                              :omit-error-detail? true}) [:id]))

(defn- check-head!
  "Reject a changed head before showing or posting pins."
  [c parsed sha]
  (when-not (= sha (get-in (rest-pull c parsed) [:head :sha]))
    (u/fail! u/exit-conflict "the merge request head changed; review the new head before commenting")))

(defn- diff-file [{:keys [filename previous_filename patch status additions deletions]}]
  {:old-path (or previous_filename filename) :new-path filename :patch patch
   :status (keyword status) :additions additions :deletions deletions})

(defn- review-head [c {:keys [repo num] :as parsed}]
  (let [id (:id (review-user c))
        mine #(filter (fn [n] (= id (get-in n [:user :id]))) (tg/paged c %))
        submitted (filter :submitted_at (user-reviews c parsed id))
        by-id (into {} (keep #(when (:id %) [(:id %) %]) submitted))
        reviews (for [r submitted] {:date (:submitted_at r) :sha (:commit_id r)})
        notes (concat
               ;; A comment drafted before submission becomes visible with
               ;; its review. Its current line can move after a later push.
               (for [n (mine (str (pull-path repo num) "/comments"))
                     :let [r (by-id (:pull_request_review_id n))]]
                 {:author id :date (or (:submitted_at r) (:created_at n))
                  :sha (or (:commit_id r) (:original_commit_id n))})
               ;; Issue comments have no associated commit. A newer one must
               ;; invalidate the earlier review instead of silently reusing it.
               (for [n (mine (str "/repos/" repo "/issues/" num "/comments"))]
                 {:author id :date (:created_at n)}))]
    (review/last-head id [{:notes notes}] reviews nil)))

(defn- compare-diff [c repo target since sha opts]
  ;; Only the first page carries files. A merge can occur on any commit page.
  (let [path #(str "/repos/" repo "/compare/" % "..." sha)
        pages (diff/ancestor!
               since
               #(let [pages (tg/paged c (path since) {} vector)]
                  (when (#{"ahead" "identical"} (:status (first pages))) pages)))
        files (or (:files (first pages)) (u/fail! u/exit-error "GitHub omitted the comparison files"))
        commits (for [{:keys [sha parents commit]} (mapcat :commits pages)]
                  {:sha sha :parents parents :title (first (str/split-lines (or (:message commit) "")))})
        result (diff/result c sha since (map diff-file files) (>= (count files) 300) opts)]
    ;; Comparing pinned SHAs avoids the pull request commits endpoint's 250-commit cap.
    (diff/merge-warning result c commits #(map :sha (tg/paged c (path target) {} :commits)))))

(defn- mr-diff [c {:keys [repo num] :as parsed} opts]
  (when-let [pr (rest-pull c parsed)]
    (when (and (:target-sha opts) (not= (:target-sha opts) (get-in pr [:base :sha])))
      (u/fail! u/exit-conflict "pull request diff does not match the pinned target"))
    (let [sha (or (get-in pr [:head :sha]) (u/fail! u/exit-error "GitHub did not return the head SHA"))
          since (if (:since-review opts) (review-head c parsed) (:since opts))
          ;; GitHub compares from the merge base. Only an ancestor makes that
          ;; the same comparison as a direct diff from the requested commit.
          result (if since
                   (compare-diff c repo (get-in pr [:base :sha]) since sha opts)
                   (let [files (tg/paged c (str (pull-path repo num) "/files"))]
                     (diff/result c sha nil (map diff-file files)
                                  (or (>= (count files) 3000) (diff/incomplete? (:changed_files pr) files))
                                  opts)))
          after (rest-pull c parsed)]
      (when-not (= (mapv #(get-in pr [% :sha]) [:head :base])
                   (mapv #(get-in after [% :sha]) [:head :base]))
        (u/fail! u/exit-conflict "the pull request changed while reading the diff; retry"))
      result)))

(defn- line-plan
  "Fetch changed files, using the previous name to resolve deletions in renames."
  [c {:keys [repo num] :as parsed} sha comments]
  (let [files (tg/paged c (str (pull-path repo num) "/files"))]
    ;; Check the head after the paged read, so a push during the read is caught.
    (check-head! c parsed sha)
    {:sha sha
     :comments (diff/resolve-lines
                (map diff-file files)
                comments (partial http/visible-text c))}))

(defn- inline-body
  "Build a GitHub review comment using the path in the PR and a side-specific line."
  [{:keys [new-path line old-line text]}]
  {:path new-path :line (or line old-line) :side (if line "RIGHT" "LEFT") :body text})

(defn- write-inline!
  "Check the live head and pin the write to it, including when a push races the check."
  [c {:keys [repo num] :as parsed} {:keys [op sha event text comments]}]
  (check-head! c parsed sha)
  ;; A push can still land between the check and the post. commit_id makes GitHub place the
  ;; comments on the head they were planned against, not on the new one.
  (let [comments (mapv inline-body comments)]
    (if (= :review op)
      (submit-review! c parsed event text sha comments)
      (select-keys (http/json! c {:method :post :path (str (pull-path repo num) "/comments")
                                  :body (assoc (first comments) :commit_id sha)
                                  :omit-error-detail? true}) [:id]))))

(defn- inline-signature [note]
  ;; A later push can move a comment. Compare the line at the reviewed commit.
  (assoc (select-keys note [:path :side])
         :line (or (:original_line note) (:line note))
         :body (some-> (:body note) (str/replace #"\r\n?" "\n"))))

(defn- verify-inline
  "Compare the submitted pins, using original coordinates if a push moved the diff."
  [c {:keys [repo num]} {:keys [op sha comments]} id]
  (when id
    (let [actual (if (= :review op)
                   ;; The review's own comments endpoint returns null for line, original_line
                   ;; and side, so pick the review's comments from all those of the PR.
                   (filterv #(= id (:pull_request_review_id %))
                            (tg/paged c (str (pull-path repo num) "/comments")))
                   [(http/json! c {:path (str (pull-path repo nil) "/comments/" id)
                                   :omit-error-detail? true})])]
      ;; When a later push moves a comment, GitHub updates commit_id and line but keeps what
      ;; was posted in original_commit_id and original_line, so compare those when present.
      ;; Counting with frequencies means two identical comments need two matches.
      (and (every? #(= sha (or (:original_commit_id %) (:commit_id %))) actual)
           (or (= :review op) (= id (:id (first actual))))
           (= (frequencies (map (comp inline-signature inline-body) comments))
              (frequencies (map inline-signature actual)))))))

(defn- review-rows
  "An absent or malformed page cannot prove that the reviewer has no pending work.
  Save comment IDs page by page in case a later request fails."
  [c path & [receipt]]
  (tg/paged c path {}
            (fn [page]
              (when-not (and (sequential? page) (every? map? page))
                (u/fail! u/exit-conflict "GitHub did not return a review collection"))
              (when receipt
                (vswap! receipt update :comment-ids into (filter pos-int? (map :id page))))
              page)))

(defn- check-private-head! [c parsed {:keys [ref sha]}]
  (let [pr (rest-pull c parsed)]
    (when-not (and (= "open" (:state pr)) (= sha (get-in pr [:head :sha]))
                   (core/same-host? (str/trim ref) (:html_url pr)))
      (u/fail! u/exit-conflict "GitHub did not confirm the open pull request at the reviewed head"))))

(defn- pending-reviews [c parsed reviewer-id]
  (when-not (= reviewer-id (:id (review-user c)))
    (u/fail! u/exit-conflict "GitHub did not confirm the authenticated reviewer"))
  ;; A pending review belongs to the account and PR, even across pushes.
  (filterv (fn [{:keys [state user]}]
             (when (or (not (string? state)) (str/blank? state)
                       (and (= "PENDING" state) (not (pos-int? (:id user)))))
               (u/fail! u/exit-conflict "GitHub did not identify the review state or pending reviewer"))
             (and (= "PENDING" state) (= reviewer-id (:id user))))
           (review-rows c (review-path parsed))))

(defn- pending-review? [c parsed reviewer-id]
  (boolean (seq (pending-reviews c parsed reviewer-id))))

(defn- check-private-review! [c parsed {:keys [reviewer-id] :as plan}]
  (when (pending-review? c parsed reviewer-id)
    (u/fail! u/exit-conflict "You already have a pending GitHub review on this pull request"))
  (check-private-head! c parsed plan))

(defn- confirm-pending! [{:keys [review-id sha reviewer-id]} review]
  (when-not (and (pos-int? review-id) (= review-id (:id review))
                 (= reviewer-id (get-in review [:user :id]))
                 (= "PENDING" (:state review)) (nil? (:submitted_at review))
                 (or (nil? (:body review)) (= "" (:body review)))
                 (= sha (:commit_id review)))
    (u/fail! u/exit-manual "GitHub did not confirm the pending review, reviewer and commit")))

(defn- pending-comment
  "The review collection can omit line and side. Read that exact comment by ID
  instead of assuming pending comments appear in the PR's public conversation."
  [c {:keys [repo]} {:keys [reviewer-id sha review-id]} {:keys [id] :as row}]
  (let [note (if (and (:side row) (or (:original_line row) (:line row)))
               row
               (http/json! c {:path (str (pull-path repo nil) "/comments/" id)
                              :omit-error-detail? true}))]
    (when-not (and (= id (:id note)) (= reviewer-id (get-in note [:user :id]))
                   (= review-id (:pull_request_review_id note))
                   (= sha (or (:original_commit_id note) (:commit_id note))))
      (u/fail! u/exit-manual "GitHub did not confirm the comment owner, review and commit"))
    note))

(defn- pending-ids
  "Match pins in plan order. Consume each ID once, even for identical comments
  returned in a different order across pages."
  [expected notes]
  (let [by-pin (group-by inline-signature (sort-by :id notes))]
    (loop [[pin & more] (map inline-signature expected) remaining by-pin ids []]
      (if pin
        (if-let [note (first (get remaining pin))]
          (recur more (update remaining pin next) (conj ids (:id note)))
          (u/fail! u/exit-manual "GitHub did not confirm the pending comment text and positions"))
        ids))))

(defn- verify-pending! [c parsed plan receipt]
  (let [pins (mapv inline-body (:comments plan))
        review-url (str (review-path parsed) "/" (:review-id @receipt))
        rows (review-rows c (str review-url "/comments") receipt)]
    (when-not (= (count pins) (count rows) (count (set (:comment-ids @receipt))))
      (u/fail! u/exit-manual "GitHub did not return one unique ID per comment"))
    (let [notes (mapv #(pending-comment c parsed @receipt %) rows)]
      (vswap! receipt assoc :comment-ids (pending-ids pins notes)))
    ;; Check for a concurrent push or submission during the paged reads.
    (confirm-pending! @receipt (http/json! c {:path review-url :omit-error-detail? true}))
    (check-private-head! c parsed plan)
    @receipt))

(defn- reconcile-inline-review! [c {:keys [ref sha reviewer-id] :as plan} known]
  ;; A lost create response can leave no ID at all. Require a unique pending
  ;; review and every pin, even when some pages were already read successfully.
  (let [parsed (parse-ref ref)
        [review & others] (pending-reviews c parsed reviewer-id)
        receipt (volatile! {:ref (ref-key ref) :sha sha :reviewer-id reviewer-id
                            :review-id (or (:review-id known) (:id review)) :comment-ids []})]
    (when others (u/fail! u/exit-manual "Ambiguous pending GitHub reviews"))
    (confirm-pending! @receipt review)
    (let [actual (verify-pending! c parsed plan receipt)
          ids (:comment-ids known)]
      ;; Partial page IDs are in server order, unlike the final receipt.
      (when-not (and (= (count ids) (count (set ids))) (every? (set (:comment-ids actual)) ids))
        (u/fail! u/exit-manual "GitHub pending comment IDs changed"))
      actual)))

(defn- stage-inline-review!
  "Create a single private review. Keep the pinned revision and known IDs on
  uncertainty. Never retry a possibly accepted POST or alter an existing review."
  [c {:keys [ref sha reviewer-id comments text event checkpoint!] :as plan}]
  (let [{:keys [error] :as parsed} (parse-ref ref)
        path (review-path parsed)
        pins (mapv inline-body comments)
        receipt (volatile! {:ref (ref-key ref) :sha sha :reviewer-id reviewer-id
                            :review-id nil :comment-ids []})
        authorize! http/*before-write*]
    (when error (u/fail! u/exit-error error))
    (when-not (and (pos-int? reviewer-id) (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str sha))
                   (nil? text) (nil? event) (seq pins)
                   (every? (fn [{:keys [body path line]}]
                             (and (string? body) (not (str/blank? body))
                                  (string? path) (not (str/blank? path)) (pos-int? line))) pins))
      (u/fail! u/exit-error "private review needs a reviewer ID, full SHA and only resolved inline comments"))
    (try
      ;; Omit event entirely. GitHub interprets even COMMENT as immediate submission.
      ;; Recheck on a 429 retry too, with the caller's live gate check last.
      (let [review (binding [http/*before-write* (fn []
                                                   (check-private-review! c parsed plan)
                                                   (when authorize! (authorize!))
                                                   (when checkpoint! (checkpoint! :sending nil)))]
                     (http/json! c {:method :post :path path :omit-error-detail? true
                                    :body {:commit_id sha :comments pins}}))]
        (when (pos-int? (:id review))
          (vswap! receipt assoc :review-id (:id review))
          (when checkpoint! (checkpoint! :accepted @receipt)))
        (confirm-pending! @receipt review))
      (verify-pending! c parsed plan receipt)
      (catch Exception e
        ;; A rejected position is final. A 404 during read-back says nothing
        ;; about whether the earlier create succeeded.
        (when (or (:http/refused? (ex-data e))
                  (and (nil? (:review-id @receipt)) (writes/write-refused? e)))
          (throw e))
        (u/fail! u/exit-manual
                 (str "Check the pending GitHub review before retrying."
                      (when (and (u/exit-code e) (nil? (http/status-of e)))
                        (str " " (ex-message e))))
                 {:receipt @receipt :http/outcome-unknown? true})))))

(defn- confirm-no-checks!
  "Check the base repository for suites on the PR head, even for a fork PR."
  [c {:keys [repo]} detail]
  (let [sha (get-in (meta detail) [:merge :sha])
        path (str "/repos/" repo "/commits/" (http/enc sha) "/check-suites")
        suites (tg/paged c path {}
                         (fn [{:keys [check_suites]}]
                           (when-not (vector? check_suites)
                             (u/fail! u/exit-error "GitHub did not return the head's check suites"))
                           check_suites))]
    ;; Actions can queue a workflow or wait for approval before it has any check runs.
    ;; Other apps can leave empty queued suites that never produce a run.
    (when (some (fn [{:keys [app status conclusion latest_check_runs_count]}]
                  (or (= "github-actions" (:slug app))
                      (some? conclusion)
                      (not= "queued" status)
                      (not= 0 latest_check_runs_count)))
                suites)
      (u/fail! u/exit-error "GitHub reports check suites for the head; check the workflow status on GitHub"))))

(defn- merge-options
  "Account for repository auto-deletion and identify the source even for a fork."
  [_ detail opts]
  (let [{:keys [source-repo host-deletes-branch?]} (:merge (meta detail))
        source-branch (:source detail)
        delete? (boolean (or (:delete-source-branch opts) host-deletes-branch?))]
    (when (and delete? (not host-deletes-branch?)
               (or (str/blank? source-repo) (str/blank? source-branch)))
      (u/fail! u/exit-error "GitHub did not identify the source branch to delete"))
    {:method (if (:squash opts) "squash" "merge")
     :delete-source-branch delete? :host-deletes-branch? host-deletes-branch?
     :source-repo source-repo :source-branch source-branch}))

(defn- merge!
  "Merge the planned head, then conditionally delete that same revision of the branch."
  [c repo num {:keys [sha method delete-source-branch host-deletes-branch? source-repo source-branch]}]
  (let [result (http/json! c {:method :put :path (str (pull-path repo num) "/merge")
                              :body {:sha sha :merge_method method} :omit-error-detail? true})]
    (when-not (true? (:merged result))
      (u/fail! u/exit-error "GitHub did not accept the merge"))
    (if (and delete-source-branch (not host-deletes-branch?))
      (try
        (let [result (graphql! c "mutation($input: UpdateRefsInput!) {
                                    updateRefs(input:$input) { clientMutationId }
                                  }" {:input {:repositoryId source-repo
                                              :refUpdates [{:name (str "refs/heads/" source-branch)
                                                            :beforeOid sha
                                                            :afterOid (apply str (repeat (count sha) "0"))}]}})]
          (if (:updateRefs result) {} {:branch-error "GitHub did not confirm the deletion"}))
        (catch Exception e {:branch-error (ex-message e)}))
      {})))

(defn- apply-write!
  "Use the issues API for a conversation note and GraphQL for review threads."
  [c {:keys [repo num] :as parsed} {:keys [op thread text after event unapprove sha comments] :as plan}]
  (case op
    :merge (merge! c repo num plan)
    (:close :reopen) (do (http/json! c {:method :patch :path (pull-path repo num)
                                        :body {:state (if (= :close op) "closed" "open")}
                                        :omit-error-detail? true})
                         {})
    :note (if (seq comments)
            (write-inline! c parsed plan)
            (select-keys (http/json! c {:method :post
                                        :path (str "/repos/" repo "/issues/" num "/comments")
                                        :body {:body text} :omit-error-detail? true})
                         [:id]))
    :reply (mutation-id! c "addPullRequestReviewThreadReply"
                         "AddPullRequestReviewThreadReplyInput" :comment
                         {:pullRequestReviewThreadId thread :body text})
    :review (if (seq comments)
              (write-inline! c parsed plan)
              (submit-review! c parsed event text (:sha plan) nil))
    :approve (if unapprove
               (loop [[review & more] (own-approvals c parsed) dismissed []]
                 (if review
                   (let [error (try
                                 (http/json! c {:method :put
                                                :path (str (review-path parsed) "/" (:id review) "/dismissals")
                                                :body {:message "Approval withdrawn" :event "DISMISS"}
                                                :omit-error-detail? true})
                                 nil
                                 (catch Exception e
                                   (if (seq dismissed) (ex-message e) (throw e))))]
                     (if error
                       {:dismissed dismissed :review-error error}
                       (recur more (conj dismissed (:id review)))))
                   {:dismissed dismissed}))
               (do
                 ;; GitHub can accept reviews on older commits. Check the head again
                 ;; after planning, and keep the request pinned if a push races the check.
                 (when-not (= sha (get-in (rest-pull c parsed) [:head :sha]))
                   (u/fail! u/exit-conflict "the merge request head changed; review the new head before approving"))
                 (submit-review! c parsed "APPROVE" nil sha nil)))
    :resolve (let [[mutation input] (if after
                                      ["resolveReviewThread" "ResolveReviewThreadInput"]
                                      ["unresolveReviewThread" "UnresolveReviewThreadInput"])]
               (mutation-id! c mutation input :thread {:threadId thread}))))

(defn adapter
  "The GitHub git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))
        viewer (delay (core/viewer @c))]
    {:kind :github
     :parse-ref parse-ref
     :viewer (fn [] {:id (:id @viewer) :username (:login @viewer)})
     :review-activity (fn [ref]
                        ;; This read-only GraphQL query uses POST even inside
                        ;; a write preflight. Never recurse into that preflight.
                        ;; The raw response can include unsubmitted drafts.
                        (binding [http/*before-write* nil http/*recorder* nil]
                          (review-mr @c (:login @viewer) ref true)))
     :pending-review? (fn [ref id]
                        (binding [http/*recorder* nil] (pending-review? @c (parse-ref ref) id)))
     :refs (fn [text] (core/refs cfg text))
     :ref-key ref-key
     :mr-info (fn [ref] (fetch ref #(some-> (rest-pull @c %) ->mr)))
     :mr-diff (fn [ref opts] (fetch ref #(mr-diff @c % opts)))
     :review-commits (fn [ref sha]
                       (fetch ref (fn [{:keys [repo num] :as parsed}]
                                    (let [commits (tg/paged @c (str (pull-path repo num) "/commits"))]
                                      (check-head! @c parsed sha)
                                      (set (map :sha commits))))))
     :line-plan (fn [ref sha comments] (fetch ref #(line-plan @c % sha comments)))
     :check-inline-review! (fn [plan]
                             (binding [http/*recorder* nil]
                               (check-private-review! @c (parse-ref (:ref plan)) plan)))
     :reconcile-inline-review! (fn [plan known _sending?]
                                 (binding [http/*recorder* nil] (reconcile-inline-review! @c plan known)))
     :stage-inline-review! (fn [plan]
                             ;; Pending review responses contain private comment text.
                             (binding [http/*recorder* nil] (stage-inline-review! @c plan)))
     :verify-inline (fn [{:keys [ref] :as plan} {:keys [id]}]
                      (verify-inline @c (parse-ref ref) plan id))
     :mr-fields (fn [ref]
                  (fetch ref #(when-let [pr (rest-pull @c %)]
                                (assoc (->mr pr) :text (:body pr) :node-id (:node_id pr)
                                       :same-project? (and (= "open" (:state pr)) (some? (get-in pr [:head :repo :full_name]))
                                                           (= (get-in pr [:head :repo :full_name]) (get-in pr [:base :repo :full_name])))
                                       :sha (get-in pr [:head :sha])
                                       :target-sha (get-in pr [:base :sha])
                                       :source (get-in pr [:head :ref])
                                       :target (get-in pr [:base :ref])
                                       :assignees (mapv :login (:assignees pr))
                                       :reviewers (mapv :login (:requested_reviewers pr))))))
     :lookup-user (fn [username] (lookup-user @c username))
     :open-target (fn [repo source target] (open-target @c repo source target))
     :find-open-candidates (fn [repo source target] (find-open-candidates @c repo source target))
     :mr-find (fn [repo source state search] (find-mrs @c repo source state search))
     :mr-list (fn [repo state] (list-mrs @c repo state))
     :mr-detail (fn [ref & [_purpose]] (fetch ref #(detail @c %)))
     :mr-brief (fn [ref] (fetch ref #(brief @c viewer %)))
     :mr-show (fn [ref] (fetch ref #(when-let [pr (detail @c %)]
                                      (into pr (show-people @c %)))))
     :mr-checks (fn [ref] (fetch ref #(checks @c %)))
     :check-log (fn [check] (check-log @c check))
     :own-approval (fn [ref sha]
                     (fetch ref #(let [reviews (own-reviews @c %)
                                       latest (->> reviews
                                                   (filter (comp #{"APPROVED" "CHANGES_REQUESTED"} :state))
                                                   (sort-by :submitted_at)
                                                   last)]
                                   ;; Withdrawal still dismisses approvals superseded by later reviews.
                                   {:approved? (boolean (some (fn [review] (= "APPROVED" (:state review)))
                                                              reviews))
                                    :approved-head? (and (= "APPROVED" (:state latest))
                                                         (= sha (:commit_id latest)))})))
     :merge-options merge-options
     :confirm-no-checks! (fn [ref detail] (confirm-no-checks! @c (parse-ref ref) detail))
     :mr-threads (fn [ref] (fetch ref #(threads @c %)))
     :apply-write (fn [{:keys [op ref] :as plan}]
                    (case op
                      :open (open-pull! @c plan)
                      :edit (edit-pull! @c plan)
                      (apply-write! @c (parse-ref ref) plan)))
     :read-note (fn [ref id]
                  (let [{:keys [repo]} (parse-ref ref)
                        note (http/json! @c {:path (str "/repos/" repo "/issues/comments/" (http/enc id))
                                             :omit-error-detail? true})]
                    {:id (:id note) :text (:body note)}))
     :find-review (fn [ref sha text]
                    (some #(when (and (= sha (:commit_id %)) (= "COMMENTED" (:state %)) (= text (:body %))) (:id %))
                          (own-reviews @c (parse-ref ref))))
     :verify-review (fn [{:keys [ref event text unapprove sha]} {:keys [id]}]
                      (let [parsed (parse-ref ref)]
                        (if unapprove
                          (empty? (own-approvals @c parsed))
                          (when id
                            (let [review (http/json! @c {:path (str (review-path parsed) "/" id)
                                                         :omit-error-detail? true})]
                              (and (= id (:id review))
                                   (or (nil? sha) (= sha (:commit_id review)))
                                   (= (case event "COMMENT" "COMMENTED"
                                            "REQUEST_CHANGES" "CHANGES_REQUESTED" "APPROVED")
                                      (:state review))
                                   (or (nil? text)
                                       (= (str/replace text #"\r\n?" "\n")
                                          (some-> (:body review) (str/replace #"\r\n?" "\n"))))))))))
     :my-open-mrs (fn [] (my-open-mrs @c))
     :my-review-mrs (fn [] (my-review-mrs @c false))
     :review-candidates (fn [] (my-review-mrs @c true))}))
