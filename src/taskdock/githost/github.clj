(ns taskdock.githost.github
  "GitHub pull requests: live state, review threads and comment writes.

  Refs: `owner/repo/pull/123` or a full PR URL. `owner/repo#123` may be an issue or a PR (they
  share numbers); the views ask the issues API, and a ref that turns out to be a PR is looked up
  here (see taskdock.lookups).

  GraphQL supplies review thread IDs and resolution state, which REST review comments do not
  expose. Plain PR conversation comments come from the REST issue comments endpoint."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.http :as http]
            [taskdock.tickets.github :as tg]
            [taskdock.util :as u]))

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
  "The canonical form of a PR ref, `owner/repo#123`, so the URL and the short forms match."
  [ref]
  (let [{:keys [repo num]} (parse-ref ref)]
    (when repo (str repo "#" num))))

(defn ->mr
  "One GitHub pull request (from the pulls API) as the map `:mr-info`
  returns (see taskdock.githost.core)."
  [pr]
  {:ref (str (get-in pr [:base :repo :full_name]) "#" (:number pr))
   :state (cond (:merged_at pr) :merged (= "closed" (:state pr)) :closed :else :opened)
   :merged-at (:merged_at pr)
   :title (:title pr)
   :url (:html_url pr)
   :draft (boolean (:draft pr))
   :updated (:updated_at pr)})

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
      ;; GraphQL can return errors in HTTP 200. Keep request text out of diagnostics.
      :else (u/fail! u/exit-error "GitHub GraphQL query failed (check the token rights and server API version)"))))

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
  [initial more]
  (loop [{:keys [nodes pageInfo]} initial acc []]
    (let [acc (into acc nodes)]
      (if (:hasNextPage pageInfo)
        (recur (more (:endCursor pageInfo)) acc)
        acc))))

(def ^:private reviews-fields
  "latestOpinionatedReviews(first:100,after:$after) {
     nodes { state } pageInfo { hasNextPage endCursor }
   }")

(defn- detail
  "Normalize PR detail with the check rollup and latest opinionated review per reviewer."
  [c {:keys [repo num] :as parsed}]
  (let [fields (str "title state isDraft headRefName baseRefName author { login }
                     statusCheckRollup { state } mergeable url body
                     baseRef { refUpdateRule { requiredApprovingReviewCount } } "
                    reviews-fields)]
    (when-let [pr (pr-page c parsed fields nil)]
      (let [reviews (collect-pages (:latestOpinionatedReviews pr)
                                   #(:latestOpinionatedReviews (pr-page c parsed reviews-fields %)))]
        {:ref (str repo "#" num)
         :title (:title pr)
         :state (case (:state pr) "MERGED" :merged "CLOSED" :closed (if (:isDraft pr) :draft :opened))
         :source (:headRefName pr) :target (:baseRefName pr) :author (get-in pr [:author :login])
         :checks (some-> (get-in pr [:statusCheckRollup :state]) str/lower-case)
         :approvals {:given (count (filter #(= "APPROVED" (:state %)) reviews))
                     :required (get-in pr [:baseRef :refUpdateRule :requiredApprovingReviewCount])}
         :mergeability (case (:mergeable pr) "MERGEABLE" "mergeable" "CONFLICTING" "conflicts" "unknown")
         :url (:url pr) :description (:body pr)}))))

(def ^:private comment-fields
  "nodes { id body createdAt author { login } } pageInfo { hasNextPage endCursor }")

(defn- review-thread
  "Normalize one review thread, fetching additional comments only when it has more pages."
  [c {:keys [id isResolved path line originalLine comments]}]
  (let [query (str "query($id:ID!,$after:String) { node(id:$id) { ... on PullRequestReviewThread {
                      comments(first:100,after:$after) {" comment-fields "} } } }")
        notes (collect-pages comments #(get-in (graphql! c query {:id id :after %}) [:node :comments]))]
    {:id id :resolved isResolved :file path :line (or line originalLine)
     :notes (mapv (fn [n] {:id (:id n) :author (get-in n [:author :login])
                           :date (:createdAt n) :text (:body n)}) notes)}))

(defn- issue-comments
  "Read all plain PR comments from the REST issue comments endpoint."
  [c {:keys [repo num]}]
  (let [path (str "/repos/" repo "/issues/" num "/comments")]
    (loop [page 1 acc []]
      (let [r (http/request! c {:path path :query {:per_page 100 :page page}})
            acc (into acc (:body r))]
        ;; Use Link to detect more pages and keep requests on the configured API host.
        (if (str/includes? (get-in r [:headers "link"] "") "rel=\"next\"")
          (recur (inc page) acc)
          acc)))))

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
            (issue-comments c parsed)))))

(defn- fetch
  "Resolve a PR ref before making the request and handle an absent PR."
  [ref f]
  (let [{:keys [error] :as parsed} (parse-ref ref)]
    (if error
      {:ref ref :error error}
      (or (f parsed) {:ref ref :missing true}))))

(defn- thread-mutation!
  "Apply a thread mutation and return the ID from its payload."
  [c mutation input-type selection input]
  (let [query (str "mutation($input:" input-type "!) { " mutation "(input:$input) { "
                   (name selection) " { id } } }")
        id (get-in (graphql! c query {:input input}) [(keyword mutation) selection :id])]
    (when-not id
      (u/fail! u/exit-error "GitHub did not confirm the thread write"))
    {:id id}))

(defn- apply-write!
  "Use the issues API for a conversation note and GraphQL for review threads."
  [c {:keys [repo num]} {:keys [op thread text after]}]
  (case op
    :note (select-keys (http/json! c {:method :post
                                     :path (str "/repos/" repo "/issues/" num "/comments")
                                     :body {:body text} :omit-error-detail? true})
                       [:id])
    :reply (thread-mutation! c "addPullRequestReviewThreadReply"
                             "AddPullRequestReviewThreadReplyInput" :comment
                             {:pullRequestReviewThreadId thread :body text})
    :resolve (let [[mutation input] (if after
                                     ["resolveReviewThread" "ResolveReviewThreadInput"]
                                     ["unresolveReviewThread" "UnresolveReviewThreadInput"])]
               (thread-mutation! c mutation input :thread {:threadId thread}))))

(defn adapter
  "The GitHub git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))]
    {:kind :github
     :refs (fn [text] (core/refs cfg text))
     :ref-key ref-key
     :mr-info (fn [ref]
                (let [{:keys [repo num error]} (parse-ref ref)]
                  (if error
                    {:ref ref :error error}
                    (try
                      (->mr (http/json! @c {:path (str "/repos/" repo "/pulls/" num)}))
                      (catch Exception e
                        (if (http/not-found? e) {:ref ref :missing true} (throw e)))))))
     :mr-detail (fn [ref] (fetch ref #(detail @c %)))
     :mr-threads (fn [ref] (fetch ref #(threads @c %)))
     :apply-write (fn [{:keys [ref] :as plan}] (apply-write! @c (parse-ref ref) plan))
     :read-note (fn [ref id]
                  (let [{:keys [repo]} (parse-ref ref)
                        note (http/json! @c {:path (str "/repos/" repo "/issues/comments/" (http/enc id))
                                             :omit-error-detail? true})]
                    {:id (:id note) :text (:body note)}))
     ;; Search results are issue-shaped: no merged_at and no base repo, so the ref is rebuilt
     ;; from repository_url. Open PRs are never merged, so :opened is right.
     :my-open-mrs (fn []
                    (mapv (fn [it] (let [t (tg/->ticket it)]
                                     {:ref (:id t) :state :opened :title (:title it) :url (:html_url it)
                                      :draft (boolean (:draft it)) :updated (:updated_at it)}))
                          (tg/search-issues @c "is:pr is:open author:@me")))}))
