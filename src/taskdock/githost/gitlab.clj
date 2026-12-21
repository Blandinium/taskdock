(ns taskdock.githost.gitlab
  "GitLab merge requests: live state, discussions and writes.

  Refs: `project!123` (a short name from `:project-aliases`), `group/sub/project!123`, or a
  full MR URL (`https://gitlab.example.com/group/project/-/merge_requests/123`). A short name
  with no alias cannot be resolved; its lookup says so."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.http :as http]
            [taskdock.tickets.gitlab :as tg]
            [taskdock.util :as u]))

(defn- project-path
  "Resolve a GitLab project path or configured short alias."
  [cfg project]
  (or (when (re-matches #"[\w.-]+(?:/[\w.-]+)+" project) project)
      (get (:project-aliases cfg) project)))

(defn parse-ref
  "An MR ref -> {:project \"group/project\" :num 123}, or {:error why}."
  [cfg ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ p n] (re-matches #"https?://[^/]+/(.+?)/-/merge_requests/(\d+)/?" ref)]
          {:project p :num (parse-long n)})
        (when-let [[_ p n] (re-matches #"([\w.-]+(?:/[\w.-]+)*)!(\d+)" ref)]
          (if-let [project (project-path cfg p)]
            {:project project :num (parse-long n)}
            {:error (str "unknown project " p ": add it to :git-host :project-aliases")}))
        {:error (str "not a GitLab merge request ref: " ref)})))

(defn ref-key
  "The canonical form of an MR ref, `group/project!123`, so `server!12` and the MR's URL match."
  [cfg ref]
  (let [{:keys [project num]} (parse-ref cfg ref)]
    (when project (str project "!" num))))

(defn ->mr
  "One GitLab merge request as the map `:mr-info` returns (see
  taskdock.githost.core)."
  [mr]
  (with-meta
    {:ref (or (get-in mr [:references :full]) (str "!" (:iid mr)))
     :state (case (:state mr) "merged" :merged "closed" :closed :opened)
     :merged-at (:merged_at mr)
     :title (:title mr)
     :url (:web_url mr)
     :draft (boolean (or (:draft mr) (:work_in_progress mr)))
     :updated (:updated_at mr)}
    {:sha (:sha mr)}))

(defn- mr-path
  "The API path for a parsed merge request reference."
  [{:keys [project num]}]
  (str "/projects/" (http/enc project) "/merge_requests/" num))

(defn- fetch
  "Resolve a ref and map a missing MR to the adapter's lookup result."
  [cfg ref f]
  (let [{:keys [error] :as parsed} (parse-ref cfg ref)]
    (if error
      {:ref ref :error error}
      (try (f (mr-path parsed))
           (catch Exception e
             (if (http/not-found? e) {:ref ref :missing true} (throw e)))))))

(defn- approvals
  "Read approval counts when the GitLab edition and token expose them."
  [c path]
  (try
    (http/json! c {:path (str path "/approvals")})
    (catch Exception e
      (when-not (#{403 404} (http/status-of e)) (throw e)))))

(defn- own-approval
  "Read the authenticated user's approval independently of the MR's approval rules."
  [c path]
  (let [approved (:user_has_approved (http/json! c {:path (str path "/approvals")}))]
    (when-not (boolean? approved)
      (u/fail! u/exit-error "GitLab did not report the authenticated user's approval"))
    approved))

(defn- assignees
  "Read assignee usernames, including the single-assignee field on older hosts."
  [mr]
  (mapv :username (or (:assignees mr) (some-> (:assignee mr) vector))))

(defn- reviewer-rows
  "Read review states when the host exposes them."
  [c path]
  (try
    (tg/paged c (str path "/reviewers") {})
    (catch Exception e
      (when-not (#{403 404} (http/status-of e)) (throw e)))))

(defn- reviewers
  "List assigned reviewers with their states. Approval data can fill in missing states."
  [c path mr approval]
  (if (seq (:reviewers mr))
    (let [states (into {} (map (juxt (comp :id :user) :state)) (reviewer-rows c path))
          approved (into #{} (keep (comp :id :user)) (:approved_by approval))]
      (mapv (fn [{:keys [id username]}]
              {:username username
               :state (if-let [state (get states id)]
                        (keyword (str/replace state "_" "-"))
                        (if (contains? approved id) :approved :unknown))})
            (:reviewers mr)))
    []))

(defn- detail
  "Normalize the detailed MR response and its approvals."
  [c path people?]
  (let [mr (http/json! c {:path path})
        m (->mr mr)
        status (:detailed_merge_status mr)
        approval (approvals c path)
        {:keys [approvals_left approvals_required approved]} approval
        ;; CE omits rule counts. Its detailed status still accounts for host merge policy.
        approved? (cond
                    (= "not_approved" status) false
                    (number? approvals_left) (zero? approvals_left)
                    (number? approvals_required) (or (zero? approvals_required) (true? approved))
                    :else (or (true? approved) (= "mergeable" status)))
        ;; Without rule counts, name what confirmed the approval.
        approval-basis (when (and approved? (not (number? approvals_left))
                                  (not (number? approvals_required)))
                         (if (true? approved) "approved flag" (str "merge status " status)))
        fields (assoc m
                      :state (case (:state mr)
                               "opened" (if (:draft m) :draft :opened)
                               "closed" :closed
                               "merged" :merged
                               :unknown)
                      :source (:source_branch mr) :target (:target_branch mr)
                      :author (get-in mr [:author :username])
                      :checks (get-in mr [:head_pipeline :status])
                      :approvals (when approval
                                   {:given (some-> (:approved_by approval) count) :required approvals_required})
                      :mergeability (cond
                                      (or (:has_conflicts mr) (= "conflict" status)) "conflicts"
                                      status status
                                      (= "can_be_merged" (:merge_status mr)) "mergeable")
                      :description (:description mr))]
    (with-meta
      (cond-> fields
        people? (assoc :assignees (assignees mr) :reviewers (reviewers c path mr approval)))
      {:merge {:sha (:sha mr) :approved? approved? :approval-basis approval-basis
               :pipeline (:head_pipeline mr)
               :ready? (or (= "mergeable" status)
                           (and (nil? status) (= "can_be_merged" (:merge_status mr))))
               :squash (:squash mr) :delete-default (:should_remove_source_branch mr)
               :force-delete (:force_remove_source_branch mr)}})))

(defn- pipeline-at-head?
  "Match the tested SHA to the source head, including GitLab's synthetic merge commits."
  [c project-path num head {:keys [sha ref]}]
  (or (= head sha)
      (when (and (not (str/blank? sha))
                 (#{(str "refs/merge-requests/" num "/merge")
                    (str "refs/merge-requests/" num "/train")} ref))
        (try
          (let [commit (http/json! c {:path (str project-path "/repository/commits/" (http/enc sha))
                                     :omit-error-detail? true})]
            (some #{head} (:parent_ids commit)))
          (catch Exception e
            (when-not (http/not-found? e) (throw e)))))))

(defn- merge-options
  "Resolve project policy so the draft and request describe the same merge."
  [c cfg ref detail opts]
  (let [{:keys [project num]} (parse-ref cfg ref)
        project-path (str "/projects/" (http/enc project))
        {:keys [sha pipeline squash delete-default force-delete]} (:merge (meta detail))
        ;; The asynchronous pipeline pointer can still refer to the previous branch head.
        _ (when-not (pipeline-at-head? c project-path num sha pipeline)
            (u/fail! u/exit-error "the passing pipeline does not match the merge request head"))
        {:keys [merge_method squash_option remove_source_branch_after_merge]}
        (http/json! c {:path project-path :omit-error-detail? true})
        squash? (case squash_option
                  "always" true
                  "never" (do (when (:squash opts)
                                (u/fail! u/exit-error "the GitLab project disallows squashing"))
                              false)
                  (boolean (or (:squash opts) squash)))]
    {:method (str (case merge_method
                    "merge" "merge commit"
                    "rebase_merge" "semi-linear merge commit"
                    "ff" "fast-forward"
                    "GitLab project default")
                  (when squash? " with squash"))
     :squash squash?
     :delete-source-branch (boolean (or (:delete-source-branch opts) force-delete
                                        (if (nil? delete-default)
                                          remove_source_branch_after_merge delete-default)))}))

(defn- merge!
  "Ask GitLab to merge only the head observed during planning."
  [c path {:keys [sha squash delete-source-branch]}]
  (http/json! c {:method :put :path (str path "/merge") :omit-error-detail? true
                 :body {:sha sha :squash squash :should_remove_source_branch delete-source-branch}})
  {})

(defn- thread
  "Normalize a discussion, using its diff note to locate the thread."
  [{:keys [id notes individual_note]}]
  (let [resolvable (filter :resolvable notes)
        {:keys [new_path old_path new_line old_line]} (some :position notes)]
    (with-meta
      {:id id :resolved (when (seq resolvable) (every? :resolved resolvable))
       :file (if (and old_line (nil? new_line)) old_path (or new_path old_path))
       :line (or new_line old_line)
       :notes (mapv (fn [n] {:id (:id n) :author (get-in n [:author :username])
                             :date (:created_at n) :text (:body n)}) notes)}
      ;; GitLab also has discussions that accept replies but cannot be resolved.
      {:individual-note individual_note})))

(def ^:private draft-prefix #"(?i)^(?:\[(?:draft|wip)\]|\((?:draft|wip)\)|(?:draft|wip):)\s*")

(defn- normalize-text
  "Match GitLab's QuickActions::Extractor: remove CRs and use rstrip, preserving leading whitespace."
  [text]
  (-> text (str/replace "\r" "") (str/replace #"[ \t\n\f\x0B\x00]+\z" "")))

(defn- mr-fields
  "Read editable fields, treating GitLab's title prefix as draft state."
  [mr]
  (assoc (->mr mr) :title (str/replace-first (:title mr) draft-prefix "")
         :text (:description mr) :source (:source_branch mr) :target (:target_branch mr)
          :assignees (assignees mr)
         :reviewers (mapv :username (:reviewers mr))))

(defn- lookup-user
  "Match only an exact GitLab username and keep the ID needed for writes."
  [c username]
  (some (fn [user]
          (when (and (:id user) (:username user)
                     (= (str/lower-case username) (str/lower-case (:username user))))
            (select-keys user [:id :username])))
        (tg/users-by-username c username)))

(defn- open-target
  "Resolve the project and check for an existing same-project MR on these branches."
  [c cfg repo source target]
  (let [project (or (project-path cfg repo)
                    (u/fail! u/exit-error "give --repo as a GitLab project path or configured alias"))
        path (str "/projects/" (http/enc project))
        info (http/json! c {:path path})
        target (or target (:default_branch info))]
    (when (str/blank? target)
      (u/fail! u/exit-error (str "no default branch for " project "; give --target")))
    {:repo project :target target
     :existing (some #(when (= (:id info) (:source_project_id %) (:target_project_id %))
                        (or (get-in % [:references :full]) (str project "!" (:iid %))))
                     (tg/paged c (str path "/merge_requests")
                               {:scope "all" :state "opened" :source_branch source :target_branch target}))}))

(defn- title-body
  "Encode GitLab draft state only when the title or draft state changes."
  [fields {:keys [title draft]}]
  (when (or (contains? fields :title) (contains? fields :draft))
    {:title (str (when (get fields :draft draft) "Draft: ") (get fields :title title))}))

(defn- apply-fields!
  "Create or edit an MR using GitLab's title-based draft state."
  [c cfg {:keys [op repo ref source target fields current people]}]
  (let [opening? (= :open op)
        path (if opening? (str "/projects/" (http/enc repo) "/merge_requests")
                 (mr-path (parse-ref cfg ref)))
        body (cond-> (merge (when opening? {:source_branch source :target_branch target})
                            (title-body fields current))
               (contains? fields :text) (assoc :description (:text fields))
               (:assignees people) (assoc :assignee_ids (mapv :id (:assignees people)))
               (:reviewers people) (assoc :reviewer_ids (mapv :id (:reviewers people))))
        mr (http/json! c {:method (if opening? :post :put) :path path
                          :body body :omit-error-detail? true})]
    {:ref (or ref (get-in mr [:references :full]) (str repo "!" (:iid mr))) :url (:web_url mr)}))

(defn- apply-write!
  "Send a note, reply or resolution to the MR endpoint selected by the plan."
  [c path {:keys [op thread text after]}]
  (let [discussion (when thread (str path "/discussions/" (http/enc thread)))
        request (case op
                  :note {:method :post :path (str path "/notes") :body {:body text}}
                  :reply {:method :post :path (str discussion "/notes") :body {:body text}}
                  :resolve {:method :put :path discussion :query {:resolved after}})
        result (http/json! c (assoc request :omit-error-detail? true))]
    {:id (:id result)}))

(defn- graphql
  "Use the same credentials for GitLab's GraphQL API and suppress server error bodies."
  [c query variables]
  (let [token (get-in c [:headers "PRIVATE-TOKEN"])
        client (cond-> (update c :base str/replace #"/v4$" "")
                 token (update :headers #(-> %
                                             (dissoc "PRIVATE-TOKEN")
                                             (assoc "Authorization" (str "Bearer " token)))))]
    (http/json! client {:method :post :path "/graphql" :body {:query query :variables variables}
                        :omit-error-detail? true})))

(defn- request-changes-supported?
  "Check the live schema since older and Community Edition hosts may omit the mutation."
  [c]
  (try
    (let [result (graphql c "{ __type(name: \"MergeRequestRequestChangesInput\") { name } }" {})]
      (when-not (and (contains? (:data result) :__type) (empty? (:errors result)))
        (u/fail! u/exit-error "GitLab could not check support for requesting changes"))
      (some? (get-in result [:data :__type])))
    (catch Exception e
      (if (http/not-found? e) false (throw e)))))

(defn- request-changes!
  "Record the review status separately from the REST note, which carries the text."
  [c {:keys [project num]}]
  (let [response (graphql c "mutation($input: MergeRequestRequestChangesInput!) {
                               mergeRequestRequestChanges(input: $input) { errors mergeRequest { id } }
                             }" {:input {:projectPath project :iid (str num)}})
        {:keys [errors mergeRequest]} (get-in response [:data :mergeRequestRequestChanges])]
    (cond
      (and (:id mergeRequest) (empty? errors) (empty? (:errors response))) {}
      (some #(re-find #"(?i)not (enabled|available|supported)|licen[cs]e" %)
            (concat errors (keep :message (:errors response))))
      {:note-only true}
      :else {:review-error "GitLab rejected the request-changes status"})))

(defn- change-request-status
  "Read back the user's change request across pages, or return :unavailable."
  [c {:keys [project num]}]
  (loop [after nil, seen #{}]
    ;; This query follows an accepted mutation. Transport and decoding errors leave
    ;; the review status unknown, just like missing data in a GraphQL response.
    (let [result (try
                   (graphql c "query($project: ID!, $iid: String!, $after: String) {
                              currentUser { id }
                              project(fullPath: $project) { mergeRequest(iid: $iid) {
                                changeRequesters(first: 100, after: $after) {
                                  nodes { id } pageInfo { hasNextPage endCursor }
                                }
                              } }
                            }" {:project project :iid (str num) :after after})
                   (catch Exception _ nil))
          id (get-in result [:data :currentUser :id])
          {:keys [nodes pageInfo]} (get-in result [:data :project :mergeRequest :changeRequesters])
          {:keys [hasNextPage endCursor]} pageInfo]
      (cond
        (or (seq (:errors result)) (not (string? id)) (not (vector? nodes))) :unavailable
        (some #(= id (:id %)) nodes) true
        (not-every? #(string? (:id %)) nodes) :unavailable
        (false? hasNextPage) false
        (and (true? hasNextPage) (string? endCursor) (not (contains? seen endCursor)))
        (recur endCursor (conj seen endCursor))
        :else :unavailable))))

(defn- review!
  "Post the text once, retaining its receipt if setting the status fails."
  [c parsed {:keys [event note-only] :as plan}]
  (let [receipt (apply-write! c (mr-path parsed) (assoc plan :op :note))]
    (if (and (= event "REQUEST_CHANGES") (not note-only))
      (try
        (merge receipt (request-changes! c parsed))
        (catch Exception e
          (assoc receipt :review-error (ex-message e))))
      (assoc receipt :note-only note-only))))

(defn- reviewer-state
  "Read the assigned user's review state when the host exposes it."
  [c id {:keys [project_id iid]}]
  (let [rows (reviewer-rows c (mr-path {:project project_id :num iid}))
        reviewer (some #(when (= id (get-in % [:user :id])) %) rows)]
    (case (:state reviewer)
      ("unreviewed" "review_started") :requested
      ("reviewed" "requested_changes" "approved" "unapproved") :reviewed
      :unknown)))

(defn- my-review-mrs
  "List open MRs assigned for review to the authenticated user."
  [c]
  (let [id (:id (http/json! c {:path "/user"}))]
    (when-not id
      (u/fail! u/exit-error "GitLab did not identify the authenticated user"))
    (let [mrs (tg/paged c "/merge_requests" {"scope" "all" "state" "opened" "reviewer_id" id})]
      (mapv (fn [m]
              (if (http/failed? m) (throw (:ex m)) m))
            (http/pmap-pool #(assoc (->mr %) :review-state (reviewer-state c id %)) mrs)))))

(defn adapter
  "The GitLab git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))]
    {:kind :gitlab
     :validate-text tg/validate-text
     :normalize-text normalize-text
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (ref-key cfg ref))
     :mr-info (fn [ref] (fetch cfg ref #(->mr (http/json! @c {:path %}))))
     :mr-fields (fn [ref] (fetch cfg ref #(mr-fields (http/json! @c {:path %}))))
     :lookup-user (fn [username] (lookup-user @c username))
     :open-target (fn [repo source target] (open-target @c cfg repo source target))
     :validate-title (fn [title]
                       (when (re-find draft-prefix title)
                         (u/fail! u/exit-error "use --draft or --ready to set GitLab draft status")))
     :mr-detail (fn [ref] (fetch cfg ref #(detail @c % false)))
     :mr-show (fn [ref] (fetch cfg ref #(detail @c % true)))
     :own-approval (fn [ref _sha]
                     (fetch cfg ref #(let [approved (own-approval @c %)]
                                       {:approved? approved :approved-head? approved})))
     :merge-options (fn [ref detail opts] (merge-options @c cfg ref detail opts))
     ;; The head pipeline pointer lags a push: until it moves, its status is the old head's.
     :checks-at-head? (fn [ref detail]
                        (let [{:keys [project num]} (parse-ref cfg ref)
                              {:keys [sha pipeline]} (:merge (meta detail))]
                          (boolean (pipeline-at-head? @c (str "/projects/" (http/enc project))
                                                      num sha pipeline))))
     :mr-threads (fn [ref]
                   (fetch cfg ref #(mapv thread (tg/paged @c (str % "/discussions") {}))))
     :request-changes-supported? (fn [] (request-changes-supported? @c))
     :apply-write (fn [{:keys [op ref unapprove sha] :as plan}]
                    (case op
                      (:open :edit) (apply-fields! @c cfg plan)
                      :merge (merge! @c (mr-path (parse-ref cfg ref)) plan)
                      :review (review! @c (parse-ref cfg ref) plan)
                      :approve (do (http/json! @c (cond-> {:method :post :omit-error-detail? true
                                                          :path (str (mr-path (parse-ref cfg ref))
                                                                     (if unapprove "/unapprove" "/approve"))}
                                                   (not unapprove) (assoc :body {:sha sha})))
                                   {})
                      (apply-write! @c (mr-path (parse-ref cfg ref)) plan)))
     :verify-review (fn [{:keys [op ref event unapprove]} {:keys [note-only review-error]}]
                      (let [parsed (parse-ref cfg ref)]
                        (if (= :approve op)
                          (= (not unapprove) (own-approval @c (mr-path parsed)))
                          (or note-only review-error (= event "COMMENT") (change-request-status @c parsed)))))
     :read-note (fn [ref id]
                  (fetch cfg ref #(let [note (http/json! @c {:path (str % "/notes/" (http/enc id))
                                                            :omit-error-detail? true})]
                                    {:id (:id note) :text (:body note)})))
     :my-open-mrs (fn [] (mapv ->mr (tg/paged @c "/merge_requests" {"scope" "created_by_me" "state" "opened"})))
     :my-review-mrs (fn [] (my-review-mrs @c))}))
