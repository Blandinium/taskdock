(ns taskdock.githost.gitlab
  "GitLab merge requests: live state, discussions and writes.

  Refs: `project!123`, `group/sub/project!123`, or a full MR URL. Configured aliases work
  offline. Live lookups can also find a project by its exact slug."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.githost.diff :as diff]
            [taskdock.githost.review :as review]
            [taskdock.http :as http]
            [taskdock.tickets.gitlab :as tg]
            [taskdock.util :as u]
            [taskdock.writes :as writes]))

(def ^:private full-project #"[\w.-]+(?:/[\w.-]+)+")

(defn- project-path
  "Resolve a GitLab project path or configured short alias."
  [cfg project]
  (or (re-matches full-project project)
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
            {:slug p :num (parse-long n)
             :error (str "unknown project " p " offline. Give the full ref or set :git-host :project-aliases")}))
        {:error (str "not a GitLab merge request ref: " ref)})))

(defn ref-key
  "The canonical form of an MR ref, `group/project!123`, so `server!12` and the MR's URL match."
  [cfg ref]
  (let [{:keys [project num]} (parse-ref cfg ref)]
    (when project (str project "!" num))))

(def ^:private project-search-pages
  "Pages of 100 projects to read for one short name. gitlab.com has thousands of public
  matches for a common name, read one page after another."
  5)

(defn- find-projects
  "Projects that match slug, from the configured namespace only when there is one. That is
  usually a group, but it can also be a user, which GitLab serves from another endpoint."
  [c namespace slug]
  (let [search #(tg/paged c %1 (merge {:search slug :simple true} %2) {:max-pages project-search-pages})
        search-in (fn [path params]
                    (try (search path params)
                         (catch Exception e (when-not (http/not-found? e) (throw e)))))]
    (if namespace
      (or (search-in (str "/groups/" (http/enc namespace) "/projects")
                     {:include_subgroups true :with_shared false})
          (when-not (str/includes? namespace "/")
            (search-in (str "/users/" (http/enc namespace) "/projects") {})))
      (search "/projects" {}))))

(defn- search-project
  "GitLab searches names and descriptions too. Check the last path component of every match
  before deciding that a visible project is unique."
  [c {:keys [project-namespace]} slug]
  (let [projects (find-projects c project-namespace slug)
        paths (into (sorted-set)
                    (for [{:keys [path_with_namespace]} projects
                          :when (and (string? path_with_namespace)
                                     (re-matches full-project path_with_namespace)
                                     (str/ends-with? path_with_namespace (str "/" slug))
                                     (or (nil? project-namespace)
                                         (str/starts-with? path_with_namespace (str project-namespace "/"))))]
                      path_with_namespace))]
    (if (:truncated? (meta projects))
      ;; A project on a page we did not read could have the same slug.
      {:error (str "too many GitLab projects match " slug " to find it by its short name. Give the full ref or set "
                   ":git-host :project-aliases" (when-not project-namespace " or :project-namespace"))}
      (case (count paths)
        0 {:error (str "unknown project " slug ": no visible GitLab project with that exact slug"
                       (when project-namespace (str " under " project-namespace))
                       ". Give the full ref or set :git-host :project-aliases")}
        1 {:project (first paths)}
        {:error (str "ambiguous GitLab project " slug ": " (str/join ", " paths)
                     ". Give the full ref or set :git-host :project-aliases")}))))

(defn- resolve-ref
  "Look up unconfigured short names only when the caller provides a live search."
  [cfg search ref]
  (let [{:keys [slug num] :as parsed} (parse-ref cfg ref)]
    (if (and slug search)
      (assoc (search slug) :slug slug :num num)
      parsed)))

(defn- pin-ref!
  "Pin a discovered project. Keep explicit refs intact, including URLs for the write host check."
  [cfg search ref offline?]
  (let [{:keys [slug project num error]} (resolve-ref cfg (when-not offline? search) ref)]
    (when error (u/fail! u/exit-error error))
    (if slug (str project "!" num) ref)))

(defn ->mr
  "One GitLab merge request as the map `:mr-info` returns (see
  taskdock.githost.core)."
  [mr & [c]]
  (with-meta
    {:ref (or (get-in mr [:references :full]) (str "!" (:iid mr)))
     :state (case (:state mr) "merged" :merged "closed" :closed :opened)
     :merged-at (:merged_at mr)
     :title (:title mr)
     :url (tg/web-url c (:web_url mr))
     :draft (boolean (or (:draft mr) (:work_in_progress mr)))
     :updated (:updated_at mr)}
    {:sha (:sha mr) :reviewers (:reviewers mr)
     :author-id (get-in mr [:author :id]) :author (get-in mr [:author :username])
     :source (:source_branch mr) :target (:target_branch mr)
     :conflicts (or (:has_conflicts mr) (= "conflict" (:detailed_merge_status mr)))}))

(defn- mr-path
  "The API path for a parsed merge request reference."
  [{:keys [project num]}]
  (str "/projects/" (http/enc project) "/merge_requests/" num))

(defn- fetch
  "Map a missing MR to the adapter's lookup result. Some GitLab responses omit references.full."
  [{:keys [project num error] :as parsed} ref f]
  (if error
    {:ref ref :error error}
    (try
      (let [result (f (mr-path parsed))]
        (if (some-> (:ref result) (str/starts-with? "!"))
          (assoc result :ref (str project "!" num))
          result))
      (catch Exception e
        (if (http/not-found? e) {:ref ref :missing true} (throw e))))))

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
  [c path mr get-approval]
  (if (seq (:reviewers mr))
    (let [states (into {} (map (juxt (comp :id :user) :state)) (reviewer-rows c path))
          approved (delay (into #{} (keep (comp :id :user)) (:approved_by (get-approval))))]
      (mapv (fn [{:keys [id username]}]
              {:username username
               :state (if-let [state (get states id)]
                        (keyword (str/replace state "_" "-"))
                        (if (contains? @approved id) :approved :unknown))})
            (:reviewers mr)))
    []))

;; Tests can exercise the full retry schedule without sleeping.
(def ^:dynamic *sleep!* (fn [ms] (Thread/sleep (long ms))))

(defn- pending-mergeability?
  "Older hosts may supply only merge_status. A detailed status takes precedence."
  [mr]
  (and (= "opened" (:state mr))
       (not (:has_conflicts mr))
       (contains? #{"unchecked" "checking"} (or (:detailed_merge_status mr) (:merge_status mr)))))

(defn- retry-mergeability
  "Keep the last pending response if time runs out. Surface other errors, including
  rate limits, without waiting out Retry-After inside the short retry window."
  [c path timeout-ms]
  (when (pos? timeout-ms)
    (binding [http/*max-retries* 0]
      (try
        (http/json! c {:path path :timeout-ms timeout-ms})
        (catch clojure.lang.ExceptionInfo e
          (when-not (:http/timeout? (ex-data e)) (throw e)))))))

(defn- read-mergeability
  "The first GET can start GitLab's check. Retry just that GET, keeping the whole
  latest response so a change of head or state also reaches the merge guards."
  [c path purpose]
  (let [deadline (+ (System/nanoTime) 3000000000)
        remaining-ms #(quot (- deadline (System/nanoTime)) 1000000)]
    (loop [mr (http/json! c {:path path})
           [delay-ms & more] (when (#{:show :merge} purpose) [400 800 1200])]
      (if (and delay-ms (pending-mergeability? mr) (< delay-ms (remaining-ms)))
        (do
          (*sleep!* delay-ms)
          (if-let [latest (retry-mergeability c path (remaining-ms))]
            (recur latest more)
            mr))
        mr))))

(defn- pipeline-match
  "Distinguish a stale pipeline from one whose synthetic commit cannot be verified."
  [c project-path num head {:keys [sha ref] :as pipeline}]
  (cond
    (nil? pipeline) :absent
    (or (str/blank? head) (str/blank? sha)) :unknown
    (= head sha) :current
    (#{(str "refs/merge-requests/" num "/merge")
       (str "refs/merge-requests/" num "/train")} ref)
    (try
      (let [commit (http/json! c {:path (str project-path "/repository/commits/" (http/enc sha))
                                  :omit-error-detail? true})]
        (if-let [parents (:parent_ids commit)]
          (if (some #{head} parents) :current :stale)
          :unknown))
      (catch Exception e
        (if (#{403 404} (http/status-of e)) :unknown (throw e))))
    :else :stale))

(defn- displayed-checks
  "GitLab can still point at the previous pipeline while CI queues the new head."
  [c path {:keys [sha head_pipeline] :as mr}]
  (when (contains? mr :head_pipeline)
    (let [[project-path num] (str/split path #"/merge_requests/")
          pipeline-path (if-let [id (:project_id head_pipeline)] (str "/projects/" id) project-path)]
      (case (pipeline-match c pipeline-path num sha head_pipeline)
        :current (:status head_pipeline)
        :unknown "unknown"
        "none yet"))))

(defn- mr-status [c mr checks]
  (let [m (->mr mr c)
        status (:detailed_merge_status mr)]
    (assoc m
           :state (case (:state mr)
                    "opened" (if (:draft m) :draft :opened)
                    "closed" :closed
                    "merged" :merged
                    :unknown)
           :target (:target_branch mr)
           :checks checks
           :mergeability (cond
                           (or (:has_conflicts mr) (= "conflict" status)) "conflicts"
                           status status
                           (pending-mergeability? mr) (:merge_status mr)
                           (= "can_be_merged" (:merge_status mr)) "mergeable"))))

(defn- detail
  "Normalize the detailed MR response and its approvals."
  [c path purpose]
  (let [mr (read-mergeability c path purpose)
        status (:detailed_merge_status mr)
        pending? (pending-mergeability? mr)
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
        ;; Merge validates the raw pipeline separately. Wait must also display only head results.
        checks (cond
                 (= :merge purpose) (get-in mr [:head_pipeline :status])
                 (or (= :show purpose) (:head_pipeline mr)) (displayed-checks c path mr))
        fields (assoc (mr-status c mr checks)
                      :source (:source_branch mr)
                      :author (get-in mr [:author :username])
                      :approvals (when approval
                                   {:given (some-> (:approved_by approval) count) :required approvals_required})
                      :description (:description mr))]
    (with-meta
      (cond-> fields
        (= :show purpose) (assoc :assignees (assignees mr) :reviewers (reviewers c path mr (constantly approval)))
        (and purpose pending?) (assoc :mergeability-hint "Run the command again shortly."))
      {:merge {:sha (:sha mr) :approved? approved? :approval-basis approval-basis
               :pipeline (:head_pipeline mr)
               :no-checks? (and (contains? mr :head_pipeline) (nil? (:head_pipeline mr))
                                (nil? (:pipeline mr)))
               :status-source (select-keys mr [:sha :source_project_id :target_project_id :project_id])
               :ready? (or (= "mergeable" status)
                           (and (nil? status) (= "can_be_merged" (:merge_status mr))))
               :squash (:squash mr) :delete-default (:should_remove_source_branch mr)
               :force-delete (:force_remove_source_branch mr)}})))

(defn- commit-statuses
  "Read commit statuses from the source project, or return nil if the source commit is not visible."
  [c project-path {:keys [sha source_project_id target_project_id project_id]} query]
  (when sha
    (let [path (if source_project_id (str "/projects/" source_project_id) project-path)
          fork? (and source_project_id (not= source_project_id (or target_project_id project_id)))]
      (try
        (tg/paged c (str path "/repository/commits/" (http/enc sha) "/statuses") query)
        (catch Exception e
          ;; The target project can expose the merge request even if the fork is private or gone.
          (when-not (and fork? (#{403 404} (http/status-of e)))
            (throw e)))))))

(defn- checks
  "List jobs in the current head pipeline and external statuses on the source commit."
  [c {:keys [project num] :as parsed} ref]
  (let [{:keys [sha head_pipeline] :as mr}
        (fetch parsed ref #(http/json! c {:path %}))]
    (if (or (:error mr) (:missing mr))
      mr
      (let [project-path (str "/projects/" (http/enc project))
            pipeline-path (str "/projects/" (or (:project_id head_pipeline) (http/enc project)))
            match (pipeline-match c pipeline-path num sha head_pipeline)
            pipeline (when (and (= :current match) (:id head_pipeline)) head_pipeline)
            jobs (when pipeline
                   (tg/paged c (str pipeline-path "/pipelines/" (:id pipeline) "/jobs") {}))
            statuses (commit-statuses c project-path mr {"stage" "external" "ref" (:source_branch mr)})
            job-ids (into #{} (map :id) jobs)
            rows (into (mapv (fn [{:keys [id name status web_url]}]
                               (with-meta {:id (str id) :name name :state status :url (tg/web-url c web_url)}
                                 {:trace (str pipeline-path "/jobs/" id "/trace")}))
                             jobs)
                       (for [{:keys [id name status target_url]} statuses
                             :when (not (job-ids id))]
                         ;; Another service's own link, which can share GitLab's host name.
                         {:id (str id) :name name :state status :url target_url}))
            checks (if (and pipeline (empty? rows))
                     [{:id (str "pipeline:" (:id pipeline)) :name "pipeline"
                       :state (:status pipeline) :url (tg/web-url c (:web_url pipeline))}]
                     rows)]
        ;; Keep partial results in the usual array format even when the fork is private.
        (with-meta checks {:statuses-unavailable? (nil? statuses)
                           :pipeline-unverified? (= :unknown match)})))))

(defn- confirm-no-checks!
  "Check for commit statuses outside the merge request pipeline."
  [c {:keys [project]} detail]
  (let [source (get-in (meta detail) [:merge :status-source])
        statuses (commit-statuses c (str "/projects/" (http/enc project)) source {})]
    (cond
      (nil? statuses) (u/fail! u/exit-error "could not confirm the head has no commit statuses")
      (seq statuses) (u/fail! u/exit-error "the head has commit statuses; wait for its checks to pass"))))

(defn- merge-options
  "Resolve project policy so the draft and request describe the same merge."
  [c cfg ref detail opts]
  (let [{:keys [project num]} (parse-ref cfg ref)
        project-path (str "/projects/" (http/enc project))
        {:keys [sha pipeline squash delete-default force-delete]} (:merge (meta detail))
        ;; The asynchronous pipeline pointer can still refer to the previous branch head.
        _ (when-not (or (:no-checks opts) (= :current (pipeline-match c project-path num sha pipeline)))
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
  [{:keys [id notes]}]
  (let [resolvable (filter :resolvable notes)
        {:keys [new_path old_path new_line old_line]} (some :position notes)]
    {:id id :resolved (when (seq resolvable) (every? :resolved resolvable))
     :file (if (and old_line (nil? new_line)) old_path (or new_path old_path))
     :line (or new_line old_line)
     :notes (mapv (fn [n] {:id (:id n) :author (get-in n [:author :username])
                           :date (:created_at n) :text (:body n)
                           :system (boolean (:system n))}) notes)}))

(def ^:private draft-prefix #"(?i)^(?:\[(?:draft|wip)\]|\((?:draft|wip)\)|(?:draft|wip):)\s*")

(defn- normalize-text
  "Match GitLab's QuickActions::Extractor: remove CRs and use rstrip, preserving leading whitespace."
  [text]
  (-> text (str/replace "\r" "") (str/replace #"[ \t\n\f\x0B\x00]+\z" "")))

(defn- mr-fields
  "Read editable fields and head SHA, treating GitLab's title prefix as draft state."
  [c mr]
  (let [raw-title (or (:title mr) "")
        base (->mr mr c)
        draft? (if (and (nil? (:draft mr)) (nil? (:work_in_progress mr)))
                 (boolean (re-find draft-prefix raw-title))
                 (:draft base))]
    (assoc base
           :title (str/replace-first raw-title draft-prefix "")
           :draft draft?
           :same-project? (and (= "opened" (:state mr)) (some? (:source_project_id mr))
                               (= (:source_project_id mr) (:target_project_id mr)))
           :sha (or (:sha mr) (get-in mr [:diff_refs :head_sha]))
           :diff-refs (select-keys (:diff_refs mr) [:base_sha :start_sha :head_sha])
           :text (:description mr)
           :source (:source_branch mr)
           :target (:target_branch mr)
           :assignees (assignees mr)
           :reviewers (mapv :username (:reviewers mr))
           :people-ids {:assignees (mapv :id (or (:assignees mr) (some-> (:assignee mr) vector)))
                        :reviewers (mapv :id (:reviewers mr))})))

(defn- lookup-user
  "Match a single exact GitLab username and keep the ID needed for writes."
  [c username]
  (let [target (str/lower-case username)
        matches (filter (fn [user]
                          (and (:id user) (:username user)
                               (= target (str/lower-case (:username user)))))
                        (tg/users-by-username c username))]
    ;; GitLab requires unique usernames. Refuse an inconsistent response rather than pick a user.
    (when (next matches)
      (u/fail! u/exit-error (str "ambiguous gitlab user: " username)))
    (when-let [user (first matches)]
      (select-keys user [:id :username]))))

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

(defn- find-open-candidates
  "List all same-project MRs across all states matching exact source and target branches,
  normalized with editable fields and head SHA for read-only reconciliation."
  [c cfg repo source target]
  (let [project (or (project-path cfg repo)
                    (u/fail! u/exit-error "give --repo as a GitLab project path or configured alias"))
        path (str "/projects/" (http/enc project))
        info (http/json! c {:path path})
        project-id (:id info)]
    (when-not project-id
      (u/fail! u/exit-error (str "GitLab did not return a project ID for " project)))
    (into []
          (comp
           (filter #(= project-id (:source_project_id %) (:target_project_id %)))
           (map (fn [mr]
                  (let [fields (mr-fields c mr)
                        ref (or (get-in mr [:references :full]) (str project "!" (:iid mr)))
                        state (case (:state mr)
                                "opened" :opened
                                "merged" :merged
                                "closed" :closed
                                "locked" :locked
                                :unknown)]
                    (assoc fields :ref ref :state state)))))
          (tg/paged c (str path "/merge_requests")
                    {:scope "all" :state "all" :source_branch source :target_branch target}))))

(defn- list-mrs
  "Read merge requests for a GitLab project, preserving pagination metadata."
  [c cfg repo params & [opts]]
  (let [project (or (project-path cfg repo)
                    (u/fail! u/exit-error "give --repo as a GitLab project path or configured alias"))
        path (str "/projects/" (http/enc project) "/merge_requests")
        mrs (tg/paged c path (assoc params :scope "all") opts)]
    (with-meta (mapv (fn [mr]
                       (assoc (select-keys (->mr mr c) [:state :title])
                              :ref (or (get-in mr [:references :full]) (str project "!" (:iid mr)))
                              :target (:target_branch mr)
                              :source (:source_branch mr)
                              :description (:description mr)))
                     mrs) (meta mrs))))

(defn- find-mrs
  "Filter a project's merge requests by branch and/or title and description."
  [c cfg repo source state search]
  (let [repo (if (and (re-matches #"[\w.-]+" repo) (not (project-path cfg repo)))
               (let [{:keys [project error]} (search-project c cfg repo)]
                 (or project (u/fail! u/exit-error error)))
               repo)
        params (cond-> {:state (name state)}
                 source (assoc :source_branch source)
                 search (assoc :search search))
        mrs (list-mrs c cfg repo params (when-not (or source search) {:max-pages 1}))]
    (with-meta (mapv #(dissoc % :source :description) mrs) (meta mrs))))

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
    {:ref (or ref (get-in mr [:references :full]) (str repo "!" (:iid mr)))
     :url (tg/web-url c (:web_url mr))}))

(defn- apply-write!
  "Send a note, reply or resolution to the MR endpoint selected by the plan."
  [c path {:keys [op thread text after]}]
  (let [discussion (when thread (str path "/discussions/" (http/enc thread)))
        request (case op
                  (:close :reopen) {:method :put :path path :body {:state_event (name op)}}
                  :note {:method :post :path (str path "/notes") :body {:body text}}
                  :reply {:method :post :path (str discussion "/notes") :body {:body text}}
                  :resolve {:method :put :path discussion :query {:resolved after}})
        result (http/json! c (assoc request :omit-error-detail? true))]
    {:id (:id result)}))

(def ^:private diff-shas [:base_sha :start_sha :head_sha])

(defn- diff-refs!
  "Read all three refs used by a GitLab text position, requiring them to match the MR head."
  [mr sha]
  (let [refs (select-keys (:diff_refs mr) diff-shas)]
    (when-not (= sha (:sha mr))
      (u/fail! u/exit-conflict "the merge request head changed; review the new head before commenting"))
    ;; GitLab computes diff_refs in the background after a push, so for a moment they can
    ;; still describe the previous head, or be missing.
    (when-not (and (= sha (:head_sha refs))
                   (every? #(not (str/blank? (refs %))) diff-shas))
      (u/fail! u/exit-error "GitLab's diff refs are not ready for the current head; retry shortly"))
    refs))

(defn- check-diff-refs!
  "Return the current MR, rejecting a changed diff even when the head SHA stayed the same."
  [c path {:keys [sha diff-refs]}]
  ;; A moved target branch changes base_sha and start_sha, and with them the line numbers,
  ;; without a push to the MR's own branch.
  (let [mr (http/json! c {:path path :omit-error-detail? true})]
    (when-not (= diff-refs (diff-refs! mr sha))
      (u/fail! u/exit-conflict "the merge request diff changed; review the new diff before commenting"))
    mr))

(defn- diff-file [{:keys [old_path new_path a_mode b_mode collapsed too_large diff new_file deleted_file]}]
  {:old-path old_path :new-path new_path
   :old-mode a_mode :new-mode b_mode
   :status (cond new_file :added deleted_file :removed (not= old_path new_path) :renamed :else :modified)
   :omitted (cond too_large "GitLab omitted a large patch" collapsed "GitLab collapsed the patch")
   :patch (when-not (or collapsed too_large) diff)})

(defn- stable-diff [c path mr sha]
  (let [refs (diff-refs! mr sha)
        files (tg/paged c (str path "/diffs") {})
        plan {:sha sha :diff-refs refs}]
    ;; The diff comes in pages. Reading the refs again afterwards catches a push between
    ;; pages, which would mix two diffs.
    (check-diff-refs! c path plan)
    (assoc plan :files (map diff-file files))))

(defn- line-plan
  "Resolve pins against GitLab's paged diff and confirm it was stable during the read."
  [c path sha comments]
  (let [mr (http/json! c {:path path :omit-error-detail? true})
        {:keys [files] :as plan} (stable-diff c path mr sha)]
    (assoc (dissoc plan :files) :comments
           (diff/resolve-lines files comments (partial http/visible-text c)))))

(defn- position
  "Build the host position; absent coordinates stay absent on added and deleted lines."
  [refs {:keys [old-path new-path line old-line]}]
  (cond-> (assoc refs :position_type "text" :old_path old-path :new_path new-path)
    line (assoc :new_line line)
    old-line (assoc :old_line old-line)))

(defn- note-signature
  "Compare text and all position coordinates, treating omitted and null coordinates alike."
  [{:keys [body position]}]
  [(some-> body normalize-text)
   ;; Draft Notes serializes unpositioned notes with a default text type and null coordinates.
   (when (some #(get position %) [:old_path :new_path :old_line :new_line :head_sha])
     (into {} (remove (comp nil? val))
           (select-keys position (into diff-shas [:position_type :old_path :new_path
                                                  :old_line :new_line :line_range]))))])

(defn- discussion-notes
  "Read raw note positions across all pages, including the review summary."
  [c path]
  (mapcat :notes (tg/paged c (str path "/discussions") {})))

(defn- write-discussion!
  "Create one discussion, with a position for a line comment, and retain both IDs."
  [c path {:keys [comments diff-refs text] :as plan}]
  (let [comment (first comments)
        body (if comment
               (do (check-diff-refs! c path plan)
                   {:body (:text comment) :position (position diff-refs comment)})
               {:body text})
        result (http/json! c {:method :post :path (str path "/discussions")
                              :body body :omit-error-detail? true})]
    {:id (get-in result [:notes 0 :id]) :discussion (:id result)}))

(defn- write-note!
  "Route plain notes and discussions to their respective GitLab endpoints."
  [c path {:keys [as-thread comments] :as plan}]
  (if (or as-thread (seq comments))
    (write-discussion! c path plan)
    (apply-write! c path plan)))

(defn- delete-drafts!
  "Delete the drafts that this command made. Returns the ids that may still be there."
  [c draft-path ids]
  ;; Clean up even after the claim or grant ended: nobody else knows about these drafts.
  (binding [http/*before-write* nil]
    (filterv (fn [id]
               (try (http/json! c {:method :delete :path (str draft-path "/" id)
                                   :omit-error-detail? true})
                    false
                    ;; A 404 means the draft is already gone.
                    (catch Exception e (not (http/not-found? e)))))
             ids)))

(defn- abandon-review!
  "Delete this command's drafts, then fail with the exit code and message of e."
  [c draft-path ids e]
  (let [remaining (delete-drafts! c draft-path ids)]
    (u/fail! (or (u/exit-code e) u/exit-error)
             (str (ex-message e) ". Review was not submitted; check pending drafts before retrying"
                  (when (seq remaining) (str " (cleanup failed for " (str/join ", " remaining) ")"))))))

(defn- inline-notes [{:keys [comments diff-refs]}]
  (mapv #(hash-map :body (:text %) :position (position diff-refs %)) comments))

(defn- create-draft! [c draft-path {:keys [body position]}]
  (http/json! c {:method :post :path draft-path
                 :body (cond-> {:note body} position (assoc :position position))
                 :omit-error-detail? true}))

(defn- matches-draft? [note draft]
  (= (note-signature note) (note-signature (assoc draft :body (:note draft)))))

(defn- pending-drafts [c path reviewer-id]
  ;; The list belongs to the token owner. An empty list under a different account
  ;; says nothing about the intended reviewer's drafts.
  (when-not (= reviewer-id (:id (http/json! c {:path "/user" :omit-error-detail? true})))
    (u/fail! u/exit-conflict "GitLab did not confirm the authenticated reviewer"))
  (tg/paged c (str path "/draft_notes") {} {:omit-error-detail? true :require-list? true}))

(defn- check-private-drafts!
  "Require exactly the drafts created so far, including their original contents and pins."
  [c path {:keys [ref reviewer-id] :as plan} notes known sending?]
  (let [pending (pending-drafts c path reviewer-id)
        by-id (into {} (map (juxt :id identity)) pending)
        ;; At most one response can be lost. An absent note could have
        ;; been submitted or removed, so never retry that position.
        draft-ids (if sending? (conj known (first (remove (set known) (keys by-id)))) known)
        mr (check-diff-refs! c path plan)]
    (when-not (and (= "opened" (:state mr))
                   (core/same-host? ref (tg/web-url c (:web_url mr)))
                   (some #(= reviewer-id (:id %)) (:reviewers mr)))
      (u/fail! u/exit-conflict "GitLab did not confirm the open MR and its assigned reviewer"))
    ;; GitLab may reorder drafts across pages. Check by ID, even for identical comments.
    (when-not (and (<= (count draft-ids) (count notes))
                   (= (count pending) (count by-id) (count draft-ids) (count (set draft-ids)))
                   (every? pos-int? draft-ids)
                   (every? (fn [[id note]]
                             (let [draft (by-id id)]
                               (and (= reviewer-id (:author_id draft))
                                    (matches-draft? note draft))))
                           (map vector draft-ids notes)))
      (u/fail! u/exit-conflict (if (seq draft-ids)
                                 "GitLab's pending draft notes changed"
                                 "GitLab has pending draft notes on this MR")))
    draft-ids))

(defn- stage-inline-review!
  "Leave private drafts for the assigned reviewer. Only the public review path may
  publish or clean up. Preserve every known ID for reconciliation after a partial write."
  [c cfg {:keys [ref reviewer-id comments text draft-ids checkpoint!] :as plan}]
  (let [{:keys [error] :as parsed} (parse-ref cfg ref)
        path (mr-path parsed)
        notes (inline-notes plan)
        ids (volatile! (or draft-ids []))
        ;; A configured alias may point elsewhere by the time a caller reconciles.
        evidence (assoc (select-keys plan [:sha :diff-refs :reviewer-id]) :ref (ref-key cfg ref))
        check! #(check-private-drafts! c path plan notes @ids false)
        authorize! http/*before-write*]
    (when error (u/fail! u/exit-error error))
    (when-not (and (pos-int? reviewer-id) (seq comments) (nil? text))
      (u/fail! u/exit-error "private review needs a reviewer ID and only inline comments"))
    ;; Validate the entire batch before leaving even one draft behind.
    (doseq [{:keys [body position]} notes]
      (when-not (and (string? body) (not (str/blank? body))
                     (not (str/blank? (:old_path position))) (not (str/blank? (:new_path position)))
                     (some pos-int? [(:old_line position) (:new_line position)]))
        (u/fail! u/exit-error "private review needs nonblank text and resolved diff positions"))
      (tg/validate-text body))
    (try
      ;; Run the same preflight on HTTP retries. Keep the caller's gate check last.
      (binding [http/*before-write* (fn []
                                      (check!)
                                      (when authorize! (authorize!))
                                      (when checkpoint! (checkpoint! :sending nil)))]
        (doseq [note (drop (count @ids) notes)]
          (let [{:keys [id author_id] :as draft}
                (try (create-draft! c (str path "/draft_notes") note)
                     (catch Exception e
                       ;; A rejection applies only to this note. Earlier
                       ;; receipts still need to survive the outer failure.
                       (when (and checkpoint! (writes/write-refused? e))
                         (checkpoint! :refused nil))
                       (throw e)))]
            (when-not (and (pos-int? id) (not (some #{id} @ids)))
              (u/fail! u/exit-error "GitLab did not return a unique draft note ID"))
            (vswap! ids conj id)
            (when checkpoint! (checkpoint! :accepted (assoc evidence :draft-ids @ids)))
            (when-not (and (= reviewer-id author_id) (matches-draft? note draft))
              (u/fail! u/exit-error "GitLab did not confirm the draft note, reviewer and position")))))
      ;; Each preflight reads back the preceding writes. Verify the last one too.
      (check!)
      (assoc evidence :draft-ids @ids)
      (catch Exception e
        (when (and (empty? @ids) (:http/refused? (ex-data e)))
          (throw e))
        (u/fail! u/exit-manual
                 (str "Check private GitLab drafts before retrying."
                      (when (u/exit-code e) (str " " (ex-message e))))
                 {:receipt (assoc evidence :draft-ids @ids) :http/outcome-unknown? true})))))

(defn- stage-for-publication!
  "Stage and check only this command's drafts; delete known drafts if staging fails."
  [c draft-path notes check!]
  (let [created (volatile! [])]
    (try
      (doseq [note notes]
        (let [draft (create-draft! c draft-path note)]
          ;; Record the draft before checking it, so a draft that fails the check is still
          ;; deleted below.
          (when (:id draft) (vswap! created conj draft))
          (when-not (and (:id draft) (:author_id draft) (matches-draft? note draft))
            (u/fail! u/exit-error "GitLab did not confirm the draft note and its position"))))
      (check! (set (map :id @created)))
      @created
      (catch Exception e
        ;; Delete only the drafts this command made; never touch drafts the user had. Keep the
        ;; original exit code, so a conflict is still reported as a conflict.
        (abandon-review! c draft-path (map :id @created) e)))))

(defn- publish-inline-review!
  "Publish the staged comments and any overall text in one GitLab review."
  [c path {:keys [text] :as plan}]
  (let [draft-path (str path "/draft_notes")
        pending #(tg/paged c draft-path {} {:omit-error-detail? true})
        ;; The ids of the notes already there, so verify-inline can tell the notes this review
        ;; adds from older ones.
        before (into #{} (map :id) (discussion-notes c path))
        notes (cond-> (inline-notes plan)
                (some? text) (conj {:body text}))]
    (check-diff-refs! c path plan)
    ;; Older GitLab releases ignore ids and publish all drafts for the current user.
    (when (seq (pending))
      (u/fail! u/exit-error "GitLab has pending draft notes on this MR; submit or remove them first"))
    ;; After staging, the pending drafts must be exactly ours: anything else (another session
    ;; with the same token) would be published with them on older releases.
    (let [drafts (stage-for-publication! c draft-path notes
                                         (fn [ids]
                                           (check-diff-refs! c path plan)
                                           (when-not (= ids (set (map :id (pending))))
                                             (u/fail! u/exit-conflict "GitLab's pending draft notes changed"))))
          ids (mapv :id drafts)]
      (try
        (http/json! c {:method :post :path (str draft-path "/bulk_publish")
                       :body {:ids ids} :omit-error-detail? true})
        ;; The request may have published some or all drafts before it failed. A retry could
        ;; post the review twice, so hand it to a person (exit-manual).
        (catch Exception e
          ;; Taskdock itself refused to send it, so nothing was published.
          (when (:http/refused? (ex-data e)) (abandon-review! c draft-path ids e))
          (u/fail! u/exit-manual
                   (str "GitLab did not confirm review publication: " (ex-message e)
                        ". Check the discussions and draft notes before retrying (draft IDs: "
                        (str/join ", " ids) ")"))))
      {:verification {:before before :author (:author_id (first drafts))}})))

(defn- verify-discussion
  "Read back the exact note, checking its position or that a general thread can resolve."
  [c path expected as-thread {:keys [id discussion]}]
  (when (and id discussion)
    (let [actual (http/json! c {:path (str path "/discussions/" (http/enc discussion))
                                :omit-error-detail? true})]
      (and (= discussion (:id actual))
           (some #(and (= id (:id %))
                       (= expected (note-signature %))
                       (or (not as-thread) (:resolvable %)))
                 (:notes actual))))))

(defn- verify-inline
  "Read back newly published notes and check each pin, including identical repeated comments."
  [c path {:keys [op comments diff-refs text]} {:keys [verification] :as receipt}]
  (let [expected (mapv #(note-signature {:body (:text %) :position (position diff-refs %)}) comments)]
    (if (= :note op)
      (verify-discussion c path (first expected) false receipt)
      ;; Count signatures, so two identical comments need two notes. Compare with <=, not =:
      ;; the same account may post other notes between publish and read-back. The summary is
      ;; a note without a position.
      (let [{:keys [before author]} verification
            actual (frequencies (for [note (discussion-notes c path)
                                      :when (and (:id note) (not (before (:id note)))
                                                 (= author (get-in note [:author :id])))]
                                  (note-signature note)))]
        (every? (fn [[signature n]] (<= n (get actual signature 0)))
                (frequencies (cond-> expected
                               (some? text) (conj (note-signature {:body text})))))))))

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
    (let [input-type "MergeRequestRequestChangesInput"
          {:keys [data errors]} (graphql c (str "{ __type(name: \"" input-type "\") { name } }") {})
          types (get-in data [:__schema :types])]
      (cond
        (seq errors) (u/fail! u/exit-error "GitLab could not check support for requesting changes")
        (contains? data :__type) (some? (:__type data))
        ;; Some GitLab hosts return the full schema for a single-type query.
        (vector? types) (boolean (some #(= input-type (:name %)) types))
        :else (u/fail! u/exit-error "GitLab could not check support for requesting changes")))
    (catch Exception e
      (if (http/not-found? e) false (throw e)))))

(defn- request-changes!
  "Record the review status separately from any REST write that carries text."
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

(defn- change-request-status-from
  "Find the current user's state in a paged GraphQL connection."
  [c {:keys [project num]} connection]
  (let [reviewers? (= :reviewers connection)
        query (str "query($project: ID!, $iid: String!, $after: String) {
                     currentUser { id }
                     project(fullPath: $project) { mergeRequest(iid: $iid) { "
                   (name connection) "(first: 100, after: $after) {
                         nodes { id " (when reviewers? "mergeRequestInteraction { reviewState }") " }
                         pageInfo { hasNextPage endCursor }
                       }
                     } }
                   }")]
    (loop [after nil, seen #{}]
      ;; This follows an accepted mutation. A failed read leaves the state unknown.
      (let [result (try (graphql c query {:project project :iid (str num) :after after})
                        (catch Exception _ nil))
            id (get-in result [:data :currentUser :id])
            {:keys [nodes pageInfo]} (get-in result [:data :project :mergeRequest connection])
            {:keys [hasNextPage endCursor]} pageInfo
            reviewer (when (and (string? id) (vector? nodes))
                       (some #(when (= id (:id %)) %) nodes))]
        (cond
          (or (seq (:errors result)) (not (string? id)) (not (vector? nodes))) :unavailable
          reviewer (if reviewers?
                     (let [state (get-in reviewer [:mergeRequestInteraction :reviewState])]
                       (if (string? state) (= "REQUESTED_CHANGES" state) :unavailable))
                     true)
          (not-every? #(string? (:id %)) nodes) :unavailable
          (false? hasNextPage) (if reviewers? :unavailable false)
          (and (true? hasNextPage) (string? endCursor) (not (contains? seen endCursor)))
          (recur endCursor (conj seen endCursor))
          :else :unavailable)))))

(defn- change-request-status
  "Read back the authenticated user's change request on either GitLab schema."
  [c parsed]
  (let [status (change-request-status-from c parsed :changeRequesters)]
    (if (= :unavailable status)
      (change-request-status-from c parsed :reviewers)
      status)))

(defn- review-with-comments!
  "Post the text once, retaining its receipt if setting the status fails."
  [c parsed {:keys [event note-only comments] :as plan}]
  (let [path (mr-path parsed)
        receipt (if (seq comments)
                  (publish-inline-review! c path plan)
                  (write-note! c path (assoc plan :op :note)))]
    (if (and (= event "REQUEST_CHANGES") (not note-only))
      (try
        (merge receipt (request-changes! c parsed))
        (catch Exception e
          (assoc receipt :review-error (ex-message e))))
      (assoc receipt :note-only note-only))))

(defn- review!
  "With no comment to post, the mutation is the only write and has no fallback."
  [c parsed plan]
  (if (:state-only plan)
    (let [{:keys [note-only review-error]} (request-changes! c parsed)]
      (when note-only
        (u/fail! u/exit-error "Requesting changes is unavailable on this GitLab instance"))
      (when review-error
        (u/fail! u/exit-error review-error))
      {:event (:event plan)})
    (review-with-comments! c parsed plan)))

(defn- review-discussion
  "Keep plain notes for the cutoff too. System events neither start nor answer a thread."
  [{:keys [id notes]}]
  (let [notes (remove :system notes)
        resolvable (filter :resolvable notes)
        root (first resolvable)]
    ;; No :sha, even for line comments: GitLab moves their position to the latest diff, so
    ;; its head can be newer than the one the author saw. See version-at.
    {:id id :notes (mapv (fn [n] {:author (get-in n [:author :id]) :date (:created_at n)
                                  :id (:id n) :updated (:updated_at n)}) notes)
     :resolved (and root (every? :resolved resolvable))
     :resolved-by (get-in root [:resolved_by :id])
     :resolved-at (:resolved_at root)}))

(defn- discussions [c path mr]
  (when-not (= 0 (:user_notes_count mr))
    (map review-discussion (tg/paged c (str path "/discussions") {}))))

(defn- version-at [c path sha since]
  ;; Notes do not say which head they were written on. Use the latest published diff
  ;; version before the note only if the history reaches the current head.
  (let [versions (tg/paged c (str path "/versions") {} {:require-list? true})]
    (when (every? :created_at versions)
      (let [by-time (group-by #(java.time.Instant/parse (:created_at %)) versions)
            times (sort (keys by-time))
            unique-at #(when (= 1 (count (by-time %))) (first (by-time %)))]
        (when (and sha (= sha (:head_commit_sha (unique-at (last times)))) (not (by-time since)))
          (unique-at (last (take-while #(.isBefore % since) times))))))))

(defn- previous-revision [c path {:keys [sha target_branch]} id rows]
  ;; A version pins both commits but does not name the branch. Only carry
  ;; the listed target back across a complete discussion history with no
  ;; intervening system events except pushes. A retarget or a re-request
  ;; (even one the reviewer state no longer shows) rules out this shortcut.
  (let [notes (mapcat :notes rows)
        mine? #(and (not (:system %)) (= id (get-in % [:author :id])))
        instant #(java.time.Instant/parse %)
        since (last (sort (map (comp instant :created_at) (filter mine? notes))))]
    (when-let [version (and since (version-at c path sha since))]
      (let [start (instant (:created_at version))
            quiet? (fn [{:keys [system body created_at updated_at resolved resolved_at] :as note}]
                     (if system
                       (or (.isBefore (instant created_at) start)
                           (re-find #"(?i)^(?:added|pushed) \d+ commits?\b" body))
                       (and (or (mine? note) (.isBefore (instant (or updated_at created_at)) since))
                            (or (not resolved) (.isBefore (instant resolved_at) since)))))]
        (when (and (every? (comp seq :notes) rows) (every? quiet? notes))
          {:sha (:head_commit_sha version) :target-sha (:start_commit_sha version) :target target_branch})))))

(defn- compare-files [c path since sha]
  (let [repo (str (first (str/split path #"/merge_requests/")) "/repository")
        base (diff/ancestor!
              since
              #(let [r (http/json! c {:path (str repo "/merge_base?refs%5B%5D=" (http/enc since)
                                                 "&refs%5B%5D=" (http/enc sha))})]
                 (when (some-> (:id r) (str/starts-with? (str/lower-case since))) (:id r))))]
    (http/json! c {:path (str repo "/compare") :query {:from base :to sha :straight true}})))

(defn- mr-diff [c path opts]
  (let [mr (http/json! c {:path path})
        sha (or (:sha mr) (u/fail! u/exit-error "GitLab did not return the head SHA"))
        since (if (:since-review opts)
                (review/last-head (:id (http/json! c {:path "/user"})) (discussions c path mr)
                                  [] #(:head_commit_sha (version-at c path sha %)))
                (:since opts))]
    (if since
      (let [r (compare-files c path since sha)
            result (diff/result c sha since (map diff-file (:diffs r))
                                (or (:compare_timeout r) (:overflow r) (nil? (:diffs r))) opts)
            commits (for [{:keys [id parent_ids title]} (:commits r)]
                      {:sha id :parents parent_ids :title title})
            result (diff/merge-warning result c commits #(map :id (tg/paged c (str path "/commits") {})))
            after (http/json! c {:path path})]
        (when-not (= (select-keys mr [:sha :target_branch :diff_refs])
                     (select-keys after [:sha :target_branch :diff_refs]))
          (u/fail! u/exit-conflict "the merge request head changed while reading the diff; retry"))
        result)
      (let [{:keys [files diff-refs]} (stable-diff c path mr sha)]
        (when (if (:diff-refs opts)
                (not= (:diff-refs opts) diff-refs)
                (and (:target-sha opts) (not= (:target-sha opts) (:start_sha diff-refs))))
          (u/fail! u/exit-conflict "merge request diff changed since planning"))
        (diff/result c sha nil files (or (:overflow mr) (diff/incomplete? (:changes_count mr) files)) opts)))))

(defn- authored-mr
  "The list usually omits the head pipeline. Read the detail once in that case,
  without waiting for mergeability or fetching individual jobs."
  [c {:keys [project_id iid] :as hit}]
  (let [path (mr-path {:project project_id :num iid})
        mr (if (contains? hit :head_pipeline) hit (merge hit (http/json! c {:path path})))]
    (when (= "opened" (:state mr))
      (let [checks (displayed-checks c path mr)]
        (merge (->mr mr c)
               {:checks checks}
               (review/author-summary (get-in mr [:author :id])
                                      (reviewers c path mr #(approvals c path))
                                      (discussions c path mr) (mr-status c mr checks)))))))

(defn- reviewer-state
  "Some GitLab installations hide reviewer states but still expose approvals."
  [c path id reviewer?]
  (or (when reviewer?
        (some #(when (= id (get-in % [:user :id])) (:state %)) (reviewer-rows c path)))
      (let [approval (approvals c path)]
        (when (or (:user_has_approved approval)
                  (and id (some #(= id (get-in % [:user :id])) (:approved_by approval))))
          "approved"))))

(defn- brief
  "Read the current merge status without waiting for a pending check. An approval
  can belong to the token owner even when they are not an assigned reviewer."
  [c viewer path]
  (let [mr (http/json! c {:path path})
        id (:id @viewer)
        assigned? (some #(= id (:id %)) (:reviewers mr))
        state (reviewer-state c path id (and id (or assigned? (nil? (:reviewers mr)))))]
    (assoc (select-keys (mr-status c mr (displayed-checks c path mr))
                        [:ref :state :target :checks :mergeability :title])
           :review-state (cond
                           state (keyword (str/replace state "_" "-"))
                           (or (nil? id) assigned?) :unknown))))

(defn- request-events [username rows]
  ;; Re-requesting an already assigned reviewer may leave the reviewer state
  ;; unchanged. System notes have stable IDs even on MRs with zero user notes.
  (for [{:keys [system body id created_at]} (mapcat :notes rows)
        :when (and system (string? body)
                   (re-find #"(?i)^(?:re-?)?requested (?:a )?(?:new )?review from " body)
                   (some #{(str "@" username)} (re-seq #"@[\w.-]+" body)))]
    [id created_at]))

(defn- review-thread [c head {:keys [notes] :as row}]
  (when-not (and (sequential? notes) (seq notes) (every? map? notes))
    (u/fail! u/exit-error "missing discussion notes"))
  (when-let [human (seq (remove :system notes))]
    (when (or (and (:position (first human)) (not (boolean? (:resolvable (first human)))))
              (some #(and (:resolvable %) (not (boolean? (:resolved %)))) human))
      (u/fail! u/exit-error "missing discussion resolution"))
    (let [scrub #(when (string? %) (http/scrub c %))
          root (first human)
          position (:position root)
          original (or (:original_position root) position)]
      ;; GitLab may relocate a note onto a later diff. Keep the original
      ;; coordinates separately for linking a submitted private finding.
      (assoc (thread (assoc row :notes (map #(update % :body scrub) human)))
             :author-id (get-in root [:author :id])
             :original (select-keys original [:head_sha :old_path :new_path :old_line :new_line])
             :outdated (when position (not= head (:head_sha position)))))))

(defn- review-mr
  "A fresh request can reset the reviewer state even when we already left notes."
  [c {:keys [id username context? include-requests?]} {:keys [project_id iid] :as mr}]
  (let [path (mr-path {:project project_id :num iid})
        reviewer (some #(when (= id (get-in % [:user :id])) %) (reviewer-rows c path))
        state (case (or (:state reviewer) (reviewer-state c path id false))
                ("unreviewed" "review_started") :requested
                ("reviewed" "unapproved") :waiting-on-author
                "requested_changes" :changes-requested
                "approved" :approved
                :unknown)
        rows (when (and (not= :approved state) (or context? username (not= 0 (:user_notes_count mr))))
               (tg/paged c (str path "/discussions") {} {:require-list? true}))
        threads (map review-discussion rows)
        reasons (when-not (= :approved state)
                  (review/reasons id threads
                                  nil #(map (fn [commit] (or (:committed_date commit) (:created_at commit)))
                                            (tg/paged c (str path "/commits") {}))))]
    ;; An earlier comment can leave empty activity counts even after a new
    ;; request. Imports compare request fingerprints to suppress repeats.
    (vary-meta (merge (->mr mr c) (review/summary state (if (and include-requests? (= :requested state))
                                                          (not-empty reasons) reasons)))
               assoc :reviewer-id id
               :activity (review/activity-digest id threads)
               :previous-revision (when (and include-requests? (not context?)
                                             (#{:waiting-on-author :changes-requested} state)
                                             (= #{:new-commits} (set (keys reasons))))
                                    (delay (previous-revision c path mr id rows)))
               ;; Use the very pages that produced the fingerprint. A second
               ;; read could give the worker replies outside this snapshot.
               :threads (when context? (into [] (keep (partial review-thread c (:sha mr))) rows))
               :request (when (= :requested state)
                          (u/text-digest (pr-str [(:created_at reviewer) (:requested_at reviewer)
                                                  (sort-by pr-str (request-events username rows))]))))))

(defn- my-review-mrs
  "List open MRs assigned for review to the authenticated user."
  [c include-requests?]
  (let [{:keys [id] :as viewer} (http/json! c {:path "/user"})]
    (when-not id
      (u/fail! u/exit-error "GitLab did not identify the authenticated user"))
    (let [mrs (tg/paged c "/merge_requests" {"scope" "all" "state" "opened" "reviewer_id" id}
                        {:require-list? include-requests?})]
      ;; The interactive list doesn't compare request IDs across runs. Keep
      ;; its fast path for MRs without human notes.
      (core/open-mrs #(review-mr c (if include-requests? (assoc viewer :include-requests? true) {:id id}) %)
                     #(->mr % c) mrs))))

(defn adapter
  "The GitLab git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))
        viewer (delay (core/viewer @c))
        ;; One adapter lives for one command. Keep mr wait on the same project across polls.
        search (memoize #(search-project @c cfg %))
        parse #(resolve-ref cfg search %)
        read-ref (fn [ref f] (fetch (parse ref) ref f))]
    {:kind :gitlab
     ;; A diff version keeps its start_sha when the target advances.
     :review-target-sha (fn [project branch]
                          (get-in (http/json! @c {:path (str "/projects/" (http/enc project)
                                                             "/repository/branches/" (http/enc branch))})
                                  [:commit :id]))
     :parse-ref (partial parse-ref cfg)
     :review-activity (fn [ref]
                        (read-ref ref (fn [path]
                                        (let [mr (http/json! @c {:path path})]
                                          (when (some #(= (:id @viewer) (:id %)) (:reviewers mr))
                                            (review-mr @c (assoc @viewer :context? true :include-requests? true) mr))))))
     :pending-review? (fn [ref id]
                        (binding [http/*recorder* nil]
                          (boolean (seq (pending-drafts @c (mr-path (parse-ref cfg ref)) id)))))
     :validate-text tg/validate-text
     :normalize-text normalize-text
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (ref-key cfg ref))
     :pin-ref! (fn [ref offline?] (pin-ref! cfg search ref offline?))
     :mr-info (fn [ref] (read-ref ref #(->mr (http/json! @c {:path %}) @c)))
     :mr-diff (fn [ref opts] (read-ref ref #(mr-diff @c % opts)))
     :review-commits (fn [ref sha]
                       (read-ref ref (fn [path]
                                       (let [commits (tg/paged @c (str path "/commits") {})]
                                         (when (= sha (:sha (http/json! @c {:path path})))
                                           (set (map :id commits)))))))
     :line-plan (fn [ref sha comments] (read-ref ref #(line-plan @c % sha comments)))
     ;; Even a preview can encounter the user's existing private notes.
     :check-inline-review! (fn [plan]
                             (binding [http/*recorder* nil]
                               (check-private-drafts! @c (mr-path (parse-ref cfg (:ref plan))) plan [] [] false)))
     :reconcile-inline-review!
     (fn [{:keys [ref] :as plan} known sending?]
       (binding [http/*recorder* nil]
         (let [ids (check-private-drafts! @c (mr-path (parse-ref cfg ref)) plan
                                          (inline-notes plan) (or (:draft-ids known) []) sending?)]
           (assoc (select-keys plan [:sha :diff-refs :reviewer-id])
                  :ref (ref-key cfg ref) :draft-ids ids))))
     :stage-inline-review! (fn [plan]
                             (binding [http/*recorder* nil] (stage-inline-review! @c cfg plan)))
     :verify-inline (fn [{:keys [ref] :as plan} receipt]
                      (verify-inline @c (mr-path (parse-ref cfg ref)) plan receipt))
     :verify-thread (fn [{:keys [ref text]} receipt]
                      (verify-discussion @c (mr-path (parse-ref cfg ref))
                                         (note-signature {:body text}) true receipt))
     :mr-fields (fn [ref] (read-ref ref #(mr-fields @c (http/json! @c {:path %}))))
     :lookup-user (fn [username] (lookup-user @c username))
     :open-target (fn [repo source target] (open-target @c cfg repo source target))
     :find-open-candidates (fn [repo source target] (find-open-candidates @c cfg repo source target))
     :mr-find (fn [repo source state search] (find-mrs @c cfg repo source state search))
     :mr-list (fn [repo state] (list-mrs @c cfg repo {:state (name state)}))
     :validate-title (fn [title]
                       (when (re-find draft-prefix title)
                         (u/fail! u/exit-error "use --draft or --ready to set GitLab draft status")))
     :mr-detail (fn [ref & [purpose]] (read-ref ref #(detail @c % purpose)))
     :mr-brief (fn [ref] (read-ref ref #(brief @c viewer %)))
     :mr-show (fn [ref] (read-ref ref #(detail @c % :show)))
     :mr-checks (fn [ref] (checks @c (parse ref) ref))
     :check-log (fn [check]
                  (when-let [trace (:trace (meta check))] (http/log-text! @c trace)))
     :own-approval (fn [ref _sha]
                     (read-ref ref #(let [approved (own-approval @c %)]
                                      {:approved? approved :approved-head? approved})))
     :merge-options (fn [ref detail opts] (merge-options @c cfg ref detail opts))
     :confirm-no-checks! (fn [ref detail] (confirm-no-checks! @c (parse-ref cfg ref) detail))
     :mr-threads (fn [ref]
                   (read-ref ref #(mapv thread (tg/paged @c (str % "/discussions") {}))))
     :viewer (fn [] (select-keys @viewer [:id :username]))
     :request-changes-supported? (fn [] (request-changes-supported? @c))
     :apply-write (fn [{:keys [op ref unapprove sha] :as plan}]
                    (case op
                      (:open :edit) (apply-fields! @c cfg plan)
                      :merge (merge! @c (mr-path (parse-ref cfg ref)) plan)
                      :note (write-note! @c (mr-path (parse-ref cfg ref)) plan)
                      :review (review! @c (parse-ref cfg ref) plan)
                      :approve (do (http/json! @c (cond-> {:method :post :omit-error-detail? true
                                                           :path (str (mr-path (parse-ref cfg ref))
                                                                      (if unapprove "/unapprove" "/approve"))}
                                                    (not unapprove) (assoc :body {:sha sha})))
                                   {})
                      (apply-write! @c (mr-path (parse-ref cfg ref)) plan)))
     :find-review (fn [ref _sha text]
                    (let [id (:id @viewer)]
                      (some #(when (and id (= id (get-in % [:author :id])) (= text (:body %))) (:id %))
                            (tg/paged @c (str (mr-path (parse-ref cfg ref)) "/notes") {}))))
     :verify-review (fn [{:keys [op ref event unapprove]} {:keys [note-only review-error]}]
                      (let [parsed (parse-ref cfg ref)]
                        (if (= :approve op)
                          (= (not unapprove) (own-approval @c (mr-path parsed)))
                          (or note-only review-error (= event "COMMENT") (change-request-status @c parsed)))))
     :read-note (fn [ref id]
                  (read-ref ref #(let [note (http/json! @c {:path (str % "/notes/" (http/enc id))
                                                            :omit-error-detail? true})]
                                   {:id (:id note) :text (:body note)})))
     :my-open-mrs (fn [] (core/open-mrs #(authored-mr @c %) #(->mr % @c)
                                        (tg/paged @c "/merge_requests" {"scope" "created_by_me" "state" "opened"})))
     :my-review-mrs (fn [] (my-review-mrs @c false))
     :review-candidates (fn [] (my-review-mrs @c true))}))
