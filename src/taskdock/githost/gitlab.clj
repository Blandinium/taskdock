(ns taskdock.githost.gitlab
  "GitLab merge requests: live state, discussions and comment writes.

  Refs: `project!123` (a short name from `:project-aliases`), `group/sub/project!123`, or a
  full MR URL (`https://gitlab.example.com/group/project/-/merge_requests/123`). A short name
  with no alias cannot be resolved; its lookup says so."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.http :as http]
            [taskdock.tickets.gitlab :as tg]))

(defn parse-ref
  "An MR ref -> {:project \"group/project\" :num 123}, or {:error why}."
  [cfg ref]
  (let [ref (str/trim (str ref))
        aliases (:project-aliases cfg)]
    (or (when-let [[_ p n] (re-matches #"https?://[^/]+/(.+?)/-/merge_requests/(\d+)/?" ref)]
          {:project p :num (parse-long n)})
        (when-let [[_ p n] (re-matches #"([\w.-]+(?:/[\w.-]+)*)!(\d+)" ref)]
          (cond
            (str/includes? p "/") {:project p :num (parse-long n)}
            (get aliases p) {:project (get aliases p) :num (parse-long n)}
            :else {:error (str "unknown project " p ": add it to :git-host :project-aliases")}))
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
  {:ref (or (get-in mr [:references :full]) (str "!" (:iid mr)))
   :state (case (:state mr) "merged" :merged "closed" :closed :opened)
   :merged-at (:merged_at mr)
   :title (:title mr)
   :url (:web_url mr)
   :draft (boolean (or (:draft mr) (:work_in_progress mr)))
   :updated (:updated_at mr)})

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
    (let [a (http/json! c {:path (str path "/approvals")})]
      {:given (some-> (:approved_by a) count) :required (:approvals_required a)})
    (catch Exception e
      (when-not (#{403 404} (http/status-of e)) (throw e)))))

(defn- detail
  "Normalize the detailed MR response and its approvals."
  [c path]
  (let [mr (http/json! c {:path path})
        m (->mr mr)
        status (:detailed_merge_status mr)]
    (assoc m
           :state (if (and (= :opened (:state m)) (:draft m)) :draft (:state m))
           :source (:source_branch mr) :target (:target_branch mr)
           :author (get-in mr [:author :username])
           :checks (get-in mr [:head_pipeline :status])
           :approvals (approvals c path)
           :mergeability (cond
                           (or (:has_conflicts mr) (= "conflict" status)) "conflicts"
                           status status
                           (= "can_be_merged" (:merge_status mr)) "mergeable")
           :description (:description mr))))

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

(defn adapter
  "The GitLab git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))]
    {:kind :gitlab
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (ref-key cfg ref))
     :mr-info (fn [ref] (fetch cfg ref #(->mr (http/json! @c {:path %}))))
     :mr-detail (fn [ref] (fetch cfg ref #(detail @c %)))
     :mr-threads (fn [ref]
                   (fetch cfg ref #(mapv thread (tg/paged @c (str % "/discussions") {}))))
     :apply-write (fn [{:keys [ref] :as plan}]
                    (apply-write! @c (mr-path (parse-ref cfg ref)) plan))
     :read-note (fn [ref id]
                  (fetch cfg ref #(let [note (http/json! @c {:path (str % "/notes/" (http/enc id))
                                                            :omit-error-detail? true})]
                                    {:id (:id note) :text (:body note)})))
     :my-open-mrs (fn [] (mapv ->mr (tg/paged @c "/merge_requests" {"scope" "created_by_me" "state" "opened"})))}))
