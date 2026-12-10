(ns taskdock.githost.gitlab
  "GitLab merge requests, read only: the state of one MR, MR refs in text, my open MRs.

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

(defn adapter
  "The GitLab git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))]
    {:kind :gitlab
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (ref-key cfg ref))
     :mr-info (fn [ref]
                (let [{:keys [project num error]} (parse-ref cfg ref)]
                  (if error
                    {:ref ref :error error}
                    (try
                      (->mr (http/json! @c {:path (str "/projects/" (http/enc project) "/merge_requests/" num)}))
                      (catch Exception e
                        (if (http/not-found? e) {:ref ref :missing true} (throw e)))))))
     :my-open-mrs (fn [] (mapv ->mr (tg/paged @c "/merge_requests" {"scope" "created_by_me" "state" "opened"})))}))
