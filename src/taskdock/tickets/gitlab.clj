(ns taskdock.tickets.gitlab
  "GitLab issues adapter, read side: issues by query map, my open issues, issues by ref with
  their last note, whoami. Auth: the `PRIVATE-TOKEN` header.

  `:base-url` is the GitLab web root (`https://gitlab.example.com`); the API is under `/api/v4`.
  `:query` is a map of `/issues` parameters. With `\"project_id\"` it reads that project's
  issues, with `\"group_id\"` a group's, else the instance-wide `/issues` (which defaults to
  the issues you created). Pages follow `X-Next-Page`.

  Refs are `group/project#12`, or `#12` in the project `:project` names. GitLab has no
  in-progress state: open issues are :todo, closed ones :done."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]))

(defn web-base [cfg] (str/replace (str (:base-url cfg)) #"/+$" ""))

(defn client
  "The HTTP client for cfg (`:tickets` or `:git-host` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)]
    (http/client {:name "gitlab" :base (str (web-base cfg) "/api/v4")
                  :headers (cond-> {} token (assoc "PRIVATE-TOKEN" token))
                  :secrets [token]})))

(defn paged
  "Every element of a GitLab list endpoint, following the X-Next-Page header."
  [c path params]
  (loop [page 1 acc []]
    (let [r (http/request! c {:path path :query (merge params {"per_page" 100 "page" page})})
          acc (into acc (:body r))
          nxt (some-> (get-in r [:headers "x-next-page"]) str/trim not-empty parse-long)]
      (if nxt (recur nxt acc) acc))))

(defn parse-ref
  "`group/sub/project#12` (or `#12` with default-project) -> {:project :num}, else nil."
  [default-project ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ p n] (re-matches #"([\w.-]+(?:/[\w.-]+)+)#(\d+)" ref)] {:project p :num (parse-long n)})
        (when-let [[_ n] (re-matches #"#(\d+)" ref)]
          (when default-project {:project default-project :num (parse-long n)})))))

(defn ->ticket
  "One GitLab issue as a ticket map (spec 4.2)."
  [issue]
  {:id (or (get-in issue [:references :full]) (str "#" (:iid issue)))
   :title (:title issue)
   :status (:state issue)
   :status-category (if (= "closed" (:state issue)) :done :todo)
   :assignee (or (some-> issue :assignees first :username) (get-in issue [:assignee :username]))
   :version (get-in issue [:milestone :title])
   :updated (:updated_at issue)
   :url (:web_url issue)})

(defn- last-note
  "The newest note on an issue that a person wrote (system notes such as `changed the
  description` are skipped)."
  [c project num]
  (let [ns (http/json! c {:path (str "/projects/" (http/enc project) "/issues/" num "/notes")
                          :query {"sort" "desc" "order_by" "created_at" "per_page" 20}})]
    (when-let [n (first (remove :system ns))]
      {:author (get-in n [:author :username]) :at (:created_at n)})))

(defn- get-issue [c {:keys [project num]}]
  (try
    (let [is (http/json! c {:path (str "/projects/" (http/enc project) "/issues/" num)})]
      (assoc (->ticket is) :last-note (last-note c project num)))
    (catch Exception e
      (if (http/not-found? e) {:id (str project "#" num) :missing true} (throw e)))))

(defn search*
  "Issues for a query map (see the ns docstring)."
  [c q]
  (let [q (into {} (map (fn [[k v]] [(name k) v]) q))
        [path params] (cond
                        (q "project_id") [(str "/projects/" (http/enc (q "project_id")) "/issues") (dissoc q "project_id")]
                        (q "group_id") [(str "/groups/" (http/enc (q "group_id")) "/issues") (dissoc q "group_id")]
                        :else ["/issues" q])]
    (mapv ->ticket (paged c path params))))

(defn adapter
  "The GitLab issues adapter for cfg: a map of read functions (see taskdock.tickets.core)."
  [cfg]
  (let [c (delay (client cfg))
        dp (:project cfg)]
    {:kind :gitlab
     :search (fn [q _opts] (search* @c (core/query-map q)))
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
