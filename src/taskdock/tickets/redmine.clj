(ns taskdock.tickets.redmine
  "Redmine adapter, read side: issues by query map, my open issues, issues by number with their
  last note, whoami. Auth: the `X-Redmine-API-Key` header.

  `:query` is a map of `/issues.json` parameters, such as
  `{\"project_id\" \"proj\" \"status_id\" \"open\" \"sort\" \"priority:desc,id\"}`, or
  `{\"query_id\" 12}` for a saved query. Results are paged with `offset` and `limit`.

  Redmine has no status category. A status is :done when Redmine says it is closed
  (`is_closed`), :in-progress when its name is in `:in-progress-statuses` (default
  [\"In Progress\"], case ignored), else :todo."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]))

(defn client
  "The HTTP client for cfg (`:tickets` of the workspace config)."
  [cfg]
  (let [token (http/read-secret cfg)]
    (http/client {:name "redmine" :base (:base-url cfg)
                  :headers (cond-> {} token (assoc "X-Redmine-API-Key" token))
                  :secrets [token]})))

(defn- in-progress-names [cfg]
  (set (map str/lower-case (or (:in-progress-statuses cfg) ["In Progress"]))))

(defn- closed-status-ids
  "Ids of the closed statuses, from `/issue_statuses.json`. Older Redmine versions do not put
  `is_closed` on the status of an issue, so this list fills the gap."
  [c]
  (set (keep #(when (:is_closed %) (:id %)) (:issue_statuses (http/json! c {:path "/issue_statuses.json"})))))

(defn ->ticket
  "One Redmine issue as a ticket map (spec 4.2). closed-ids: see closed-status-ids."
  [cfg closed-ids issue]
  (let [st (:status issue)
        closed (if (contains? st :is_closed) (:is_closed st) (contains? closed-ids (:id st)))
        last-j (some->> (:journals issue) (filter #(not (str/blank? (:notes %)))) last)]
    {:id (str "#" (:id issue))
     :title (:subject issue)
     :status (:name st)
     :status-category (cond closed :done
                            ((in-progress-names cfg) (str/lower-case (str (:name st)))) :in-progress
                            :else :todo)
     :assignee (get-in issue [:assigned_to :name])
     :version (get-in issue [:fixed_version :name])
     :updated (:updated_on issue)
     :url (str (str/replace (str (:base-url cfg)) #"/+$" "") "/issues/" (:id issue))
     :last-note (when last-j {:author (get-in last-j [:user :name]) :at (:created_on last-j)})}))

(defn- all-issues
  "Every issue for the given /issues.json parameters, page by page."
  [c params]
  (loop [offset 0 acc []]
    (let [b (http/json! c {:path "/issues.json" :query (merge params {"limit" 100 "offset" offset})})
          issues (:issues b)
          acc (into acc issues)]
      (if (or (empty? issues) (>= (count acc) (or (:total_count b) 0)))
        acc
        (recur (count acc) acc)))))

(defn- num-of
  "The number in a Redmine ref (`#123` -> 123), or nil."
  [ref]
  (some->> (str ref) (re-find #"\d+") parse-long))

(defn- with-notes
  "The issues again with their journals, one request each, in parallel (the list call cannot
  include journals). Issues that fail to load keep their list data."
  [c issues]
  (mapv (fn [is r] (if (http/failed? r) is r))
        issues
        (http/pmap-pool #(:issue (http/json! c {:path (str "/issues/" (:id %) ".json") :query {"include" "journals"}}))
                        issues)))

(defn adapter
  "The Redmine adapter for cfg: a map of read functions (see taskdock.tickets.core)."
  [cfg]
  (let [c (delay (client cfg))
        closed (delay (try (closed-status-ids @c) (catch Exception _ #{})))
        tickets (fn [issues] (mapv #(->ticket cfg @closed %) issues))]
    {:kind :redmine
     :search (fn [q opts]
               (let [q (core/query-map q)]
                 (tickets (cond->> (all-issues @c (into {} (map (fn [[k v]] [(name k) v]) q)))
                            (:notes? opts) (with-notes @c)))))
     :mine (fn [opts] (tickets (cond->> (all-issues @c {"assigned_to_id" "me" "status_id" "open"})
                                 (:notes? opts) (with-notes @c))))
     :get-tickets (fn [ids]
                    (let [nums (vec (distinct (keep num-of ids)))
                          ;; status_id=* also returns closed issues; the list call is batched
                          ;; 100 numbers at a time.
                          found (vec (mapcat #(all-issues @c {"issue_id" (str/join "," %) "status_id" "*"})
                                             (partition-all 100 nums)))
                          by-num (into {} (map (juxt :id identity) (with-notes @c found)))]
                      ;; One answer per ref, in the order given (the contract of :get-tickets).
                      (mapv (fn [id] (let [n (num-of id)]
                                       (cond
                                         (nil? n) {:id id :missing true :error "not a Redmine issue ref"}
                                         (by-num n) (->ticket cfg @closed (by-num n))
                                         :else {:id (str "#" n) :missing true})))
                            ids)))
     :url (fn [id] (str (str/replace (str (:base-url cfg)) #"/+$" "") "/issues/" (num-of id)))
     :refs (fn [text] (core/refs cfg text))
     :ref-key (fn [ref] (some->> (num-of ref) (str "#")))
     :whoami (fn [] (get-in (http/json! @c {:path "/users/current.json"}) [:user :id]))}))
