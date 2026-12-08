(ns taskdock.tickets.github
  "GitHub issues adapter, read side: issue search, my open issues, issues by ref with their
  last comment, whoami. Auth: a bearer token (a fine-grained or classic personal access token);
  without one, public repos are read anonymously, with GitHub's low rate limit.

  `:query` is search qualifiers (`repo:owner/repo is:issue is:open label:taskdock`), sent to
  `GET /search/issues` with `advanced_search=true`. Refs are `owner/repo#123`, or `#123` in the
  repo `:repo` names. On GitHub issues and pull requests share numbers: a ref that turns out to
  be a pull request comes back with `:pull-request true`, and the views treat it as a merge
  request (spec 4.3).

  GitHub has no in-progress state: open issues are :todo, closed ones :done."
  (:require [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.tickets.core :as core]))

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
  {:id (str (repo-of issue) "#" (:number issue))
   :title (:title issue)
   :status (:state issue)
   :status-category (if (= "closed" (:state issue)) :done :todo)
   :assignee (get-in issue [:assignee :login])
   :version (get-in issue [:milestone :title])
   :updated (:updated_at issue)
   :url (:html_url issue)
   :pull-request (boolean (:pull_request issue))})

(defn search-issues
  "Every issue the search q finds, in its order. GitHub's search returns at most 1000 results,
  100 a page."
  [c q]
  (loop [page 1 acc []]
    (let [b (http/json! c {:path "/search/issues"
                           :query {"q" q "per_page" 100 "page" page "advanced_search" "true"}})
          items (:items b)
          acc (into acc items)]
      (if (or (< (count items) 100) (>= (count acc) (min 1000 (or (:total_count b) 0))))
        acc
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

(defn adapter
  "The GitHub issues adapter for cfg: a map of read functions (see taskdock.tickets.core)."
  [cfg]
  (let [c (delay (client cfg))
        default-repo (:repo cfg)]
    {:kind :github
     :search (fn [q _opts] (mapv ->ticket (search-issues @c (str q))))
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
     :whoami (fn [] (:login (http/json! @c {:path "/user"})))}))
