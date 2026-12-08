(ns taskdock.it.smoke
  "`bb smoke <adapter>`: read-only checks against a server the user names (spec 8.2). It calls
  every read function of the adapter once, prints one line per check (`ok`, `FAIL <reason>`,
  `skip <why>`) and exits 0 only if nothing failed. It never writes.

  Target, from env vars (A = JIRA, GITHUB, REDMINE or GITLAB):
    TASKDOCK_SMOKE_A_URL         server root (GitHub: API root, default https://api.github.com)
    TASKDOCK_SMOKE_A_TOKEN_FILE  file with the token (GitHub: optional for public repos)
    TASKDOCK_SMOKE_A_PROJECT     Jira project key, Redmine project identifier, owner/repo, group/project
    TASKDOCK_SMOKE_A_QUERY       optional: the native query (EDN map for Redmine and GitLab)
    TASKDOCK_SMOKE_JIRA_EMAIL    Jira Cloud account email (leave unset for Data Center)
    TASKDOCK_SMOKE_A_MR          optional, GitHub and GitLab: a merge request ref to look up
  `--record DIR` also writes each response to DIR, with people, hosts and the token replaced,
  for the offline fixtures. Look through DIR before you share it."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [taskdock.githost.core :as githost]
            [taskdock.it.checks :as ck :refer [check! expect!]]
            [taskdock.tickets.core :as tickets]
            [taskdock.tickets.jira :as jira]))

(defn- env [a k] (not-empty (System/getenv (str "TASKDOCK_SMOKE_" (str/upper-case (name a)) "_" k))))

(defn- default-query
  "A query over the whole project, when TASKDOCK_SMOKE_A_QUERY is not set."
  [a project]
  (case a
    :jira (str "project = " project " ORDER BY key DESC")
    :github (str "repo:" project " is:issue")
    :redmine {"project_id" project "status_id" "*" "sort" "id:desc"}
    :gitlab {"project_id" project "order_by" "created_at" "sort" "desc"}))

(defn- missing-ref
  "A ref in the project that surely does not exist."
  [a project]
  (case a
    :jira (str project "-999999999")
    :github (str project "#999999999")
    :redmine "#999999999"
    :gitlab (str project "#999999999")))

(defn config
  "The adapter config built from the env vars, or nil with the missing vars printed."
  [a]
  (let [url (env a "URL")
        project (env a "PROJECT")
        q (env a "QUERY")
        q (if (and q (#{:redmine :gitlab} a)) (edn/read-string q) q)
        need (cond-> []
               (and (not= a :github) (not url)) (conj "URL")
               (not project) (conj "PROJECT")
               (and (not= a :github) (not (env a "TOKEN_FILE"))) (conj "TOKEN_FILE"))]
    (if (seq need)
      (do (println (str "set " (str/join ", " (map #(str "TASKDOCK_SMOKE_" (str/upper-case (name a)) "_" %) need))))
          nil)
      (cond-> {:adapter a :query (or q (default-query a project)) :project project}
        url (assoc :base-url url)
        (env a "TOKEN_FILE") (assoc :token-file (env a "TOKEN_FILE"))
        (env a "EMAIL") (assoc :email (env a "EMAIL"))
        (= a :github) (assoc :repo project)))))

(defn- ids-text [ts] (str/join ", " (take 3 (map :id ts))))

(defn checks!
  "Every read check for adapter a with config cfg."
  [a cfg]
  (let [ad (tickets/adapter cfg)
        found (atom [])]
    (when (= a :jira)
      (check! "jira deployment" #(if (jira/cloud? cfg) "Cloud (basic auth, /rest/api/3/search/jql)" "Data Center (bearer, /rest/api/2/search)")))
    (check! "whoami" #(let [w ((:whoami ad))] (expect! (some? w) "no id") (str "you are " (if (string? w) (str (subs w 0 (min 3 (count w))) "…") w))))
    (check! "search (the query)"
            #(let [ts ((:search ad) (:query cfg) {})]
               (reset! found ts)
               (expect! (every? (fn [t] (and (:id t) (:status t) (#{:todo :in-progress :done} (:status-category t)))) ts)
                        "a ticket without id, status or status category")
               (if (seq ts) (str (count ts) " tickets, first " (ids-text ts)) (ck/skip "the query found no tickets"))))
    (check! "search: versions"
            #(if-let [vs (seq (distinct (keep :version @found)))]
               (str (count vs) " versions, e.g. " (str/join ", " (take 3 vs)))
               (ck/skip "no ticket of the query has a version or milestone")))
    (check! "mine (open, assigned to you)" #(str (count ((:mine ad) {})) " tickets"))
    (check! "get-tickets: by ref, with last note; an unknown ref is :missing"
            #(let [ids (mapv :id (take 3 @found))
                   ts ((:get-tickets ad) (conj ids (missing-ref a (:project cfg))))]
               (expect! (= (count ts) (inc (count ids))) "one answer per ref")
               (expect! (:missing (last ts)) (str "unknown ref came back as " (pr-str (last ts))))
               (expect! (= ids (mapv :id (butlast ts))) (pr-str (map :id ts)))
               (str (count ids) " read, " (count (filter :last-note ts)) " with a last note")))
    (check! "url" #(if-let [t (first @found)] (str ((:url ad) (:id t))) (ck/skip "no ticket")))
    (check! "refs in text"
            #(if-let [t (first @found)]
               (let [rs ((:refs ad) (str "see " (:id t) " for details"))]
                 (expect! (some #{(:id t)} (map (fn [r] ((:ref-key ad) r)) rs)) (pr-str rs)) (str/join ", " rs))
               (ck/skip "no ticket")))
    (check! "a wrong token: 401, the token not in the message"
            #(if-not (:token-file cfg)
               (ck/skip "no token")
               (let [tok (str/trim (slurp (str (babashka.fs/expand-home (:token-file cfg)))))
                     bad (str (str/reverse tok) "x")
                     f (str (babashka.fs/create-temp-file))
                     _ (spit f bad)
                     msg (try ((:whoami (tickets/adapter (assoc cfg :token-file f)))) nil
                              (catch Exception e (ex-message e)))]
                 (babashka.fs/delete f)
                 (expect! (and msg (re-find #"HTTP 40[13]" msg)) (str "no 401: " msg))
                 (expect! (not (str/includes? msg bad)) "the token is in the message")
                 (expect! (not (str/includes? msg tok)) "the token is in the message")
                 (first (re-find #"HTTP 40[13]" msg)))))
    (when (#{:github :gitlab} a)
      (let [h (githost/adapter cfg)
            mine (atom nil)]
        (check! "my-open-mrs" #(let [ms ((:my-open-mrs h))] (reset! mine ms) (str (count ms) " open")))
        (check! "mr-info"
                #(if-let [r (or (env a "MR") (:ref (first @mine)))]
                   (let [m ((:mr-info h) r)]
                     (expect! (not (:error m)) (str (:error m)))
                     (expect! (not (:missing m)) (str r " not found"))
                     (str r ": " (name (:state m)) (when (:draft m) " (draft)")))
                   (ck/skip (str "no open MR of yours; set TASKDOCK_SMOKE_" (str/upper-case (name a)) "_MR"))))
        (when (= a :github)
          (check! "an owner/repo#N ref that is a pull request"
                  #(if-let [r (some-> (or (env a "MR") (:ref (first @mine)))
                                      (str/replace #"^(?:https?://[^/]+/)?([\w.-]+/[\w.-]+)/pull/(\d+)/?$" "$1#$2"))]
                     (let [t (first ((:get-tickets ad) [r]))]
                       (expect! (:pull-request t) (str r " not seen as a pull request"))
                       r)
                     (ck/skip "no pull request ref"))))))))

(defn -main
  [& args]
  (let [[adapter & more] args
        a (some-> adapter keyword)]
    (cond
      (not (#{:jira :github :redmine :gitlab} a))
      (do (println "usage: bb smoke jira|github|redmine|gitlab [--record DIR]   (env: see it/README.md)")
          (System/exit 1))
      (some #{"--write"} more)
      (do (println "bb smoke --write comes with ticket-backed workspaces (phase 4)") (System/exit 1))
      :else
      (if-let [cfg (config a)]
        (let [dir (second (drop-while #(not= "--record" %) more))
              host (some-> (:base-url cfg) (str/replace #"^https?://" "") (str/replace #"/.*$" ""))
              secrets (cond-> [] (:email cfg) (conj (:email cfg))
                        (:token-file cfg) (conj (str/trim (slurp (str (babashka.fs/expand-home (:token-file cfg)))))))]
          (println (str "taskdock smoke " (name a) " (read-only)"))
          (ck/with-recording [dir host secrets] (checks! a cfg))
          (System/exit (ck/summary!)))
        (System/exit 1)))))
