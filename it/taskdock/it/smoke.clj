(ns taskdock.it.smoke
  "`bb smoke <adapter>`: read-only checks against a server the user names (spec 8.2). It calls
  every read function of the adapter once, prints one line per check (`ok`, `FAIL <reason>`,
  `skip <why>`) and exits 0 only if nothing failed. GitHub also supports opt-in write checks
  with `--write --project owner/repo` for explicitly allowlisted repositories.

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
    :jira (str "project = " (jira/jql-str project) " ORDER BY key DESC")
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
  [a project-override]
  (let [url (env a "URL")
        project (or project-override (env a "PROJECT"))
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

(defn- write-refusal [a project]
  (let [allowed (->> (str/split (or (System/getenv "TASKDOCK_SMOKE_WRITE_PROJECTS") "") #"[,\s]+")
                     (map str/lower-case)
                     set)]
    (cond
      (not= a :github) "--write is available for GitHub"
      (not (and project (re-matches #"[\w.-]+/[\w.-]+" project))) "--write requires --project owner/repo"
      (not (allowed (str/lower-case project))) "project must be in TASKDOCK_SMOKE_WRITE_PROJECTS"
      (not (env a "TOKEN_FILE")) "--write requires TASKDOCK_SMOKE_GITHUB_TOKEN_FILE")))

(defn- write-checks! [cfg]
  (let [statuses (if-let [configured (env :github "STATUSES")]
                   (mapv str/trim (str/split configured #"," -1))
                   ["closed" "open" "not planned"])
        ad (tickets/adapter cfg)
        run! (fn [request]
               (let [plan ((:plan-write ad) request)]
                 (if (:noop? plan)
                   (ck/skip "already at the requested value")
                   (let [receipt ((:apply-write ad) plan)]
                     ;; Print the URL before verification so cleanup is possible even on failure.
                     (when (= :create (:op request))
                       (println "      created" (or (:url receipt) ((:url ad) (:ref receipt)))))
                     (let [result ((:verify-write ad) plan receipt)]
                       (expect! result (str "read-back did not confirm " (:op request) " for " (:ref receipt)))
                       result)))))]
    (when-let [{:keys [ref]}
               (check! "ticket create"
                       #(run! {:op :create :title "taskdock smoke test" :text "Temporary issue for adapter write checks."}))]
      (check! "ticket note" #(run! {:op :note :ref ref :text "taskdock smoke test comment"}))
      (doseq [user ["me" "none"]]
        (check! (str "ticket assign " user) #(run! {:op :assign :ref ref :target user})))
      (doseq [status statuses]
        (check! (str "ticket status " status) #(run! {:op :status :ref ref :target status}))))))

(defn -main
  "Run smoke checks against the configured server. Writes require an explicit allowlisted target."
  [& args]
  (let [[adapter & more] args
        a (some-> adapter keyword)
        write? (some #{"--write"} more)
        project (second (drop-while #(not= "--project" %) more))
        refusal (when write? (write-refusal a project))]
    (cond
      (not (#{:jira :github :redmine :gitlab} a))
      (do (println "usage: bb smoke jira|github|redmine|gitlab [--record DIR]   (env: see it/README.md)")
          (println "     bb smoke github --write --project owner/repo [--record DIR]")
          (System/exit 1))
      refusal
      (do (println (str "FAIL  " refusal))
          (System/exit 1))
      :else
      (if-let [cfg (config a (when write? project))]
        (let [dir (second (drop-while #(not= "--record" %) more))
              host (some-> (:base-url cfg) (str/replace #"^https?://" "") (str/replace #"/.*$" ""))
              secrets (cond-> [] (:email cfg) (conj (:email cfg))
                        (:token-file cfg) (conj (str/trim (slurp (str (babashka.fs/expand-home (:token-file cfg)))))))]
          (println (str "taskdock smoke " (name a) (if write? " (including writes)" " (read-only)")))
          (ck/with-recording [dir host secrets]
            (checks! a cfg)
            (when write? (write-checks! cfg)))
          (System/exit (ck/summary!)))
        (System/exit 1)))))
