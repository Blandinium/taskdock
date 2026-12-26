(ns taskdock.it.redmine
  "`bb it redmine`: the Redmine adapter against a real Redmine in a container (it/README.md).

  Starts the official `redmine` image (SQLite), enables the REST API and makes an API key with
  `rails runner`, loads the default statuses and trackers, then seeds through the API: a
  project, versions, a second user, issues in several statuses, a relation and notes. It runs
  read and write checks (adapter and CLI), records the responses as fixtures in
  test/resources/fixtures/redmine/ (with --record), and removes the container."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.cli :as cli]
            [taskdock.http :as http]
            [taskdock.it.checks :as ck :refer [check! expect!]]
            [taskdock.it.container :as ct]
            [taskdock.tickets.core :as tickets]))

(def image (or (System/getenv "TASKDOCK_IT_REDMINE_IMAGE") "redmine:6"))
(def cname "taskdock-it-redmine")

(defn- api-key!
  "Enable the REST API and make an API key for admin. Returns the key."
  []
  (let [out (ct/exec! cname (str "cd /usr/src/redmine && "
                                 "REDMINE_LANG=en bundle exec rake redmine:load_default_data >/dev/null 2>&1; "
                                 "bundle exec rails runner '"
                                 "Setting.rest_api_enabled = %q(1); "
                                 "t = Token.create!(user: User.find_by_login(%q(admin)), action: %q(api)); "
                                 "puts %q(KEY=) + t.value' 2>/dev/null"))]
    (or (second (re-find #"KEY=([0-9a-f]+)" out))
        (throw (ex-info (str "no API key in: " out) {})))))

(defn- seed!
  "Seed through the API as admin. Returns ids the checks need."
  [c]
  (let [post (fn [path body & [as]] (http/json! c {:method :post :path path :body body
                                                   :headers (when as {"X-Redmine-Switch-User" as})}))
        put (fn [path body & [as]] (http/request! c {:method :put :path path :body body
                                                     :headers (when as {"X-Redmine-Switch-User" as})}))
        _ (post "/projects.json" {:project {:name "Proj" :identifier "proj" :tracker_ids [1 2 3]
                                            :enabled_module_names ["issue_tracking"]}})
        bob (get-in (post "/users.json" {:user {:login "bob" :firstname "Bob" :lastname "Example"
                                                :mail "bob@example.com" :password "secret-pass-123"}})
                    [:user :id])
        role (some #(when (= "Developer" (:name %)) (:id %)) (:roles (http/json! c {:path "/roles.json"})))
        _ (doseq [u [1 bob]] (post "/projects/proj/memberships.json" {:membership {:user_id u :role_ids [role]}}))
        v (into {} (for [n ["9.0" "9.9" "9.10"]]
                     [n (get-in (post "/projects/proj/versions.json" {:version {:name n}}) [:version :id])]))
        issue (fn [subject & {:as kv}]
                (get-in (post "/issues.json" {:issue (merge {:project_id "proj" :tracker_id 1 :subject subject} kv)})
                        [:issue :id]))
        i1 (issue "Login fails" :fixed_version_id (v "9.0") :assigned_to_id 1)
        i2 (issue "Old bug" :fixed_version_id (v "9.0"))
        i3 (issue "Export slow" :fixed_version_id (v "9.10"))
        i4 (issue "Docs" :fixed_version_id (v "9.9"))
        i5 (issue "No version yet" :assigned_to_id 1)]
    ;; Redmine ignores status_id on create (the workflow starts every issue in its default
    ;; status), so statuses are set by an update.
    (put (str "/issues/" i1 ".json") {:issue {:status_id 2}})
    (put (str "/issues/" i2 ".json") {:issue {:status_id 5 :notes "fixed long ago"}})
    (put (str "/issues/" i1 ".json") {:issue {:notes "first look"}})
    (put (str "/issues/" i1 ".json") {:issue {:notes "found it"}} "bob")
    ;; A change without a note: the last *note* stays bob's.
    (put (str "/issues/" i1 ".json") {:issue {:done_ratio 50}})
    (post (str "/issues/" i3 "/relations.json") {:relation {:issue_to_id i4 :relation_type "blocks"}})
    ;; Redmine has no API to create field definitions. Seed one in the disposable container.
    (ct/exec! cname (str "cd /usr/src/redmine && bundle exec rails runner '"
                         "IssueCustomField.create!(name: %q(Release channel), field_format: %q(list), "
                         "possible_values: [%q(preview), %q(stable)], is_for_all: true, tracker_ids: [1])'"))
    {:i1 i1 :i2 i2 :i3 i3 :i4 i4 :i5 i5}))

(defn- run-cli
  "Run taskdock in-process; returns {:exit :out :err}."
  [& args]
  (let [err (java.io.StringWriter.)
        exit (atom nil)
        out (with-out-str (binding [*err* err] (reset! exit (cli/run (map str args)))))]
    {:exit @exit :out out :err (str err)}))

(defn- checks!
  [url key {:keys [i1 i2 i3 i4 i5]}]
  (let [tf (str (fs/path (fs/create-temp-dir) "token"))
        _ (spit tf key)
        cfg {:adapter :redmine :base-url url :token-file tf}
        a (tickets/adapter cfg)
        refs (fn [& ns] (mapv #(str "#" %) ns))]
    (check! "whoami" #(let [w ((:whoami a))] (expect! (= 1 w) (str "got " w)) (str "user " w)))
    (check! "search: open issues of a project, in query order"
            #(let [ts ((:search a) {"project_id" "proj" "status_id" "open" "sort" "id"} {})]
               (expect! (= (refs i1 i3 i4 i5) (mapv :id ts)) (pr-str (map :id ts)))
               (expect! (= [:in-progress :todo :todo :todo] (mapv :status-category ts)) (pr-str (map :status-category ts)))
               (expect! (= ["9.0" "9.10" "9.9" nil] (mapv :version ts)) (pr-str (map :version ts)))
               (str (count ts) " tickets")))
    (check! "search: closed issue is :done"
            #(let [t (first (filter (comp #{(str "#" i2)} :id) ((:search a) {"project_id" "proj" "status_id" "*"} {})))]
               (expect! (= :done (:status-category t)) (pr-str t))))
    (check! "search: query as text (key=value&...)"
            #(let [ts ((:search a) "project_id=proj&status_id=closed" {})]
               (expect! (= (refs i2) (mapv :id ts)) (pr-str (map :id ts)))))
    (check! "search: saved query (query_id)" #(ck/skip "saved queries cannot be made through the API"))
    (check! "mine: open issues assigned to me"
            #(let [ts ((:mine a) {})]
               (expect! (= (set (refs i1 i5)) (set (map :id ts))) (pr-str (map :id ts)))))
    (check! "get-tickets: batch, last note, missing"
            #(let [[t1 t2 t9 tx] ((:get-tickets a) [(str "#" i1) (str "#" i2) "#999" "x"])]
               (expect! (and (:missing tx) (= "x" (:id tx))) (pr-str tx))
               (expect! (= "Bob Example" (get-in t1 [:last-note :author])) (pr-str (:last-note t1)))
               (expect! (= :done (:status-category t2)) (pr-str t2))
               (expect! (:missing t9) (pr-str t9))))
    (check! "url" #(let [u ((:url a) (str "#" i1))] (expect! (= (str url "/issues/" i1) u) u) u))
    (check! "a bad key: 401, and the key is not in the message"
            #(let [bad (str/reverse key)
                   tf2 (str (fs/path (fs/create-temp-dir) "token"))
                   _ (spit tf2 bad)
                   msg (try ((:whoami (tickets/adapter (assoc cfg :token-file tf2)))) nil
                            (catch Exception e (ex-message e)))]
               (expect! (and msg (str/includes? msg "401")) (str msg))
               (expect! (not (str/includes? msg bad)) msg)))
    ;; The CLI on a workspace that reads this Redmine.
    (let [root (str (fs/path (fs/create-temp-dir) "ws"))
          _ (run-cli "init" root)
          _ (spit (str (fs/path root "config.edn"))
                  (pr-str {:tickets (assoc cfg :query {"project_id" "proj" "status_id" "open" "sort" "id"})}))
          pf (str (fs/path (fs/parent root) "p.txt"))
          _ (spit pf "prompt")
          add (fn [t & refs] (-> (apply run-cli "add" "--root" root "--title" t "--prompt-file" pf refs) :out str/trim
                                 fs/file-name str (str/replace #"\.md$" "")))
          a1 (add "Fix login" "--ticket" (str "#" i1))
          _a2 (add "Old" "--ticket" (str "#" i2))]
      (check! "cli refs"
              #(let [r (run-cli "refs" "--root" root a1)]
                 (expect! (zero? (:exit r)) (:err r))
                 (expect! (re-find #"In Progress\s+Login fails" (:out r)) (:out r))))
      (check! "cli tickets: versions in numeric order, covering items, done candidates"
              #(let [r (run-cli "tickets" "--root" root)
                     out (:out r)]
                 (expect! (zero? (:exit r)) (:err r))
                 (expect! (< (str/index-of out "## 9.0") (str/index-of out "## 9.9") (str/index-of out "## 9.10")) out)
                 (expect! (re-find (re-pattern (str "\\| #" i1 " \\| In Progress \\| \\S+ Bob Example \\| T1 \\|")) out) out)
                 (expect! (str/includes? out "all done or closed: 1") out)))
      (check! "cli link: unknown issue refused"
              #(let [r (run-cli "link" "--root" root a1 "--ticket" "#999")]
                 (expect! (= 1 (:exit r)) (pr-str r))))
      (check! "cli tickets -q: from cache, no network"
              #(let [r (run-cli "tickets" "--root" root "-q")]
                 (expect! (zero? (:exit r)) (:err r))
                 (expect! (str/includes? (:out r) "(cached") (:out r)))))))

(defn- write-checks!
  "Exercise the CLI against the disposable project and collect scrubbed write responses."
  [url key dir]
  (let [tmp (fs/create-temp-dir)
        root (str (fs/path tmp "ws"))
        token (str (fs/path tmp "token"))
        host (str/replace url #"^https?://" "")
        responses (atom [])
        run! (fn [op & args]
               (let [{:keys [exit out err]}
                     (apply run-cli (ck/approved-args run-cli
                                                      (concat ["ticket" op "--root" root "--by" "redmine-it"] args)
                                                      "write to the disposable Redmine project"))]
                 (expect! (zero? exit) err)
                 out))
        record! (fn [{:keys [method url body]}]
                  (when (seq body)
                    (let [path (str (.getRawPath (java.net.URI. url)))
                          entry {:method method :path path :body (json/parse-string body true)}]
                      (swap! responses conj (ck/scrub-json entry host [key])))))]
    (try
      (spit token key)
      (expect! (zero? (:exit (run-cli "init" root))) "could not initialize write workspace")
      (spit (str (fs/path root "config.edn"))
            (pr-str {:tickets {:adapter :redmine :base-url url :token-file token
                               :create {:project "proj" :type "Bug"}}}))
      (binding [http/*recorder* (when dir record!)]
        (when-let [ref
                   (check! "ticket create"
                           #(let [out (run! "create" "--title" "Write check" "--text" "First\n\n*Second*"
                                            "--field" "Release channel=preview")
                                  ref (re-find #"#\d+" out)]
                              (expect! ref out)
                              (println "      created" (str url "/issues/" (subs ref 1)))
                              ref))]
          (check! "ticket note" #(expect! (str/includes? (run! "note" ref "--text" "A *plain* note")
                                                         "#change-")
                                          "no journal URL"))
          (check! "ticket edit" #(expect! (str/includes? (run! "edit" ref "--title" "Write check, edited"
                                                               "--text" "New\n\n*text*")
                                                         " edited: ")
                                          "no edited line"))
          ;; Redmine stores CRLF: the same text again must still be a no-op.
          (check! "ticket edit again is a no-op"
                  #(expect! (str/includes? (run! "edit" ref "--text" "New\n\n*text*") "Nothing to do")
                            "not a no-op"))
          (check! "ticket assign me" #(run! "assign" ref "me"))
          (check! "ticket assign none" #(run! "assign" ref "none"))
          (check! "ticket status with a custom field"
                  #(run! "status" ref "In Progress" "--field" "Release channel=stable"))
          (check! "ticket set custom field" #(run! "set" ref "Release channel" "preview"))
          (doseq [status ["Resolved" "Closed"]]
            (check! (str "ticket status " status) #(run! "status" ref status)))))
      (when dir
        (spit (str (fs/path dir "write-responses.json"))
              (json/generate-string @responses {:pretty true})))
      (finally (fs/delete-tree tmp)))))

(defn -main
  "Start, seed, check, record (with --record), remove. Exit 0 only if nothing failed."
  [& args]
  (let [record? (some #{"--record"} args)
        keep? (some #{"--keep"} args)]
    (println (str "Redmine " image " with " (ct/engine) "..."))
    (let [{:keys [url]} (ct/run! cname image 3000)]
      (try
        (ct/wait-ready! url 300)
        (let [key (api-key!)
              c (http/client {:name "redmine" :base url :headers {"X-Redmine-API-Key" key} :secrets [key]})
              ids (seed! c)
              dir (when record? (str (fs/path "test" "resources" "fixtures" "redmine")))]
          (when dir (fs/delete-tree dir))
          (ck/with-recording [dir (str/replace url #"^https?://" "") [key]]
            (checks! url key ids))
          (write-checks! url key dir)
          (when keep?
            (let [f (str (fs/create-temp-file {:prefix "redmine-key-"}))]
              (spit f key)
              (println "API key in" f))))
        (catch Exception e
          (println "FAIL  setup:" (ex-message e))
          (swap! ck/results conj :fail))
        (finally
          (if keep?
            (println "kept container" cname "at" url)
            (ct/rm! cname)))))
    (when (pos? (ck/summary!)) (throw (ex-info "checks failed" {:babashka/exit 1})))))
