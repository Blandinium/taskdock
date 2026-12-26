(ns taskdock.it.gitlab
  "`bb it gitlab`: the GitLab issue and merge-request adapters against a real GitLab CE in a
  container (it/README.md). It needs about 4 GB of RAM and several minutes to boot, so CI does not
  run it.

  Seed: a root token (`gitlab-rails runner`), a second user, a group with two projects, labels,
  milestones, issues (open, closed, assigned, with notes), an issue link, and merge requests in
  each state: open, draft, closed, merged. Then the read and ticket write checks; with
  --record the responses become fixtures in test/resources/fixtures/gitlab/.

  The container's external URL is http://gitlab.example.com, so the URLs GitLab puts in its
  answers are already free of local host names."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.cli :as cli]
            [taskdock.githost.core :as githost]
            [taskdock.http :as http]
            [taskdock.it.checks :as ck :refer [check! expect!]]
            [taskdock.it.container :as ct]
            [taskdock.tickets.core :as tickets]))

(def image (or (System/getenv "TASKDOCK_IT_GITLAB_IMAGE") "gitlab/gitlab-ce:latest"))
(def cname "taskdock-it-gitlab")
(def token "glpat-taskdockIT0123456789ab")

;; Smaller than the defaults, so the container fits in about 4 GB.
(def omnibus-config
  (str "external_url 'http://gitlab.example.com'; "
       "puma['worker_processes'] = 0; sidekiq['concurrency'] = 5; "
       "prometheus_monitoring['enable'] = false; gitlab_rails['usage_ping_enabled'] = false;"))

(defn- root-token!
  "Make a personal access token for root with a known value."
  []
  (ct/exec! cname (str "gitlab-rails runner \""
                       "t = User.find_by_username('root').personal_access_tokens.create!("
                       "scopes: ['api', 'sudo'], name: 'taskdock-it', expires_at: 30.days.from_now); "
                       "t.set_token('" token "'); t.save!\"")))

(defn- wait-until!
  "Call f every second until it returns truthy, for at most secs; returns its value."
  [secs what f]
  (let [end (+ (System/currentTimeMillis) (* 1000 secs))]
    (loop []
      (or (f)
          (if (> (System/currentTimeMillis) end)
            (throw (ex-info (str "timed out waiting for " what) {}))
            (do (Thread/sleep 1000) (recur)))))))

(defn- seed!
  "Seed through the API as root. Returns what the checks need."
  [c]
  (let [req (fn [method path & [body as]]
              (http/json! c {:method method :path path :body body :headers (when as {"Sudo" as})}))
        post (fn [path body & [as]] (req :post path body as))
        put (fn [path body & [as]] (req :put path body as))
        enc http/enc
        bob (:id (post "/users" {:email "bob@example.com" :username "bob" :name "Bob Example"
                                 :password "Secret-Pass-12345!x" :skip_confirmation true}))
        grp (:id (post "/groups" {:name "grp" :path "grp" :visibility "private"}))
        proj (fn [n] (:id (post "/projects" {:name n :path n :namespace_id grp :initialize_with_readme true})))
        app (proj "app")
        server (proj "server")
        _ (doseq [p [app server]] (post (str "/projects/" p "/members") {:user_id bob :access_level 30}))
        _ (post (str "/projects/" app "/labels") {:name "taskdock" :color "#428BCA"})
        ms (into {} (for [m ["9.0" "9.9" "9.10"]]
                      [m (:id (post (str "/projects/" app "/milestones") {:title m}))]))
        issue (fn [title & {:as kv}] (:iid (post (str "/projects/" app "/issues")
                                                 (merge {:title title :labels "taskdock"} kv))))
        root-id (:id (req :get "/user"))
        i1 (issue "Login fails" :milestone_id (ms "9.0") :assignee_ids [root-id])
        i2 (issue "Old bug" :milestone_id (ms "9.0"))
        i3 (issue "Export slow" :milestone_id (ms "9.10"))
        i4 (issue "Docs" :milestone_id (ms "9.9"))
        i5 (issue "No milestone" :assignee_ids [root-id])
        _ (put (str "/projects/" app "/issues/" i2) {:state_event "close"})
        _ (post (str "/projects/" app "/issues/" i1 "/notes") {:body "first look"})
        _ (post (str "/projects/" app "/issues/" i1 "/notes") {:body "found it"} "bob")
        ;; A system note comes after bob's note; the adapter must skip it.
        _ (put (str "/projects/" app "/issues/" i1) {:labels "taskdock,bug"})
        link (try (post (str "/projects/" app "/issues/" i3 "/links")
                        {:target_project_id app :target_issue_iid i4 :link_type "blocks"})
                  :blocks
                  (catch Exception _
                    ;; The free edition has only `relates_to` links.
                    (post (str "/projects/" app "/issues/" i3 "/links")
                          {:target_project_id app :target_issue_iid i4 :link_type "relates_to"})
                    :relates-to))
        ;; Merge requests in grp/server: a branch with one commit each.
        mr (fn [branch title]
             (post (str "/projects/" server "/repository/commits")
                   {:branch branch :start_branch "main" :commit_message title
                    :actions [{:action "create" :file_path (str branch ".txt") :content title}]})
             (:iid (post (str "/projects/" server "/merge_requests")
                         {:source_branch branch :target_branch "main" :title title})))
        m-open (mr "open-1" "Speed up export")
        m-draft (mr "draft-1" "Draft: Rework cache")
        m-closed (mr "closed-1" "Abandoned idea")
        m-merged (mr "merged-1" "Fix login")]
    (post (str "/projects/" server "/merge_requests/" m-open "/discussions")
          {:body "Please review the export change."})
    (put (str "/projects/" server "/merge_requests/" m-closed) {:state_event "close"})
    ;; GitLab checks mergeability in the background: wait until it says it can merge.
    (wait-until! 120 "the MR to be mergeable"
                 #(= "can_be_merged" (:merge_status (req :get (str "/projects/" server "/merge_requests/" m-merged)))))
    (wait-until! 60 "the merge"
                 #(try (put (str "/projects/" server "/merge_requests/" m-merged "/merge") {}) true
                       (catch Exception _ nil)))
    {:app app :server server :i1 i1 :i2 i2 :i3 i3 :i4 i4 :i5 i5 :link link
     :m-open m-open :m-draft m-draft :m-closed m-closed :m-merged m-merged :enc enc}))

(defn- run-cli [& args]
  (let [err (java.io.StringWriter.)
        exit (atom nil)
        out (with-out-str (binding [*err* err] (reset! exit (cli/run (map str args)))))]
    {:exit @exit :out out :err (str err)}))

(defn- checks!
  [url {:keys [i1 i2 i3 i4 i5 link m-open m-draft m-closed m-merged]}]
  (let [tf (str (fs/path (fs/create-temp-dir) "token"))
        _ (spit tf token)
        tcfg {:adapter :gitlab :base-url url :token-file tf :project "grp/app"}
        hcfg {:adapter :gitlab :base-url url :token-file tf :project-aliases {"server" "grp/server"}}
        a (tickets/adapter tcfg)
        h (githost/adapter hcfg)
        ref #(str "grp/app#" %)]
    (check! "whoami" #(let [w ((:whoami a))] (expect! (= "root" w) (str w)) w))
    (check! "search: project issues, opened, in query order"
            #(let [ts ((:search a) {"project_id" "grp/app" "state" "opened" "labels" "taskdock"
                                    "order_by" "created_at" "sort" "asc"} {})]
               (expect! (= (map ref [i1 i3 i4 i5]) (map :id ts)) (pr-str (map :id ts)))
               (expect! (= ["9.0" "9.10" "9.9" nil] (map :version ts)) (pr-str (map :version ts)))
               ;; Newer GitLab links issues as work items (`/-/work_items/N`); both forms open the issue.
               (expect! (re-find #"^http://gitlab\.example\.com/grp/app/-/(issues|work_items)/\d+$" (str (:url (first ts)))) (:url (first ts)))
               (str (count ts) " tickets")))
    (check! "search: group issues, query as text"
            #(let [ts ((:search a) "group_id=grp&state=closed" {})]
               (expect! (= [(ref i2)] (map :id ts)) (pr-str (map :id ts)))
               (expect! (= :done (:status-category (first ts))) "")))
    (check! "mine: assigned to me, opened"
            #(let [ts ((:mine a) {})]
               (expect! (= (set (map ref [i1 i5])) (set (map :id ts))) (pr-str (map :id ts)))))
    (check! "get-tickets: last note skips system notes; #N in :project; missing"
            #(let [[t1 t2 t9] ((:get-tickets a) [(ref i1) (str "#" i2) (ref 999)])]
               (expect! (= "bob" (get-in t1 [:last-note :author])) (pr-str (:last-note t1)))
               (expect! (= :done (:status-category t2)) (pr-str t2))
               (expect! (:missing t9) (pr-str t9))))
    (check! "issue links" #(str "free edition link type: " (name link)))
    (check! "mr-info: opened, draft, closed, merged"
            #(let [st (fn [n] ((:mr-info h) (str "server!" n)))
                   o (st m-open) d (st m-draft) c (st m-closed) m (st m-merged)]
               (expect! (= [:opened :opened :closed :merged] (map :state [o d c m])) (pr-str (map :state [o d c m])))
               (expect! (and (:draft d) (not (:draft o))) "draft flag")
               (expect! (:merged-at m) "merged-at")
               (expect! (= (str "grp/server!" m-open) (:ref o)) (:ref o))))
    (check! "mr-info: full path and URL refs; unknown alias"
            #(let [u ((:mr-info h) (str "http://gitlab.example.com/grp/server/-/merge_requests/" m-merged))
                   p ((:mr-info h) (str "grp/server!" m-closed))
                   x ((:mr-info h) "nope!1")
                   n ((:mr-info h) "server!999")]
               (expect! (= :merged (:state u)) (pr-str u))
               (expect! (= :closed (:state p)) (pr-str p))
               (expect! (:error x) (pr-str x))
               (expect! (:missing n) (pr-str n))))
    (check! "mr-detail and mr-threads"
            #(let [ref (str "server!" m-open)
                   detail ((:mr-detail h) ref)
                   threads ((:mr-threads h) ref)]
               (expect! (= ["open-1" "main" "root"] ((juxt :source :target :author) detail))
                        (pr-str detail))
               (expect! (some (fn [t]
                                (and (:id t)
                                     (= "Please review the export change." (get-in t [:notes 0 :text]))))
                              threads)
                        (pr-str threads))))
    (check! "my-open-mrs: open and draft"
            #(let [ms ((:my-open-mrs h))]
               (expect! (= #{(str "grp/server!" m-open) (str "grp/server!" m-draft)} (set (map :ref ms))) (pr-str (map :ref ms)))))
    ;; The CLI on a workspace that reads this GitLab.
    (let [root (str (fs/path (fs/create-temp-dir) "ws"))
          _ (run-cli "init" root)
          _ (spit (str (fs/path root "config.edn"))
                  (pr-str {:tickets (assoc tcfg :query {"project_id" "grp/app" "state" "opened"})
                           :git-host hcfg}))
          pf (str (fs/path (fs/parent root) "p.txt"))
          _ (spit pf "prompt")
          add (fn [t & refs] (-> (apply run-cli "add" "--root" root "--title" t "--prompt-file" pf refs) :out str/trim
                                 fs/file-name str (str/replace #"\.md$" "")))
          a1 (add "Fix login" "--ticket" (ref i1) "--mr" (str "server!" m-merged))
          a2 (add "Speed up" "--mr" (str "server!" m-open))]
      (check! "cli refs"
              #(let [out (:out (run-cli "refs" "--root" root a1))]
                 (expect! (re-find #"grp/app#\d+\s+ticket\s+opened\s+Login fails" out) out)
                 (expect! (re-find #"server!\d+\s+mr\s+MERGED \d{4}-\d\d-\d\d" out) out)))
      (check! "cli mrs"
              #(let [out (:out (run-cli "mrs" "--root" root))]
                 (expect! (re-find (re-pattern (str "grp/server!" m-open "\\s+opened\\s+" a2)) out) out)
                 (expect! (re-find (re-pattern (str a1 "\\s+Fix login\\s+server!" m-merged " MERGED")) out) out)))
      (check! "cli status: blocked on a merged MR is UNBLOCKED?"
              #(do (run-cli "block" "--root" root a1 "--reason" (str "waits on server!" m-merged) "--by" "alice")
                   (let [out (:out (run-cli "status" "--root" root))]
                     (expect! (re-find #"MRs: server!\d+ MERGED .*UNBLOCKED\?" out) out))))
      (check! "cli tickets"
              #(let [r (run-cli "tickets" "--root" root)]
                 (expect! (zero? (:exit r)) (:err r))
                 (expect! (str/includes? (:out r) "## 9.0: 1 open") (:out r)))))))

(defn- write-checks!
  "Exercise the CLI against the seeded GitLab project and record its scrubbed responses."
  [url dir]
  (let [tmp (fs/create-temp-dir)
        root (str (fs/path tmp "ws"))
        tf (str (fs/path tmp "token"))
        host (str/replace url #"^https?://" "")
        responses (atom [])
        run! (fn [op & args]
               (let [{:keys [exit out err]}
                     (apply run-cli (ck/approved-args run-cli
                                                      (concat ["ticket" op "--root" root "--by" "gitlab-it"] args)
                                                      "write to the disposable GitLab project"))]
                 (expect! (zero? exit) err)
                 out))
        record! (fn [{:keys [method url body]}]
                  (when (and (#{:post :put} method) (seq body))
                    (let [path (.getRawPath (java.net.URI. url))
                          entry {:method method :path path :body (json/parse-string body true)}]
                      (swap! responses conj (ck/scrub-json entry host [token])))))]
    (try
      (spit tf token)
      (expect! (zero? (:exit (run-cli "init" root))) "could not initialize write workspace")
      (spit (str (fs/path root "config.edn"))
            (pr-str {:tickets {:adapter :gitlab :base-url url :token-file tf :project "grp/app"
                               :create {:labels ["taskdock"]}
                               :status-labels ["in progress" "blocked"]}}))
      (binding [http/*recorder* (when dir record!)]
        (when-let [ref (check! "ticket create"
                               #(let [out (run! "create" "--title" "Write check" "--text" "Temporary issue.")
                                      ref (re-find #"grp/app#\d+" out)]
                                  (expect! ref out)
                                  (println "      created" (str/trim out))
                                  ref))]
          (check! "ticket note" #(expect! (str/includes? (run! "note" ref "--text" "A *plain* note")
                                                         "#note_")
                                          "no note URL"))
          (check! "ticket edit" #(expect! (str/includes? (run! "edit" ref "--title" "Write check, edited"
                                                               "--text" "New\n\n*text*")
                                                         " edited: ")
                                          "no edited line"))
          (check! "ticket edit again is a no-op"
                  #(expect! (str/includes? (run! "edit" ref "--text" "New\n\n*text*") "Nothing to do")
                            "not a no-op"))
          (doseq [user ["bob" "me" "none"]]
            (check! (str "ticket assign " user) #(run! "assign" ref user)))
          (doseq [status ["in progress" "blocked" "closed" "open" "closed"]]
            (check! (str "ticket status " status)
                    #(let [out (run! "status" ref status)]
                       (expect! (str/includes? out (str "status: " status)) out))))))
      (when (and dir (not-any? #{:fail} @ck/results))
        (spit (str (fs/path dir "write-responses.json"))
              (json/generate-string @responses {:pretty true})))
      (finally (fs/delete-tree tmp)))))

(defn- mr-write-checks!
  "Exercise MR creation, editing and discussion writes on the disposable GitLab project."
  [c url {:keys [server m-open]}]
  (let [tmp (fs/create-temp-dir)
        root (str (fs/path tmp "ws"))
        tf (str (fs/path tmp "token"))
        ref (str "grp/server!" m-open)
        path (str "/projects/" (http/enc "grp/server") "/merge_requests/" m-open)
        run! (fn [command & args]
               (let [{:keys [exit out err]}
                     (apply run-cli "mr" command "--root" root "--by" "gitlab-it" args)]
                 (expect! (zero? exit) err)
                 out))
        approved! (fn [command & args]
                    (let [{:keys [exit out err]}
                          (apply run-cli (ck/approved-args run-cli
                                                           (concat ["mr" command "--root" root "--by" "gitlab-it"] args)
                                                           "write to the disposable GitLab project"))]
                      (expect! (zero? exit) err)
                      out))
        write! (fn [command & args] (apply approved! command ref args))]
    (try
      (spit tf token)
      (expect! (zero? (:exit (run-cli "init" root))) "could not initialize MR write workspace")
      (spit (str (fs/path root "config.edn"))
            ;; :user :by is the run's own --by, so `mr approve` runs as the user would.
            (pr-str {:user {:by "gitlab-it"}
                     :git-host {:adapter :gitlab :base-url url :token-file tf
                                :project-aliases {"server" "grp/server"}}}))
      (when-let [opened
                 (check! "mr open with default target"
                         #(let [args ["--repo" "server" "--source" "write-check"
                                      "--title" "Write check" "--draft"]]
                            (http/json! c {:method :post :path (str "/projects/" server "/repository/commits")
                                           :body {:branch "write-check" :start_branch "main"
                                                  :commit_message "Add write check"
                                                  :actions [{:action "create" :file_path "write-check.txt"
                                                             :content "Write check"}]}})
                            (expect! (str/includes? (apply run! "draft" "open" args) "write-check -> main")
                                     "draft did not resolve the default branch")
                            (let [out (apply approved! "open" args)
                                  opened (re-find #"grp/server!\d+" out)
                                  duplicate (apply run-cli "mr" "draft" "open" "--root" root
                                                   "--by" "gitlab-it" args)]
                              (expect! opened out)
                              (expect! (and (= 1 (:exit duplicate)) (str/includes? (:err duplicate) opened))
                                       "duplicate branch pair was not reported")
                              opened)))]
        (check! "mr edit title, description and draft status"
                #(let [args [opened "--title" "Updated write check" "--text" "Updated details" "--ready"]]
                   (apply approved! "edit" args)
                   (expect! (str/includes? (apply run! "edit" args) "Nothing to do")
                            "repeated edit did not become a no-op"))))
      (check! "mr note"
              #(let [draft (run! "draft" "note" ref "--text" "A general note")]
                 (expect! (str/includes? draft "mr-comment: not granted") draft)
                 (write! "note" "--text" "A general note")))
      (check! "mr reply turns a general note into a thread"
              #(let [discussions (http/json! c {:path (str path "/discussions")})
                     thread (some (fn [d] (when (and (:individual_note d)
                                                     (= "A general note" (get-in d [:notes 0 :body])))
                                            (:id d))) discussions)]
                 (expect! thread "missing individual note")
                 (run! "draft" "reply" ref thread "--text" "Thanks.")
                 (write! "reply" thread "--text" "Thanks.")
                 (let [updated (http/json! c {:path (str path "/discussions/" thread)})]
                   (expect! (and (false? (:individual_note updated))
                                 (= ["A general note" "Thanks."] (mapv :body (:notes updated))))
                            "the reply did not join the original note"))))
      (when-let [thread
                 (check! "create diff discussion for MR write checks"
                         #(let [position (wait-until! 60 "the MR diff refs"
                                                      (fn [] (let [refs (:diff_refs (http/json! c {:path path}))]
                                                               (when (and refs (every? refs [:base_sha :head_sha :start_sha]))
                                                                 refs))))
                                discussion (http/json! c {:method :post :path (str path "/discussions")
                                                          :body {:body "Review the new line."
                                                                 :position (assoc position :position_type "text"
                                                                                  :old_path "open-1.txt" :new_path "open-1.txt"
                                                                                  :new_line 1)}})]
                            (expect! (some? (:id discussion)) "GitLab returned no discussion ID")
                            (:id discussion)))]
        (check! "mr reply" #(write! "reply" thread "--text" "Reviewed the new line."))
        (check! "mr resolve" #(write! "resolve" thread))
        (check! "mr resolve again is a no-op"
                #(let [out (run! "resolve" ref thread)]
                   (expect! (str/includes? out "Nothing to do") out)))
        (check! "mr unresolve" #(write! "resolve" thread "--unresolve"))
        (check! "mr review --comment"
                #(let [draft (run! "draft" "review" ref "--comment" "--text" "Looks fine so far.")]
                   (expect! (str/includes? draft "mr-comment: not granted") draft)
                   (write! "review" "--comment" "--text" "Looks fine so far.")))
        ;; The ref comes back quoted: `!` is history expansion in interactive shells.
        (check! "mr approve refuses an agent and prints the command"
                #(let [{:keys [exit err]} (run-cli "mr" "approve" ref "--root" root
                                                   "--by" "claude-it")]
                   (expect! (and (= 1 exit)
                                 (str/includes? err (str "taskdock mr approve '" ref "' --by ")))
                            err)))
        ;; The root user wrote the MR; GitLab CE lets an author approve unless the project forbids it.
        (check! "mr approve again resolves the open thread, then unapprove"
                #(let [draft (run! "draft" "approve" ref)
                       sha (:sha (http/json! c {:path path}))]
                   (expect! (str/includes? draft thread) (str "draft does not list " thread ": " draft))
                   (expect! (str/includes? (run! "approve" ref "--sha" sha "--keep-threads") " approved")
                            "approval did not verify")
                   (expect! (str/includes? (run! "approve" ref "--sha" sha) "already approved; resolved")
                            "repeat approval did not resolve the thread")
                   ;; GitLab keeps the resolved flag on each resolvable note of a discussion.
                   (expect! (some (fn [d] (and (= thread (str (:id d)))
                                               (every? :resolved (filter :resolvable (:notes d)))))
                                  (http/json! c {:path (str path "/discussions")}))
                            "the thread is still open after approval")
                   (expect! (str/includes? (run! "approve" ref "--unapprove") "approval withdrawn")
                            "unapprove did not verify")
                   (expect! (str/includes? (run! "approve" ref "--unapprove") "nothing to withdraw")
                            "repeat unapprove did not report a no-op"))))
      (check! "mr merge requires a green pipeline and verifies the merged MR"
              #(let [mr (http/json! c {:path path})
                     refused (run-cli "mr" "draft" "merge" ref "--root" root "--by" "gitlab-it")]
                 (expect! (and (= 1 (:exit refused))
                               (str/includes? (:err refused) "pipeline or required checks"))
                          "merge draft accepted an MR without CI")
                 ;; An external commit status gives the disposable project CI without a runner.
                 (http/json! c {:method :post :path (str "/projects/" server "/statuses/" (:sha mr))
                                :body {:state "success" :name "external-ci" :ref (:source_branch mr)}})
                 (wait-until! 120 "the MR head pipeline to pass"
                              (fn [] (let [live (http/json! c {:path path})]
                                       (and (= "success" (get-in live [:head_pipeline :status]))
                                            (= "mergeable" (:detailed_merge_status live))))))
                 (expect! (str/includes? (run! "draft" "merge" ref) (:sha mr))
                          "merge draft did not pin the head")
                 (expect! (str/includes? (write! "merge" "--sha" (:sha mr)) " merged")
                          "merge did not verify")))
      (finally (fs/delete-tree tmp)))))

(defn -main
  "Start, seed, check, record (with --record), remove (unless --keep)."
  [& args]
  (let [record? (some #{"--record"} args)
        keep? (some #{"--keep"} args)]
    (println (str "GitLab " image " with " (ct/engine) " (boots in several minutes)..."))
    (let [{:keys [url]} (ct/run! cname image 80 ["--shm-size" "256m" "-e" (str "GITLAB_OMNIBUS_CONFIG=" omnibus-config)])]
      (try
        (ct/wait-ready! (str url "/users/sign_in") 900)
        (println "ready; making the root token")
        (root-token!)
        (let [c (http/client {:name "gitlab" :base (str url "/api/v4") :headers {"PRIVATE-TOKEN" token} :secrets [token]})
              _ (println "seeding")
              ids (seed! c)
              dir (when record? (str (fs/path "test" "resources" "fixtures" "gitlab")))]
          (when dir (fs/delete-tree dir))
          (ck/with-recording [dir (str/replace url #"^https?://" "") [token]]
            (checks! url ids))
          (write-checks! url dir)
          (mr-write-checks! c url ids))
        (catch Exception e
          (println "FAIL  setup:" (ex-message e))
          (swap! ck/results conj :fail))
        (finally
          (if keep?
            (println "kept container" cname "at" url)
            (ct/rm! cname)))))
    (when (pos? (ck/summary!)) (throw (ex-info "checks failed" {:babashka/exit 1})))))
