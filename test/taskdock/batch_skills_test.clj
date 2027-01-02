(ns taskdock.batch-skills-test
  "Exercise external skill discovery through the worker CLIs and a pinned local review."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.skills :as skills]
            [taskdock.batch.store :as store]
            [taskdock.batch-test-util :refer [command git-in init-git-repo! latest]]
            [taskdock.config :as config]
            [taskdock.test-util :as tu :refer [add!]]
            [taskdock.worker :as worker]))

(def ^:private sample "---\nname: example\ndescription: Check the sample.\n---\nCheck empty inputs.\n")

(defn- fixture! [dir]
  (let [path (fs/create-dirs (fs/path dir ".agents" "skills" "example"))]
    (spit (fs/file path "SKILL.md") sample)
    (str (fs/real-path dir))))

(defn- flags [args flag]
  (for [[k v] (partition 2 1 args) :when (= flag k)] v))

(deftest worktree-discovery
  (tu/with-isolated-config
    (let [dir (fixture! (fs/path (tu/temp-dir) "skills & tools"))
          source (str (fs/path dir ".agents" "skills"))
          scratch (tu/temp-dir)
          process p/process]
      (doseq [[agent events]
              [["claude" [{:subtype "init" :permissionMode "auto"}
                          {:type "result" :subtype "success" :is_error false :result "ok"}]]
               ["copilot" [{:type "assistant.message" :data {:content "ok"}}
                           {:type "result" :exitCode 0}]]
               ["opencode" [{:type "step_start" :part {:messageID "m"}}
                            {:type "text" :part {:messageID "m" :text "ok"}}
                            {:type "step_finish" :part {:messageID "m" :reason "stop"}}]]]]
        (with-redefs [p/process
                      (fn [{:keys [env] :as opts} & args]
                        (is (= agent (first args)))
                        (is (= config/*cwd* (:dir opts)))
                        (is (= (if (= agent "opencode") [] [scratch]) (flags args "--add-dir")))
                        (case agent
                          "claude" (is (= [(str (fs/path dir ".agents"))] (flags args "--plugin-dir")))
                          "copilot" (is (= source (first (str/split (env "COPILOT_SKILLS_DIRS") #","))))
                          "opencode" (let [cfg (json/parse-string (env "OPENCODE_CONFIG_CONTENT"))]
                                       (is (= [source] (cfg "skills")))
                                       (is (= {(str (fs/unixify (fs/real-path scratch)) "/*") "allow"}
                                              (get-in cfg ["permission" "external_directory"])))))
                        (process opts "bb" "-e"
                                 (str "(slurp *in*) (println " (pr-str (str/join "\n" (map json/generate-string events))) ")")))]
          (is (= "ok" (worker/run {:agent agent :repo config/*cwd* :scratch scratch :skills-dir dir} "Review"))))))))

(deftest trusted-paths
  (tu/with-isolated-config
    (let [dir (fixture! (fs/path config/*cwd* "team skills"))
          root (tu/make-ws {:config {:agent {:skills-dir "missing"}}})
          draft #(apply command root "run" "draft" % "--no-repo" "--items" "T1" "--grant" "none" %&)]
      (add! root "Check input" "--checkout" "none")
      (doseq [raw [" " "absent" "team skills\n" root (str (fs/path root "config.edn"))]]
        (is (= 1 (:exit (draft "codex" "--skills-dir" raw)))))
      (is (= 1 (:exit (draft "codex"))))
      (is (= 1 (:exit (draft "codex" "--skills-dir" dir "--skills-dir" dir))))
      (is (= 1 (:exit (draft "codex,antigravity" "--skills-dir" dir))))
      (is (= 1 (:exit (command root "run" "antigravity" "--no-repo" "--items" "T1" "--grant" "none" "--skills-dir" dir))))
      (is (nil? (latest root)))
      (is (str/includes? (:out (draft "codex" "--skills-dir" "team skills")) dir))
      (with-redefs [fs/home (constantly (fs/path config/*cwd*))]
        (let [r (draft "codex" "--skills-dir" "~/team skills" "--json")]
          (is (= dir (:skills-dir (json/parse-string (:out r) true))) r)))
      (let [comma (fixture! (fs/path config/*cwd* "two,roots"))]
        (is (= 1 (:exit (draft "copilot" "--skills-dir" comma)))))
      (is (thrown-with-msg? Exception #"glob" (worker/validate-skills! "codex" dir ["**"])))
      (is (thrown-with-msg? Exception #"OpenCode" (worker/validate-skills! "opencode" "{file:example}" [])))
      (when-not (fs/windows?)
        (let [link (fs/path config/*cwd* "alias")]
          (fs/create-sym-link link dir)
          (is (str/includes? (:out (draft "codex" "--skills-dir" "alias")) dir))
          (fs/create-sym-link (fs/path dir "outside") root)
          (is (= 1 (:exit (draft "codex" "--skills-dir" dir))))))
      (is (nil? (latest root))))))

(deftest skill-repository-changes
  (tu/with-isolated-config
    (let [ws (config/load-workspace (tu/make-ws))
          dir (fixture! (init-git-repo! (fs/path (tu/temp-dir) "skills")))
          notes (fs/file dir "notes.txt")
          ignored (fs/file dir "output.txt")]
      (spit notes "original")
      (spit (fs/file dir ".gitignore") "output.txt\n")
      (git-in dir "add" ".agents" ".gitignore" "notes.txt")
      (git-in dir "commit" "-qm" "Example skill")
      (spit notes "already changed")
      (let [saved (skills/plan! ws ["codex"] {:skills-dir dir})
            check #(skills/check! saved)]
        (is (nil? (check)))
        (spit notes "another version")
        (is (thrown-with-msg? Exception #"skills directory changed" (check)))
        (spit notes "already changed")
        (is (nil? (check)))
        (git-in dir "add" "notes.txt")
        (is (thrown-with-msg? Exception #"skills directory changed" (check)))
        (let [staged (skills/plan! ws ["codex"] {:skills-dir dir})]
          (spit ignored "user data")
          (is (thrown-with-msg? Exception #"skills directory changed" (skills/check! staged)))
          (is (= "user data" (slurp ignored))))))))

(defn- fake-codex [dir sha calls]
  (let [process p/process]
    (fn [{:keys [in] :as opts} & args]
      (if (= "codex" (first args))
        (let [[scratch tree :as roots] (flags args "--add-dir")
              [profile permissions] (flags args "-c")]
          (swap! calls inc)
          (is (= dir (:dir opts)))
          (is (= 2 (count roots)))
          (is (= "default_permissions=\"taskdock\"" profile))
          (is (some #{"--strict-config"} args))
          (is (some #{"--skip-git-repo-check"} args))
          (is (= 2 (count (re-seq #"=\"write\"" permissions))))
          (doseq [path [tree scratch]]
            (is (str/includes? permissions (str (pr-str path) "=\"write\""))))
          (is (not (str/includes? permissions dir)))
          (is (str/includes? in (pr-str tree)))
          (is (str/includes? in (pr-str dir)))
          (is (str/includes? in "Review only"))
          (is (= "" (git-in tree "branch" "--show-current")))
          (is (= sha (git-in tree "rev-parse" "HEAD")))
          ;; Only a child that finds the fixture from cwd and reads the
          ;; pinned file can return a successful review.
          (process opts "bb" "-e"
                   (pr-str '(let [[tree out sha] *command-line-args*
                                  skill (slurp (babashka.fs/file ".agents" "skills" "example" "SKILL.md"))]
                              (slurp *in*)
                              (when (and (clojure.string/includes? skill "Check empty inputs.")
                                         (= "pinned" (slurp (babashka.fs/file tree "sample.txt"))))
                                (spit out (str "READY " sha " [tests=not-run] Checked.")))))
                   tree (first (flags args "-o")) sha))
        (apply process opts args)))))

(deftest pinned-review-and-resume
  (tu/with-isolated-config
    (let [parent (tu/temp-dir)
          repo (init-git-repo! (fs/path parent "backend"))
          _ (spit (fs/file repo "sample.txt") "pinned")
          _ (git-in repo "add" "sample.txt")
          _ (git-in repo "commit" "-qm" "Sample")
          sha (git-in repo "rev-parse" "HEAD")
          root (tu/make-ws {:config {:resources {:git-repos-under [parent]}
                                     :agent {:skills-dir "../team skills"}}})
          dir (fixture! (fs/path (fs/parent root) "team skills"))
          calls (atom 0)
          path (fs/file dir ".agents" "skills" "example" "SKILL.md")
          worker-run worker/run
          start #(command root "run" "codex" "--items" "T1" "--review-only" "--grant" "none")]
      (add! root "Review" "--checkout" "backend")
      (is (= 1 (:exit (command root "run" "draft" "codex" "--items" "T1" "--review-only" "--grant" "none"
                               "--worktree-dir" (str (fs/path dir "trees"))))))
      (with-redefs [p/process (fake-codex dir sha calls)]
        (testing "a valid reply cannot hide a change to an existing skill"
          (with-redefs [worker/run (fn [ctx prompt]
                                     (let [answer (worker-run ctx prompt)]
                                       (spit path (str/replace sample "empty" "blank"))
                                       answer))]
            (let [r (start)]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "skills directory changed") r)))
          (is (str/includes? (slurp path) "blank")))
        (let [id (:id (latest root))
              saved (config/read-edn-file (store/path id ".edn"))
              cfg (fs/file root "config.edn")]
          (is (= dir (:skills-dir saved)))
          (is (not (str/includes? (pr-str saved) "Check empty inputs.")))
          (spit cfg (pr-str (assoc (config/read-edn-file cfg) :agent {:skills-dir "missing"})))
          (let [preview (json/parse-string (:out (command root "resume" "draft" id "--json")) true)]
            (is (= dir (:skills-dir preview)))
            (is (= ["skills-dir"] (get-in preview [:items 0 :blockers])))
            (is (nil? (:command preview))))
          (is (= 1 (:exit (command root "resume" id))))
          (is (= 1 @calls))
          (spit path sample)
          (with-redefs [worker/check-available! (constantly nil)]
            (is (str/includes? (:err (command root "resume" id "--agent" "antigravity")) "--skills-dir")))
          (is (= 1 @calls))
          (let [r (command root "resume" id)]
            (is (zero? (:exit r)) r)
            (is (= 2 @calls))
            (is (= "done" (:status (latest root))))))))))
