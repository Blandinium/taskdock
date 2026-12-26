(ns taskdock.version-test
  "`taskdock --version` on throwaway git repositories and on this checkout."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.config :as config]
            [taskdock.repos :as repos]
            [taskdock.test-util :as tu :refer [run-cli]]
            [taskdock.version :as version]))

(def ^:private bb-version (System/getProperty "babashka.version"))

(defn- git [dir & args]
  (str/trim (:out (apply p/shell {:dir (str dir) :out :string
                                  :extra-env {"GIT_AUTHOR_DATE" "2026-01-02T12:00:00Z"
                                              "GIT_COMMITTER_DATE" "2026-01-03T12:00:00Z"}}
                         "git" "-c" "user.name=alice" "-c" "user.email=alice@example.com"
                         "-c" "commit.gpgsign=false" args))))

(defn- repo!
  "A repository with one committed file, a.txt."
  []
  (let [dir (fs/path (tu/temp-dir) "checkout")]
    (fs/create-dirs dir)
    (git dir "init" "-q")
    (spit (str (fs/path dir "a.txt")) "a\n")
    (git dir "add" "a.txt")
    (git dir "commit" "-qm" "initial")
    dir))

(deftest version-line
  (is (= "taskdock e5a7876 (2026-12-22), babashka 1.2.3"
         (version/line {:commit "e5a7876" :date "2026-12-22" :modified false :babashka "1.2.3"})))
  (is (= "taskdock e5a7876 (2026-12-22, uncommitted changes), babashka 1.2.3"
         (version/line {:commit "e5a7876" :date "2026-12-22" :modified true :babashka "1.2.3"})))
  (is (= "taskdock e5a7876 (2026-12-22, changes not checked), babashka 1.2.3"
         (version/line {:commit "e5a7876" :date "2026-12-22" :modified nil :babashka "1.2.3"})))
  (is (= "taskdock unknown, babashka 1.2.3"
         (version/line {:commit nil :date nil :modified nil :babashka "1.2.3"}))))

(deftest version-of-a-checkout
  (when (fs/which "git")
    (let [dir (repo!)
          want {:commit (git dir "rev-parse" "--short" "HEAD") :date "2026-01-03"
                :modified false :babashka bb-version}]
      (is (= want (version/info dir)) "the commit date, not the author date")
      (testing "a git worktree, where .git is a file"
        (let [wt (fs/path (fs/parent dir) "worktree")]
          (git dir "worktree" "add" "-q" "--detach" (str wt))
          (is (fs/regular-file? (fs/path wt ".git")))
          (is (= want (version/info wt)))
          (spit (str (fs/path wt "a.txt")) "changed\n")
          (is (= (assoc want :modified true) (version/info wt)))
          (is (= want (version/info dir)) "a change in one worktree does not mark another")))
      (testing "only tracked files count as changes"
        (spit (str (fs/path dir "new.txt")) "new\n")
        (is (= want (version/info dir)))
        (git dir "add" "new.txt")
        (is (= (assoc want :modified true) (version/info dir)) "staged")))))

(deftest version-without-git-data
  (let [unknown {:commit nil :date nil :modified nil :babashka bb-version}]
    (is (= unknown (version/info nil)) "the source is not a file")
    (is (= unknown (version/info (tu/temp-dir))))
    (when (fs/which "git")
      (let [dir (repo!)
            copy (fs/path dir "copy")]
        (fs/create-dirs copy)
        (is (= unknown (version/info copy)) "a copy inside another repository does not name that one")
        (fs/create-dirs (fs/path copy ".git"))
        (is (= unknown (version/info copy)) "nor with a broken .git")
        (testing "a repository without commits"
          (let [empty-repo (tu/temp-dir)]
            (git empty-repo "init" "-q")
            (is (= unknown (version/info empty-repo)))))
        (testing "git is missing or too slow"
          (binding [repos/*git* "taskdock-test-no-such-git"]
            (is (= unknown (version/info dir))))
          (binding [repos/*git-timeout-ms* 0]
            (is (= unknown (version/info dir)))))))
    (binding [repos/*git* "taskdock-test-no-such-git"]
      (let [r (run-cli "--version")]
        (is (zero? (:exit r)))
        (is (= (str "taskdock unknown, babashka " bb-version) (:out r)))
        (is (= "" (:err r)))))))

(deftest version-flag
  (tu/with-isolated-config
    (let [line (version/line (version/info))]
      (testing "outside a workspace, with global flags on either side"
        (doseq [args [["--version"] ["--by" "alice" "--version"] ["--version" "-q"]]]
          (let [r (apply run-cli args)]
            (is (zero? (:exit r)) (str args " " (:err r)))
            (is (= line (:out r)) (str args))))
        (doseq [args [["--version" "--json"] ["--json" "--version"]]]
          (is (= (version/info) (json/parse-string (:out (apply run-cli args)) true)) (str args))))
      (testing "with a user config that does not parse"
        (fs/create-dirs (config/user-config-dir))
        (spit (str (config/user-config-path)) "{")
        (is (= 1 (:exit (run-cli "list"))))
        (is (= line (:out (run-cli "--version"))))))
    (testing "help"
      (is (str/starts-with? (:out (run-cli "--version" "-h")) "Usage: taskdock --version"))
      (is (str/includes? (:out (run-cli "-h")) "taskdock --version")))
    (testing "it is not a flag of the commands, and takes no command"
      (doseq [[args err] [[["list" "--version"] "unknown flag: --version"]
                          [["lock" "--version"] "unknown flag before the command: --version"]
                          [["--version" "list"] "unexpected argument: list"]
                          [["--version" "--bogus"] "unknown flag: --bogus"]]]
        (let [r (apply run-cli args)]
          (is (= 1 (:exit r)) (str args))
          (is (str/includes? (:err r) err) (str args " " (:err r))))))))

(deftest version-of-the-running-source
  (when (fs/which "git")
    (testing "a process started inside another repository, with a git hook's variables set"
      (let [dir (repo!)
            other (str (fs/path dir ".git"))
            r (tu/result (p/process (tu/bb-cmd "--version")
                                    {:out :string :err :string :dir (str dir)
                                     :extra-env {"GIT_DIR" other "GIT_WORK_TREE" (str dir)
                                                 "GIT_INDEX_FILE" (str (fs/path other "index"))}}))]
        (is (zero? (:exit r)) (:err r))
        (is (= (version/line (version/info)) (:out r)))))))

(deftest only-version-and-doctor-read-git
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          calls (atom 0)
          run-git repos/run-git]
      (with-redefs [repos/run-git (fn [& args] (swap! calls inc) (apply run-git args))]
        (doseq [args [["-h"] ["list"] ["status"] ["config"]]]
          (is (zero? (:exit (apply run-cli (concat args ["--root" root]))))))
        (is (zero? @calls))
        (let [r (run-cli "doctor" "--root" root)
              data (json/parse-string (:out (run-cli "doctor" "--root" root "--json")) true)]
          (is (= [(version/line (version/info)) "ok"] (str/split-lines (:out r))))
          (is (= (version/info) (:version data))))))))
