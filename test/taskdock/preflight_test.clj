(ns taskdock.preflight-test
  "Exercise local and opt-in checks without provider calls or a real checkout."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.test-util :as tu :refer [run-cli]]
            [taskdock.worker :as worker]))

(def ^:private help-text
  (str "--approve-for-me --add-dir --skip-git-repo-check -c -o --json "
       "-p --output-format --verbose --permission-mode --permission-prompts --effort "
       "--input-format --mode --disable-slash-commands -s --no-ask-user "
       "--allow-tool --deny-tool --trust-folder --standalone --format private-data"))

(defn- check [agent & flags]
  (apply run-cli "agent" "preflight" agent flags))

(deftest local-only
  (with-redefs [fs/which (constantly nil)]
    (is (str/includes? (:err (check "antigravity")) "agy not found on PATH"))
    (is (str/includes? (:err (check "opencode" "--reasoning" "high")) "not supported"))
    (is (= 1 (:exit (check "codex" "-q" "--live")))))
  (let [process p/process
        calls (atom [])]
    (with-redefs [worker/check-available! identity
                  p/process (fn [args opts]
                              (swap! calls conj args)
                              (process opts "bb" "-e" (str "(println " (pr-str help-text) ")")))]
      (doseq [agent ["codex" "claude" "copilot" "opencode" "antigravity"]]
        (let [{:keys [exit out]} (check agent "--json")]
          (is (zero? exit))
          (is (= "unknown" (:shell (json/parse-string out true))))
          (is (not (str/includes? out "private-data")))))
      (is (= [["codex" "exec" "--help"] ["claude" "--help"] ["copilot" "--help"]
              ["opencode" "run" "--help"] ["agy" "--help"]] @calls)))))

(defn- fake-opencode [help script]
  (let [process p/process
        dirs (atom [])]
    (with-redefs [worker/check-available! identity
                  p/process (fn [a b & args]
                              (let [local? (vector? a)
                                    opts (if local? b a)]
                                (swap! dirs conj (:dir opts))
                                (is (not-any? (:env opts) ["TASKDOCK_ROOT" "TASKDOCK_WORKSPACE" "TASKDOCK_BY"]))
                                (when-not local?
                                  (is (= ["opencode" "run" "--standalone" "--format" "json"] (cons b args)))
                                  (is (fs/exists? (fs/path (:dir opts) "challenge.txt"))))
                                (process opts "bb" "-e"
                                         (if local? (str "(println " (pr-str help) ")")
                                             (str "(slurp *in*) (binding [*out* *err*] (println \"private-data\")) " script)))))]
      (let [result (check "opencode" "--live")]
        (is (not (str/includes? (str result) "private-data")))
        (is (not-any? fs/exists? @dirs))
        result))))

(deftest incompatible-flags
  (let [result (fake-opencode "--standalone-extra --format private-data" nil)]
    (is (= 1 (:exit result)))
    (is (str/includes? (:err result) "does not list --standalone")))
  ;; The live probe itself runs repo-free. Still check repository flags.
  (let [process p/process
        help (str/replace help-text "--add-dir" "")]
    (with-redefs [worker/check-available! identity
                  p/process (fn [_ opts] (process opts "bb" "-e" (str "(println " (pr-str help) ")")))]
      (is (str/includes? (:err (check "codex")) "does not list --add-dir")))))

(defn- answer [expr]
  (str "(require '[cheshire.core :as json])"
       "(doseq [e [{:type :step_start :part {:messageID 1}}"
       "{:type :text :part {:messageID 1 :text " expr "}}"
       "{:type :step_finish :part {:messageID 1 :reason :stop}}]]"
       "(println (json/generate-string e)))"))

(defn- provider-error [kind]
  (str "(println " (pr-str (json/generate-string
                            {:type "error" :error {:type kind :message "private-data"}})) ")"))

(deftest live-checks
  (tu/with-isolated-config
    (doseq [[script expected]
            [[(provider-error "provider.auth") "Authentication failed"]
             [(provider-error "permission_denied") "Permission denied"]
             [(answer "\"DENIED\"") "permission denial"]
             [(answer "\"private-data\"") "unverified"]]]
      (let [result (fake-opencode help-text script)]
        (is (= 1 (:exit result)))
        (is (str/includes? (:err result) expected))))
    (let [result (fake-opencode help-text
                                (answer "(str (slurp \"challenge.txt\") \" \" (clojure.string/trim (with-out-str (load-file \"probe.clj\"))))"))]
      (is (= 0 (:exit result)))
      (is (str/includes? (:out result) "verified"))
      (is (str/includes? (:out result) "Git permissions  unknown")))))
