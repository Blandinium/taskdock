(ns taskdock.cli-test
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.admin :as admin]
            [taskdock.cli :as cli]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]))

(deftest every-command-has-help
  (doseq [c cli/commands]
    (let [r (apply run-cli (concat (:cmd c) ["-h"]))]
      (is (zero? (:exit r)) (str (:cmd c)))
      (is (str/starts-with? (:out r) (str "Usage: taskdock " (str/join " " (:cmd c)))))))
  (is (str/includes? (:out (run-cli "-h")) "Exit codes")))

(deftest no-command-takes-apply
  (testing "a preview is a draft command, never a flag"
    (doseq [c cli/commands]
      (is (not (contains? (:spec c) :apply)) (str (:cmd c))))
    (let [names (set (map :cmd cli/commands))]
      (doseq [[write draft] [[["ticket" "note"] ["ticket" "draft" "note"]]
                             [["mr" "merge"] ["mr" "draft" "merge"]]
                             [["move"] ["move" "draft"]]
                             [["refresh"] ["refresh" "draft"]]]]
        (is (and (names write) (names draft)) (str write " and " draft)))))
  (testing "an old command line with --apply fails and names the flag"
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            id (add! root "a")]
        (doseq [args [["ticket" "note" "PROJ-1" "--text" "x" "--apply"]
                      ["mr" "note" "group/project!1" "--text" "x" "--apply"]
                      ["mr" "approve" "group/project!1" "--sha" "abc" "--apply"]
                      ["move" id "--to" "other" "--apply"]
                      ["refresh" "--apply"]]]
          (let [r (apply run-cli (concat args ["--root" root "--by" "alice-1"]))]
            (is (= 1 (:exit r)) (str args))
            (is (str/includes? (:err r) "unknown flag: --apply") (str args " " (:err r)))))))))

(deftest readme-command-reference
  (testing "the reference names every command and every flag"
    (let [md (cli/reference-markdown)]
      (doseq [c cli/commands]
        (is (str/includes? md (str "#### `" (str/join " " (:cmd c)) "`")) (str (:cmd c)))
        (doseq [k (keys (merge cli/global-spec (:spec c)))]
          (is (re-find (re-pattern (str "`--?" (name k) "[`,]")) md) (str (:cmd c) " " k))))))
  (testing "README.md holds what bb docs writes"
    ;; Fails when a command, flag, usage line or description changed in cli.clj and README.md
    ;; was not regenerated, or when someone edited the generated part by hand.
    (let [readme (slurp "README.md")]
      (is (= readme (cli/with-reference readme))
          "README.md command reference differs from the CLI: run bb docs")))
  (testing "a missing marker is an error, not a guess"
    (is (thrown? clojure.lang.ExceptionInfo (cli/with-reference "# README\n")))))

(deftest usage-errors-exit-1
  (is (= 1 (:exit (run-cli "frobnicate"))))
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (is (= 1 (:exit (run-cli "list" "--root" root "--bogus"))))
      (is (= 1 (:exit (run-cli "add" "--root" root "--prompt-file" "x"))) "missing --title")
      (is (= 1 (:exit (run-cli "claim" "--root" root))) "no --by"))))

(defn- usage-max-args
  "The most positional args a usage line names: the words in capitals (`ID`, `[ID]`, `TYPE:REF`,
  `GATES|none`) that are not the value of the flag before them; :many when one ends in `...`."
  [c]
  (let [flag? #(re-find #"^[\[(]?-|^\|$" %)
        ts (drop (count (:cmd c)) (str/split (:usage c) #" "))
        value? (map (fn [prev] (boolean (and prev (flag? prev) (not (re-find #"[\])]$" prev)))))
                    (cons nil ts))
        pos (keep (fn [[t v]] (when (and (not v) (not (flag? t))
                                         (re-matches #"\[?[A-Z][A-Za-z:|]*\]?(\.\.\.)?" t))
                                t))
                  (map vector ts value?))]
    (if (some #(str/ends-with? % "...") pos) :many (count pos))))

(deftest positional-args-match-usage
  (doseq [c cli/commands]
    (is (= (usage-max-args c) (get c :max-args 0)) (:usage c))))

(deftest stray-positional-args-exit-1
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")
          agents-path (str (fs/path root "AGENTS.md"))
          cfile (str (fs/path root "config.edn"))]
      (testing "refresh drafts (a typo of refresh draft) writes nothing"
        ;; Make AGENTS.md out of date, so a refresh would rewrite it.
        (spit cfile (pr-str (assoc (read-string (slurp cfile)) :done-at :mr-merged)))
        (let [before (slurp agents-path)
              r (run-cli "refresh" "drafts" "--root" root)]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "unexpected argument: drafts"))
          (is (not (str/includes? (:out r) "wrote")))
          (is (= before (slurp agents-path)))))
      (testing "every command refuses positional args it does not use"
        (doseq [args [["move" id "extra" "--to" "other"]
                      ["show" id "extra"]
                      ["status" "extra"]
                      ["unset" id "NAME" "extra"]
                      ["ticket" "draft" "note" "PROJ-1" "extra" "--text" "x"]
                      ["mr" "draft" "reply" "group/project!1" "1" "extra" "--text" "x"]]]
          (let [r (apply run-cli (concat args ["--root" root "--by" "alice-1"]))]
            (is (= 1 (:exit r)) (str args))
            (is (str/includes? (:err r) "unexpected argument: extra") (str args " " (:err r))))))
      (testing "variadic commands still take many"
        (doseq [args [["lock" "release" "a" "b" "c"]
                      ["grant" id "commit" "push"]]]
          (let [r (apply run-cli (concat args ["--root" root "--by" "alice-1"]))]
            (is (not (str/includes? (:err r) "unexpected argument")) (str args " " (:err r)))))))))

(deftest global-flags-everywhere
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (add! root "a")
      (doseq [args [["list"] ["status"] ["next"] ["show" "T1"] ["path" "T1"] ["lock" "list"] ["resources"] ["config"] ["doctor"] ["refresh" "draft"]]]
        (let [r (apply run-cli (concat args ["--root" root "--by" "alice-1" "-q" "--json"]))]
          (is (zero? (:exit r)) (str args " " (:err r)))
          (is (some? (json/parse-string (:out r))) (str args " prints JSON")))))))

(deftest global-flags-before-between-after
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          id (add! root "a")
          ok (fn [& args]
               (let [r (apply run-cli args)]
                 (is (zero? (:exit r)) (str args " " (:err r)))
                 r))]
      (testing "before, between and after the command words"
        (is (= id (get (first (json/parse-string (:out (ok "--by" "alice" "--root" root "list" "--json")))) "id")))
        (is (str/starts-with? (:out (ok "--root" root "show" "--by" "alice" id)) (str "### " id " - a")))
        (is (str/includes? (:out (ok (str "--root=" root) "-q" "path" id)) (str id ".md")) "--root=DIR form")
        (ok "--root" root "lock" "--by" "alice" "take" "staging-1" "--item" id)
        (is (str/includes? (:out (ok "lock" "--root" root "list")) "staging-1"))
        (ok "--by" "alice" "lock" "release" "--root" root "staging-1"))
      (testing "a value flag takes the next arg, even a command name"
        (let [r (run-cli "--by" "list")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "no command given")))
        (doseq [args [["--by"] ["list" "--root" root "--by"] ["--root" root "lock" "take" "x" "--why"]]]
          (let [r (apply run-cli args)]
            (is (= 1 (:exit r)) (str args))
            (is (re-find #"--(by|why) needs a value" (:err r)) (str args)))))
      (testing "help"
        (doseq [args [["-h"] ["--json" "-h"] ["--help"] ["help"]]]
          (is (str/starts-with? (:out (apply ok args)) "taskdock: a todo queue") (str args)))
        (is (str/starts-with? (:out (ok "-h" "list")) "Usage: taskdock list"))
        (is (str/starts-with? (:out (ok "list" "--help")) "Usage: taskdock list"))
        (is (str/starts-with? (:out (ok "lock" "-h" "take")) "Usage: taskdock lock take"))
        (testing "a group word alone with -h lists the group's commands"
          (doseq [args [["session" "-h"] ["--json" "session" "--help"]]]
            (let [out (:out (apply ok args))]
              (is (str/starts-with? out "Usage: taskdock session <command>") (str args))
              (is (str/includes? out "session new") (str args))
              (is (not (str/includes? out "lock take")) (str args))))))
      (testing "errors name the command words, never the flags"
        (let [r (run-cli "--by" "alice" "frobnicate" "T1")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "unknown command: frobnicate. ")))
        (is (str/includes? (:err (run-cli "-q" "lock" "--json" "frob")) "unknown command: lock frob. Run taskdock lock -h"))
        (let [r (run-cli "session")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "session needs a command: new, list, end. Run taskdock session -h")))
        (is (str/includes? (:err (run-cli "--by" "alice")) "no command given"))
        (testing "only global flags may come before the command"
          (doseq [args [["--wait" "start" id] ["lock" "--why" "x" "take" "y"]]]
            (let [r (apply run-cli args)]
              (is (= 1 (:exit r)) (str args))
              (is (str/includes? (:err r) "unknown flag before the command: --") (str args)))))))))

(deftest add-and-fields
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:fields [{:name "Product" :required true :values ["web" "mobile"]}
                                              {:name "Area" :default "infra"}]
                                     :resources {:static ["staging-1"]}}})]
      (is (= 1 (:exit (run-cli "add" "--root" root "--title" "x" "--include" "example"))) "required field")
      (testing "--resources: comma lists, repeatable"
        (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2" "staging-3"]}}})
              id (add! root "r" "--resources" "staging-1, Staging-2" "--resources" "staging-3,staging-1")]
          (is (= ["staging-1" "staging-2" "staging-3"]
                 (:resources (json/parse-string (:out (run-cli "show" "--root" root id "--json")) true))))
          (is (= 1 (:exit (run-cli "add" "--root" root "--title" "x" "--include" "example"
                                   "--resources" "staging-1" "--resources" "nope"))))))
      (is (= 1 (:exit (run-cli "add" "--root" root "--title" "x" "--include" "example" "--field" "Product=tv"))))
      (is (= 1 (:exit (run-cli "add" "--root" root "--title" "x" "--include" "example" "--field" "product=web" "--resources" "nope"))))
      (let [id (add! root "x" "--field" "product=Web" "--field" "Owner=alice" "--resources" "Staging-1")
            j (json/parse-string (:out (run-cli "show" "--root" root id "--json")) true)]
        (is (= {:Product "Web" :Area "infra" :Owner "alice"} (:fields j)))
        (is (= ["staging-1"] (:resources j)))
        (is (= 1 (:exit (run-cli "unset" "--root" root id "Product"))) "required")
        (is (zero? (:exit (run-cli "set" "--root" root id "Area" "web"))))
        (is (= 1 (:exit (run-cli "set" "--root" root id "Waits on" "T1"))) "built-in")
        (is (= 1 (:exit (run-cli "list" "--root" root "--where" "Area=infra" "--json" "--state" "nonsense"))))
        (is (= [] (json/parse-string (:out (run-cli "list" "--root" root "--where" "Area=infra" "--json")))))
        (is (= 1 (count (json/parse-string (:out (run-cli "list" "--root" root "--where" "area=WEB" "--json"))))))))))

(deftest set-names-the-command-for-item-lists
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a")]
      (doseq [[field hint] [["Resources" "taskdock resource ID --add"]
                            ["done WHEN" "taskdock edit ID --done"]
                            ["Needs from the user" "taskdock edit ID --needs"]]]
        (let [r (run-cli "set" "--root" root id field "text")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) hint) (:err r)))))))

(deftest resource-on-open-item
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1" "staging-2" "device-a" "device-b"]}}})
          id (add! root "a" "--resources" "staging-1,staging-2" "--field" "Area=web")
          path (:out (run-cli "path" "--root" root id))
          original (slurp path)
          change #(apply run-cli "resource" id "--root" root %&)]
      (doseq [args [[] ["--add" " , "] ["--add" "device-a,unknown" "--remove" "staging-1"]]]
        (is (= 1 (:exit (apply change args))) (str args))
        (is (= original (slurp path))))
      (let [r (change "--add" "Device-A,staging-1" "--add" "device-b,device-a"
                      "--remove" "STAGING-2,device-b" "--remove" "old" "--json")]
        (is (zero? (:exit r)) (:err r))
        (is (= {:id id :path path :resources ["staging-1" "device-a"]}
               (json/parse-string (:out r) true)))
        (is (= (str/replace original "staging-1, staging-2" "staging-1, device-a") (slurp path))))
      (is (= path (:out (change "--remove" "staging-1,device-a"))))
      (is (= (str/replace original "staging-1, staging-2" "none") (slurp path)))
      (is (zero? (:exit (run-cli "done" "--root" root id "--result" "ok"))))
      (is (= 3 (:exit (change "--add" "device-b")))))))

(deftest edit-questions-and-checks
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "a" "--needs" "Old question" "--done" "Old check" "--done" "Another")
          path (:out (run-cli "path" "--root" root id))
          edit #(apply run-cli "edit" id "--root" root %&)
          show #(json/parse-string (:out (run-cli "show" id "--root" root "--json")) true)]
      (is (zero? (:exit (run-cli "answer" id "--root" root "--by" "alice" "--text" "Keep this."))))
      (let [before (str/replace (slurp path) "\n" "\r\n")]
        (spit path before)
        (doseq [flag ["--needs" "--done"]]
          (is (= 1 (:exit (edit "--title" "Changed" flag "a\nb"))))
          (is (= before (slurp path))))
        (is (= path (:out (edit "--needs" " First, second? " "--needs" "Last?"))))
        (is (= (str/replace before "user:** Old question" "user:**\r\n  - First, second?\r\n  - Last?")
               (slurp path))))
      (is (= path (:out (edit "--done" "Single, unsplit"))))
      (is (= "Single, unsplit" (:done-when (show))))
      (is (= ["First, second?" "Last?"] (:needs-from-user (show))))
      (let [r (with-in-str "Updated" (edit "--prompt-file" "-" "--needs" "" "--done" "One, two" "--done" "Three"))]
        (is (zero? (:exit r)) (:err r))
        (is (nil? (:needs-from-user (show))))
        (is (= ["One, two" "Three"] (:done-when (show))))
        (is (str/includes? (slurp path) "> Updated\r\n\r\n**Answers:**"))
        (is (str/ends-with? (slurp path) "Keep this.\r\n")))
      (is (= path (:out (edit "--done" ""))))
      (is (= "-" (:done-when (show))))
      (is (zero? (:exit (run-cli "claim" id "--root" root "--by" "alice"))))
      (is (= 3 (:exit (edit "--by" "alice" "--needs" "Again?")))))))

(deftest edit-open-item
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "Old title")
          path (str (fs/path root "open" (str id ".md")))
          prompt-file (str (fs/path root "replacement.txt"))
          fields (str "\r\n- **Added:** 2026-01-05\r\n"
                      "- **Waits on:** -\n- **Custom:**  exact  spacing  \r\n"
                      "\r\n<!-- retained -->\r\n **Prompt:**  \r\n")
          original (str "### " id " - Old title\r\n" fields "\r\n> Old prompt\r\n")
          expected (str "### " id " - New title\r\n" fields
                        "\r\n> First line\r\n>\r\n> - **Custom:** prompt text\r\n")
          edit #(apply run-cli "edit" "--root" root id %&)]
      (spit path original)
      (spit prompt-file "First line\n\n- **Custom:** prompt text\n")
      (testing "validation leaves the original bytes intact"
        (doseq [args [[] ["--title" ""] ["--prompt-file" (str prompt-file ".missing")]
                      ["--title" "A\nB" "--prompt-file" prompt-file]
                      ["--title" "New title" "--prompt-file" (str prompt-file ".missing")]
                      ["--title" "New title" "--prompt-file" prompt-file "--include" "example"]]]
          (is (= 1 (:exit (apply edit args))) (str args)))
        (is (= 1 (:exit (with-in-str "\n " (edit "--title" "New title" "--prompt-file" "-")))))
        (is (= 1 (:exit (with-in-str "\n " (edit "--prompt-file" "-")))))
        (is (= original (slurp path))))
      (testing "file input replaces both parts and preserves the exact fields and line endings"
        (let [r (edit "--title" "New title" "--prompt-file" prompt-file)
              text (slurp path)
              doc (item/parse text)]
          (is (zero? (:exit r)) (:err r))
          (is (= path (:out r)))
          (is (= expected text (item/render doc)))
          (is (= (item/fields (item/parse original)) (item/fields doc)))
          (is (= "First line\n\n- **Custom:** prompt text" (item/prompt doc)))))
      (testing "--title alone keeps the prompt; --prompt-file alone keeps the title"
        (let [r (edit "--title" "Only title")]
          (is (zero? (:exit r)) (:err r))
          (is (= (str/replace expected "New title" "Only title") (slurp path))))
        (spit prompt-file "Only prompt\n")
        (let [r (edit "--prompt-file" prompt-file)]
          (is (zero? (:exit r)) (:err r))
          (is (= (str "### " id " - Only title\r\n" fields "\r\n> Only prompt\r\n") (slurp path))))
        (spit prompt-file "First line\n\n- **Custom:** prompt text\n"))
      (testing "prompt edits keep all recorded answers byte for byte"
        (spit path (str "### " id " - Old title\r\n" fields
                        "\r\n> Old prompt\r\n> **Answers:** (2026-01-05 10:00)\r\n"))
        (doseq [text ["Use the default branch.\n\nKeep the current server." "Retry once."]]
          (is (zero? (:exit (run-cli "answer" "--root" root id "--text" text "--by" "alice")))))
        (let [answered (slurp path)
              answers (subs answered (str/index-of answered "\r\n**Answers:** ("))
              r (edit "--title" "New title" "--prompt-file" prompt-file)]
          (is (zero? (:exit r)) (:err r))
          (is (= (str expected answers) (slurp path)))))
      (testing "stdin also works, including an older item without a prompt marker"
        (spit path (str "### " id " - Legacy title\r\n\r\n- **Custom:**  untouched "))
        (let [r (with-in-str "Stdin prompt\n" (edit "--title" "New title" "--prompt-file" "-" "--json"))]
          (is (zero? (:exit r)) (:err r))
          (is (= {:id id :path path} (json/parse-string (:out r) true)))
          (is (= (str "### " id " - New title\r\n\r\n- **Custom:**  untouched "
                      "\r\n\r\n**Prompt:**\r\n\r\n> Stdin prompt\r\n")
                 (slurp path)))))
      (testing "claimed and blocked items cannot be edited, even by their holder"
        (is (zero? (:exit (run-cli "claim" "--root" root id "--by" "alice"))))
        (is (= 3 (:exit (edit "--by" "alice" "--title" "Changed" "--prompt-file" prompt-file))))
        (is (zero? (:exit (run-cli "block" "--root" root id "--by" "alice" "--reason" "pending"))))
        (is (= 3 (:exit (edit "--title" "Changed" "--prompt-file" prompt-file))))
        (is (str/starts-with? (:out (run-cli "show" "--root" root id)) (str "### " id " - New title")))))))

(deftest result-and-reason-files
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          [a b c d] (mapv #(add! root %) ["a" "b" "c" "d"])
          f (str (fs/path root "text.txt"))
          field #(item/field (item/parse (slurp (:out (run-cli "path" "--root" root %)))) %2)
          today (u/date-str)]
      (testing "exactly one of the inline flag and the file flag"
        (spit f "from a file")
        (doseq [[cmd k] [["done" "result"] ["drop" "result"] ["block" "reason"]]]
          (is (= 1 (:exit (run-cli cmd "--root" root a))) cmd)
          (let [r (run-cli cmd "--root" root a (str "--" k) "x" (str "--" k "-file") f)]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) (str "give exactly one of --" k " and --" k "-file"))))))
      (testing "a file with more than one line exits 1 and names the file flag; trimming comes first"
        (spit f "first\nsecond\n")
        (let [r (run-cli "done" "--root" root a "--result-file" f)]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "--result-file must hold one line")))
        (let [r (with-in-str "a\nb" (run-cli "block" "--root" root a "--reason-file" "-"))]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "--reason-file must hold one line")))
        (is (= 1 (:exit (with-in-str " \n" (run-cli "drop" "--root" root a "--result-file" "-")))))
        (is (= 1 (:exit (run-cli "done" "--root" root a "--result-file" (str f ".missing")))))
        (is (str/includes? (:out (run-cli "path" "--root" root a)) "open/")))
      (testing "file and stdin forms keep quotes, backticks and $ as written"
        (spit f "\n  ran `bb test`; \"$HOME\" kept  \n\n")
        (is (zero? (:exit (run-cli "done" "--root" root a "--result-file" f))))
        (is (= (str today ": ran `bb test`; \"$HOME\" kept") (field a "Result")))
        (is (zero? (:exit (with-in-str "no longer needed\n" (run-cli "drop" "--root" root b "--result-file" "-")))))
        (is (= (str today ": no longer needed") (field b "Result")))
        (is (zero? (:exit (with-in-str "waits on `review`\n" (run-cli "block" "--root" root c "--reason-file" "-")))))
        (is (= (str today ": waits on `review`") (field c "Blocked by"))))
      (testing "a closed item is refused before stdin is read"
        (is (= 3 (:exit (with-in-str "x\n" (run-cli "block" "--root" root a "--reason-file" "-")))))
        (is (zero? (:exit (run-cli "done" "--root" root d "--result" "inline still works"))))))))

(deftest depend-link-next-claim
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          a (add! root "a") b (add! root "b") _c (add! root "c (9.1)")]
      ;; Like every changing command, depend and link print the item's path; --json has the value.
      (is (str/ends-with? (:out (run-cli "depend" "--root" root b "--on" a)) "open/T2.md"))
      (is (= "T1" (:value (json/parse-string (:out (run-cli "depend" "--root" root b "--on" a "--json")) true))))
      (is (= 1 (:exit (run-cli "depend" "--root" root b "--on" "T99"))) "refuses ids that do not exist")
      (let [r (run-cli "depend" "--root" root a "--on" b)]
        (is (str/includes? (:err r) "cycle T1 -> T2 -> T1")))
      (run-cli "depend" "--root" root a "--off" b)
      (is (str/ends-with? (:out (run-cli "link" "--root" root a "--ticket" "PROJ-1" "--mr" "server!12" "--ticket" "PROJ-1")) "open/T1.md"))
      (let [r (run-cli "link" "--root" root a "--ticket" "PROJ-1" "--json")]
        (is (= ["PROJ-1" "server!12"] (:related (json/parse-string (:out r) true)))
            "no duplicates; --json has the Related entries as a list")
        (is (str/includes? (:err r) "PROJ-1: already in Related") "a skipped entry gets a message"))
      (is (= 1 (:exit (run-cli "link" "--root" root a "--mr" "not a ref"))))
      (let [r (run-cli "next" "--root" root "-n" "5" "--skip-version" "9.1")]
        (is (= ["T1"] (map #(first (str/split % #"\s+")) (str/split-lines (:out r)))))
        (is (str/includes? (:err r) "skip T3")))
      (is (str/ends-with? (:out (run-cli "claim" "--root" root "--by" "s-1" "--skip" "T1")) "T3.md"))
      (is (= 2 (:exit (run-cli "claim" "--root" root b "--by" "s-1" "--start"))) "still skips unmet waits with --start")
      (is (str/ends-with? (:out (run-cli "claim" "--root" root "--by" "s-1")) "T1.md"))
      (is (= 2 (:exit (run-cli "claim" "--root" root "--by" "s-1"))) "nothing ready"))))

(deftest release-with-status
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "Review")
          run #(apply run-cli "--root" root "--by" "alice" %&)
          file (str (fs/path root "note.txt"))
          now (java.time.LocalDateTime/of 2030 1 7 9 30)
          first-note "**Status:** (2030-01-07 09:30)\n\nChecked the API."
          history (str first-note "\n\n**Status:** (2030-01-08 09:30)\n\nChecked the UI.\nTests remain.")]
      (let [path (:out (run "claim" id))]
        (is (zero? (:exit (run "grant" id "commit" "--note" "yes"))))
        (doseq [args [["--note" " "] ["--note-file" file] ["--note" "a" "--note-file" "-"]]]
          (is (= 1 (:exit (apply run "release" id args))))
          (is (str/includes? (slurp path) "**Granted:** commit"))))
      (binding [u/*now* now]
        (let [r (run "release" id "--note" "Checked the API.")]
          (is (zero? (:exit r)))
          (is (str/includes? (:out r) "grant removed"))
          (is (not (str/includes? (:out (run "show" id)) "**Granted:**")))))
      (is (str/includes? (slurp (:out (run "claim" id))) (str "> Prompt for Review\n\n" first-note)))
      (spit file "Checked the UI.\r\nTests remain.\r\n")
      (binding [u/*now* (.plusDays now 1)]
        (let [r (run "release" id "--note-file" file)]
          (is (zero? (:exit r)))
          (is (not (str/includes? (:out r) "grant removed")))))
      (is (str/includes? (:out (run "show" id)) (str "> Prompt for Review\n\n" history)))
      (is (zero? (:exit (run "edit" id "--prompt-file" file))))
      (is (str/includes? (slurp (:out (run "claim" id))) history)))))

(deftest release-keeps-status-out-of-fields-without-a-prompt
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "Legacy")
          run #(apply run-cli "--root" root "--by" "alice" %&)
          path (:out (run "claim" id))
          note "Previous state\n- **Granted:** ticket-update (2026-01-01: approved)\n- **Phase:** approval"]
      (spit path (str/replace (slurp path) "**Prompt:**\n" ""))
      (is (zero? (:exit (run "grant" id "commit" "--note" "yes"))))
      (is (zero? (:exit (run "release" id "--note" note))))
      (is (zero? (:exit (run-cli "--root" root "--by" "bob" "claim" id))))
      (let [it (json/parse-string (:out (run "show" id "--json")) true)]
        (is (nil? (:granted it)))
        (is (nil? (:phase-line it)))
        (is (str/includes? (str (:prompt it)) note))))))

(deftest release-checks-the-claim-after-reading-the-note
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          id (add! root "Review")
          run #(apply run-cli "--root" root "--by" "alice" %&)
          transition! files/transition!]
      (is (zero? (:exit (run "claim" id))))
      ;; The same session gives back and reclaims the item before the write lock is taken.
      (with-redefs [files/transition! (fn [ws id opts]
                                        (with-redefs [files/transition! transition!]
                                          (is (zero? (:exit (run "release" id))))
                                          (is (zero? (:exit (run "claim" id))))
                                          (transition! ws id opts)))]
        (is (= 3 (:exit (run "release" id "--note" "Outdated")))))
      (is (not (str/includes? (:out (run "show" id)) "Outdated"))))))

(deftest not-before-date
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          midnight (java.time.LocalDateTime/of 2030 1 7 0 0)
          run #(apply run-cli "--root" root "--by" "alice" %&)
          data #(json/parse-string (:out (apply run "--json" %&)) true)
          id (add! root "Check the weekly job" "--not-before" "2030-01-07" "--field" "priority=high")]
      (binding [u/*now* (.minusSeconds midnight 1)]
        (is (str/includes? (:out (run "show" id)) "- **Not before:** 2030-01-07"))
        (is (str/includes? (:out (run "list")) "[not before 2030-01-07]"))
        (is (= {:not-before "2030-01-07" :ready false}
               (select-keys (first (data "list")) [:not-before :ready])))
        (is (= (str "WAITING ON ITEMS OR DATES (1)\n  T1  Check the weekly job\n"
                    "      not before 2030-01-07")
               (:out (run "status" "--section" "waiting"))))
        (is (= "2030-01-07" (get-in (data "status") [:waiting 0 :not-before])))
        (is (empty? (:ready (data "status"))))
        (doseq [args [["next"] ["claim"] ["claim" "--start"] ["claim" id "--start" "--wait"]]]
          (is (= 2 (:exit (apply run args))) (str args)))
        (let [a (add! root "available") b (add! root "also available")]
          (is (= [a b] (mapv :id (data "next" "-n" 3))))
          (is (= a (:id (data "claim"))))
          (is (= b (:id (data "claim" "--start"))))))
      (binding [u/*now* midnight]
        (is (= [id] (mapv :id (:ready (data "status")))))
        (is (empty? (:waiting (data "status"))))
        (is (= id (:id (first (data "next")))))
        (is (= id (:id (data "claim" "--start"))))
        (is (zero? (:exit (run "release" id)))))
      (binding [u/*now* (.plusDays midnight 1)]
        (is (true? (:ready (data "show" id))))
        (is (= id (:id (data "claim"))))))))

(deftest not-before-timestamp
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          run #(apply run-cli "--root" root "--by" "alice" %&)
          stamp "2030-01-07 09:30"
          start (java.time.LocalDateTime/of 2030 1 7 9 30)
          id (add! root "check" "--not-before" stamp)
          waiting (add! root "follow up" "--waits-on" id)]
      (binding [u/*now* (.minusSeconds start 1)]
        (is (zero? (:exit (run "set" waiting "not-before" stamp))))
        (is (= 2 (:exit (run "next"))))
        (is (= 2 (:exit (run "claim" id "--start"))))
        (let [r (run "claim" waiting)]
          (is (zero? (:exit r)))
          (is (str/ends-with? (:out r) "T2.md"))
          (is (str/includes? (:err r) "waits on T1 (open)"))
          (is (str/includes? (:err r) (str "not before " stamp))))
        (let [r (run "claim" id "--json")]
          (is (= stamp (:not-before (json/parse-string (:out r) true))))
          (is (empty? (:err r))))
        (is (zero? (:exit (run "release" id)))))
      (binding [u/*now* start]
        (let [r (run "claim" id "--start")]
          (is (zero? (:exit r)))
          (is (empty? (:err r))))))))

(deftest postponed-during-claim
  (tu/with-isolated-config
    (binding [u/*now* (java.time.LocalDateTime/of 2030 1 6 12 0)]
      (let [root (tu/make-ws)
            id (add! root "postponed")
            other (add! root "available")
            transition! files/transition!]
        ;; Postpone the first candidate after selection, just before the atomic move.
        (with-redefs [files/transition!
                      (fn [ws candidate opts]
                        (when (= id candidate)
                          (is (zero? (:exit (run-cli "set" "--root" root id "not-before" "2030-01-07")))))
                        (transition! ws candidate opts))]
          (let [r (run-cli "claim" "--root" root "--by" "alice" "--json")]
            (is (= other (:id (json/parse-string (:out r) true))))))
        (is (= 2 (:exit (run-cli "next" "--root" root))))))))

(deftest not-before-validation
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          run #(apply run-cli "--root" root %&)]
      (doseq [args [["--not-before" "2030-02-29"] ["--not-before" "2030-01-07 24:00"]
                    ["--not-before" "2030-01-07" "--not-before" "2030-01-08"]
                    ["--field" "Not before=tomorrow"] ["--field" "not-before=tomorrow"]]]
        (is (= 1 (:exit (with-in-str "Check" (apply run "add" "--title" "Check" "--prompt-file" "-" args))))))
      (let [id (add! root "check")]
        (is (= "T1" id) "invalid dates do not use up ids")
        (is (zero? (:exit (run "set" id "Not before" "2099-01-07T09:30:15"))))
        (let [before (:out (run "show" id))]
          (is (= 1 (:exit (run "set" id "not-before" "2030-01-07 09:30 later"))))
          (is (= before (:out (run "show" id)))))
        (is (zero? (:exit (run "unset" id "not-before"))))
        (is (not (str/includes? (:out (run "show" id)) "Not before")))
        (is (zero? (:exit (run "next"))))))))

(deftest stored-priority
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          low (add! root "later")
          plain (add! root "ticket")
          waiting (add! root "waiting" "--waits-on" low "--field" "priority=high")
          normal (add! root "another ticket")
          first-review (add! root "review")
          second-review (add! root "another review" "--field" "Priority=High")
          order [first-review second-review plain normal low]
          data #(json/parse-string (:out (apply run-cli "--root" root "--json" %&)) true)]
      (doseq [[id priority] [[low "low"] [normal "normal"] [first-review "high"]]]
        (is (zero? (:exit (run-cli "set" "--root" root id "priority" priority)))))
      (testing "a bad value leaves the stored priority alone"
        (let [r (run-cli "set" "--root" root low "Priority" "urgent")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "high, normal, low"))))
      (is (= order (mapv :id (data "next" "-n" 10))))
      (is (= order (mapv :id (:ready (data "status")))))
      (is (= [waiting] (mapv :id (:waiting (data "status")))))
      (is (= [second-review] (mapv :id (data "next" "--where" "priority=high" "--skip" first-review))))
      (is (= first-review (:id (data "claim" "--by" "alice-1"))))
      (is (= second-review (:id (data "claim" "--by" "alice-2"))))
      (is (= plain (:id (data "claim" "--by" "alice-3"))))
      (is (zero? (:exit (run-cli "unset" "--root" root low "priority"))))
      (is (= [low normal] (mapv :id (data "next" "-n" 2)))))))

(deftest workspace-priority-values
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:fields [{:name "Priority" :required true :values ["P1" "P2"]}]}})
          id (add! root "ticket" "--field" "Priority=P1")]
      (is (zero? (:exit (run-cli "set" "--root" root id "priority" "P2"))))
      (let [r (run-cli "set" "--root" root id "priority" "high")]
        (is (= 1 (:exit r)))
        (is (str/includes? (:err r) "must be one of: P1, P2")))))
  (testing "a definition without :values takes any text"
    (tu/with-isolated-config
      (let [root (tu/make-ws {:config {:fields [{:name "Priority" :required true}]}})
            id (add! root "ticket" "--field" "Priority=P1")]
        (is (zero? (:exit (run-cli "set" "--root" root id "priority" "P2"))))))))

(deftest status-sections
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:resources {:static ["staging-1"]}}})
          _a (add! root "a" "--needs" "which limit" "--resources" "staging-1")
          b (add! root "b" "--waits-on" "T1")
          _ (add! root "c")]
      (run-cli "claim" "--root" root "T3" "--by" "s-1")
      ;; claim sets no phase; ask puts the item under NEEDS YOU.
      (run-cli "ask" "--root" root "T3" "--by" "s-1" "--note" "which branch?")
      (run-cli "block" "--root" root b "--reason" "waits on review of server!2700")
      (run-cli "lock" "take" "staging-1" "--item" "T3" "--root" root "--by" "s-1")
      (let [out (:out (run-cli "status" "--root" root "-q"))]
        (is (str/includes? out "NEEDS YOU (1)"))
        (is (str/includes? out "needs you: which limit"))
        (is (str/includes? out "waits on T1 (open)"))
        (is (str/includes? out "waits on review of server!2700"))
        (is (re-find #"staging-1\s+T3" out)))
      (is (= "NEEDS YOU (1)" (first (str/split-lines (:out (run-cli "status" "--root" root "--section" "needs-you")))))))))

(deftest status-dependency-phases
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          _ (doseq [title ["asking" "claimed" "open" "done"]] (add! root title))
          waiting (add! root "waiting" "--waits-on" "T1,T2,T3,T4")
          needs-you (add! root "needs you" "--waits-on" "T1,T2,T3,T4")
          working (add! root "working" "--waits-on" "T1,T2,T3,T4")
          expected [{:id "T1" :state "in-progress" :phase "asking"}
                    {:id "T2" :state "in-progress" :phase nil}
                    {:id "T3" :state "open" :phase nil}]]
      (doseq [id ["T1" "T2" needs-you working]]
        (is (zero? (:exit (run-cli "claim" "--root" root id "--by" "s-1")))))
      (doseq [id ["T1" needs-you]]
        (is (zero? (:exit (run-cli "ask" "--root" root id "--by" "s-1" "--note" "which branch?")))))
      (is (zero? (:exit (run-cli "done" "--root" root "T4" "--result" "finished"))))
      (doseq [[section id] [[:waiting waiting] [:needs-you needs-you] [:in-progress working]]]
        (let [args ["status" "--root" root "-q" "--section" (name section)]
              out (:out (apply run-cli args))
              rows (get (json/parse-string (:out (apply run-cli (conj args "--json"))) true) section)]
          (is (str/includes? out "waits on T1 (asking), T2 (in-progress), T3 (open)"))
          (is (not (str/includes? out "T4 (")))
          (is (= expected (:waits (first (filter #(= id (:id %)) rows))))))))))

(deftest import-copies-or-nothing
  (tu/with-isolated-config
    (let [src (tu/make-ws) dst (tu/make-ws)]
      (add! src "a") (add! src "b")
      (run-cli "done" "--root" src "T2" "--result" "x")
      (let [r (run-cli "import" "--root" dst src)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (:out r) "copied 2 items")))
      (is (= 1 (:exit (run-cli "import" "--root" dst src))) "clash: copy nothing")
      (is (= "T3" (add! dst "c")))
      (is (zero? (:exit (run-cli "doctor" "--root" dst)))))))

(deftest import-copies-only-markdown-blocks
  (tu/with-isolated-config
    (let [src (tu/make-ws)
          dst (tu/make-ws)
          block "notes.md"
          backup "notes.md.bak-20260101"
          extra "README"]
      (spit (str (fs/path src "blocks" block)) "Block text")
      (spit (str (fs/path src "blocks" backup)) "Source backup")
      (spit (str (fs/path src "blocks" extra)) "Extra file")
      (spit (str (fs/path dst "blocks" backup)) "Local backup")
      (let [r (run-cli "import" "--root" dst src)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (:out r) "copied blocks: notes.md"))
        (is (str/includes? (:out r) "skipped blocks: README, notes.md.bak-20260101")))
      (is (= "Block text" (slurp (str (fs/path dst "blocks" block)))))
      (is (= "Local backup" (slurp (str (fs/path dst "blocks" backup)))))
      (is (not (fs/exists? (fs/path dst "blocks" extra))))
      (let [r (run-cli "import" "--root" dst src "--json")]
        (is (zero? (:exit r)) (:err r))
        (is (= {:items [] :blocks [] :skipped-blocks [extra backup]}
               (json/parse-string (:out r) true)))))))

(deftest doctor-finds-problems
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (add! root "a")
      (spit (str root "/open/T7.md") "### T7 - by hand\n\n- **Added:** 2026-01-01\n- **Waits on:** T8\n- **Resources:** ghost\n\n**Prompt:**\n\n> x\n")
      (spit (str root "/open/T8.md") "### T8 - by hand\n\n- **Waits on:** T7\n\n**Prompt:**\n\n> x\n")
      (spit (str root "/done/T1.md") "### T1 - dup\n")
      (let [r (run-cli "doctor" "--root" root)]
        (is (= 4 (:exit r)))
        (is (str/includes? (:out r) "duplicate id T1"))
        (is (str/includes? (:out r) "missing marker ids/T7"))
        (is (str/includes? (:out r) "unknown resource ghost"))
        (is (str/includes? (:out r) "cycle T7 -> T8 -> T7")))
      (run-cli "doctor" "--root" root "--fix")
      (is (not (str/includes? (:out (run-cli "doctor" "--root" root)) "missing marker"))))))

(deftest init-points-to-agent-docs
  (let [r (run-cli "init" (str (fs/path (tu/temp-dir) "ws")))
        last-line (last (str/split-lines (:out r)))]
    (is (zero? (:exit r)) (:err r))
    (is (str/starts-with? last-line "next: add the lines from `taskdock agent docs AGENT` (claude, "))
    (is (str/includes? last-line "(e.g. ~/.claude/CLAUDE.md)"))))

(deftest workspace-rules-stay-user-owned
  (tu/with-isolated-config
    (let [root (str (fs/path (tu/temp-dir) "ws"))
          agents-path (str (fs/path root "AGENTS.md"))
          rules-path (str (fs/path root "RULES.md"))
          local-rules "# Local rules\r\n\r\nAsk before restarting a test server.\r\n"
          old-agents "# Old agent instructions\n"]
      (let [r (run-cli "init" root)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (slurp agents-path) "Also read `RULES.md`"))
        (is (not (fs/exists? rules-path))))
      (spit rules-path local-rules)
      (spit agents-path old-agents)
      (let [r (run-cli "refresh" "draft" "--root" root)]
        (is (zero? (:exit r)) (:err r))
        (is (str/includes? (:out r) "Also read `RULES.md`"))
        (is (str/includes? (:out r) "+approval gates or prohibitions in `AGENTS.md`."))
        (is (not (str/includes? (:out r) "Ask before restarting")))
        (is (= old-agents (slurp agents-path)))
        (is (= local-rules (slurp rules-path))))
      (let [r (run-cli "refresh" "--root" root)]
        (is (zero? (:exit r)) (:err r))
        (is (= "wrote: AGENTS.md" (:out r)))
        (is (str/includes? (slurp agents-path) "Also read `RULES.md`"))
        (is (= local-rules (slurp rules-path)))))))

;; What doctor says after its first line, the version in use.
(defn- doctor-report [r]
  (str/replace (:out r) #"^taskdock .*, babashka .*\R" ""))

(deftest refresh-and-doctor-agents-md
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          agents-path (str (fs/path root "AGENTS.md"))
          claude-path (str (fs/path root "CLAUDE.md"))
          copilot-path (str (fs/path root ".github" "copilot-instructions.md"))]
      (testing "up to date"
        (let [doc (run-cli "doctor" "--root" root)
              ref (run-cli "refresh" "draft" "--root" root)
              app (run-cli "refresh" "--root" root)]
          (is (zero? (:exit doc)))
          (is (= "ok" (doctor-report doc)))
          (is (zero? (:exit ref)))
          (is (= "up to date" (:out ref)))
          (is (zero? (:exit app)))
          (is (= "up to date" (:out app)))))

      (testing "out of date from config change: doctor warns, --fix leaves it alone, refresh draft diffs, refresh rewrites"
        (let [cfile (str (fs/path root "config.edn"))
              before (slurp agents-path)]
          (spit cfile (pr-str (assoc (read-string (slurp cfile))
                                     :done-at :mr-merged :user {:by "alice"})))
          (let [doc (run-cli "doctor" "--root" root)]
            (is (zero? (:exit doc)) "warning only, not error")
            (is (str/includes? (:out doc) "warn: AGENTS.md differs"))
            (is (str/includes? (:out doc) "run taskdock refresh (or taskdock refresh draft")))
          (let [fix (run-cli "doctor" "--root" root "--fix")]
            (is (zero? (:exit fix)))
            (is (str/includes? (:out fix) "warn: AGENTS.md differs"))
            (is (= before (slurp agents-path)) "doctor --fix never touches AGENTS.md"))
          (let [ref (run-cli "refresh" "draft" "--root" root)]
            (is (zero? (:exit ref)) "a diff is not an error")
            (is (str/includes? (:out ref) "--- AGENTS.md (current)"))
            (is (str/includes? (:out ref) "+++ AGENTS.md (template)"))
            (is (str/includes? (:out ref) "-Code work is done when its merge request is open"))
            (is (str/includes? (:out ref) "+Code work is done when its merge request is merged."))
            (is (str/includes? (:out ref) "taskdock mr approve 'widget!123' --by alice --sha REVIEWED_SHA"))
            (is (not (str/includes? (:out ref) "CLAUDE.md")))
            (is (str/includes? (:out ref) "nothing written; run taskdock refresh to rewrite"))
            (is (= before (slurp agents-path)) "refresh draft writes nothing"))
          (let [app (run-cli "refresh" "--root" root)]
            (is (zero? (:exit app)) (:err app))
            (is (= "wrote: AGENTS.md" (:out app)))
            (is (str/includes? (slurp agents-path) "when its merge request is merged.")))
          (is (= "up to date" (:out (run-cli "refresh" "draft" "--root" root))))
          (is (= "ok" (doctor-report (run-cli "doctor" "--root" root))))))

      (testing "refresh shows a placeholder when the user has no configured id"
        (let [root (tu/make-ws {:config {:user {}}})
              ref (run-cli "refresh" "draft" "--root" root)]
          (is (zero? (:exit ref)))
          (is (str/includes? (:out ref) "taskdock mr approve 'widget!123' --by <your id> --sha REVIEWED_SHA"))))

      (testing "hand-edited files and missing file"
        (let [orig-agents (slurp agents-path)
              edited-agents (str orig-agents "\n## Local note\nKeep this.\n")
              edited-claude "@AGENTS.md\n# custom line\n"]
          (spit agents-path edited-agents)
          (spit claude-path edited-claude)
          (fs/delete copilot-path)
          (let [doc (run-cli "doctor" "--root" root)]
            (is (zero? (:exit doc)))
            (is (str/includes? (:out doc) "warn: AGENTS.md differs")))
          (let [fix (run-cli "doctor" "--root" root "--fix")]
            (is (zero? (:exit fix)))
            (is (= edited-agents (slurp agents-path)) "doctor --fix preserves hand edits"))
          (let [ref (run-cli "refresh" "draft" "--root" root)
                ref-json (run-cli "refresh" "draft" "--root" root "--json")]
            (is (zero? (:exit ref)))
            (is (zero? (:exit ref-json)))
            (is (= ["AGENTS.md" "CLAUDE.md" ".github/copilot-instructions.md"]
                   (:changed (json/parse-string (:out ref-json) true))))
            (is (str/includes? (:out ref) "-## Local note"))
            (is (str/includes? (:out ref) "-# custom line"))
            (is (str/includes? (:out ref) "--- .github/copilot-instructions.md (missing)"))
            (is (= edited-agents (slurp agents-path)))
            (is (= edited-claude (slurp claude-path)))
            (is (not (fs/exists? copilot-path))))
          (let [app (run-cli "refresh" "--root" root)]
            (is (zero? (:exit app)) (:err app))
            (is (= "wrote: AGENTS.md, CLAUDE.md, .github/copilot-instructions.md" (:out app)))
            (is (= orig-agents (slurp agents-path)))
            (is (= (admin/template "CLAUDE.md") (slurp claude-path)))
            (is (fs/exists? copilot-path)))
          (is (= "up to date" (:out (run-cli "refresh" "draft" "--root" root))))
          (is (= "ok" (doctor-report (run-cli "doctor" "--root" root))))))

      (testing "--apply is gone: an unknown flag, and nothing is written"
        (spit agents-path "edited\n")
        (let [r (run-cli "refresh" "--root" root "--apply")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "unknown flag: --apply")))
        (is (= "edited\n" (slurp agents-path))))

      (testing "missing AGENTS.md warns in doctor"
        (fs/delete agents-path)
        (let [doc (run-cli "doctor" "--root" root)]
          (is (zero? (:exit doc)))
          (is (str/includes? (:out doc) "warn: AGENTS.md is missing"))
          (is (str/includes? (:out doc) "taskdock refresh")))
        (is (zero? (:exit (run-cli "refresh" "--root" root))))
        (is (= "ok" (doctor-report (run-cli "doctor" "--root" root)))))

      (testing "unified-diff line-ending fallback"
        (let [d (admin/unified-diff "AGENTS.md" "a\r\nb\r\n" "a\nb\n")]
          (is (str/includes? d "--- AGENTS.md (current)"))
          (is (str/includes? d "line endings or trailing newline")))))))

(deftest option-values-and-repetition
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          pf (str (fs/path root "prompt.txt"))]
      (spit pf "Test prompt")
      (let [r (run-cli "add" "--root" root "--title" "-first" "--needs" "A" "--needs" "B"
                       "--done" "--link" "--done=-1" "--related" "PROJ-1" "--related" "server!12"
                       "--prompt-file" pf)]
        (is (zero? (:exit r)) (:err r))
        (when (zero? (:exit r))
          (let [body (slurp (:out r))]
            (doseq [expected ["T1 - -first" "**Needs from the user:**\n  - A\n  - B"
                              "**Done when:**\n  - --link\n  - -1" "**Related:** PROJ-1, server!12"]]
              (is (str/includes? body expected))))
          (testing "several --needs stay on one status line; --json gives them as a list"
            (let [out (:out (run-cli "status" "--root" root "--section" "ready"))]
              (is (str/includes? out "needs you: A; B") out)
              (is (not-any? #(= "B" (str/trim %)) (str/split-lines out)) out))
            (let [ready (:ready (json/parse-string (:out (run-cli "status" "--root" root "--json")) true))
                  shown (json/parse-string (:out (run-cli "show" "--root" root "T1" "--json")) true)]
              (is (= ["A" "B"] (:needs (first ready))))
              (is (= ["A" "B"] (:needs-from-user shown)))
              (is (= ["--link" "-1"] (:done-when shown)))))))
      (testing "a value with a line break is refused before the id is taken"
        ;; The parser ends a field's bullets at the first unindented line, so a second line
        ;; would hide the rest of that value and every repeated value after it.
        (doseq [flag ["--needs" "--done" "--related" "--ticket" "--mr" "--related-item"]]
          (let [r (run-cli "add" "--root" root "--title" "multi" "--prompt-file" pf
                           flag "First\nsecond" flag "Third")]
            (is (= 1 (:exit r)) (str flag " " (:out r)))
            (is (str/includes? (:err r) "one line each") (:err r))))
        (let [r (run-cli "add" "--root" root "--title" "after" "--prompt-file" pf)]
          (is (str/includes? (:out r) "T2.md") "the refused adds used no id")))
      (testing "a --needs or --done value of **Prompt:** keeps every field and the prompt"
        (let [r (run-cli "add" "--root" root "--title" "marker" "--prompt-file" pf
                         "--needs" "a" "--needs" "**Prompt:**" "--done" "**Prompt:**" "--done" "x")]
          (is (zero? (:exit r)) (:err r))
          (when (zero? (:exit r))
            (let [text (slurp (:out r))
                  shown (json/parse-string (:out (run-cli "show" "--root" root "T3" "--json")) true)]
              (is (= text (item/render (item/parse text))) "byte-exact round trip")
              (is (= ["a" "**Prompt:**"] (:needs-from-user shown)))
              (is (= ["**Prompt:**" "x"] (:done-when shown)))
              (is (= "Test prompt" (:prompt shown)))
              (is (= ["T3" "marker"] ((juxt :id :title) shown)))))))
      (testing "attached short-option values can contain flag letters"
        (let [r (run-cli "list" "-wqq" "--help")]
          (is (zero? (:exit r)) (:err r))
          (is (str/starts-with? (:out r) "Usage: taskdock list")))
        (let [r (run-cli "list" "-qwqq")]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "unknown workspace \"qq\"") (:err r))))
      (doseq [args [["--root" root "list" "--root" root] ["list" "-w" "x" "--workspace=y"]
                    ["list" "-wqq" "--workspace=y"] ["list" "-qwqq" "-q"]
                    ["list" "-h" "--help"] ["list" "-qq"] ["list" "-qq1"]]]
        (let [r (apply run-cli args)]
          (is (= 1 (:exit r)))
          (is (str/includes? (:err r) "repeated flag"))))
      (testing "a digit ends a short cluster; the flags before it still count"
        (doseq [t ["-qq" "-qq1"]]
          (let [r (run-cli "list" t)]
            (is (= 1 (:exit r)) t)
            (is (str/includes? (:err r) "repeated flag: --q") (:err r))))))))
