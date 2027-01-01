(ns taskdock.findings-test
  "Synthetic worker documents and pinned host patches for private reviews."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [taskdock.batch.findings :as findings]))

(def ^:private sha (apply str (repeat 40 "a")))
(def ^:private pinned
  {:sha sha
   :files [{:old-path "add" :new-path "add" :patch "@@ -0,0 +1 @@\n+first"}
           {:old-path "drop" :new-path "drop" :patch "@@ -1 +0,0 @@\n-last"}
           {:old-path "old name" :new-path "new name"
            :patch "@@ -5,2 +8,2 @@\n context\n-removed\n+added\n\\ No newline at end of file"}]})
(def ^:private added {:file "add" :side "new" :line 1 :text "Validate input first."})
(def ^:private empty-doc {:version 1 :reviewed-sha sha :findings []})

(defn- validate [entries]
  (findings/validate sha pinned (json/generate-string (assoc empty-doc :findings entries))))

(deftest pinned-lines
  (let [entries [added
                 {:file "drop" :side "old" :line 1 :text "Keep the guard."}
                 {:file "new name" :side "new" :line 8 :text "Check the caller."}
                 {:file "old name" :side "old" :line 6 :text "Preserve the fallback."}
                 {:file "new name" :side "new" :line 9 :text "Handle the empty case."}]]
    (is (= (assoc empty-doc :findings entries) (validate entries))))
  (is (= empty-doc (validate [])))
  (let [long-sha (apply str (repeat 64 "b"))
        doc (assoc empty-doc :reviewed-sha long-sha)]
    (is (= doc (findings/validate long-sha (assoc pinned :sha long-sha) (json/generate-string doc))))))

(deftest invalid-pin-rejects-the-whole-document
  (doseq [[file side line] [["missing" "new" 1] ["add" "old" 1] ["drop" "new" 1]
                            ["old name" "new" 9] ["new name" "old" 6]
                            ["old name" "old" 5] ["new name" "new" 10]
                            ["add" "both" 1] ["add" nil 1] ["add" "new" 0]
                            ["add" "new" -1] ["add" "new" 1.5] ["add" "new" "1"]]]
    (is (thrown? Exception (validate [added (assoc added :file file :side side :line line)]))))
  ;; Even a hostile patch with a matching path cannot authorize traversal.
  (doseq [path ["/etc/file" "C:/file" "a\\b" "../file" "a/../b" "./a" "a//b" "a\nb" ""]]
    (let [raw (json/generate-string (assoc empty-doc :findings [(assoc added :file path)]))]
      (is (thrown? Exception (findings/validate sha (assoc-in pinned [:files 0 :new-path] path) raw)))))
  (is (thrown-with-msg? Exception #"duplicate" (validate [added added])))
  (is (thrown-with-msg? Exception #"duplicate" (validate [added (update added :text str " \n")]))))

(deftest missing-malformed-or-stale-is-never-empty
  (let [raw (json/generate-string empty-doc)
        other (apply str (repeat 40 "b"))]
    (is (thrown-with-msg? Exception #"missing findings" (findings/validate sha pinned nil)))
    (doseq [bad ["" " " "null" "[]" "{" "{}" (str raw " null") (str raw raw)
                 (str/replace raw "\"findings\"" "\"findings\":null,\"findings\"")
                 (json/generate-string (dissoc empty-doc :findings))
                 (json/generate-string (assoc empty-doc :version 2))
                 (json/generate-string (assoc empty-doc :reviewed-sha other))
                 (json/generate-string (assoc empty-doc :reviewed-sha (subs sha 0 7)))
                 (json/generate-string (assoc empty-doc :comment "general"))]]
      (is (thrown? Exception (findings/validate sha pinned bad))))
    (doseq [bad [nil {} (assoc pinned :sha other) (assoc pinned :warnings ["truncated"])]]
      (is (thrown? Exception (findings/validate sha bad raw))))
    (doseq [entries [nil {} [nil] [(dissoc added :file)] [(assoc added :text " \t")]
                     [(assoc added :text false)] [(assoc added :extra true)]]]
      (is (thrown? Exception (validate entries))))))
