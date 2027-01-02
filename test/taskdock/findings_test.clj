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

(def ^:private review
  {:version 2 :reviewed-sha sha :scope "All changed files"
   :change-summary "Adds a parser." :rationale "Checked the parser and callers."
   :complete true :certain true :findings [] :prior-concerns []})

(def ^:private blocker
  (assoc added :id "empty-input" :severity "blocking" :evidence "Empty input throws."))

(def ^:private minor
  (assoc added :id "doc" :severity "minor" :text "Update the docs."
         :evidence "The example still uses the old syntax."))

(def ^:private suggestion
  {:id "names" :severity "suggestion" :text "Rename the argument."
   :evidence "Callers all use a different name."})

(defn- assess
  ([doc] (assess doc pinned))
  ([doc patch] (findings/validate-review sha patch (json/generate-string doc))))

(deftest advisory-verdicts
  (doseq [[fields verdict counts]
          [[{:advice "REQUEST CHANGES"} "APPROVE" {}]
           [{:findings [minor] :advice "APPROVE"} "COMMENT" {"minor" 1}]
           [{:prior-concerns [suggestion]} "COMMENT" {"suggestion" 1}]
           [{:findings [blocker minor suggestion] :advice "COMMENT"}
            "REQUEST CHANGES" {"blocking" 1 "minor" 1 "suggestion" 1}]
           [{:prior-concerns [blocker] :advice "APPROVE"} "REQUEST CHANGES" {"blocking" 1}]
           [{:complete false :findings [blocker]} "INCONCLUSIVE" {"blocking" 1}]
           [{:certain false :prior-concerns [blocker]} "INCONCLUSIVE" {"blocking" 1}]
           [{:certain false :advice "APPROVE"} "INCONCLUSIVE" {}]]]
    (let [result (assess (merge review fields))]
      (is (= verdict (:verdict result)) (pr-str fields))
      (is (= counts (:counts result)) (pr-str fields))
      (is (not (str/blank? (:explanation result))))
      (when (get counts "blocking")
        (is (str/includes? (:explanation result) (:id blocker)))
        (is (str/includes? (:explanation result) (:evidence blocker))))))
  (doseq [kind ["correctness" "security" "data-loss"]]
    (let [result (assess (assoc review :findings [(assoc minor :defect kind)]))]
      (is (= "REQUEST CHANGES" (:verdict result)))
      (is (= "blocking" (get-in result [:findings 0 :severity]))))))

(deftest incomplete-evidence-cannot-approve
  (doseq [field [:scope :change-summary :rationale :complete :certain :findings :prior-concerns]]
    (is (= "INCONCLUSIVE" (:verdict (assess (dissoc review field)))) (name field)))
  (doseq [patch [nil {:sha sha} (dissoc pinned :sha) (assoc pinned :warnings ["truncated"])
                 (update-in pinned [:files 0] dissoc :patch)
                 (assoc-in pinned [:files 0 :warning] "missing patch")]]
    (let [result (assess (assoc review :findings [blocker]) patch)]
      (is (= "INCONCLUSIVE" (:verdict result)))
      (is (false? (:complete result)))
      (is (= [blocker] (:local-findings result)))
      (is (empty? (:findings result))))))

(deftest only-current-new-lines-are-stageable
  (let [deleted (assoc minor :file "drop" :side "old")
        context (assoc minor :id "context" :file "new name" :line 8)
        prior (assoc minor :id "prior")
        result (assess (assoc review :findings [deleted suggestion context] :prior-concerns [prior]))]
    (is (= [deleted context] (:findings result)))
    (is (= [suggestion] (:local-findings result)))
    (is (= [prior] (:prior-concerns result)))
    (is (= {"minor" 3 "suggestion" 1} (:counts result))))
  (doseq [entry [(dissoc blocker :file :side :line) (assoc blocker :line 2)
                 (assoc blocker :file "absent") (assoc blocker :side "old")
                 (assoc blocker :file "old name" :side "old" :line 5)]]
    (let [result (assess (assoc review :findings [entry minor]))]
      (is (= [minor] (:findings result)))
      (is (= [entry] (:local-findings result)))
      (is (= "REQUEST CHANGES" (:verdict result))))))

(deftest stable-concern-identity
  (let [result (assess (assoc review :findings [blocker minor minor]
                              :prior-concerns [blocker blocker]))]
    (is (= [minor] (:findings result)))
    (is (= [blocker] (:prior-concerns result)))
    (is (= {"blocking" 1 "minor" 1} (:counts result))))
  (is (thrown-with-msg? Exception #"conflicting"
                        (assess (assoc review :findings [blocker]
                                       :prior-concerns [(assoc blocker :severity "minor")])))))

(deftest imported-review-evidence
  (let [history {:required ["thread:example" "concern:empty-input"]
                 :threads [{:id "example" :resolved nil :notes [{:text "Update  the docs."}]}]
                 :prior-concern-ids ["empty-input"] :prior-concerns [blocker]}
        prior (assoc blocker :text "The caller still accepts empty inputs.")
        new (assoc minor :id "bounds" :text "Check the upper bound.")
        stale (assoc minor :id "moved" :text "Check for overflow." :line 12)
        evidence [{:id "thread:example" :evidence "The example uses the new syntax."}
                  {:id "concern:empty-input" :evidence "The caller now rejects empty inputs."}]
        check #(findings/validate-review sha pinned (json/generate-string (merge review %)) history)
        result (check {:findings [prior minor new stale] :reassessed evidence})]
    (is (= [new] (:findings result)))
    (is (= [stale] (:local-findings result)))
    (is (= [prior minor] (:prior-concerns result)))
    (is (= evidence (:reassessed result)))
    (is (= "APPROVE" (:verdict (check {:reassessed evidence}))))
    (doseq [fields [{} {:reassessed []} {:reassessed [(first evidence)]}]]
      (is (= "INCONCLUSIVE" (:verdict (check fields)))))
    (doseq [bad [(conj evidence (first evidence)) (assoc-in evidence [0 :id] "other")
                 (assoc-in evidence [0 :evidence] " ") (assoc-in evidence [0 :command] "resolve")]]
      (is (thrown? Exception (check {:reassessed bad}))))))

(deftest thread-recommendations-require-current-evidence
  (let [thread {:id "input" :resolved false :url "https://example.com/group/app/pull/1#discussion_r7"
                :notes [{:id "root" :text (:text blocker)}] :finding-id "empty-input"}
        history {:threads [thread] :required ["thread:input"] :prior-concerns [blocker]
                 :prior-concern-ids ["empty-input"]}
        row {:id "thread:input" :outcome "addressed" :severity "minor" :concern "Empty input."
             :reasoning "The guard returns first." :evidence "The parser rejects empty input."}
        check (fn [ctx rows]
                (findings/validate-review sha pinned
                                          (json/generate-string (assoc review :reassessed rows)) ctx))
        assessment #(check history [(merge row %)])]
    (doseq [evidence [{} {:commit (apply str (repeat 40 "b"))}
                      {:file "old name" :side "new" :line 9}
                      {:file "new name" :side "new" :line 99 :commit sha}]]
      (let [doc (assessment evidence)]
        (is (= {"Human review" 1} (:action-counts doc)))
        (is (= "REQUEST CHANGES" (:verdict doc)))
        (is (= {"blocking" 1} (:counts doc)))))
    (is (= {"Resolve" 1} (:action-counts (assessment {:commit sha}))))
    (is (= {"Reply" 1} (:action-counts (assessment {:outcome "clarification"}))))
    (let [resolved (assoc-in history [:threads 0 :resolved] true)
          doc (check resolved [(assoc row :outcome "regression")])]
      (is (= {} (:action-counts doc)))
      (is (= "Human review" (get-in doc [:thread-actions 0 :action]))))
    ;; An untrusted reply can copy a prior finding verbatim. It cannot
    ;; silence a blocker that the reviewer still reports as outstanding.
    (let [closed (assoc history :threads [(-> thread
                                              (dissoc :finding-id)
                                              (assoc :resolved true :notes [{:id "root" :text "Update docs."}
                                                                            {:id "reply" :text (:text blocker)}]))])
          raw (json/generate-string (assoc review :prior-concerns [blocker]
                                           :reassessed [(assoc row :outcome "resolved")]))
          doc (findings/validate-review sha pinned raw closed)]
      (is (= [{} {"blocking" 1} "REQUEST CHANGES"] ((juxt :action-counts :counts :verdict) doc))))
    (is (= "INCONCLUSIVE" (:verdict (check history [(select-keys row [:id :evidence])]))))
    (is (= "INCONCLUSIVE" (:verdict (check (assoc history :missing-discussions [thread]) [row]))))
    (doseq [bad [{:action "Resolve"} {:url "https://example.com"} {:finding-id "input"}
                 {:outcome "reply"} {:commit "abc"} {:file "../add" :side "new" :line 1}]]
      (is (thrown? Exception (assessment bad))))))

(deftest malformed-reviews
  (doseq [field [:findings :prior-concerns]
          entries [nil {} [nil] [(dissoc blocker :id)] [(assoc blocker :id "bad id")]
                   [(assoc blocker :id 42)] [(assoc blocker :evidence " ")]
                   [(dissoc blocker :evidence)] [(assoc blocker :text false)]
                   [(assoc blocker :severity "high")] [(dissoc blocker :severity)]
                   [(assoc blocker :defect "other")] [(assoc blocker :extra true)]
                   [(assoc blocker :file "../add")] [(dissoc blocker :side)]
                   [(assoc blocker :line 0)] [(assoc blocker :line "1")]]]
    (is (thrown? Exception (assess (assoc review field entries))) (pr-str [field entries])))
  (doseq [fields [{:version 1} {:version 3} {:reviewed-sha "abc"}
                  {:scope " "} {:change-summary 1} {:rationale "bad\u0000text"}
                  {:certain "true"} {:complete 1} {:advice "MERGE"} {:verdict "APPROVE"}]]
    (is (thrown? Exception (assess (merge review fields))) (pr-str fields)))
  (is (thrown? Exception (assess review (assoc pinned :sha (apply str (repeat 40 "b"))))))
  (let [raw (json/generate-string review)]
    (is (thrown? Exception (findings/validate sha pinned raw)))
    (doseq [bad [nil "[]" (str raw raw) (str/replace raw "\"findings\"" "\"findings\":[],\"findings\"")]]
      (is (thrown? Exception (findings/validate-review sha pinned bad))))))

(deftest documented-advisory-review
  (let [raw (second (re-find #"(?s)#### Private advisory reviews .*?```json\s+(.*?)```"
                             (slurp "README.md")))
        head "0123456789abcdef0123456789abcdef01234567"
        patch {:sha head :files [{:new-path "src/input.clj" :old-path "src/input.clj"
                                  :patch "@@ -11,0 +12 @@\n+(defn parse [row] (nth row 0))"}]}
        result (findings/validate-review head patch raw)]
    (is (= "REQUEST CHANGES" (:verdict result)))
    (is (= ["name-records"] (mapv :id (:findings result))))
    (is (= ["empty-input"] (mapv :id (:prior-concerns result))))
    (is (str/includes? (:explanation result) "empty-input"))))
