(ns taskdock.item-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.item :as item]))

(defn- sample [n] (slurp (str (fs/path "test" "resources" "items" n)) :encoding "UTF-8"))

(deftest round-trip-byte-for-byte
  (doseq [f (fs/list-dir (fs/path "test" "resources" "items"))]
    (let [t (slurp (str f) :encoding "UTF-8")]
      (is (= t (item/render (item/parse t))) (str f)))))

(deftest parse-fields
  (let [d (item/parse (sample "T26.md"))]
    (is (= {:id "T26" :title "Fix login timeout on staging (W01, 9.0)"} (item/header d)))
    (is (= "T20, T21-T23" (item/field d "waits on")))
    (is (= "which retry limit" (item/field d "Needs from the user")))
    (is (= [["Kind" "bug"] ["Product" "web"]] (item/extra-fields d)) "unknown fields are kept")
    (is (= "W01, 9.0" (item/title-tags (:title (item/header d)))))
    (is (re-find #"ünïcödé" (item/prompt d)))
    (is (re-find #"\ttab-indented" (item/prompt d)))))

(deftest edits-touch-only-their-line
  (let [t (sample "T26.md")
        d (item/parse t)
        d2 (item/set-field d "Claimed" "alice, 2026-12-07 10:00")
        lines (:lines d2)]
    (is (= "- **Claimed:** alice, 2026-12-07 10:00" (nth lines 3)) "a new field goes after Added")
    (is (= t (item/render (item/remove-field d2 "Claimed"))))
    (is (= "- **Phase:** asking" (nth (:lines (item/set-field d2 "Phase" "asking" {:after "Claimed"})) 4)))
    (is (= "mobile" (item/field (item/set-field d "Product" "mobile") "Product")))
    (is (= (count (:lines d)) (count (:lines (item/set-field d "Product" "mobile")))))))

(deftest crlf-is-kept
  (let [t (sample "OPS7.md")
        d (item/parse t)
        d2 (item/set-field d "Result" "2026-12-07: done")
        out (item/render d2)]
    (is (:crlf? d))
    (is (re-find #"- \*\*Result:\*\* 2026-12-07: done\r\n" out))
    (is (not (re-find #"[^\r]\n" out)) "every line ends in CRLF")
    (is (= "Line one\n\nLine three" (item/prompt d)))))

(deftest new-item
  (let [t (item/new-item-text {:id "T1" :title "X" :fields [["Added" "2026-12-07"] ["Waits on" "-"]]
                               :prompt "a\n\nb"})
        d (item/parse t)]
    (is (= "a\n\nb" (item/prompt d)))
    (is (= "-" (item/field d "Waits on")))
    (is (re-find #"\n> a\n>\n> b\n$" t))
    (is (= t (item/render d)))))

(deftest reserved-names
  (is (item/reserved-field? "waits on"))
  (is (item/reserved-field? "Phase"))
  (is (item/reserved-field? "Checkout"))
  (is (item/reserved-field? "checkout"))
  (is (item/reserved-field? "Branch"))
  (is (item/reserved-field? "Base"))
  (is (not (item/reserved-field? "Product"))))

(deftest checkout-branch-base-round-trip
  (let [t (item/new-item-text {:id "T1" :title "With checkout"
                               :fields [["Added" "2026-12-29"]
                                        ["Resources" "staging-1"]
                                        ["Checkout" "backend"]
                                        ["Branch" "feat/login"]
                                        ["Base" "origin/main"]
                                        ["Product" "web"]]
                               :prompt "work"})]
    (doseq [[label text] [["LF" t] ["CRLF" (str/replace t "\n" "\r\n")]]]
      (testing label
        (let [d (item/parse text)]
          (is (= text (item/render d)) "byte-exact round trip")
          (is (= "backend" (item/field d "Checkout")))
          (is (= "feat/login" (item/field d "Branch")))
          (is (= "origin/main" (item/field d "Base")))
          (is (= [["Product" "web"]] (item/extra-fields d))
              "Checkout, Branch and Base are built-in, not extra fields"))))))

(deftest append-block
  (let [t (item/new-item-text {:id "T1" :title "X" :fields [["Added" "2026-12-07"]] :prompt "a"})
        d (item/parse t)
        one (item/render (item/append-block d "**Answers:** (2026-12-11 10:00)" "  yes\r\nno\n\n"))
        two (item/render (item/append-block (item/parse one) "**Answers:** (2026-12-11 11:00)" "later"))]
    (is (= (str t "\n**Answers:** (2026-12-11 10:00)\n\nyes\nno\n") one) "the item is kept; one blank line before")
    (is (= (str one "\n**Answers:** (2026-12-11 11:00)\n\nlater\n") two) "a second block, not merged")
    (is (= two (item/render (item/parse two))) "round trip"))
  (testing "missing prompt marker with no final newline or extra trailing blank lines"
    (doseq [text ["x" "x\n\n\n"]]
      (is (= "x\n\n**Prompt:**\n\n**A:** (d)\n\ny\n"
             (item/render (item/append-block (item/parse text) "**A:** (d)" "y"))))))
  (testing "CRLF items get CRLF lines"
    (let [t (sample "OPS7.md")
          out (item/render (item/append-block (item/parse t) "**Answers:** (d)" "y\nz"))]
      (is (str/starts-with? out (str/trimr t)))
      (is (str/ends-with? out "\r\n\r\n**Answers:** (d)\r\n\r\ny\r\nz\r\n"))
      (is (not (re-find #"[^\r]\n" out)) "every line ends in CRLF"))))

;; An item as `add --needs A --needs B --done X --done Y` writes it, plus a bullet list after
;; Related that a person wrote by hand.
(def ^:private bullet-item
  (str "### T9 - Bullets\n"
       "\n"
       "- **Added:** 2026-12-11\n"
       "- **Related:**\n"
       "  - not a field value\n"
       "- **Needs from the user:**\n"
       "  - A\n"
       "  - B\n"
       "- **Done when:**\n"
       "  - X\n"
       "  - Y\n"
       "\n"
       "**Prompt:**\n"
       "\n"
       "> Do it.\n"))

(defn- crlf [s] (str/replace s "\n" "\r\n"))

(deftest replace-prompt-on-legacy-item-with-answers
  (let [header "### T1 - Legacy\n\n- **Custom:** kept\n"
        answers "\n**Answers:** (2026-12-11 10:00)\n\n**Prompt:**\n\nAnswer text\n"
        doc (item/parse (crlf (str header answers)))]
    (is (= {:prompt nil :answers [{:at "2026-12-11 10:00" :text "**Prompt:**\n\nAnswer text"}]
            :status-notes []}
           (item/content doc)))
    (is (= (crlf (str header answers)) (item/render doc)))
    (is (= (crlf (str header "\n**Prompt:**\n\n> New prompt\n" answers))
           (item/render (item/replace-prompt doc "New prompt"))))))

(deftest bullet-fields
  (doseq [[label t] [["LF" bullet-item] ["CRLF" (crlf bullet-item)]]]
    (testing label
      (let [d (item/parse t)
            needs (first (filter #(= "Needs from the user" (:name %)) (item/field-entries d)))]
        (is (= t (item/render d)) "byte-exact round trip")
        (testing "field-entries reads the bullets as one value"
          (is (= {:idx 5 :end 8 :value "A\nB" :bullets ["A" "B"]}
                 (select-keys needs [:idx :end :value :bullets])))
          (is (= "X\nY" (item/field d "Done when")))
          (is (= ["X" "Y"] (item/field-bullets d "done when"))))
        (testing "only Needs from the user and Done when own bullets"
          (is (= "" (item/field d "Related")))
          (is (nil? (item/field-bullets d "Related")))
          (is (= (str/replace t "- **Related:**" "- **Related:** T2")
                 (item/render (item/set-field d "Related" "T2")))
              "set-field replaces the Related line and keeps the bullet below it")
          (is (str/includes? (item/render (item/remove-field d "Related")) "  - not a field value")))
        (testing "set-field replaces the bullets with one line"
          (let [out (item/render (item/set-field d "Needs from the user" "C"))]
            (is (= (str/replace bullet-item "- **Needs from the user:**\n  - A\n  - B\n"
                                "- **Needs from the user:** C\n")
                   (str/replace out "\r\n" "\n")))
            (is (= (str/includes? t "\r") (str/includes? out "\r\n- **Done when:**")))))
        (testing "a field added after a bullet field goes after its bullets"
          (let [lines (:lines (item/set-field d "Claimed" "alice" {:after "Done when"}))]
            (is (= ["  - Y" "- **Claimed:** alice" ""] (map #(str/replace % "\r" "") (subvec lines 10 13))))))
        (testing "remove-field takes the bullets with it"
          (let [out (item/render (item/remove-field d "Needs from the user"))]
            (is (= (str/replace bullet-item "- **Needs from the user:**\n  - A\n  - B\n" "")
                   (str/replace out "\r\n" "\n")))))))))

(deftest prompt-marker-as-a-value
  ;; A value of `**Prompt:**`, as a bullet (`add` with two --needs or --done) or on its field
  ;; line, is not the prompt marker: every field and the real prompt are kept.
  (let [t (item/new-item-text {:id "T1" :title "t"
                               :fields [["Added" "2026-12-11"]
                                        ["Needs from the user" ["a" "**Prompt:**"]]
                                        ["Done when" ["**Prompt:**" "x"]]
                                        ["Owner" "**Prompt:**"]]
                               :prompt "real prompt"})]
    (doseq [[label t] [["LF" t] ["CRLF" (crlf t)]]]
      (testing label
        (let [d (item/parse t)]
          (is (= t (item/render d)) "byte-exact round trip")
          (is (= [["Added" "2026-12-11"] ["Needs from the user" "a\n**Prompt:**"]
                  ["Done when" "**Prompt:**\nx"] ["Owner" "**Prompt:**"]]
                 (item/fields d)))
          (is (= ["**Prompt:**" "x"] (item/field-bullets d "Done when")))
          (is (= "real prompt" (item/prompt d))))))))

(deftest related-entries-split-back
  (testing "render-related quotes an entry with a comma; related-entries splits it back whole"
    (let [es ["PROJ-1" "see thread, from Ann" "T1" "from Ann"]]
      (is (= "PROJ-1, \"see thread, from Ann\", T1, from Ann" (item/render-related es)))
      (is (= es (item/related-entries (item/render-related es))))))
  (testing "no value, blanks and spaces"
    (is (= [] (item/related-entries "-")))
    (is (= [] (item/related-entries nil)))
    (is (= ["a" "b"] (item/related-entries " a ,, b ,")))
    (is (= ["a, b"] (item/related-entries "\" a, b \""))))
  (testing "a hand-written value without quotes splits on every comma"
    (is (= ["see thread" "from Ann"] (item/related-entries "see thread, from Ann")))))
