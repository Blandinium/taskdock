(ns taskdock.adf-test
  "Markdown to ADF and ADF back to text (taskdock.tickets.adf)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.tickets.adf :as adf]))

(defn- t [s] {:type "text" :text s})
(defn- m [s & marks] {:type "text" :text s :marks (vec marks)})
(defn- p [& content] {:type "paragraph" :content (vec content)})
(defn- doc [& blocks] {:type "doc" :version 1 :content (vec blocks)})

(deftest inline-marks
  (is (= [(t "a ") (m "code" {:type "code"}) (t " and ") (m "bold" {:type "strong"})
          (t " and ") (m "it" {:type "em"}) (t " and ") (m "gone" {:type "strike"})]
         (adf/inline "a `code` and **bold** and *it* and ~~gone~~")))
  (testing "links, bare URLs without trailing punctuation, and marks inside links"
    (is (= [(m "IN-23" {:type "link" :attrs {:href "https://x.test/browse/IN-23"}})]
           (adf/inline "[IN-23](https://x.test/browse/IN-23)")))
    (is (= [(t "see ") (m "https://x.test/a" {:type "link" :attrs {:href "https://x.test/a"}}) (t ".")]
           (adf/inline "see https://x.test/a.")))
    (is (= [(m "b" {:type "strong"} {:type "link" :attrs {:href "u"}})]
           (adf/inline "[**b**](u)"))))
  (testing "code takes no other mark, and literal text stays"
    (is (= [(m "x" {:type "code"})] (adf/inline "**`x`**")))
    (is (= [(t "a_b_c * d 2*3 *x")] (adf/inline "a_b_c * d 2*3 *x")))
    (is (= [(t "*not em*")] (adf/inline "\\*not em\\*")))))

(deftest blocks
  (is (= (doc {:type "heading" :attrs {:level 2} :content [(t "Goal")]}
              (p (t "One line and the next.")))
         (adf/markdown->adf "## Goal\n\nOne line\nand the next.")))
  (testing "nested and numbered lists"
    (is (= (doc {:type "bulletList"
                 :content [{:type "listItem"
                            :content [(p (t "a"))
                                      {:type "orderedList" :attrs {:order 3}
                                       :content [{:type "listItem" :content [(p (t "b more"))]}]}]}
                           {:type "listItem" :content [(p (t "c"))]}]})
           (adf/markdown->adf "- a\n  3. b\n     more\n- c"))))
  (testing "a blank line between items keeps one list"
    (is (= 1 (count (:content (adf/markdown->adf "- a\n\n- b"))))))
  (testing "code, quote, rule, table"
    (let [d (adf/markdown->adf "```clojure\n(+ 1 2)\n\n**x**\n```\n\n> q\n\n---\n\n| A | B |\n|---|:-:|\n| `x` | y \\| z |")]
      (is (= [{:type "codeBlock" :attrs {:language "clojure"} :content [(t "(+ 1 2)\n\n**x**")]}
              {:type "blockquote" :content [(p (t "q"))]}
              {:type "rule"}]
             (take 3 (:content d))))
      (is (= "table" (:type (nth (:content d) 3))))
      (is (= (p (t "y | z"))
             (get-in d [:content 3 :content 1 :content 1 :content 0])))))
  (testing "empty text is one empty paragraph"
    (is (= (doc {:type "paragraph"}) (adf/markdown->adf "")))))

(deftest round-trip
  (let [md (str/join "\n" ["# Title" "" "Text with `code`, **bold** and [a link](https://x.test)." ""
                           "- one" "  - two" "- three" "" "1. first" "2. second" ""
                           "```sh" "echo hi" "```" "" "| A | B |" "|---|---|" "| 1 | 2 |" "" "> quote"])]
    (is (= md (adf/->text (adf/markdown->adf md)))))
  (testing "split text nodes render the same"
    (is (= "**ab** c"
           (adf/->text (doc (p (m "a" {:type "strong"}) (m "b" {:type "strong"}) (t " ") (t "c")))))))
  (is (nil? (adf/->text nil))))
