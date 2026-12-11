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
  (is (not (item/reserved-field? "Product"))))

(deftest append-block
  (let [t (item/new-item-text {:id "T1" :title "X" :fields [["Added" "2026-12-07"]] :prompt "a"})
        d (item/parse t)
        one (item/render (item/append-block d "**Answers:** (2026-12-11 10:00)" "  yes\r\nno\n\n"))
        two (item/render (item/append-block (item/parse one) "**Answers:** (2026-12-11 11:00)" "later"))]
    (is (= (str t "\n**Answers:** (2026-12-11 10:00)\n\nyes\nno\n") one) "the item is kept; one blank line before")
    (is (= (str one "\n**Answers:** (2026-12-11 11:00)\n\nlater\n") two) "a second block, not merged")
    (is (= two (item/render (item/parse two))) "round trip"))
  (testing "no final newline, extra trailing blank lines"
    (is (= "x\n\n**A:** (d)\n\ny\n" (item/render (item/append-block (item/parse "x") "**A:** (d)" "y"))))
    (is (= "x\n\n**A:** (d)\n\ny\n" (item/render (item/append-block (item/parse "x\n\n\n") "**A:** (d)" "y")))))
  (testing "CRLF items get CRLF lines"
    (let [t (sample "OPS7.md")
          out (item/render (item/append-block (item/parse t) "**Answers:** (d)" "y\nz"))]
      (is (str/starts-with? out (str/trimr t)))
      (is (str/ends-with? out "\r\n\r\n**Answers:** (d)\r\n\r\ny\r\nz\r\n"))
      (is (not (re-find #"[^\r]\n" out)) "every line ends in CRLF"))))
