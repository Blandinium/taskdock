(ns taskdock.githost.core
  "Git-host adapters: shared parts. Phase 1 holds only the merge-request ref patterns (pure)."
  (:require [clojure.string :as str]))

;; GitLab: a merge request URL or `group/project!12`. GitHub: a pull request URL or
;; `owner/repo/pull/12`.
(def default-ref-regex
  {:gitlab "https?://[^\\s)>\\]]+/-/merge_requests/\\d+|\\b[\\w.-]+(?:/[\\w.-]+)*!\\d+"
   :github "https?://[^\\s)>\\]]+/pull/\\d+|\\b[\\w.-]+/[\\w.-]+/pull/\\d+"})

(defn ref-regex
  "The merge-request ref pattern for the adapter; with :none, any adapter's pattern."
  [host-cfg]
  (re-pattern (or (get default-ref-regex (:adapter host-cfg))
                  (str/join "|" (map #(str "(?:" % ")") (vals default-ref-regex))))))

(defn refs
  "Merge-request refs in text, distinct, in order."
  [host-cfg text]
  (->> (re-seq (ref-regex host-cfg) (str text))
       (map #(if (string? %) % (first %)))
       distinct
       vec))

(defn valid-ref?
  "true when all of s (trimmed) is one merge-request ref."
  [host-cfg s]
  (boolean (re-matches (ref-regex host-cfg) (str/trim (str s)))))
