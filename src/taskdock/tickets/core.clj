(ns taskdock.tickets.core
  "Ticket adapters: shared parts. Phase 1 holds only the ref patterns (pure); the adapters come
  later."
  (:require [clojure.string :as str]))

;; How each tracker's refs look in free text. The lookbehind `(?<![\w/])` keeps `#12` from
;; matching inside `owner/repo#12` or `abc#12`.
(def default-ref-regex
  {:redmine "(?<![\\w/])#\\d+\\b"
   :jira "\\b[A-Z][A-Z0-9_]+-\\d+\\b"
   :github "\\b[\\w.-]+/[\\w.-]+#\\d+\\b|(?<![\\w/])#\\d+\\b"
   :gitlab "\\b[\\w.-]+(?:/[\\w.-]+)+#\\d+\\b|(?<![\\w/])#\\d+\\b"})

(defn ref-regex
  "The pattern for ticket refs in item text: :ref-regex from config, else the adapter default.
  With adapter :none and no :ref-regex, any adapter's default pattern."
  [tickets-cfg]
  (re-pattern (or (:ref-regex tickets-cfg)
                  (get default-ref-regex (:adapter tickets-cfg))
                  (str/join "|" (map #(str "(?:" % ")") (vals default-ref-regex))))))

(defn refs
  "Ticket refs in text, distinct, in order."
  [tickets-cfg text]
  (->> (re-seq (ref-regex tickets-cfg) (str text))
       (map #(if (string? %) % (first %)))
       distinct
       vec))

(defn valid-ref?
  "true when all of s (trimmed) is one ticket ref."
  [tickets-cfg s]
  (boolean (re-matches (ref-regex tickets-cfg) (str/trim (str s)))))
