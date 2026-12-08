(ns taskdock.tickets.core
  "Ticket adapters: shared parts. The ref patterns (pure), the parsing of a query given as
  text, and `adapter`, which builds the adapter a workspace config names.

  An adapter is a map of functions (spec 4.2):
  - `(:search a) query opts` and `(:mine a) opts`: tickets, in the order the system returns them.
    opts `{:notes? true}` asks for each ticket's last note where that costs extra requests.
  - `(:get-tickets a) refs`: one ticket per ref, in the same order; `{:id :missing true}` for a
    ref the system does not know.
  - `(:url a) ref`, `(:refs a) text`, `(:ref-key a) ref` (the canonical form of a ref, so two
    spellings of one ticket match), `(:whoami a)`.
  A ticket is `{:id :title :status :status-category (:todo :in-progress :done) :assignee
  :version :updated :url :last-note {:author :at}}`. The adapters live in
  taskdock.tickets.{jira,redmine,github,gitlab}; they are loaded only when a workspace uses one."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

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

(defn query-map
  "A query for the map-based adapters (Redmine, GitLab): a map as is; text as EDN when it starts
  with `{`, else `key=value&key=value` (how `--query` gives it on the command line)."
  [q]
  (cond
    (map? q) q
    (str/starts-with? (str/trim (str q)) "{") (edn/read-string (str q))
    :else (into {} (for [part (str/split (str q) #"&")
                         :let [[k v] (str/split part #"=" 2)]
                         :when (not (str/blank? k))]
                     [(str/trim k) (str/trim (str v))]))))

;; Adapter constructors by keyword. Resolved lazily, so a workspace without a ticket system
;; loads no adapter code.
(def ^:private constructors
  {:jira 'taskdock.tickets.jira/adapter
   :redmine 'taskdock.tickets.redmine/adapter
   :github 'taskdock.tickets.github/adapter
   :gitlab 'taskdock.tickets.gitlab/adapter})

(defn adapter
  "The ticket adapter for tickets-cfg (`:tickets` of a workspace config), or nil for :none."
  [tickets-cfg]
  (when-let [sym (get constructors (:adapter tickets-cfg))]
    (when-not (:base-url tickets-cfg)
      (when-not (= :github (:adapter tickets-cfg))
        (throw (ex-info ":tickets needs :base-url" {:taskdock/exit 1}))))
    ((requiring-resolve sym) tickets-cfg)))
