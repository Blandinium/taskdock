(ns taskdock.tickets.core
  "Ticket adapters: shared parts. The ref patterns (pure), the parsing of a query given as
  text, and `adapter`, which builds the adapter a workspace config names.

  An adapter is a map of functions:
  - `(:find a) text project open? limit`: tickets matching one term, across projects if project
    is nil. Stop paging once there are `limit` of them (a last page can hold more); the
    metadata then says :truncated? when the server had more.
  - `(:search a) query opts` and `(:mine a) opts`: tickets, in the order the system returns them.
    opts `{:notes? true}` asks for each ticket's last note where that costs extra requests.
  - `(:get-tickets a) refs`: one ticket per ref, in the same order; `{:id :missing true}` for a
    ref the system does not know.
  - `(:show a) ref`: a fresh ticket with :description, :assignees and :versions (lists of names),
    :custom-fields (maps with :id, :name, :value), :attachments (filenames),
    :related (maps with :ref and :type), and :notes (oldest first: :id, :author, :at, :text,
    plus optional :system and :changes). Jira Cloud keeps ADF descriptions and notes as maps.
    Where the tracker has them, also :type and :priority (names; Redmine's tracker is the type)
    and :labels and :components (lists of names). An adapter leaves out a key it does not support.
  - `(:statuses a)` (Redmine and Jira): statuses in server order with :id, :name, :closed
    and, on Jira, the :category key. Jira's done category counts as closed.
  - `(:url a) ref`, `(:refs a) text`, `(:ref-key a) ref` (the canonical form of a ref, so two
    spellings of one ticket match), `(:whoami a)`.
  An adapter supporting writes also supplies:
  - `(:plan-write a) request`: read-only validation and resolution. A request has :op
    (:create, :note, :status or :assign), :ref for existing tickets, :text for create/note,
    :title/:project/:type/:labels for create, and :target for status/assign. Return a plan
    containing the request, the live ticket :title, and display values :before/:after for
    status/assign (nil is unassigned). When a display value can stand for more than one thing,
    also give what is behind it, which --draft-hash covers: :before-id for the current value,
    and :label-changes {:add [...] :remove [...]} (sorted) for a status kept in labels.
    Create shows the resolved project/type/labels. When a create request has no :assignee,
    :assignee-default may say in words what the server will do (only when that is certain);
    the draft shows it.
    Use :noop? when already at the target. Adapter-specific data stays in the plan, e.g.
    a Jira transition and resolution, a Redmine status id or a GitHub label update.
  - Optional for create and note, either `(:upload-file a) plan file` before the write
    (its results become :uploads on the plan), or `(:attach-files a) ref files` after.
    Each file has :name, :size, :sha256 and the approved bytes in :data.
  - `(:apply-write a) plan`: make a single write using that plan. Return a receipt including
    :ref for create and any identifiers needed to find the write (e.g. the new comment id).
  - `(:verify-write a) plan receipt`: read the result from the server. Return the public
    result map (:ref, :url, and :status or :assignee as applicable), or nil if it does not
    match. A note's :url names the comment and a create's :url names the new ticket.
  Adapter functions report validation/workflow errors with the normal taskdock exit codes.
  The CLI owns gates, follow-up notes, output and auditing.

  A ticket is `{:id :title :status :status-category (:todo :in-progress :done) :assignee
  :version :project :updated :url :last-note {:author :at}}`. `:project` is the project name
  or key as a string, when known. The adapters live in
  taskdock.tickets.{jira,redmine,github,gitlab}; they are loaded only when a workspace uses one."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.http :as http]
            [taskdock.util :as u]))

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

(defn default-project
  "The repo or project in which GitHub or GitLab resolves a short ticket ref, if set."
  [{:keys [adapter repo project]}]
  (let [scope (case adapter :github repo :gitlab project nil)]
    (when-not (str/blank? scope) scope)))

(defn- short-ref? [tcfg]
  (or (= :redmine (:adapter tcfg)) (some? (default-project tcfg))))

(defn- ref-forms [{:keys [adapter ref-regex] :as tcfg}]
  (if ref-regex
    (str "a ref matching :tickets :ref-regex " (pr-str ref-regex))
    (let [qualified (case adapter
                      :github ["owner/repo#123"]
                      :gitlab ["group/project#123"]
                      :jira ["PROJ-123"]
                      :redmine []
                      ["#123" "PROJ-123" "owner/repo#123" "group/project#123"])]
      (str/join " or " (if (short-ref? tcfg) (into ["123" "#123"] qualified) qualified)))))

(defn check-ref!
  "Validate a command argument as a ticket ref, or exit 1. Accept a bare number as `#N`
  when the workspace defines where short refs point. Use `refs` for free-text detection."
  [tcfg ref]
  (let [number (re-matches #"\d+" (str/trim ref))
        short-ref (when (and number (short-ref? tcfg)) (str "#" number))]
    (cond
      (and short-ref (valid-ref? tcfg short-ref)) short-ref
      (valid-ref? tcfg ref) ref
      :else (u/fail! u/exit-error (str "not a ticket ref: " ref "; use " (ref-forms tcfg))))))

(defn- invalid-query! []
  (u/fail! u/exit-error
           "--query: use a JSON object, an EDN map or key=value pairs such as 'status_id=open&project_id=proj-a'"))

(defn- read-query-map [s]
  ;; Both readers can stop after one value. Reject trailing input so no filter is lost.
  (or (try
        (let [values (json/parsed-seq (java.io.StringReader. s))]
          (when-not (next values) (first values)))
        (catch Exception _ nil))
      (try
        (let [r (java.io.PushbackReader. (java.io.StringReader. s))
              m (edn/read r)]
          (when (= ::eof (edn/read {:eof ::eof} r)) m))
        (catch Exception _ nil))
      (invalid-query!)))

(defn- check-query-values
  "Refuse lists and maps as values: they have no single form as a URL parameter, and a filter
  sent wrong looks like an empty result."
  [q]
  (doseq [[k v] q]
    (when (coll? v)
      (u/fail! u/exit-error (str "ticket query: " (if (keyword? k) (name k) k)
                                 " must be a single value, not a list or map; write several"
                                 " values the way the ticket system expects, such as \"bug,ui\""))))
  q)

(defn- query-pair [part]
  (let [[k v] (map str/trim (str/split part #"=" 2))]
    (when (or (str/blank? k) (nil? v)) (invalid-query!))
    ;; Decode only runs of escapes for the hint. A plus or a lone % is literal.
    (let [decoded (str/replace v #"(?:%[0-9a-fA-F]{2})+" #(java.net.URLDecoder/decode % "UTF-8"))]
      (when (not= v decoded)
        (u/warn! "--query: give values unencoded. If you meant"
                 (json/generate-string (str k "=" decoded))
                 "use that form. Sending the percent signs literally.")))
    [k v]))

(defn query-map
  "Take a Redmine or GitLab query map, or parse a JSON object, EDN map or key=value pairs."
  [q]
  (if (map? q)
    (check-query-values q)
    (let [s (str/trim (str q))]
      (if (str/starts-with? s "{")
        (check-query-values (read-query-map s))
        ;; A trailing or doubled & adds no filter. Text without any filter is refused: it
        ;; would match every ticket.
        (let [parts (remove str/blank? (str/split s #"&"))]
          (when (empty? parts) (invalid-query!))
          (into {} (map query-pair) parts))))))

(defn- refused?
  "true when the failed write certainly changed nothing: taskdock stopped it before sending
  (no HTTP status) or the server answered with a 3xx or 4xx. After a timeout, a lost
  connection, a 5xx or an unreadable answer, the write may have taken effect."
  [e]
  (let [status (http/status-of e)]
    (boolean (and (u/exit-code e)
                  (or (nil? status) (and (number? status) (< status 500)))))))

(defn post-links!
  "Post relations in order and stop at the first failure. The receipt keeps the accepted
  links, and a failed one that may exist anyway as :unconfirmed-links, for the audit. The
  caller reports the failure after logging these writes."
  [ref links post!]
  (reduce (fn [receipt {:keys [kind] :as link}]
            (try
              (post! link)
              (update receipt :accepted-links conj (select-keys link [:kind :ref]))
              (catch Exception e
                (let [unconfirmed? (not (refused? e))]
                  (reduced
                   (cond-> (assoc receipt :link-error
                                  (str kind ":" (:ref link) ": " (ex-message e)
                                       (when unconfirmed?
                                         ". The link may exist: check the ticket before you retry")))
                     unconfirmed? (assoc :unconfirmed-links [(select-keys link [:kind :ref])])))))))
          {:ref ref :accepted-links []}
          (when ref links)))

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
