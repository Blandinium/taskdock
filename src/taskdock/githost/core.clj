(ns taskdock.githost.core
  "Git-host adapters: shared parts. The merge-request ref patterns (pure), and `adapter`,
  which builds the adapter a workspace config names.

  An adapter is a map of functions: `(:mr-info a) ref` ->
  `{:ref :state (:opened :merged :closed) :merged-at :title :url :draft}` (or `{:missing true}`,
  `{:error why}`), `(:refs a) text`, `(:ref-key a) ref` (the canonical form of a ref), and
  `(:my-open-mrs a)` for the author's open MRs with :needs-you, :review-reasons and :reviewers.
  `(:my-review-mrs a)` lists open MRs for the token's reviewer account,
  adding :review-state (:requested, :approved, :changes-requested, :waiting-on-author,
  :re-check or :unknown) and :review-reasons when :re-check or :changes-requested
  needs attention.
  `(:review-candidates a)` includes reviewer ID, head, request and activity
  fingerprints in metadata for imports. `(:review-activity a) ref` refreshes
  a single request with human discussions in private :threads metadata.
  GitLab's `(:review-target-sha a) project branch` reads the current target tip
  separately from the diff version. GitHub returns :target-sha in :mr-fields.
  `(:pending-review? a) ref reviewer-id` checks the token
  owner's private drafts across all revisions without exposing their text.
  In both lists an MR whose details cannot be read has :error and none of those keys.
  `(:mr-find a) repo source state search` returns a vector of {:ref :state :title :target}
  matching the source branch and/or title and description search, with :all for any state.
  Without either filter it returns one page with :truncated? metadata when more remain.
  `(:mr-list a) repo state` lists MRs for :opened or :all, adding :source and :description
  for ticket searches.
  `(:mr-detail a) ref` returns the current head status and merge fields used by `mr wait`. Pass a second
  argument `:merge` for merge plans so GitLab can retry a pending mergeability check.
  `(:confirm-no-checks! a) ref detail` refuses if the head has checks outside the rollup or
  pipeline, or if the adapter cannot confirm that there are none.
  `(:mr-show a) ref` adds :assignees (usernames) and :reviewers ({:username :state} maps),
  or nil for a list the host cannot provide.
  `(:mr-brief a) ref` returns :ref, :state, :target, :checks, :mergeability, :title and
  the token owner's :review-state, using the same reviewer states as :mr-show.
  `(:mr-checks a) ref` lists {:id :name :state :url} for the current head. `(:check-log a) row`
  returns scrubbed text for one check row or nil when the host has no log.
  `(:mr-threads a) ref` returns a vector of {:id :resolved :file :line :notes}.
  GitLab notes carry a :system boolean. A plain note has nil :resolved.
  Both lookups use the same error and missing maps as
  :mr-info. `:mr-fields` reads editable fields (plus head `:sha`) for planning and verification,
  on GitLab with the account ids of :assignees and :reviewers under :people-ids.
  `:lookup-user` takes a username and returns `{:username :id}` or nil if unknown.
  On GitLab, `(:viewer a)` returns the token owner's :id and :username for comparison
  with the :reviewers in the metadata of :mr-info.
  `(:check-inline-review! a)` checks the account, revision and absence of private
  drafts for a preview. The write repeats these checks immediately before sending.
  `(:stage-inline-review! a)` takes an authorized :line-plan result
  with :ref and :reviewer-id added. It leaves the notes private and returns canonical :ref,
  :sha and :reviewer-id. GitHub adds :review-id and :comment-ids, GitLab adds :diff-refs
  and :draft-ids. Both return IDs in comment order on success. After a partial or uncertain
  write, :receipt in the exception data carries the known IDs for reconciliation.
  A missing ID does not rule out a successful POST. Batch plans may include
  :checkpoint! (state, receipt) around each POST and verified GitLab :draft-ids
  to continue after. `(:reconcile-inline-review! a) plan known sending?` reads
  the private drafts and verifies the recorded IDs and pins. Only an in-flight
  request can account for one additional GitLab draft.
  `:open-target` resolves a repository and base branch and reports any duplicate.
  `:find-open-candidates` takes `(repo source target)` and lists all same-project MRs across
  all states matching those exact branches, normalized with `:ref`, `:url`, `:state`,
  `:source`, `:target`, `:sha`, `:title`, `:text`, `:draft`, `:assignees`, and `:reviewers`.
  `:apply-write` sends a validated plan and returns a receipt identifying the write.
  `:read-note` takes the MR ref and a note ID and returns {:id :text} for verification.
  The adapters live in taskdock.githost.{gitlab,github}."
  (:require [clojure.string :as str]
            [taskdock.http :as http])
  (:import [java.net URI]))

(def failed-check-states
  "Unsuccessful check states for both individual checks and the host's rollup."
  #{"failure" "failed" "error" "timed_out" "cancelled" "canceled" "stale"
    "action_required" "startup_failure"})

(defn open-mrs
  "Fetch activity with bounded concurrency, dropping stale search hits (nil).
  One unreadable MR must not hide the others: it becomes (basic hit), the row the list alone
  can give, plus :error. `lookups` keeps a list with such a row out of the cache.
  A bad token, a rate limit or an unreachable host affects every MR, so it still fails the list."
  [fetch basic hits]
  (into [] (keep (fn [[hit m]]
                   (cond
                     (not (http/failed? m)) m
                     (or (:rate-limited (ex-data (:ex m)))
                         (#{401 429 :unreachable} (http/status-of (:ex m)))) (throw (:ex m))
                     :else (assoc (basic hit) :error (or (:error m) "unknown error")))))
        (map vector hits (http/pmap-pool fetch hits))))

(defn viewer
  "Identify the token owner for brief review status. Public MRs can still be readable
  when the server does not expose the account."
  [client]
  (try
    (http/json! client {:path "/user"})
    (catch Exception e
      (when-not (#{401 403 404} (http/status-of e)) (throw e)))))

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

(defn- url-host-port
  "The [host port] of a web ref, ignoring case. The port is nil when it is the scheme's default."
  [ref]
  (when-let [[_ scheme] (re-find #"^(https?)://" (str ref))]
    (when-let [authority (try (some-> (URI. ref) .getAuthority str/lower-case)
                              (catch java.net.URISyntaxException _ nil))]
      (let [[_ host port] (re-matches #"(.*?)(?::(\d*))?" authority)]
        [host (when-not (contains? #{nil "" ({"http" "80" "https" "443"} scheme)} port) port)]))))

(defn same-host?
  "Shorthand uses the configured host; full URLs must name the live MR's host. The live URL
  has the configured port, which can be for the API only, so a browser URL may omit it."
  [ref live-url]
  (or (not (re-find #"^https?://" ref))
      (when-let [[live-host live-port] (url-host-port live-url)]
        (let [[host port] (url-host-port ref)]
          (and (= live-host host) (or (nil? port) (= live-port port)))))))

(defn valid-ref?
  "true when all of s (trimmed) is one merge-request ref."
  [host-cfg s]
  (boolean (re-matches (ref-regex host-cfg) (str/trim (str s)))))

(defn pin-ref!
  "Expand a ref that relies on live search before storing it or planning a write.
  Leave explicit refs and configured aliases alone."
  [adapter ref offline?]
  (if-let [pin (:pin-ref! adapter)] (pin ref offline?) ref))

(def ^:private constructors
  {:gitlab 'taskdock.githost.gitlab/adapter
   :github 'taskdock.githost.github/adapter})

(defn adapter
  "The git-host adapter for host-cfg (`:git-host` of a workspace config), or nil for :none.
  Offline ref checks need only the alias map, even if the server is not configured yet."
  [host-cfg & [offline?]]
  (when-let [sym (get constructors (:adapter host-cfg))]
    (when (and (not offline?) (= :gitlab (:adapter host-cfg)) (not (:base-url host-cfg)))
      (throw (ex-info ":git-host needs :base-url" {:taskdock/exit 1})))
    ((requiring-resolve sym) host-cfg)))
