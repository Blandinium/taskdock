(ns taskdock.gates
  "Approval gates (README, Concepts: Gates): the built-in lists, the workspace's changes to
  them, grants."
  (:require [clojure.string :as str]))

;; Gates are actions an agent must not take on its own. Before one, it parks the item in phase
;; `approval` (`taskdock await-approval`) and the user answers with `taskdock grant`.
;; This list goes into the workspace AGENTS.md word for word, so each :desc is written for the
;; agent that reads it.
(def approval
  [{:id :commit :desc "create, amend or squash a commit"}
   {:id :push :desc "push to any remote (new branch or existing)"}
   {:id :open-mr :desc "open a merge request or pull request, or change its title, description, labels or reviewers"}
   {:id :merge :desc "merge a merge request or pull request (requires approvals and passing checks, or an explicit --no-checks choice if none exist)"}
   {:id :mr-close :desc "close or reopen a merge request or pull request"}
   {:id :mr-review-draft :desc "stage private inline review comments for the authenticated account without submitting a review"}
   {:id :review-test :desc "let the private review runner run configured checks in disposable isolation on a locked test server"}
   {:id :mr-comment :desc "post a review comment or reply, request changes, or resolve a thread"}
   {:id :ticket-create :desc "create a ticket"}
   {:id :ticket-note :desc "post a note or comment on a ticket"}
   {:id :ticket-update :desc "change a ticket's status, assignee, links, version or other fields"}
   {:id :deploy :desc "deploy to, restart, or change config or data on a shared environment (test servers included)"}
   {:id :destructive :desc "delete or reset anything outside the agent's own work tree: branches, data, files, databases, containers"}
   {:id :publish :desc "send anything outside: a release, a package, a docs site, a chat message, an email, a paste"}
   {:id :install :desc "install software or change settings on a machine (not project dependencies inside the work tree)"}
   {:id :spend :desc "start anything that costs money: cloud resources, paid APIs, paid CI minutes beyond normal"}
   {:id :add-item :desc "add a taskdock item"}
   {:id :move-item :desc "move an item to another workspace"}
   {:id :knowledge :desc "change shared knowledge: docs, agent instructions, skills, the workspace AGENTS.md"}])

;; Gates the user may grant ahead of time, for a whole item (`grant --for-item`). The others
;; need a yes each time.
(def grantable-default [:commit :push :deploy :ticket-update :ticket-note])

;; Actions an agent never takes, even with a grant: only the user does these.
(def forbidden
  [{:id :approve-mr :desc "approve a merge request or pull request, or withdraw approval"}
   {:id :force-push :desc "force-push, or rewrite history others may have pulled"}
   {:id :break-lock :desc "`taskdock lock release --force`, or delete lock or queue files"}
   {:id :bypass-checks :desc "skip hooks, CI, formatters or tests (`--no-verify`, skip flags) to get past a failure"}
   {:id :secrets :desc "print, copy, commit or send credentials"}])

(def taskdock-write-gates
  "Taskdock-mediated remote write gates exercisable by a worker via CLI commands that audit
  their writes in writes.log."
  #{:mr-close :mr-review-draft :mr-comment :ticket-create :ticket-note :ticket-update})

(defn- normalize
  "A config gate list: keywords keep a built-in gate, maps add one. nil = the defaults."
  [entries defaults]
  (if (nil? entries)
    defaults
    (let [by-id (into {} (map (juxt :id identity) (concat approval forbidden)))]
      (vec (keep (fn [e]
                   (cond (keyword? e) (or (by-id e) {:id e :desc "(no description)"})
                         (map? e) (update e :id keyword)))
                 entries)))))

(defn effective
  "{:approval [...] :grantable [ids] :forbidden [...]} from the :gates config."
  [gates-cfg]
  (let [blocked (normalize (:forbidden gates-cfg) forbidden)]
    ;; Workspace overrides cannot grant MR approval to agents.
    {:approval (normalize (:approval gates-cfg) approval)
     :grantable (into [] (remove #{:approve-mr}) (or (:grantable gates-cfg) grantable-default))
     :forbidden (cond-> blocked
                  (not-any? #(= :approve-mr (:id %)) blocked) (conj (first forbidden)))}))

(defn gate-name
  "A gate id as it is written in item fields and on the command line: :open-mr -> open-mr."
  [k]
  (name k))

(defn parse-gates
  "`commit, push` or `commit push` -> [:commit :push]."
  [s]
  (->> (str/split (str s) #"[,\s]+") (remove str/blank?)
       ;; Accept `:commit` too, since that is how the config writes it.
       (map #(keyword (str/replace (str/lower-case %) #"^:" "")))
       distinct vec))
