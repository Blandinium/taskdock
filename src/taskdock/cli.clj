(ns taskdock.cli
  "Entry point: dispatch, global flags, help text, exit codes.

  `run` finds the command in the `commands` table, parses its flags, finds and loads the
  workspace, calls the command with a ctx map and prints what it returns. It returns the exit
  code instead of exiting, so tests can call it directly."
  (:require [babashka.cli :as bcli]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.admin :as admin]
            [taskdock.agents :as agents]
            [taskdock.batch :as batch]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.githost.import-reviews :as reviews]
            [taskdock.githost.read :as mr-read]
            [taskdock.githost.write :as mr-write]
            [taskdock.ids :as ids]
            [taskdock.move :as move]
            [taskdock.preflight :as preflight]
            [taskdock.quota :as quota]
            [taskdock.tickets.read :as ticket-read]
            [taskdock.tickets.write :as ticket-write]
            [taskdock.util :as u]
            [taskdock.version :as version]
            [taskdock.views :as views]
            [taskdock.workspaces :as wss]))

;; Flags every command takes. Specs use babashka.cli's format; :desc feeds the help text.
(def global-spec
  {:root {:coerce :string :desc "workspace folder"}
   :workspace {:alias :w :coerce :string :desc "workspace name from the registry (env TASKDOCK_WORKSPACE)"}
   :by {:coerce :string :desc "who you are: a session id (env TASKDOCK_BY)"}
   :json {:coerce :boolean :desc "print data as JSON"}
   :q {:coerce :boolean :desc "no network: cached data only"}
   :h {:alias :help :coerce :boolean :desc "help"}})

;; Short spec builders: a string flag, a boolean flag, a repeatable string flag.
;; The rule for list flags (AGENTS.md, Naming rules): a flag for ids or names is `many` and
;; its values are read with u/split-lists, so it takes comma lists and repeats; a flag for free
;; text is `many` and never split.
(defn- s [desc] {:coerce :string :desc desc})
(defn- b [desc] {:coerce :boolean :desc desc})
(defn- many [desc] {:coerce [:string] :desc desc})

;; Flag sets shared by several commands.
(def exclusion-spec
  {:skip (many "leave out these ids or ranges (T52,T53 or T73-T80); repeatable")
   :skip-version (many "leave out items whose release lines are all these, comma list; repeatable")
   :where (many "keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable")})

(def filter-spec
  (assoc exclusion-spec :items (many "keep only these ids or ranges (T1,T3-T5), comma list; repeatable")))

(def wait-spec
  {:wait (b "if a resource is held, block until you have it")
   :timeout (s "with --wait: give up after 90, 90s, 30m or 2h (exit 2)")})

(def batch-spec
  {:items (many "ordered ids or ranges, comma lists or repeated (T1,T3-T5); deferred items stop the batch before it starts")
   :where (many "select matching open items (NAME=VALUE) in dependency order, ready items by priority (high, normal, low) then numeric ID; repeatable; skip deferred items")
   :branch (s "required current Git branch in the checkout")
   :shared-mr (b "with --branch and --target, push once and open one MR after all items succeed (grant commit,push,open-mr on every item)")
   :mr-title (s "single-line title for --shared-mr (default uses the batch's commit subjects)")
   :mr-text (s "description for --shared-mr (default lists all commit subjects)")
   :mr-text-file (s "UTF-8 description file for --shared-mr instead of --mr-text. Run saves the text for resume")
   :review-only (b "review checkout HEAD with --grant none. Add --existing-mr to review the MR head and grant mr-comment to publish. Never resolve conflicts")
   :review-import-file (s "with --draft-review, include discovery skips and errors from mr import-reviews --json in reports (- for stdin). Must match selected items")
   :draft-review (b "with --review-only --existing-mr, save findings locally (--grant none) or let the runner stage new private inline comments (--grant mr-review-draft). Never submit a review")
   :live-tests (b "with --draft-review and --grant review-test, let the runner execute selected isolated checks on configured locked servers. Off by default")
   :existing-mr (b "review each linked open MR in a detached worktree. Imported groups require --review-only --draft-review. For single MRs grant commit,push for conflict resolution and mr-comment to publish findings")
   :branch-per-item (b "create and work on a dedicated Git branch per repo item")
   :branch-prefix (s "prefix for generated branch names (requires --branch-per-item)")
   :base (s "base Git ref for every --branch-per-item item (overrides item Base: and origin/HEAD)")
   :worktrees (b "run each --branch-per-item repo item in an isolated Git worktree (requires --branch-per-item)")
   :worktree-dir (s "base directory for private Git worktrees (requires --worktrees, --review-only or --existing-mr; default <state-dir>/worktrees)")
   :target (s "MR target branch for --shared-mr or --branch-per-item runs with open-mr (overrides derived remote base branch)")
   :mr-draft (b "open merge requests as draft (requires --branch-per-item and open-mr in --grant)")
   :reviewer (many "MR reviewer username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant)")
   :assignee (many "MR assignee username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant)")
   :ticket (many "override post-MR ticket note target per item: IDS=REF (e.g. T1=PROJ-123, T2-T3=#42); repeatable (requires --branch-per-item and open-mr,ticket-note in --grant)")
   :checkout (many "override checkout per item: IDS=REPO or IDS=none (e.g. T1-T3=backend-other, T4=none); repeatable")
   :no-repo (b "run all selected items without a Git repository, in private per-attempt scratch directories")
   :agent-strategy (s "AGENTS is one name or a comma-separated pool. Select by most-quota (pool default, unknown last), round-robin, ordered or least-busy. Ties follow pool order")
   :quota-reserve {:coerce :long :desc "only dispatch above this remaining percentage (0-100). A positive reserve excludes unknown quota"}
   :parallel {:coerce :long :desc "maximum active workers (1-20, default 1)"}
   :agent-limit (many "cap active workers for a pool member with NAME=N (positive integer, repeatable, saved on resume)")
   :instructions-file (s "UTF-8 file of shared instructions for every worker. Draft checks it and run saves the text for resume")
   :skills-dir (s "trusted external folder containing .agents/skills (overrides :agent :skills-dir, saved for resume)")
   :grant (many "required: GATES (run-wide default) or IDS=GATES (per-item override, e.g. T1=commit,deploy or T2=none); repeatable")
   :no-mr (b "never open a merge request (already the default)")
   :reasoning (s "Codex, Claude and Antigravity: reasoning effort (low, medium, high or xhigh; Claude and Antigravity also take max)")})

(def ticket-draft-spec {:item (s "item whose grants the draft checks")})

(def ticket-write-spec
  {:item (s "item for grants and audit")
   :approved (s "the user's approval in their words")})

(def draft-hash-spec
  {:draft-hash (s "hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs")})

(def ticket-text-spec {:text (s "full text") :text-file (s "file with the full text, or - for stdin")})

(def ^:private ticket-attachment-spec
  (assoc ticket-text-spec :attach (many "attach FILE (repeatable, Redmine, Jira and GitLab)")))

(defn- agent-spawn
  "`agent spawn -n N AGENT [filters]`: check the filters the way next and claim would, then
  start the sessions (taskdock.agents/spawn)."
  [ctx]
  (let [ws (cmd/ws! ctx)
        {:keys [opts]} ctx
        n (:n opts)
        _ (when-not (and (integer? n) (<= 1 n 20)) (u/fail! u/exit-error "-n must be 1 to 20"))
        _ (cmd/filters ws opts)
        fargs (vec (concat (mapcat #(vector "--skip" %) (:skip opts))
                           (mapcat #(vector "--skip-version" %) (:skip-version opts))
                           (mapcat #(vector "--where" %) (:where opts))))
        ;; A registered workspace is passed by name, so the session's commands also find the
        ;; other workspaces its ids may point to; else by folder.
        ws-env (if (contains? (config/registry (:user-config ctx)) (:name ws))
                 {"TASKDOCK_WORKSPACE" (:name ws)}
                 {"TASKDOCK_ROOT" (str (:root ws))})
        lines (agents/spawn ws (keyword (cmd/arg! ctx 0 "AGENT")) n fargs ws-env)]
    {:text (str/join "\n" lines) :data {:agent (cmd/arg! ctx 0 "AGENT") :n n :lines (vec lines)}}))

;; The seven ticket writes. Each verb makes two commands: `ticket draft VERB` shows the draft
;; and never writes; `ticket VERB` writes. Both take the same arguments, so they share :args,
;; :spec and the plan; only the write adds --approved and --draft-hash. See
;; taskdock.tickets.write for why a draft has its own command rather than a flag.
(def ^:private ticket-verbs
  [{:verb "create" :max-args 0 :args "--title T (--text T | --text-file F) [--attach FILE]... [--project P] [--type T] [--label L]... [--component C]... [--mention REF]... [--parent REF] [--link TYPE:REF]... [--priority P] [--assignee USER] [--field NAME=VALUE]... [--allow-duplicate]"
    :what "a new ticket" :draft ticket-write/draft-create :write ticket-write/create
    :write-desc "create a ticket"
    :spec (merge ticket-attachment-spec
                 {:title (s "ticket title") :project (s "project") :type (s "ticket type (Redmine tracker name, required unless configured)")
                  :label (many "labels, comma list; repeatable")
                  :component (many "components, comma list; repeatable (Jira)")
                  :mention (many "related ticket refs, named in the description, comma list; repeatable")
                  :parent (s "parent ticket (Jira, GitHub, Redmine)")
                  :link (many "links from the new ticket: blocks:REF, blocked-by:REF or relates:REF (Jira and Redmine; unavailable on GitHub and GitLab), comma list; repeatable; changes no item")
                  :priority (s "priority by name, e.g. High (Jira and Redmine)")
                  :assignee (s "assignee: a name, an email, an alias from :users, me or none (Jira)")
                  :field (many "custom field by name or ID, NAME=VALUE; repeatable (Redmine only)")
                  :allow-duplicate (b "create even when an open ticket in the project has the same title")})}
   {:verb "note" :max-args 1 :args "REF (--text T | --text-file F) [--attach FILE]..."
    :what "a ticket comment" :draft ticket-write/draft-note :write ticket-write/note
    :write-desc "post a ticket comment" :spec ticket-attachment-spec}
   {:verb "edit" :max-args 1 :args "REF [--title T] [--text T | --text-file F]"
    :what "a title or description change" :draft ticket-write/draft-edit :write ticket-write/edit
    :write-desc "replace a ticket's title or description"
    :spec (merge ticket-text-spec
                 {:title (s "new ticket title") :text (s "the new description, in full")
                  :text-file (s "file with the new description, or - for stdin")})}
   {:verb "status" :max-args 2 :args "REF STATUS [--field NAME=VALUE]... [--note T]"
    :what "a status change" :draft ticket-write/draft-status :write ticket-write/status
    :write-desc "change a ticket's status"
    :spec {:field (many "custom field by name or ID, NAME=VALUE; repeatable (Redmine only)")
           :note (s "comment to post after the change")}}
   {:verb "assign" :max-args 2 :args "REF USER [--note T]"
    :what "an assignee change" :draft ticket-write/draft-assign :write ticket-write/assign
    :write-desc "change a ticket's assignee" :spec {:note (s "comment to post after the change")}}
   {:verb "set" :max-args 3 :args "REF FIELD VALUE [--field NAME=VALUE]..."
    :what "a Jira or Redmine field change (including Redmine custom fields by name or ID)"
    :draft ticket-write/draft-set :write ticket-write/set-field
    :write-desc (str "change parent, priority or fix-versions on Jira or Redmine. Redmine takes one target version and also supports custom fields by name or ID. "
                     "On Jira, labels, fix-versions and component take +x,-y (start with + or put -- before a first -y)")
    :spec {:field (many "additional custom field by name or ID, NAME=VALUE; repeatable (Redmine only)")}}
   {:verb "link" :max-args 2 :args "REF TYPE:REF"
    :what "a new ticket link (Jira and Redmine; unavailable on GitHub and GitLab)" :draft ticket-write/draft-link :write ticket-write/link
    :write-desc "add a typed link between two tickets: blocks:REF, blocked-by:REF or relates:REF (Jira and Redmine; unavailable on GitHub and GitLab); changes no item" :spec {}}])

(def ^:private ticket-commands
  (concat
   (for [{:keys [verb args what draft spec max-args]} ticket-verbs]
     {:cmd ["ticket" "draft" verb] :max-args max-args :group "Ticket drafts"
      :usage (str "ticket draft " verb " " args " [--item ID]")
      :desc (str "show the draft of " what "; writes nothing") :run draft
      :spec (merge spec ticket-draft-spec)})
   (for [{:keys [verb args write write-desc spec max-args]} ticket-verbs]
     {:cmd ["ticket" verb] :max-args max-args :group "Ticket writes"
      :usage (str "ticket " verb " " args " [--item ID] [--draft-hash HASH] [--approved WORDS]")
      :desc (str write-desc "; checks the gates first") :run write
      :spec (merge spec ticket-write-spec draft-hash-spec)})))

(def ^:private mr-people-spec
  {:assignee (many "assignee usernames, comma list; repeatable")
   :reviewer (many "reviewer usernames, comma list; repeatable. GitLab Community Edition keeps only one reviewer")})

(def ^:private mr-people-args " [--assignee USER]... [--reviewer USER]...")

(defn- mr-sha-spec [action]
  (s (str "reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to " action)))

(def ^:private mr-comments-file
  (s "JSON array of {file, line and/or old-line, text} objects (also accepts old_line and body), or - for stdin"))

(def ^:private mr-verbs
  [{:verb "open" :max-args 0 :args (str "--repo R --source BRANCH [--target BRANCH] --title T [--text T | --text-file F] [--draft]" mr-people-args)
    :what "open a merge request"
    :spec (merge ticket-text-spec mr-people-spec
                 {:repo (s "project path, GitLab alias or GitHub owner/repo")
                  :source (s "pushed source branch")
                  :target (s "target branch; defaults to the repository's default")
                  :title (s "merge request title") :draft (b "open as a draft")})}
   {:verb "edit" :max-args 1 :args (str "REF [--title T] [--text T | --text-file F] [--draft | --ready]" mr-people-args)
    :what "edit a merge request"
    :spec (merge ticket-text-spec mr-people-spec
                 {:title (s "new merge request title")
                  :draft (b "mark as draft") :ready (b "mark as ready for review")})}
   {:verb "close" :max-args 1 :args "REF [--text T | --text-file F]"
    :what "close without merging or deleting the branch (mr-close), optionally commenting first (mr-comment)"
    :spec ticket-text-spec}
   {:verb "reopen" :max-args 1 :args "REF [--text T | --text-file F]"
    :what "reopen a closed merge request (mr-close), optionally commenting first (mr-comment)"
    :spec ticket-text-spec}
   {:verb "note" :max-args 1 :args "REF (--text T | --text-file F) [--thread | --file PATH (--line N [--old-line N] | --old-line N) [--sha SHA]]"
    :write-args "REF (--text T | --text-file F) [--thread | --file PATH (--line N [--old-line N] | --old-line N) --sha SHA]"
    :what "post a merge request comment"
    :spec (merge ticket-text-spec {:thread (b "start a resolvable general thread on GitLab; GitHub general comments cannot be resolved")
                                   :file (s "file path in the diff")
                                   :line (s "line number on the new side")
                                   :old-line (s "line number on the old side; use alone for a deletion")
                                   :sha (mr-sha-spec "post a line comment")})}
   {:verb "reply" :max-args 2 :args "REF THREAD (--text T | --text-file F)"
    :what "reply to a review thread or a general GitLab comment" :spec ticket-text-spec}
   {:verb "resolve" :max-args :many :args "REF THREAD... [--unresolve]"
    :what "resolve or reopen one or more merge request threads"
    :spec {:unresolve (b "reopen all selected threads")}}
   {:verb "stage-review" :max-args 1 :args "REF --comments-file F [--sha SHA]"
    :write-args "REF --comments-file F --sha SHA"
    :what "stage private inline comments for the authenticated account without submitting a review (mr-review-draft)"
    :spec {:comments-file mr-comments-file :sha (mr-sha-spec "stage private comments")}}
   {:verb "review" :max-args 1 :args "REF [--comment | --request-changes] [--text T | --text-file F] [--thread | --comments-file F [--sha SHA]]"
    :write-args "REF [--comment | --request-changes] [--text T | --text-file F] [--thread | --comments-file F --sha SHA]"
    :what "submit a merge request review; GitHub requires overall text, GitLab allows line comments or --request-changes alone"
    :spec (merge ticket-text-spec {:comment (b "submit a comment (default with --comments-file, otherwise choose --comment or --request-changes)")
                                   :request-changes (b "request changes (on GitLab the token owner must be a reviewer)")
                                   :thread (b "post overall text as a resolvable GitLab thread in a review without line comments; GitHub overall text cannot be resolved")
                                   :comments-file mr-comments-file
                                   :sha (mr-sha-spec "post a review with line comments")})}
   {:verb "merge" :max-args 1 :args "REF [--sha SHA] [--no-checks] [--squash] [--delete-source-branch]"
    :write-args "REF --sha SHA [--no-checks] [--squash] [--delete-source-branch]"
    :what "merge an open, approved, conflict-free merge request with passing checks (or --no-checks if none exist)"
    :spec {:sha (mr-sha-spec "merge")
           :no-checks (b "allow merging only when the host confirms no pipeline or checks for the head")
           :squash (b "squash the source commits")
           :delete-source-branch (b "delete the source branch after merging")}}
   {:verb "approve" :max-args :many :args "REF [SHA] [REF [SHA]]... [--sha SHA] [--resolve | --unapprove]"
    :what "approve merge requests as the configured user (--by USER). Accepts project !12. Omitted SHAs use the head just read"
    :spec {:unapprove (b "withdraw one approval without a SHA")
           :sha (s "single REF only. Here or after each REF, give 7 to 64 hex digits of the reviewed head")
           :resolve (b "resolve open review threads after approval")
           :keep-threads (b "deprecated, threads now stay open by default")}}])

(def ^:private mr-write-commands
  (concat
   (for [{:keys [verb args what spec max-args]} mr-verbs]
     {:cmd ["mr" "draft" verb] :max-args max-args :group "Merge request drafts" :read-only-fs true
      :usage (str "mr draft " verb " " args " [--item ID]")
      :desc (str "show a draft to " what)
      :run (partial mr-write/run-write (keyword verb) :draft)
      :spec (merge spec ticket-draft-spec)})
   (for [{:keys [verb args write-args what spec max-args]} mr-verbs]
     {:cmd ["mr" verb] :max-args max-args :group "Merge request writes"
      :usage (str "mr " verb " " (or write-args args) " [--item ID]"
                  (when-not (= "approve" verb) " [--draft-hash HASH]") " [--approved WORDS]")
      :desc (if (= "approve" verb) what (str what "; checks the gates first"))
      :run (partial mr-write/run-write (keyword verb) :write)
      ;; Only the user runs approve. Each approval sends its own full head SHA.
      :spec (merge spec ticket-write-spec (when-not (= "approve" verb) draft-hash-spec))})))

;; Every command, in help order. :cmd is the words that name it (one to three), :group its help
;; heading, :run the function that takes the ctx, :spec its own flags. :no-ws means it runs
;; without a workspace (init makes one). :id-arg means its first positional arg is an item id,
;; which may pick the workspace (an id with another registered workspace's prefix).
;; :max-args is the most positional args it takes (default 0; :many for no limit). The
;; dispatcher refuses more, so a typo such as `refresh drafts` stops before it writes.
(def commands
  (vec
   (concat
    [;; items: lifecycle
     {:cmd ["add"] :group "Items: lifecycle" :usage "add --title T [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]... [--resources R]... [--checkout R] [--branch B] [--base REF] [--waits-on IDS] [--not-before D] [--blocks IDS] [--needs T]... [--done T]... [--field NAME=VALUE]... [--prompt-file F] [--include BLOCK]..."
      :desc "new open item with a fresh id" :run cmd/add
      :spec (merge {:title (s "title, one line") :ticket (many "ticket refs for Related, comma list, checked on the server unless -q; repeatable")
                    :mr (many "merge request refs for Related, comma list, checked on the server unless -q; repeatable")
                    :produced-mr (many "MRs this item produced, also added to Related; comma list, repeatable; - for none")
                    :related-item (many "ids of items of this or a registered workspace, for Related, comma list; repeatable")
                    :related (many "any text for Related, one entry per flag, no double quote; repeatable")
                    :resources (many "resource names, comma list; repeatable")
                    :checkout (s "repo resource name for the execution checkout, or none")
                    :branch (s "Git branch name for --branch-per-item runs")
                    :base (s "base Git ref for --branch-per-item runs")
                    :waits-on (many "ids that must be done or dropped first, comma list or ranges; repeatable")
                    :not-before (s "earliest time for automatic claims, local YYYY-MM-DD or YYYY-MM-DD HH:MM")
                    :blocks (many "make these items wait on the new one, comma list or ranges; repeatable")
                    :needs (many "input to ask the user for first; repeatable") :done (many "a check that tells the item is finished; repeatable")
                    :field (many "extra field NAME=VALUE; repeatable")
                    :prompt-file (s "file with the prompt, or - for stdin")
                    :include (many "append blocks/<name>.md to the prompt, comma list; repeatable")})}
     {:cmd ["claim"] :max-args 1 :group "Items: lifecycle" :usage "claim [ID | --items IDS] [--start] [--wait] [--timeout D] [--skip IDS] [--skip-version V] [--where N=V] [--why T]"
      :desc "claim the first ready item by priority then ID. Naming an open ID without --start allows an early claim with a warning. Prints its path" :run cmd/claim :id-arg true
      :spec (merge filter-spec wait-spec
                   {:start (b "also lock its resources (start) in the same call")
                    :why (s "why, for the lock bodies")})}
     {:cmd ["start"] :max-args 1 :group "Items: lifecycle" :usage "start ID [--wait] [--timeout D]"
      :desc "check item dependencies, then lock every resource, all or nothing"
      :run cmd/start :id-arg true
      :spec (assoc wait-spec :wait (b "wait for unfinished dependencies, then for held resources"))}
     {:cmd ["ask"] :max-args 1 :group "Items: lifecycle" :usage "ask ID --note T" :desc "phase asking; notify the user"
      :run cmd/ask :id-arg true :spec {:note (s "what you ask")}}
     {:cmd ["await-approval"] :max-args 1 :group "Items: lifecycle" :usage "await-approval ID --note T"
      :desc "phase approval; notify the user" :run cmd/await-approval :id-arg true :spec {:note (s "what waits for a yes")}}
     {:cmd ["done"] :max-args :many :group "Items: lifecycle" :usage "done [ID]... [--items IDS]... [--produced-mr REF] (--result T | --result-file F)"
      :desc "move to done/YYYY-MM and release locks. For multiple items supply one shared produced MR" :run cmd/done :id-arg true
      :spec {:items (many "instead of positional ids, give ids or ranges in one workspace (T1,T3-T5), comma list, repeatable")
             :produced-mr (s "existing MR to record in Related and Produced MRs on each item")
             :result (s "what changed, links, what is left; one line")
             :result-file (s "file with the result on one line (to avoid shell quoting), or - for stdin")}}
     {:cmd ["block"] :max-args 1 :group "Items: lifecycle" :usage "block ID (--reason T | --reason-file F)"
      :desc "to blocked; release its locks" :run cmd/block :id-arg true
      :spec {:reason (s "what it waits on; one line")
             :reason-file (s "file with the reason on one line (to avoid shell quoting), or - for stdin")}}
     {:cmd ["unblock"] :max-args 1 :group "Items: lifecycle" :usage "unblock ID" :desc "blocked to open"
      :run cmd/unblock :id-arg true :spec {}}
     {:cmd ["release"] :max-args 1 :group "Items: lifecycle" :usage "release ID [--note T | --note-file F]"
      :desc "return the item to open and release its locks; grants end with the claim, so the next session must ask again"
      :run cmd/release :id-arg true
      :spec {:note (s "append a dated status for the next session")
             :note-file (s "file with the status (may span several lines), or - for stdin")}}
     {:cmd ["drop"] :max-args 1 :group "Items: lifecycle" :usage "drop ID (--result T | --result-file F)"
      :desc "given up: to dropped/YYYY-MM; release its locks" :run cmd/drop-item :id-arg true
      :spec {:result (s "why; one line")
             :result-file (s "file with the reason on one line (to avoid shell quoting), or - for stdin")}}
     {:cmd ["grant"] :max-args :many :group "Items: lifecycle" :usage "grant ID GATES|none... [--note T]"
      :desc "record gates the user granted ahead for this item (none: nothing granted)" :run cmd/grant :id-arg true :spec {:note (s "the user's words")}}
     {:cmd ["answer"] :max-args 1 :group "Items: lifecycle" :usage "answer ID (--text T | --text-file F)"
      :desc "append the user's dated answers to an open, blocked or in-progress item" :run cmd/answer :id-arg true
      :spec {:text (s "the answers") :text-file (s "file with the answers, or - for stdin")}}
     {:cmd ["move" "draft"] :max-args 1 :group "Items: lifecycle" :usage "move draft ID --to WORKSPACE"
      :desc "show the draft of a move to another workspace; writes nothing" :run move/draft :id-arg true
      :spec {:to (s "target workspace")}}
     {:cmd ["move"] :max-args 1 :group "Items: lifecycle" :usage "move ID --to WORKSPACE"
      :desc "move an open or blocked item to another workspace (gate move-item: show move draft first)"
      :run move/move :id-arg true :spec {:to (s "target workspace")}}
   ;; items: content
     {:cmd ["show"] :max-args 1 :group "Items: content" :usage "show ID"
      :desc "print the item's state and text. --json separates prompt, answers and status-notes. Use taskdock path ID for the raw file path" :run cmd/show :id-arg true :spec {}}
     {:cmd ["path"] :max-args 1 :group "Items: content" :usage "path ID"
      :desc "print the path to the raw item file" :run cmd/path :id-arg true :spec {}}
     {:cmd ["edit"] :max-args 1 :group "Items: content" :usage "edit ID [--title T] [--prompt-file F] [--needs T]... [--done T]..."
      :desc "replace an open item's title, prompt, questions or checks (give at least one)" :run cmd/edit :id-arg true
      :spec {:title (s "new title, one line") :prompt-file (s "file with the new prompt, or - for stdin")
             :needs (many "replace Needs from the user, one question per flag (empty string clears the list)")
             :done (many "replace Done when, one check per flag (empty string clears the list)")}}
     {:cmd ["resource"] :max-args 1 :group "Items: content" :usage "resource ID [--add R]... [--remove R]..."
      :desc "change resources for an open or claimed item after it leaves the queue and frees its locks"
      :run cmd/resource :id-arg true
      :spec {:add (many "resource names to add, comma list, repeatable")
             :remove (many "resource names to remove, comma list, repeatable (removal wins)")}}
     {:cmd ["depend"] :max-args 1 :group "Items: content" :usage "depend ID --on IDS | --off IDS"
      :desc "add ids to, or remove them from, Waits on" :run cmd/depend :id-arg true
      :spec {:on (many "ids to wait on, comma list or ranges; repeatable") :off (many "ids to stop waiting on, comma list or ranges; repeatable")}}
     {:cmd ["link"] :max-args 1 :group "Items: content" :usage "link ID [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]..."
      :desc "add tickets, MRs, items or text to the item's Related field, skipping entries already there; changes no ticket" :run cmd/link :id-arg true
      :spec {:ticket (many "ticket refs, comma list, checked on the server unless -q; repeatable")
             :mr (many "merge request refs, comma list, checked on the server unless -q; repeatable")
             :produced-mr (many "record MRs this item produced, also adding them to Related; comma list, repeatable; - initializes an empty list")
             :related-item (many "ids of items of this or a registered workspace, comma list; repeatable")
             :related (many "any text, one entry per flag, no double quote; repeatable")}}
     {:cmd ["set"] :max-args 3 :group "Items: content" :usage "set ID NAME VALUE"
      :desc "set not-before, checkout, branch, base or an extra field. For priority use high, normal (default) or low"
      :run cmd/set-field :id-arg true :spec {}}
     {:cmd ["unset"] :max-args 2 :group "Items: content" :usage "unset ID NAME"
      :desc "remove not-before, checkout, branch, base or an extra field"
      :run cmd/unset-field :id-arg true :spec {}}
   ;; views
     {:cmd ["status"] :group "Views" :usage "status [--section S] [--all-workspaces]"
      :desc "NEEDS YOU shows claimed items awaiting answers or approval and flags ready items with open questions. These stay in READY for interactive claim and next, but questions block unattended agent run"
      :run (fn [ctx] (cmd/status (assoc ctx :blocked-hook views/blocked-mrs)))
      :spec {:section (s "only one section: needs-you, in-progress, ready, waiting, blocked, locks")
             :all-workspaces (b "every registered workspace")}}
     {:cmd ["list"] :group "Views" :usage "list [--items IDS] [--state S,...] [--all] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]"
      :desc "one line per item" :run cmd/list-items
      :spec (merge filter-spec {:state (many "only these states, comma list; repeatable") :all (b "add done and dropped") :all-workspaces (b "every registered workspace")})}
     {:cmd ["next"] :group "Views" :usage "next [--items IDS] [-n N] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]"
      :desc "the next N ready items in claim order, without claiming" :run cmd/next-items
      :spec (merge filter-spec {:n {:coerce :long :desc "how many (default 1)"} :all-workspaces (b "every registered workspace")})}
     {:cmd ["refs"] :max-args 1 :group "Views" :usage "refs ID" :desc "the item's ticket and MR refs with their live state" :run views/refs :id-arg true :spec {}}
     {:cmd ["tickets"] :group "Views" :usage "tickets [--versions 8.1,9.0]... [--query Q] [--all-workspaces]" :desc "tickets by target version or project line, with the items that cover them"
      :run views/tickets :spec {:versions (many "whole version or project line names to show, comma list; repeatable")
                                :query (s "override :tickets :query: Jira: JQL; GitHub: search qualifiers; Redmine and GitLab: key=value&key=value (unencoded), JSON object or EDN map. Redmine tickets created since January 31, 2026: --query 'status_id=*&created_on=>=2026-01-31'")
                                :all-workspaces (b "every registered workspace that has a ticket system: one block per ticket config and query")}}
     {:cmd ["mrs"] :group "Views" :usage "mrs [--reviewing [--hide-approved]] [--all-workspaces]" :desc "your open merge requests grouped by who needs to act, with reasons, reviewers and items" :run views/mrs
      :spec {:reviewing (b "show first reviews, approvals, changes requested, reasons to re-check and requests waiting on the author")
             :hide-approved (b "omit merge requests you approved (only with --reviewing)")
             :all-workspaces (b "every registered workspace that has a git host: one block per git host")}}
     {:cmd ["mr" "import-reviews" "draft"] :group "Merge requests" :read-only-fs true
      :usage "mr import-reviews draft [--json]"
      :desc "preview live review candidates, groups, links, matching checkouts and skips without writing items or cache"
      :run #(reviews/import-reviews % true) :spec {}}
     {:cmd ["mr" "import-reviews"] :group "Merge requests"
      :usage "mr import-reviews [--notify-empty JOB-ID] [--json]"
      :desc "create or reuse open items for reviews needing your feedback. Use --json for selected IDs and skip reasons"
      :run #(reviews/import-reviews % false)
      :spec {:notify-empty (s "use :review-completed-cmd once for this job if discovery succeeds with no eligible work. Reuse the job ID on restart")}}
     {:cmd ["mr" "find"] :group "Merge requests"
      :usage "mr find [--search TEXT]... [--source BRANCH] [--repo R]... [--state opened|merged|closed|all]"
      :desc "find merge requests by text, exact source branch or both. Without either, give --repo to list up to 100 per repository with a warning if truncated. A 401 stops the host search and names the token source. Exit 1 if any repository fails"
      :run mr-read/find-mrs
      :spec {:repo (many "paths or aliases, comma list; repeatable (default: GitLab alias projects or GitHub ticket repository)")
             :search (many "text in the title or description. Repeat to list each merge request matching any term once")
             :source (s "exact source branch name")
             :state (s "opened, merged, closed or all (default: all)")}}
     {:cmd ["mr" "show"] :max-args :many :group "Merge requests" :usage "mr show [--brief] REF..."
      :desc "show one merge request in full or summarize several with --brief"
      :run mr-read/show
      :spec {:brief (b "one line per ref (use - for stdin) with state, target, checks, mergeability, your review and title, then a count of unmerged requests. Exit 1 if any lookup fails")}}
     {:cmd ["mr" "diff"] :max-args 1 :group "Merge requests"
      :usage "mr diff REF [--stat] [--file PATH]... [--since SHA | --since-review] [--json]"
      :desc "show the head SHA and unified diff; warnings flag incomplete results"
      :run mr-read/show-diff
      :spec {:stat (b "list paths and added and removed line counts only")
             :file (many "exact old or new path; repeatable")
             :since (s "compare an ancestor commit to the head")
             :since-review (b "compare from your last review or note; fails if its head is unknown")}}
     {:cmd ["mr" "threads"] :max-args 1 :group "Merge requests"
      :usage "mr threads REF [--unresolved] [--include-system]"
      :desc "show a merge request's review threads and notes" :run mr-read/threads
      :spec {:unresolved (b "show only unresolved review threads")
             :include-system (b "show GitLab system notes in text output (--json always includes them)")}}
     {:cmd ["mr" "checks"] :max-args 1 :group "Merge requests"
      :usage "mr checks REF [--failed] [--log JOB] [--tail N]"
      :desc "list checks on a merge request or show one check's log"
      :run mr-read/checks
      :spec {:failed (b "show only unsuccessful checks")
             :log (s "show the log for this check ID or exact name")
             :tail (s "with --log, show the last N lines (default: 100)")}}
     {:cmd ["mr" "wait"] :max-args 1 :group "Merge requests" :usage "mr wait REF [--timeout D] [--interval D]"
      :desc "wait until a merge request's checks are final: exit 0 passed, 1 failed or closed, 2 timeout; no checks yet counts as pending"
      :run mr-read/wait
      :spec {:timeout (s "give up after 90, 90s, 30m or 2h (exit 2); default: wait until the checks are final")
             :interval (s "ask the host again after this long: 30s by default, at least 10s")}}]
    mr-write-commands
    [{:cmd ["ticket" "find"] :max-args :many :group "Tickets"
      :usage "ticket find TEXT... [--project P | --all-projects] [--state open|all] [--limit N] [--json]"
      :desc "search ticket titles and descriptions before creating a ticket; show each ticket once with the terms that matched"
      :run ticket-read/find-tickets
      :spec {:project (s "project or repository (default: ticket create's project, otherwise all accessible projects)")
             :all-projects (b "search all accessible projects even when a default project is configured")
             :state (s "open or all (default: all, including closed tickets)")
             :limit {:coerce :long :desc "maximum tickets to display (default: 20), then a count of the rest found"}}}
     {:cmd ["ticket" "show"] :max-args 1 :group "Tickets" :usage "ticket show REF [--json] [--notes N]"
      :desc "show one ticket's description, details and notes from the server"
      :run ticket-read/show
      :spec {:notes {:coerce :long :desc "show only the latest N notes (0 hides notes; default: all)"}}}
     {:cmd ["ticket" "statuses"] :group "Tickets" :usage "ticket statuses [--workspace NAME] [--json]"
      :desc "list status IDs, names and closed flags on Redmine or Jira (Jira's done category counts as closed)"
      :run ticket-read/statuses}
     {:cmd ["ticket" "mrs"] :max-args 1 :group "Tickets"
      :usage "ticket mrs REF [--repo R]... [--state opened|all]"
      :desc "find merge requests that mention a ticket in the title, description or source branch"
      :run mr-read/ticket-mrs
      :spec {:repo (many "repository paths or GitLab project aliases, comma list; repeatable")
             :state (s "opened or all (default: opened)")}}]
    ;; ticket drafts, then ticket writes
    ticket-commands
    [;; resources and locks
     {:cmd ["lock" "take"] :max-args :many :group "Resources and locks" :usage "lock take NAMES... [--item ID] [--why T] [--wait] [--timeout D]"
      :desc "lock by hand, all or nothing" :run cmd/lock-take
      :spec (merge wait-spec {:item (s "the item the lock is for") :why (s "why")})}
     {:cmd ["lock" "release"] :max-args :many :group "Resources and locks" :usage "lock release NAMES... [--all] [--force]"
      :desc "release locks; --all = every lock this --by holds" :run cmd/lock-release
      :spec {:all (b "every lock this --by holds") :force (b "the user only: break a lock a dead session left")}}
     {:cmd ["lock" "list"] :group "Resources and locks" :usage "lock list [--all-workspaces]" :desc "each held lock" :run cmd/lock-list
      :spec {:all-workspaces (b "every registered workspace: one block per locks folder, so a shared folder shows once")}}
     {:cmd ["resources"] :group "Resources and locks" :usage "resources [--all-workspaces]" :desc "every known resource: free or held" :run cmd/resources
      :spec {:all-workspaces (b "every registered workspace: one block per locks folder, so a shared folder shows once")}}
   ;; sessions
     {:cmd ["session" "new"] :group "Sessions" :usage "session new --agent A" :desc "print a fresh session id"
      :run cmd/session-new :spec {:agent (s "claude, codex, copilot, opencode, antigravity or other")}}
     {:cmd ["session" "list"] :group "Sessions" :usage "session list [--all-workspaces]" :desc "live sessions"
      :run cmd/session-list :spec {:all-workspaces (b "every registered workspace")}}
     {:cmd ["session" "end"] :group "Sessions" :usage "session end" :desc "release this session's locks and queue entries; keep repo locks of items in progress"
      :run cmd/session-end :spec {}}
   ;; workspace and agents
     {:cmd ["init"] :max-args 1 :group "Workspace and agents" :usage "init DIR [--prefix P] [--name N] [--force]"
      :desc "create a workspace" :run admin/init :no-ws true
      :spec {:prefix (s "id prefix, 1-8 letters (default T)") :name (s "register it under this name") :force (b "add the missing parts to a non-empty folder")}}
     {:cmd ["config"] :group "Workspace and agents" :usage "config" :desc "the config in effect, and where each value came from"
      :run admin/show-config :spec {}}
     {:cmd ["doctor"] :group "Workspace and agents" :usage "doctor [--fix] [--all-workspaces]" :desc "consistency check"
      :run admin/doctor :spec {:fix (b "remove stale queue entries, add missing id markers") :all-workspaces (b "every registered workspace")}}
     {:cmd ["refresh" "draft"] :group "Workspace and agents" :usage "refresh draft"
      :desc "diff workspace agent instructions against templates and config; writes nothing"
      :run admin/refresh-draft :spec {}}
     {:cmd ["refresh"] :group "Workspace and agents" :usage "refresh"
      :desc "rewrite the workspace agent instructions that differ" :run admin/refresh :spec {}}
     {:cmd ["import"] :max-args 1 :group "Workspace and agents" :usage "import DIR"
      :desc "copy a taskdock root into this workspace; copy only blocks/*.md and list skipped block files"
      :run admin/import-root :spec {}}
     {:cmd ["guide"] :max-args 1 :group "Workspace and agents" :usage "guide TOPIC"
      :desc "print instructions for tickets, mrs or agents using workspace settings (defaults outside a workspace)"
      :run admin/guide :read-only-fs true :spec {}}
     {:cmd ["agent" "docs"] :max-args 1 :group "Workspace and agents" :usage "agent docs AGENT" :desc "lines for that agent's global instructions"
      :run (fn [ctx] {:text (agents/docs (cmd/arg! ctx 0 "AGENT") (:user-config ctx) (:ws ctx))}) :spec {}}
     {:cmd ["agent" "preflight"] :max-args 1 :group "Workspace and agents"
      :usage "agent preflight AGENT [--reasoning LEVEL] [--live] [--json]"
      :desc "check local CLI help for codex, claude, copilot, opencode or antigravity. Only --live starts a worker and may consume provider quota"
      :run (fn [ctx] (preflight/preflight (cmd/arg! ctx 0 "AGENT") (:opts ctx)))
      :no-ws true :no-user-config true
      :spec {:live (b "test model response, file read and shell in a temporary directory (may consume quota)")
             :reasoning (:reasoning batch-spec)}}
     {:cmd ["agent" "quota"] :max-args 1 :group "Workspace and agents"
      :usage "agent quota [AGENT] [--claude-status FILE] [--copilot-quota FILE] [-q] [--json]"
      :desc "show remaining quota and resets for codex, claude, antigravity, copilot or opencode (default all). Use -q for local snapshots only"
      :run quota/quota :no-ws true :no-user-config true
      :spec {:claude-status (s "Claude Code status line JSON file with rate_limits")
             :copilot-quota (s "GitHub Copilot SDK account.getQuota JSON file")}}
     {:cmd ["agent" "run" "draft"] :max-args 1 :group "Workspace and agents"
      :usage "agent run draft AGENTS [--agent-strategy POLICY] [--quota-reserve PCT] (--items IDS | --where N=V) [--review-only [--existing-mr [--draft-review [--live-tests] [--review-import-file F]]] [--worktree-dir DIR] | --existing-mr [--worktree-dir DIR] | --branch NAME [--shared-mr --target BRANCH [--mr-title T] [--mr-text T | --mr-text-file F]] | --branch-per-item [--branch-prefix P] [--base REF] [--worktrees [--worktree-dir DIR]] [--target BRANCH] [--mr-draft] [--reviewer USER]... [--assignee USER]... [--ticket SPEC]...] [--checkout SPEC]... [--no-repo] [--parallel N] [--agent-limit NAME=N]... [--instructions-file F] [--skills-dir DIR] --grant SPEC... [--no-mr] [--reasoning LEVEL] [-q] [--json]"
      :desc "preview a batch without claiming, locking, saving or launching workers. With --existing-mr, read the host and Git heads online. Show pool limits, exclusions and estimated assignments. Dispatch rechecks availability. Use -q to skip live quota reads or --json for structured output. Report questions in Needs from the user in selection order. Warn about explicit requests for user decisions in prompts without recorded answers" :run batch/draft :spec batch-spec :read-only-fs true}
     {:cmd ["agent" "run"] :max-args 1 :group "Workspace and agents"
      :usage "agent run AGENTS [--agent-strategy POLICY] [--quota-reserve PCT] (--items IDS | --where N=V) [--review-only [--existing-mr [--draft-review [--live-tests] [--review-import-file F]]] [--worktree-dir DIR] | --existing-mr [--worktree-dir DIR] | --branch NAME [--shared-mr --target BRANCH [--mr-title T] [--mr-text T | --mr-text-file F]] | --branch-per-item [--branch-prefix P] [--base REF] [--worktrees [--worktree-dir DIR]] [--target BRANCH] [--mr-draft] [--reviewer USER]... [--assignee USER]... [--ticket SPEC]...] [--checkout SPEC]... [--no-repo] [--parallel N] [--agent-limit NAME=N]... [--instructions-file F] [--skills-dir DIR] --grant SPEC... [--no-mr] [--reasoning LEVEL]"
      :desc "run fresh Codex, Claude Code, GitHub Copilot CLI, OpenCode or Antigravity CLI sessions with private scratch directories per item (up to --parallel N active workers) on a shared branch, existing MRs in detached worktrees, dedicated branches per item (optionally in isolated worktrees and/or opening MRs), or without a repository. Report all unanswered questions before claiming any item. Confirmed quota exhaustion skips agents sharing the limit. Active workers finish. Retry safe work on another eligible agent or pause worker dispatch if none qualify. Resume with --agent to switch agents. With --branch-per-item, warn about target drift and merge conflicts before publication. Save publication failures and safe recovery steps for agent report. For BLOCKED replies, show the reason and point to the worker transcript. If a worker needs a decision, save the safe summary and fail without prompting. If Antigravity returns no final answer, report any confirmed tool denial and point to the session" :run batch/start :spec batch-spec}
     {:cmd ["agent" "runs"] :group "Workspace and agents" :usage "agent runs [--json]"
      :desc "show local batches for this workspace. For shared MR batches, show verified workers, completed items and the publication phase. For running batches, show lock waits, each active item's phase, elapsed time and latest worker event. Flag 10 minutes of silence without stopping the worker. A running checkpoint shows unknown if the run lock cannot be checked" :run batch/runs :spec {} :read-only-fs true}
     {:cmd ["agent" "report"] :max-args 1 :group "Workspace and agents" :usage "agent report RUN [--full] [--json]"
      :desc "show saved agent, claim owners and workload by actual executor, including attempts, retries, outcomes, failure categories, active time and observed quota. Show worker success and completed item totals, plus each item's executor, worker, push, MR, ticket-note and completion outcomes from the checkpoint. With --shared-mr, count the verified push and MR once and show the shared MR reference. Include durations, MRs, worker-reported tests, failures, decision summaries and external grants. For publication failures, show the operation, cause, HTTP status when known, write outcome and safe next action. For existing MR reviews, lead with outcomes and advisory verdicts, new and outstanding concerns, verified drafts and suggested thread actions. Both --full and --json include private review evidence. Check local worktree paths, changed file counts including untracked files and applicable resume flags. Read-only and offline. Use --json for all details" :run batch/report :read-only-fs true
      :spec {:full (b "show detailed item and attempt tables, including executors, claim owners, sessions, verification and publication failures from earlier attempts, plus private MR findings, evidence and thread recommendations")}}
     {:cmd ["agent" "reconcile"] :max-args 1 :group "Workspace and agents"
      :usage "agent reconcile RUN [--json]"
      :desc "record manually done or dropped items and release their sessions and scratch directories. Leave unfinished items alone. Runs offline without workers or publication"
      :run batch/reconcile :spec {}}
     {:cmd ["agent" "resume" "draft"] :max-args 1 :group "Workspace and agents"
      :usage "agent resume draft RUN [--existing-mr] [-q] [--json]"
      :desc "preview recovery without writes or workers. Show verified progress, worker reruns, publication steps, blockers and consent flags. Check remote branches and uncertain MR opens read-only. With -q remote facts stay unknown. Resume checks again"
      :run batch/resume-draft :spec {:existing-mr (b "require a saved existing-MR run")} :read-only-fs true}
     {:cmd ["agent" "resume"] :max-args 1 :group "Workspace and agents"
      :usage "agent resume RUN [--existing-mr] [--report-only | [--agent AGENT] [--reasoning LEVEL] [--recover-worktree IDS]... [--retry-item IDS]... [--skip-item IDS]... [--accept-commit ID=SHA]...]"
      :desc "continue a stopped, waiting or failed batch from its saved progress. Resolve decisions before resuming. Workers that need a decision fail without prompting. Check all items before starting work and group required recovery flags in run order. With --branch-per-item, warn when targets differ from saved bases and check for merge conflicts before publication" :run batch/resume
      :spec {:existing-mr (b "require a saved existing-MR run and continue its pinned revisions")
             :report-only (b "rebuild private Markdown and JSON review reports offline from a finalized checkpoint, without workers or publication")
             :agent (s "use this agent for fresh workers on this resume only (defaults to the saved agent or pool)")
             :reasoning (:reasoning batch-spec)
             :recover-worktree (many "item ids or ranges whose uncommitted changes a replacement worker may inspect and finish; comma list; repeatable")
             :retry-item (many "item ids or ranges to retry after checking stale results, state drift, worker exit, external effects, MR creation or ticket notes. For retained edits also pass --recover-worktree. Comma list, repeatable")
             :accept-commit (many "accept a reviewed commit after a worker reports BLOCKED. Use ID=full-SHA, comma list, repeatable. Reuse the saved grants without rerunning the worker")
             :skip-item (many "item ids or ranges to drop from this run without changing workspace state; comma list; repeatable")}}
     {:cmd ["agent" "stop"] :max-args 1 :group "Workspace and agents" :usage "agent stop RUN"
      :desc "request a pause before the next item" :run batch/stop :spec {}}
     {:cmd ["agent" "spawn"] :max-args 1 :group "Workspace and agents" :usage "agent spawn -n N AGENT [--skip IDS] [--skip-version V] [--where N=V]"
      :desc "start N agent sessions (tmux windows or Windows Terminal tabs)" :run agent-spawn
      :spec (merge exclusion-spec {:n {:coerce :long :desc "how many"}})}])))

;; `taskdock --version`. Not in `commands`, because it is a flag, but it runs like one, so -h,
;; --json and stray arguments work as they do for every command. :no-user-config: it must answer
;; on a machine whose setup is broken, as that is when a bug report needs it.
(def version-command
  {:cmd ["--version"] :usage "--version" :desc "print the commit, its date and the babashka version"
   :run version/version :no-ws true :no-user-config true :spec {}})

;; Every exit code with its meaning. `taskdock -h` and the README command reference both print
;; this list.
(def exit-codes
  [[u/exit-ok "ok (also: a draft was shown)"]
   [u/exit-error "usage or other error"]
   [u/exit-unavailable "not available (held, nothing ready, timeout, no cache with -q)"]
   [u/exit-conflict "state conflict (another session took the item, another --by claimed it, or the change differs from the approved draft)"]
   [u/exit-manual "needs a manual fix"]])

(defn- wrap
  "Break s at spaces into lines of at most width characters."
  [s width]
  (str/join "\n" (reduce (fn [lines w]
                           (let [l (peek lines)]
                             (if (and l (<= (+ (count l) 1 (count w)) width))
                               (conj (pop lines) (str l " " w))
                               (conj lines w))))
                         [] (str/split s #" "))))

(def exit-codes-text
  (wrap (str "Exit codes: " (str/join "; " (map (fn [[c t]] (str c " " t)) exit-codes)) ".") 95))

(defn- flag-name
  "A flag as it is typed, with its alias (`--workspace, -w`): one dash for one-letter names."
  [k alias]
  (let [dash #(str (if (= 1 (count (name %))) "-" "--") (name %))]
    (str (dash k) (when alias (str ", " (dash alias))))))

(defn- flag-lines
  "Help lines for the flags in spec, sorted by name."
  [spec]
  (for [[k {:keys [alias desc]}] (sort-by key spec)]
    (format "  %-22s %s" (flag-name k alias) desc)))

(def ^:private command-aliases {"pr" "mr" "prs" "mrs"})
(def ^:private alias-help "Aliases: pr for mr, prs for mrs.")
(def ^:private suggestion-help "Usage errors may suggest a command or flag. Taskdock never runs a suggestion.")

(defn main-help
  "`taskdock -h`: every command by group, the global flags and the exit codes."
  []
  (str "taskdock: a todo queue for parallel coding agents\n\n"
       "Usage: taskdock <command> [flags]   (taskdock <command> -h for its flags)\n"
       "       taskdock --version             (" (:desc version-command) ")\n"
       alias-help "\n" suggestion-help "\n"
       (str/join "" (for [cs (partition-by :group commands)]
                      (str "\n" (:group (first cs)) ":\n"
                           (str/join "" (map #(format "  %-20s %s\n" (str/join " " (:cmd %)) (:desc %)) cs)))))
       "\nGlobal flags (before, inside or after the command):\n" (str/join "\n" (flag-lines global-spec)) "\n\n" exit-codes-text "\n"))

(defn command-help
  "`taskdock <command> -h`: usage line, description, its flags and the global flags."
  [c]
  (str "Usage: taskdock " (:usage c) "\n\n" (:desc c) "\n"
       (when (seq (:spec c)) (str "\nFlags:\n" (str/join "\n" (flag-lines (:spec c))) "\n"))
       "\nGlobal flags:\n" (str/join "\n" (flag-lines global-spec)) "\n"))

(defn- group-commands
  "The commands whose name starts with the words ws and is longer: those of a group."
  [ws]
  (filter #(and (> (count (:cmd %)) (count ws)) (= ws (subvec (:cmd %) 0 (count ws)))) commands))

(defn group-help
  "`taskdock <group> -h` (lock, session, agent, ticket, ticket draft): the group's commands, one
  line each."
  [ws]
  (let [cs (group-commands ws)
        g (str/join " " ws)]
    (str "Usage: taskdock " g " <command> [flags]   (taskdock " g " <command> -h for its flags)\n\n"
         (str/join "" (map #(format "  %-20s %s\n" (str/join " " (:cmd %)) (:desc %)) cs)))))

;; ------------------------------------------------------------- README command reference
;; The README's command reference is generated from the command table, so it says what `-h`
;; says and cannot drift from it. `bb docs` rewrites the part between these two markers;
;; a test in cli-test fails when README.md differs from what `bb docs` would write.

(def reference-begin
  "<!-- command reference: generated by `bb docs` from src/taskdock/cli.clj; do not edit by hand -->")
(def reference-end "<!-- end of command reference -->")

(defn- md-cell
  "Text for a Markdown table cell: a `|` would end the cell, and `<name>` would be read as an
  HTML tag and vanish."
  [s]
  (-> (str s) (str/replace "|" "\\|") (str/replace "<" "&lt;")))

(defn- sentence
  "A help description as a README sentence: capital first letter, full stop."
  [s]
  (str (str/upper-case (subs s 0 1)) (subs s 1) "."))

(defn- flag-table
  "A Markdown table of the flags in spec, sorted by name, as in `-h`."
  [spec]
  (str "| Flag | What it does |\n|---|---|\n"
       (str/join "" (for [[k {:keys [alias desc]}] (sort-by key spec)]
                      (str "| `" (flag-name k alias) "` | " (md-cell desc) " |\n")))))

(defn reference-markdown
  "The README command reference, in Markdown: global flags, exit codes, then each group of
  `taskdock -h` with each command's description, usage line and flags."
  []
  (str alias-help "\n\n" suggestion-help "\n\n"
       "`taskdock --version`: " (:desc version-command) ".\n\n"
       "Global flags work with every command, before, inside or after it:\n\n"
       (flag-table global-spec)
       "\n| Exit code | Meaning |\n|---|---|\n"
       (str/join "" (for [[c t] exit-codes] (str "| " c " | " (md-cell t) " |\n")))
       (str/join "" (for [cs (partition-by :group commands)]
                      (str "\n### " (:group (first cs)) "\n"
                           (str/join "" (for [c cs]
                                          (str "\n#### `" (str/join " " (:cmd c)) "`\n\n"
                                               (sentence (:desc c)) "\n\n"
                                               "```text\ntaskdock " (:usage c) "\n```\n"
                                               (when (seq (:spec c)) (str "\n" (flag-table (:spec c))))))))))))

(defn with-reference
  "readme with the part between the reference markers replaced by `reference-markdown`.
  Fails when a marker is missing or out of order, rather than guess where the part goes."
  [readme]
  (let [b (str/index-of readme reference-begin)
        e (some->> b (str/index-of readme reference-end))]
    (when-not (and b e)
      (u/fail! u/exit-error (str "README.md needs the lines " reference-begin " and " reference-end
                                 ", in that order")))
    (str (subs readme 0 (+ b (count reference-begin))) "\n\n"
         (reference-markdown) "\n"
         (subs readme e))))

(defn find-command
  "The command that args start with, or nil. Longer names are tried first, so
  `lock take` wins over a one-word command."
  [args]
  (or (some (fn [c] (when (= (:cmd c) (vec (take (count (:cmd c)) args))) c))
            (sort-by (comp - count :cmd) commands))
      nil))

(defn- print-result
  "Print a command's result and return its exit code. With --json, :data is printed (always to
  stdout, so a script can parse it whatever the exit code); otherwise :text."
  [{:keys [text data exit to-err]} json?]
  (let [out (if json? (json/generate-string data) text)]
    (when (and out (not (str/blank? (str out))))
      (if (and to-err (not json?))
        (binding [*out* *err*] (println out) (flush))
        (do (println out) (flush))))
    (or exit u/exit-ok)))

(defn- flag-token?
  "Whether an argv token is a flag. `-` alone (stdin) and negative numbers are positional."
  [t]
  (and (str/starts-with? t "-") (not= t "-") (not (re-matches #"-\d+" t))))

(defn- spec-entry
  "The spec entry a flag token names, by name or alias, or nil. `--by=x` names `by`."
  [spec tok]
  (let [n (first (str/split (str/replace tok #"^--?" "") #"=" 2))]
    (some (fn [[k v]] (when (or (= n (name k)) (and (:alias v) (= n (name (:alias v))))) (assoc v :key k))) spec)))

(defn- takes-value?
  "Whether a flag token eats the next token as its value: a known non-boolean flag without
  `=value`. Unknown flags are assumed to take none, and are reported as unknown later."
  [spec tok]
  (and (not (str/includes? tok "="))
       (when-let [v (spec-entry spec tok)] (not= :boolean (:coerce v)))))

(defn- no-value!
  "Usage error for a value flag that ends argv: guessing a value (or none) would hide the
  mistake, and `taskdock list --by` should not run as nobody."
  [tok]
  (u/fail! u/exit-error (str tok " needs a value. Run taskdock -h")))

(defn split-args
  "Split argv into flag tokens (with their values) and positional args, so flags and positional
  args may come in any order. babashka.cli alone stops reading flags at the first positional arg.
  `--` ends the flags. A value flag with nothing after it is a usage error."
  [spec args]
  (loop [[t & more :as ts] args flags [] pargs []]
    (cond
      (empty? ts) {:flags flags :pargs pargs}
      (= t "--") {:flags flags :pargs (into pargs more)}
      (flag-token? t)
      (cond
        (not (takes-value? spec t)) (recur more (conj flags t) pargs)
        (seq more) (recur (rest more) (conj flags (str t "=" (first more))) pargs)
        :else (no-value! t))
      :else (recur more flags (conj pargs t)))))

(defn- flag-tokens
  "The flags one token names for the repeated-flag check. In `-qwqq`, `-q` and
  `-w` are flags and the trailing `qq` is the workspace value. In `-qq1`, both `-q` are
  flags and `1` is positional data."
  [spec token]
  (if (and (str/starts-with? token "-") (not (str/starts-with? token "--")))
    (loop [[letter & more] (subs token 1) flags []]
      (let [flag (str "-" letter)]
        (cond
          ;; Babashka treats the rest as the value at the first valued letter.
          (and letter (takes-value? spec flag)) (conj flags flag)
          ;; Babashka reads a digit, and everything after it, as positional data, so the
          ;; flags before it still count. A token that starts with a digit is a number.
          (and letter (Character/isDigit ^char letter)) (if (seq flags) flags [token])
          (or (nil? letter) (= letter \-))
          (if (re-matches #"-[A-Za-z]{2,}" token) flags [token])
          :else (recur more (conj flags flag)))))
    [token]))

(defn- parse-opts
  "Parse flag tokens with babashka.cli. It reads the spec's `{:h {:alias :help}}` the other way
  round (`--help` comes back as :help, `-h` as :h), so :help is folded into :h here.
  A flag given twice exits 1 unless the spec makes it repeatable; that holds for boolean
  flags too (`-qq`, `--all --all`)."
  [flags spec]
  (reduce (fn [seen token]
            (let [{:keys [key coerce]} (spec-entry spec token)]
              (when (and (contains? seen key) (not (vector? coerce)))
                (u/fail! u/exit-error (str "repeated flag: --" (name key))))
              (if key (conj seen key) seen)))
          #{} (mapcat #(flag-tokens spec %) flags))
  (let [opts (:opts (bcli/parse-args flags {:spec spec}))]
    (if (contains? opts :help)
      (-> opts (assoc :h (or (:h opts) (:help opts))) (dissoc :help))
      opts)))

(defn- group?
  "Whether the words ws start a longer command name: `lock`, `ticket`, `ticket draft`."
  [ws]
  (boolean (seq (group-commands (vec ws)))))

;; The most words a command name has (`ticket draft note`).
(def ^:private max-command-words (apply max (map (comp count :cmd) commands)))

(defn split-command
  "Find the command in argv when global flags may come before it, between its words (`lock
  --by a take`) or after it. Reads tokens from the start: global flags (with their values) are
  set aside, other words are collected, up to max-command-words. It stops early
  at `--` or at a flag that is not global: only global flags may come before the command.
  `--version` where the command would start is version-command.

  Returns {:cmd c :args a} where a is what the command parses (the global flags set aside, then
  the words after the command name, then the rest of argv), or, when no command matches,
  {:words w :stop t :pre p}: the words read, the token reading stopped at (nil at the end) and
  the global flags set aside."
  [args]
  (loop [[t & more :as ts] args pre [] words []]
    (if (or (empty? ts) (= max-command-words (count words)) (= t "--")
            (and (flag-token? t) (not (spec-entry global-spec t))))
      (if-let [c (find-command words)]
        ;; Words past the command name are its first positional args, ahead of the rest of argv.
        {:cmd c :args (vec (concat pre (drop (count (:cmd c)) words) ts))}
        (if (and (= t "--version") (empty? words))
          {:cmd version-command :args (into pre more)}
          {:words words :stop t :pre pre}))
      (cond
        (not (flag-token? t)) (recur more pre (conj words (if (empty? words) (get command-aliases t t) t)))
        ;; A global value flag takes the next token whatever it is, so `--by list` makes `list`
        ;; the --by value, not the command: the same rule as after the command.
        (not (takes-value? global-spec t)) (recur more (conj pre t) words)
        (seq more) (recur (rest more) (conj pre (str t "=" (first more))) words)
        :else (no-value! t)))))

(defn- edit-distance
  "Levenshtein distance. Each row holds the distances to all prefixes of b."
  [a b]
  (peek
   (reduce (fn [prev x]
             (reduce-kv (fn [row i y]
                          (conj row (min (inc (peek row))
                                         (inc (prev (inc i)))
                                         (+ (prev i) (if (= x y) 0 1)))))
                        [(inc (first prev))] (vec b)))
           (vec (range (inc (count b)))) a)))

(defn- nearest [word names]
  ;; Allow a transposition on longer names. Skip distant lengths before computing
  ;; distances, since a stray argument can be arbitrarily long.
  (let [limit (if (< (count word) 4) 1 2)
        matches (for [n (distinct names)
                      :when (<= (abs (- (count n) (count word))) limit)
                      :let [d (edit-distance word n)]
                      :when (<= d limit)]
                  [d n])
        [[best choice] [runner-up]] (sort-by first matches)]
    (when (not= best runner-up) choice)))

(defn- suggestion [choice]
  (when choice (str ". Did you mean " choice "?")))

(defn- help-hint [cmd hint]
  (str (or hint ".") " Run taskdock " (when (seq cmd) (str (str/join " " cmd) " ")) "-h"))

(defn- flag-hint [spec flag]
  (let [names (map name (concat (keys spec) (keep :alias (vals spec))))
        match (or (when (and (= flag "tracker") (:type spec)) "type")
                  (nearest flag names))]
    (if match
      (suggestion (flag-name (keyword match) nil))
      (str ". Valid flags: " (str/join ", " (for [[k v] (sort-by key spec)]
                                              (flag-name k (:alias v)))) "."))))

(def ^:private synonyms
  {["ticket" "update"] ["status" "set" "edit"]
   ["mr" "comment"] ["note"]
   ["lock" "drop"] ["release"]})

(defn- command-hint [group word]
  ;; Keep the full prefix, especially draft, even when the synonym is shared.
  (let [names (map #(nth (:cmd %) (count group)) (group-commands group))
        choices (or (seq (filter (set names) (synonyms [(first group) word])))
                    (when-let [n (nearest word names)] [n]))]
    (when choices
      (suggestion (str/join " or " (map #(str/join " " (conj group %)) choices))))))

(defn- extra-hint [{:keys [cmd usage]} pargs extra]
  (case cmd
    ["tickets"] (command-hint ["ticket"] (first extra))
    ["mrs"] (suggestion "mr show --brief REF...")
    ;; A misspelled draft can occupy the ID or agent slot, pushing the real value into extra.
    (or (command-hint cmd (first pargs))
        (command-hint cmd (first extra))
        (suggestion usage))))

(defn- no-command!
  "Exit for argv that names no command. Only the words read for a command are shown, never
  flags: the longest group the words start with and the word after it, else the first word."
  [{:keys [words stop]}]
  (cond
    ;; Only global flags may come before the command (`taskdock --wait start` is refused): say
    ;; which flag, unless a word that is no command came first.
    (and stop (flag-token? stop) (not= stop "--") (or (empty? words) (group? words)))
    (let [flag (first (str/split stop #"=" 2))
          spec (cond-> global-spec (empty? words) (assoc :version version-command))]
      (u/fail! u/exit-error (str "unknown flag before the command: " flag
                                 (help-hint [] (flag-hint spec (str/replace flag #"^--?" ""))))))

    (empty? words)
    (u/fail! u/exit-error "no command given. Run taskdock -h")

    ;; A group alone (`taskdock session`, `taskdock ticket draft`): name its next words instead
    ;; of a bare "unknown".
    (group? words)
    (let [g (str/join " " words)]
      (u/fail! u/exit-error (str g " needs a command: "
                                 (str/join ", " (distinct (map #(nth (:cmd %) (count words))
                                                               (group-commands words))))
                                 ". Run taskdock " g " -h")))

    :else
    (let [g (some #(when (group? %) %) (map #(subvec words 0 %) (range (dec (count words)) -1 -1)))]
      (u/fail! u/exit-error (str "unknown command: " (str/join " " (take (inc (count g)) words))
                                 (help-hint g (command-hint g (nth words (count g)))))))))

(defn fs-error-message
  "A plain-language line for a java.nio.file error (an IOException whose message is `FILE` or
  `FILE: reason`), or nil for any other exception. When the file is in the user state folder it
  also says how to fix that: agents in a sandbox (Codex CLI's workspace-write mode, for one) often
  cannot write outside the project, and the state folder is outside it. babashka does not expose
  java.nio.file.FileSystemException, so the class is matched by name and the message parsed."
  [^Exception e]
  (let [cls (.getName (class e))]
    (when (and (instance? java.io.IOException e) (str/starts-with? cls "java.nio.file."))
      (let [[f reason] (str/split (str (ex-message e)) #": " 2)
            reason (or reason
                       (case cls
                         "java.nio.file.AccessDeniedException" "permission denied"
                         "java.nio.file.NoSuchFileException" "no such file or folder"
                         "java.nio.file.FileAlreadyExistsException" "already exists"
                         (str/replace cls #"^java\.nio\.file\." "")))
            state (str (config/state-dir))]
        (str "cannot use " f ": " (str/lower-case reason)
             (when (str/starts-with? f state)
               (str ". taskdock keeps its sessions in " state " and must be able to write there."
                    " In a sandbox, allow writes to that folder, or set TASKDOCK_STATE_DIR to a"
                    " writable folder (the same one for every session on this machine)")))))))

(defn run
  "Run one command; returns the exit code."
  [args]
  (try
    (let [args (vec args)
          found (split-command args)
          c (:cmd found)
          ;; -h before any command word (`taskdock -h`, `taskdock --json -h`) asks for the main
          ;; help; after one (`taskdock -h list`) the command parses it and prints its own help.
          main-help? (and (nil? c)
                          (or (empty? args)
                              (= "help" (first (:words found)))
                              (and (empty? (:words found))
                                   (:h (parse-opts (:pre found) global-spec)))))
          ;; `taskdock session -h`, `taskdock ticket draft -h`: a group alone with -h lists
          ;; the group's commands.
          group (when (and (nil? c) (seq (:words found)) (group? (:words found))
                           (:h (parse-opts (:pre found) global-spec)))
                  (:words found))]
      (cond
        main-help? (do (print (main-help)) (flush) u/exit-ok)

        group (do (print (group-help group)) (flush) u/exit-ok)

        (nil? c) (no-command! found)

        :else
        (let [spec (merge global-spec (:spec c))
              ;; The command words are gone; separate flags from positional args.
              {:keys [flags pargs]} (split-args spec (:args found))
              opts (parse-opts flags spec)
              ;; babashka.cli accepts any flag; taskdock refuses unknown ones, so a typo is not
              ;; silently ignored.
              unknown (remove (set (keys spec)) (keys opts))
              ;; Positional args past :max-args are refused too, for the same reason.
              max-args (get c :max-args 0)
              extra (when-not (= :many max-args) (drop max-args pargs))]
          (cond
            (:h opts) (do (print (command-help c)) (flush) u/exit-ok)
            (seq unknown) (u/fail! u/exit-error (str "unknown flag: " (str/join ", " (map #(str "--" (name %)) unknown))
                                                     (help-hint (:cmd c) (flag-hint spec (name (first unknown))))))
            (seq extra) (u/fail! u/exit-error (str "unexpected argument: " (str/join " " extra)
                                                   (help-hint (:cmd c) (extra-hint c pargs extra))))
            :else
            (let [ucfg (when-not (:no-user-config c) (config/user-config))
                  found (when-not (:no-ws c) (config/find-workspace opts ucfg))
                  ws (when found (config/load-workspace (:root found) ucfg found))
                  ;; An id from another registered workspace selects that workspace for this
                  ;; one command. `26` and ids with this workspace's prefix stay here.
                  ws (or (when (:id-arg c)
                           (let [p (some-> (first pargs) ids/id-prefix)]
                             (when (and p (not= p (some-> ws config/prefix)))
                               (when-let [f (wss/for-id ucfg (first pargs))]
                                 (config/load-workspace (:root f) ucfg f)))))
                         ws)
                  _ (doseq [w (:warnings ws)] (u/warn! (str "warning: " w)))
                  ;; config and doctor must work on a broken workspace: they report the problem
                  ;; instead of stopping on it.
                  _ (when (and ws (not (#{["config"] ["doctor"]} (:cmd c))))
                      (if (:read-only-fs c)
                        (config/check-filesystem-read-only! ws)
                        (config/check-filesystem! ws)))
                  ctx {:opts opts :args (vec pargs) :ws ws
                       :by (or (:by opts) (not-empty (System/getenv "TASKDOCK_BY")))
                       :user-config ucfg}]
              (print-result ((:run c) ctx) (:json opts)))))))
    ;; Expected failures (u/fail!) carry their exit code. Anything else is a bug or an I/O error:
    ;; print it in one line, exit 1. A file error (a read-only sandbox, a full disk) says which
    ;; file and why in plain words, not as a Java exception.
    (catch clojure.lang.ExceptionInfo e
      (if-let [code (u/exit-code e)]
        (do (u/warn! (str "taskdock: " (ex-message e))) code)
        (do (u/warn! (str "taskdock: " (ex-message e))) u/exit-error)))
    (catch Exception e
      (u/warn! (str "taskdock: " (or (fs-error-message e)
                                     (str (.getName (class e)) ": " (ex-message e)))))
      u/exit-error)))

(defn -main
  "Run and exit the process with the command's exit code."
  [& args]
  ;; System/exit, not ex-info with :babashka/exit: bb prints an ex-info message even when it is
  ;; empty, which would add a blank stderr line after every error, and exit 0 by ex-info waits
  ;; for live non-daemon threads instead of ending the process.
  (let [code (run args)]
    (flush)
    (System/exit code)))
