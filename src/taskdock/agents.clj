(ns taskdock.agents
  "What taskdock knows about each coding agent: the workspace AGENTS.md summary,
  `taskdock guide agents` and `taskdock agent docs AGENT` for global instructions.

  How an agent waits for a lock depends on its shell tool. An agent that can run a command in
  the background and is told when it exits runs `start --wait` that way: one call, no tokens
  while it waits. The others run `start --wait --timeout <max-block>` in the foreground and run
  it again while it exits 2; the timeout must stay below the agent's own limit for one command.
  Config `:agents` (README, Config reference) holds :background-wait and :max-block; `facts`
  below holds what the config does not: which files each agent reads and how it can name its
  session.

  `spawn` (`taskdock agent spawn`) starts several sessions of one agent, each in its own tmux
  window (or Windows Terminal tab), with a first prompt that points it at the workspace."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.util :as u]))

;; Checked against each vendor's docs on 2026-12-08. These facts change often: check them again
;; before relying on them, and override :background-wait / :max-block in config when they do.
;; - Claude Code (code.claude.com/docs): reads CLAUDE.md (with `@file` imports) and
;;   ~/.claude/CLAUDE.md; Bash `run_in_background` and is told when the task ends; foreground
;;   commands: 2 min default, 10 min max; every Bash call gets CLAUDE_CODE_SESSION_ID.
;; - Codex CLI (developers.openai.com/codex): reads AGENTS.md per folder and ~/.codex/AGENTS.md;
;;   no documented wake-up when a background command ends; long commands are polled in windows
;;   of up to 5 min (`background_terminal_max_timeout`); no session id for commands. Its
;;   workspace-write sandbox writes only inside the project: the state folder (sessions) needs
;;   `writable_roots` in ~/.codex/config.toml (`~` is expanded; checked by use on 2026-12-10), and
;;   it applies to sessions started after the change.
;; - Copilot CLI (docs.github.com/copilot): reads AGENTS.md, CLAUDE.md,
;;   .github/copilot-instructions.md and ~/.copilot/copilot-instructions.md (`@` imports only
;;   relative, never `~/`); background shells and their limits are not documented; no session id.
;; - opencode (opencode.ai/docs): reads AGENTS.md (else CLAUDE.md) and
;;   ~/.config/opencode/AGENTS.md; shell `background: true` calls "notify the session when they
;;   finish"; foreground default 2 min; no session id.
;; - Antigravity CLI (antigravity.google/docs, checked 2026-12-10): reads AGENTS.md or GEMINI.md
;;   from the start folder up to the repo root, and ~/.gemini/AGENTS.md (or GEMINI.md); `/tasks`
;;   shows background shell commands, but nothing says the session is told when one ends; no
;;   foreground limit documented; no session id for commands. Its terminal sandbox (on in `auto`
;;   mode) writes only to the workspace, temp folders and build caches, and hides any path that
;;   is not mounted: extra paths are `write_file(/abs/path)` rules under `permissions.allow` in
;;   ~/.gemini/antigravity-cli/settings.json. On 2026-12-10 it also hid bb, installed under ~.
(def facts
  {:claude {:title "Claude Code"
            :reads "`CLAUDE.md` (here: `@AGENTS.md`)"
            :global "~/.claude/CLAUDE.md"
            :by "`--by \"claude-$CLAUDE_CODE_SESSION_ID\"` on every command (the variable is set in each Bash call)"}
   :codex {:title "Codex CLI"
           :reads "`AGENTS.md`"
           :global "~/.codex/AGENTS.md"
           ;; :sandbox, for the agent: what to do when its sandbox blocks taskdock. :setup, for
           ;; the user (`agent docs`): how to allow it once.
           :sandbox (str "In the workspace-write sandbox, taskdock must be able to write its state "
                         "folder (`~/.local/state/taskdock`, or `TASKDOCK_STATE_DIR`) and this "
                         "workspace. If `session new` or another command says it cannot write there, "
                         "stop and tell the user; do not work around it.")
           :setup (str "Codex CLI's workspace-write sandbox only writes inside the project. Allow "
                       "taskdock's state folder (and any workspace outside the project) in "
                       "`~/.codex/config.toml`, then start new Codex sessions (running ones keep "
                       "their sandbox):\n\n"
                       "    [sandbox_workspace_write]\n"
                       "    writable_roots = [\"~/.local/state/taskdock\"]\n")}
   :copilot {:title "GitHub Copilot CLI"
             :reads "`AGENTS.md`, `.github/copilot-instructions.md`"
             :global "~/.copilot/copilot-instructions.md"}
   :opencode {:title "opencode"
              :reads "`AGENTS.md`"
              :global "~/.config/opencode/AGENTS.md"}
   :antigravity {:title "Antigravity CLI"
                 :reads "`AGENTS.md`"
                 :global "~/.gemini/AGENTS.md"
                 :sandbox (str "In the terminal sandbox (`auto` mode), taskdock must be able to "
                               "run bb and write its state folder (`~/.local/state/taskdock`, or "
                               "`TASKDOCK_STATE_DIR`) and this workspace. If a taskdock command "
                               "cannot run or write there, stop and tell the user; do not work "
                               "around it.")
                 ;; The docs ask for absolute paths in sandbox rules, so the example spells out
                 ;; a home folder; the user puts in their own.
                 :setup (str "Antigravity CLI's terminal sandbox (on in `auto` mode) only writes "
                             "inside the workspace and hides paths it does not mount. Allow "
                             "taskdock's state folder (and any workspace outside the project) "
                             "in `~/.gemini/antigravity-cli/settings.json`, with absolute paths, "
                             "plus read access to where bb and taskdock are installed if that "
                             "is under your home folder:\n\n"
                             "    {\"permissions\": {\"allow\": [\n"
                             "      \"write_file(/home/alice/.local/state/taskdock)\",\n"
                             "      \"read_file(/home/alice/.local/bin)\"]}}\n")}})

(defn- by-text
  "How agent k gets its --by."
  [k]
  (or (get-in facts [k :by])
      (str "`taskdock session new --agent " (name k) "` once; pass `--by <id>` on every command")))

(defn- wait-mode [{:keys [background-wait max-block]}]
  (if background-wait "background" (str "--timeout " (or max-block "4m"))))

(defn wait-text
  "How agent k (config entry a) waits for its item's locks."
  [k {:keys [background-wait] :as a}]
  (if background-wait
    (str "`taskdock start ITEM --wait` as a background command; you are told when it exits"
         (when (= k :opencode) " (shell `background: true`)")
         (when (= k :claude) " (Bash `run_in_background`)"))
    (str "foreground: `taskdock start ITEM --wait " (wait-mode a)
         "`; run it again while it exits 2 (you keep your place in the queue)")))

(defn agents-summary
  "One row per configured agent for the workspace AGENTS.md."
  [cfg]
  (str "| Agent | Name | Wait mode |\n|---|---|---|\n"
       (str/join "\n"
                 (for [[k a] (:agents cfg)]
                   (str "| " (get-in facts [k :title] (name k)) " | `" (name k)
                        "` | `" (wait-mode a) "` |")))))

(defn agents-table
  "The detailed table for `guide agents`, from config `:agents`, then a line for each
  configured agent whose sandbox can block taskdock."
  [cfg]
  (str "| Agent | Reads | Wait for locks | Your --by |\n|---|---|---|---|\n"
       (str/join "\n"
                 (for [[k a] (:agents cfg)]
                   (str "| " (get-in facts [k :title] (name k))
                        " | " (get-in facts [k :reads] "`AGENTS.md`")
                        " | " (wait-text k a)
                        " | " (by-text k) " |")))
       (str/join "" (for [[k _] (:agents cfg)
                          :let [t (get-in facts [k :sandbox])]
                          :when t]
                      (str "\n\n" (get-in facts [k :title]) ": " t)))))

(defn docs
  "The text of `taskdock agent docs AGENT`: lines for the agent's global instructions, so it
  finds the registered workspaces from any project. Printed only; taskdock never writes there.
  The lines are plain text, not an `@` import: Copilot CLI does not import `~/` paths, and a
  workspace path differs per machine."
  [agent ucfg ws]
  (let [k (keyword agent)
        cfg (if ws (:config ws) config/defaults)
        a (get-in cfg [:agents k])
        reg (config/registry ucfg)
        prefixes (into {} (map (fn [[n p]]
                                 [n (try (config/prefix (config/load-workspace p ucfg {:name n}))
                                         (catch Exception _ "?"))])
                               reg))
        where (get-in facts [k :global])]
    (str ;; Setup for the user comes first, so it is not taken for part of the lines to paste.
     (when-let [setup (get-in facts [k :setup])] (str "First, once: " setup "\nThen add"))
     (if (get-in facts [k :setup]) " these lines to " "Add these lines to ")
     (if where (str "`" where "`, which " (get-in facts [k :title]) " reads in every project")
         (str "the global instructions of " agent))
     ":\n\n"
     "## taskdock\n\n"
     "I use taskdock, a todo queue shared by parallel agent sessions. My workspaces:\n\n"
     (if (seq reg)
       (str/join "\n" (map (fn [[n p]] (str "- " n ": " p " (ids like " (prefixes n) "12)")) reg))
       (str "- " (if ws (str (:name ws) ": " (:root ws)) "(none registered yet: taskdock init DIR --name NAME)")))
     "\n\n"
     "When I ask you to pick up a todo item, or name an item id, read AGENTS.md in its workspace "
     "first and follow it. Also read RULES.md in that workspace if it exists. "
     "An id picks its workspace (`taskdock show OPS7`); otherwise pass "
     "`--workspace NAME`.\n"
     "For unattended `taskdock agent run` work, use the assigned identity and follow the "
     "worker prompt. The runner handles claims, locks and session cleanup.\n\n"
     "For interactive sessions:\n"
     "- Your --by: " (by-text k) ". Never use another session's id.\n"
     "- Wait for locks: " (if a (wait-text k a) "see the table in the workspace AGENTS.md") ".\n"
     "- When you have nothing in progress, and after an error: `taskdock session end --by <id>`. "
     "Waiting for an answer or an approval is not stopping.\n")))

;; ------------------------------------------------------------- spawn

(defn spawn-prompt
  "The first prompt of a spawned session. filter-args: the --skip/--skip-version/--where flags
  as given, passed on so the session's next and claim leave the same items out."
  [ws filter-args]
  (str "Read " (fs/path (:root ws) "AGENTS.md") ", then pick up the next todo item."
       (when (seq filter-args)
         (str " Pass these flags to taskdock next and taskdock claim: " (str/join " " filter-args) "."))))

(defn spawn-argv
  "The command line of one spawned session: the agent's :cmd as configured, then the prompt.
  Never adds a flag of its own beyond :prompt-flag: permission-skipping flags are the user's
  choice and belong in :cmd."
  [a prompt]
  (vec (concat (:cmd a) (if-let [f (:prompt-flag a)] [f prompt] [prompt]))))

(defn- launcher
  "How to start the windows: :tmux (Linux, macOS), :wt (Windows Terminal) or :print.
  TASKDOCK_SPAWN overrides it (tests use `print`)."
  []
  (or (some-> (System/getenv "TASKDOCK_SPAWN") not-empty keyword)
      (cond
        (and (not (u/windows?)) (fs/which "tmux")) :tmux
        (and (u/windows?) (fs/which "wt")) :wt
        :else :print)))

(def tmux-session "taskdock")

(defn- sh!
  "Run argv; exit 1 with its output when it fails."
  [argv]
  (let [r (apply p/sh argv)]
    (when-not (zero? (:exit r))
      (u/fail! u/exit-error (str (first argv) " failed: " (str/trim (str (:err r) (:out r))))))))

(defn spawn
  "Start n sessions of agent (a keyword) for workspace ws. ws-env: the env var that points a
  session at the workspace ({\"TASKDOCK_WORKSPACE\" name} or {\"TASKDOCK_ROOT\" root}).
  Returns the lines to print."
  [ws agent n filter-args ws-env]
  (let [a (or (get-in ws [:config :agents agent])
              (u/fail! u/exit-error (str "unknown agent " (name agent) "; known: "
                                         (str/join ", " (map name (keys (get-in ws [:config :agents])))))))
        _ (when (empty? (:cmd a)) (u/fail! u/exit-error (str ":agents " agent " has no :cmd")))
        argv (spawn-argv a (spawn-prompt ws filter-args))
        cwd (str (fs/cwd))
        names (mapv #(str (name agent) "-" (inc %)) (range n))
        how (launcher)]
    (case how
      :tmux
      (let [env-args (mapcat (fn [[k v]] ["-e" (str k "=" v)]) ws-env)]
        (doseq [w names]
          ;; The first window creates the detached session `taskdock`; later ones join it.
          (if (zero? (:exit (p/sh "tmux" "has-session" "-t" tmux-session)))
            (sh! (concat ["tmux" "new-window" "-d" "-t" (str tmux-session ":") "-n" w "-c" cwd] env-args argv))
            (sh! (concat ["tmux" "new-session" "-d" "-s" tmux-session "-n" w "-c" cwd] env-args argv))))
        (concat (map #(str "started " % " in tmux session " tmux-session) names)
                [(str "attach: tmux attach -t " tmux-session)]))

      :wt
      ;; Windows Terminal cannot set env per tab; the tab inherits this process's env, so the
      ;; workspace var is set here before wt starts.
      (do (doseq [w names]
            (apply p/shell {:extra-env ws-env} (concat ["wt" "-w" "0" "nt" "--title" w "-d" cwd] argv)))
          (map #(str "started " % " in a Windows Terminal tab") names))

      ;; No tmux and no wt: print the command for each session, to run by hand.
      (concat ["Start each session yourself (no tmux or Windows Terminal in use):"]
              (for [w names]
                (str "# " w "\n" (str/join " " (map (fn [[k v]] (str k "=" (u/shell-quote v))) ws-env))
                     " " (str/join " " (map u/shell-quote argv))))))))
