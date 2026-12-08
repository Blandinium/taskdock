(ns taskdock.agents
  "What taskdock knows about each coding agent: the per-agent table in the workspace AGENTS.md,
  and `taskdock agent docs AGENT`, the lines for that agent's global instructions.

  How an agent waits for a lock depends on its shell tool. An agent that can run a command in
  the background and is told when it exits runs `start --wait` that way: one call, no tokens
  while it waits. The others run `start --wait --timeout <max-block>` in the foreground and run
  it again while it exits 2; the timeout must stay below the agent's own limit for one command.
  Config `:agents` (spec 4.4) holds :background-wait and :max-block; `facts` below holds what the
  config does not: which files each agent reads and how it can name its session."
  (:require [clojure.string :as str]
            [taskdock.config :as config]))

;; Checked against each vendor's docs on 2026-12-08. These facts change often: check them again
;; before relying on them, and override :background-wait / :max-block in config when they do.
;; - Claude Code (code.claude.com/docs): reads CLAUDE.md (with `@file` imports) and
;;   ~/.claude/CLAUDE.md; Bash `run_in_background` and is told when the task ends; foreground
;;   commands: 2 min default, 10 min max; every Bash call gets CLAUDE_CODE_SESSION_ID.
;; - Codex CLI (developers.openai.com/codex): reads AGENTS.md per folder and ~/.codex/AGENTS.md;
;;   no documented wake-up when a background command ends; long commands are polled in windows
;;   of up to 5 min (`background_terminal_max_timeout`); no session id for commands.
;; - Copilot CLI (docs.github.com/copilot): reads AGENTS.md, CLAUDE.md,
;;   .github/copilot-instructions.md and ~/.copilot/copilot-instructions.md (`@` imports only
;;   relative, never `~/`); background shells and their limits are not documented; no session id.
;; - opencode (opencode.ai/docs): reads AGENTS.md (else CLAUDE.md) and
;;   ~/.config/opencode/AGENTS.md; shell `background: true` calls "notify the session when they
;;   finish"; foreground default 2 min; no session id.
(def facts
  {:claude {:title "Claude Code"
            :reads "`CLAUDE.md` (here: `@AGENTS.md`)"
            :global "~/.claude/CLAUDE.md"
            :by "`--by \"claude-$CLAUDE_CODE_SESSION_ID\"` on every command (the variable is set in each Bash call)"}
   :codex {:title "Codex CLI"
           :reads "`AGENTS.md`"
           :global "~/.codex/AGENTS.md"}
   :copilot {:title "GitHub Copilot CLI"
             :reads "`AGENTS.md`, `.github/copilot-instructions.md`"
             :global "~/.copilot/copilot-instructions.md"}
   :opencode {:title "opencode"
              :reads "`AGENTS.md`"
              :global "~/.config/opencode/AGENTS.md"}})

(defn- by-text
  "How agent k gets its --by."
  [k]
  (or (get-in facts [k :by])
      (str "`taskdock session new --agent " (name k) "` once; pass `--by <id>` on every command")))

(defn wait-text
  "How agent k (config entry a) waits for its item's locks."
  [k {:keys [background-wait max-block]}]
  (if background-wait
    (str "`taskdock start ITEM --wait` as a background command; you are told when it exits"
         (when (= k :opencode) " (shell `background: true`)")
         (when (= k :claude) " (Bash `run_in_background`)"))
    (str "foreground: `taskdock start ITEM --wait --timeout " (or max-block "4m")
         "`; run it again while it exits 2 (you keep your place in the queue)")))

(defn agents-table
  "The per-agent table of the workspace AGENTS.md, from config `:agents`."
  [cfg]
  (str "| Agent | Reads | Wait for locks | Your --by |\n|---|---|---|---|\n"
       (str/join "\n"
                 (for [[k a] (:agents cfg)]
                   (str "| " (get-in facts [k :title] (name k))
                        " | " (get-in facts [k :reads] "`AGENTS.md`")
                        " | " (wait-text k a)
                        " | " (by-text k) " |")))))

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
    (str "Add these lines to "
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
         "first and follow it. An id picks its workspace (`taskdock show OPS7`); otherwise pass "
         "`--workspace NAME`.\n"
         "- Your --by: " (by-text k) ". Never use another session's id.\n"
         "- Wait for locks: " (if a (wait-text k a) "see the table in the workspace AGENTS.md") ".\n"
         "- Before you stop, also after an error: `taskdock session end --by <id>`.\n")))
