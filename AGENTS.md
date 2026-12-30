# Working on taskdock

taskdock coordinates interactive coding sessions and unattended batches through a shared
Markdown queue. It is written in babashka. This file is for agents
that change the tool itself. (The `AGENTS.md` that `taskdock init` writes into a workspace comes
from `templates/AGENTS.md`.) `README.md` describes what users see: commands, config, adapters.

## Run

```sh
bb test                      # all tests; localhost only
bb test taskdock.ids-test    # one namespace
bb lint                      # clj-kondo as a pod, downloaded on first use
bb fmt                       # reformat with cljfmt, downloaded on first use
bb docs                      # rewrite the README command reference from the command table
bin/taskdock -h              # or: bb taskdock -h
bb it redmine                # live test in a container (docker or podman); also: bb it gitlab
bb smoke jira                # read-only checks against your own server; see it/README.md
```

Run `bb fmt` before you commit; `bb lint` does not check indentation.

After changing a command, its flags or its help text in `cli.clj`, run `bb docs`: a test in
`taskdock.cli-test` fails while the README differs.

In a sandbox that blocks localhost sockets (Codex's workspace-write sandbox does), the
fake-server tests in `taskdock.adapters-test`, `taskdock.views-test`,
`taskdock.ticket-write-test` and `taskdock.redmine-write-test` fail at server startup.
Ask to run `bb test` outside the sandbox; meanwhile run the other namespaces one by one.

Waiting for a lock needs the platform's file watcher: `inotifywait` (inotify-tools) on Linux,
`fswatch` on macOS, PowerShell on Windows. taskdock never polls files or locks. The one
exception is `mr wait`: a git host sends no event a watcher could see, so it asks the host
again at a fixed interval with a floor (`githost.read`), and stops on HTTP 429.

## Namespaces

| Namespace | Holds |
|---|---|
| `cli` | dispatch, flag splitting, help, exit codes; the command table |
| `commands` | item, list and status, lock, resource and session commands |
| `admin` | init, config, doctor, refresh, import, the workspace AGENTS.md |
| `agents` | per-agent facts, the AGENTS.md agent table, `agent docs` |
| `move` | `move` between registered workspaces |
| `config` | user config, registry, finding the workspace, config checks, resources |
| `ids` | ids, ranges, order (pure) |
| `item` | the item format, byte-exact round trip (pure) |
| `deps` | waits, readiness, claim and batch order, cycles, filters (pure) |
| `store.files` | the item store: states, atomic moves, new ids, rewrites |
| `lock` | locks, all or nothing, waiting (with the fair queue) |
| `repos` | repo resources: the snapshot of untracked files when a repo lock is taken, the reminder about changes when it is freed |
| `batch` | CLI entrypoints for `agent run draft`, `agent run`, `agent runs`, `agent report`, `agent stop`, `agent resume` |
| `batch.policy` | checkpoint schema, `:done-at` policy, gate classification, worker liveness, pure status and recovery derivation (pure) |
| `batch.git` | Git, checkout, worktree, branch, remote-URL normalization, push, and repo state probing |
| `batch.store` | checkpoint persistence, scratch dirs, run history, `agent runs`, `agent report`, `agent stop` |
| `batch.plan` | item selection, grants, checkouts, effective locks, branch-per-item naming, MR config validation, `agent run draft` |
| `batch.exec` | worker prompts, worker launch and post-worker verification, Git push, crash-safe MR publication, item completion |
| `batch.reconcile` | resume flags, `writes.log` audit probing, skip/external/manual-closure/MR/`:completing` crash reconciliation |
| `batch.scheduler` | lock-decoupled `--parallel N` DAG scheduler, FIFO waiting, failure isolation, terminal run finalization |
| `worker` | the noninteractive Codex, Claude Code, GitHub Copilot, OpenCode and Antigravity CLIs that `batch` starts; returns the final answer |
| `queue` | the fair queue of lock waiters (`<locks>/.queue/`), stale entries |
| `session` | session files in the user state folder, keep-place queue times |
| `workspaces` | the registry, ids that pick their workspace, cross-workspace lookups |
| `watch` | blocking wait on the native file watcher |
| `fsx` | create-exclusive, atomic rename and rewrite, Windows retries |
| `gates` | approval gate lists |
| `report` | output of list, next, status, lock list and resources |
| `tickets.core`, `githost.core` | ref patterns, query parsing, `adapter` from config |
| `tickets.read` | `ticket find` searches before `ticket create`; `ticket show` and `ticket statuses` display tickets and tracker statuses |
| `tickets.write` | ticket write commands: drafts, gates, the write, audit log, verify |
| `tickets.{jira,redmine,github,gitlab}` | ticket adapters: reads and writes |
| `tickets.adf` | Jira's rich text (ADF): Markdown to ADF and back (pure) |
| `githost.read` | `mr find`, `mr show`, `mr diff`, `mr threads`, `mr checks`, `mr wait`, `ticket mrs` |
| `githost.write` | merge-request write commands: drafts, gates, the write, audit log, verify |
| `githost.review` | who needs to act on a merge request, for `mrs`: activity since the last note or review (pure) |
| `githost.diff` | unified diffs: the output of `mr diff`, and line coordinates for line comments |
| `githost.{gitlab,github}` | merge-request adapters: reads and writes |
| `writes` | shared by ticket and MR writes: text input, item grants, gate checks, the hash that ties a write to its draft, audit |
| `http` | JSON requests, tokens, 429 retries, the parallel pool; job logs (redirects handled without forwarding auth, `clean-log`); secrets scrubbed from errors |
| `lookups` | live ticket and MR state for items, ticket-to-MR search cache, canonical refs, `-q` |
| `views` | `refs`, `tickets`, `mrs`, MR states in `status` |
| `version` | the version in use, from the git commit of the running checkout: `--version` and the first line of `doctor` |
| `util` | errors with exit codes, time, durations, host name |

## Naming rules

- Item commands are bare verbs (`claim`, `done`, `set`). Resource, session, agent and ticket
  commands are a noun group (`lock take`, `session end`, `ticket note`). A ticket write's draft is
  its own command, `ticket draft VERB`, so permission rules can tell it from the write. The same
  holds for `mr draft VERB`, `agent run draft`, `move draft` and `refresh draft`. No command takes `--apply`.
- Read-only commands never change state. Commands that change an item print its new path.
- `--wait [--timeout]` waits for locks and, on `start`, for unfinished item dependencies first.
  Exit 0 means you have the locks. Exit 2 means the wait timed out. Set dependencies with `depend`.
- List flags follow one rule. A flag for ids or names (values with no commas in them: item ids,
  ticket and MR refs, resources, versions, states, labels, block names) can be repeated and
  takes comma lists: `--waits-on T1,T2 --waits-on T5`. A flag for free text (`--needs`,
  `--done`, `--related`, `--field`, `--where`) can be repeated and is never split at commas.
  In `cli.clj` both are `many`; read an id or name flag with `u/split-lists`. A positional list
  (`lock take NAMES...`, `grant ID GATES`) takes comma lists too. A flag that takes one value
  (`--title`, `--item`, `--section`) stays a plain string and exits 1 when repeated.

## Comments

Keep the code readable for someone new to it. Every namespace has a docstring that says what it
holds and how it fits in; every public function has a docstring. Inside functions, comment the
why: races, platform quirks, the order of steps, anything a reader would otherwise have to work
out. New code follows the same style.

## Constraints

- Babashka only: no JVM build, Python, Node, or shell scripts with logic. Use what bb ships
  (`babashka.fs`, `babashka.process`, `babashka.cli`, `babashka.http-client`, `cheshire`,
  `org.httpkit.server` in tests). No pods at run time; `bb lint` may use the clj-kondo pod.
- Linux, macOS and Windows: build paths with `babashka.fs`, never with string `/`; expand `~`
  yourself; check process liveness with `ProcessHandle/of`. The only outside tools are the
  native file watchers named above and optional integrations. Keep the queue usable without
  Git. Repository batches require Git, and unattended runs require the selected agent CLI.
  Interactive spawn can use tmux or Windows Terminal.
- One filesystem: a workspace and its locks folder (and every workspace sharing it) must be on
  one volume; refuse with exit 4 otherwise.
- Secrets: tokens and auth emails come from files, commands or env vars, never argv. Never print
  or log them, or request bodies.
- Output for agents: short, one line per thing, stable columns. Errors go to stderr with the
  documented exit codes.

## Invariants: never break these

- Every state change is one atomic rename (`fsx/move!`); every rewrite is a temp file plus an
  atomic rename (`fsx/atomic-write!`). Never write an item in place.
- Locks, claims and id markers are made with create-exclusive. Never check-then-act.
- Taking locks is all or nothing, in sorted order. A session never holds some locks while it
  waits for others.
- In a batch, acquire the item's effective locks before claiming it. Keep explicit resources
  locked even when a checkout is replaced or isolated. Waiting for locks costs no worker slot.
- The runner owns item state, push and MR creation. Keep runner-only grants out of the
  worker's `Granted:` line. Resume from checkpoint facts and verify uncertain remote outcomes
  before repeating writes. Apply the live workspace gates and `:done-at` policy.
- Ids are never reused (`ids/` markers are never deleted).
- The item format round-trips byte for byte; unknown fields are kept.
- No remote write without its gates. No command takes `--apply`: a preview is always its own
  `draft` command that never writes (`ticket draft`, `mr draft`, `move draft`, `refresh draft`).
- No user data in the repo: examples use `example.com`, `alice`, `PROJ-123`, `staging-1`.

Add features only when the user asks.
