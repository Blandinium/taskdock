# taskdock

A todo queue for parallel coding agents.

1. [What it is](#what-it-is)
2. [The flow](#the-flow)
3. [Install](#install)
4. [Quick start](#quick-start)
5. [Linking tickets](#linking-tickets)
6. [Concepts](#concepts)
7. [Command reference](#command-reference)
8. [Config reference](#config-reference)
9. [Adapters](#adapters)
10. [Using it with each agent](#using-it-with-each-agent)
11. [Safety](#safety)
12. [Limits](#limits)
13. [Why babashka](#why-babashka)

## What it is

taskdock is a todo queue that many coding agent sessions share: Claude Code, Codex CLI, GitHub
Copilot CLI, opencode and others. Each session claims one item, asks you its questions up front,
waits for the shared resources it needs, then works alone until it is done or needs your yes.
The items are plain Markdown files in a folder, and the locks are plain files too.

It is built for one person who works with many agents at once:

- **Keep sessions short.** Split work into many small items, one session per item. A short
  session has a short context: it costs fewer tokens and stays on track.
- **Split off work instead of chasing every rabbit hole.** When you or an agent see something
  else worth doing, write it down as a new item and carry on.
- **Keep your own context out of the ticket.** An item holds what the agent needs and the
  ticket should not: local paths, the name of a test box, how you run things on your machine.
  Items mention tickets, but the ticket system never owns them.
- **Run many agents at once without them getting in each other's way.** A lock on a shared
  resource (a test server, a git clone, a device, an account) lets one session use it at a time.
  The others wait in one blocking command, at no token cost.
- **Answer first, then walk away.** Start several agents, answer all their questions, and do
  something else. When you come back, each item is done or waiting on one approval.

## The flow

Each agent session takes one item through these steps:

1. **Claim** an item, so no other session takes it.
2. **Ask** you every question it needs, in one message, and record which approval gates you
   grant ahead.
3. **Start**: wait until the item's dependencies are finished and every resource it needs can
   be locked, all at once. Many sessions can wait; waiting costs nothing.
4. **Work** alone, with the locks held.
5. **Done**: close the item and release its locks. Or stop at an approval gate (commit, push,
   post a ticket note, deploy) with `await-approval`, and go on with `start` after your yes.

```
claim -> ask -> start (wait for locks) -> work -> done
                  ^                        |
                  +---- await-approval <---+   (after your yes)

block -> unblock      stuck on a person: blocked, locks freed; unblock makes it open again
release               give a claimed item back: open again, locks freed
drop                  give the item up: dropped, locks freed
```

## Install

You need [babashka](https://babashka.org) (`bb`) 1.3.190 or newer, and the file watcher of your
platform. taskdock waits for locks with the watcher and never polls:

| Platform | Watcher | Install |
|---|---|---|
| Linux | `inotifywait` | the `inotify-tools` package (`apt`, `dnf` or `zypper install inotify-tools`) |
| macOS | `fswatch` | `brew install fswatch` |
| Windows | PowerShell | nothing: Windows has it |

Then either clone the repo and put its `bin/` folder on your `PATH`:

```sh
git clone https://github.com/Blandinium/taskdock.git
export PATH="$PWD/taskdock/bin:$PATH"    # add this to your shell profile
taskdock -h
```

or install it with [bbin](https://github.com/babashka/bbin):

```sh
bbin install io.github.Blandinium/taskdock
```

On Windows, put `bin\` on your `PATH`: `bin\taskdock.cmd` runs taskdock with `bb`, so `taskdock`
works in `cmd` and PowerShell. Keep each workspace and its locks folder on a local NTFS drive,
not on a network share. Starting the PowerShell watcher takes a second or two, so a wait reacts a
little slower than on Linux or macOS.

## Quick start

Create a workspace. `--name` registers it, so every command finds it from any folder:

```sh
$ taskdock init ~/todo --prefix T --name demo
workspace ~/todo
wrote: config.edn, AGENTS.md, CLAUDE.md, .github/copilot-instructions.md, blocks/example.md, .gitignore
registered as demo in ~/.config/taskdock/config.edn
```

Open `~/todo/config.edn`. Every key is optional and commented. Check `:user` (your name, and the
`--by` you use yourself), and add a resource that sessions must take turns on:

```clojure
:user {:name "alice" :by "alice"}
:resources {:static ["staging-1"]}
```

The workspace `AGENTS.md` names you. If you changed `:user`, rewrite it:

```sh
$ taskdock refresh --apply
wrote: AGENTS.md
$ taskdock resources
staging-1  free
```

Add two items that both need `staging-1`. The prompt is the text the agent works from:

```sh
$ echo "Run the migration tests against staging-1 and report failures." |
    taskdock add --title "Run migration tests" --resources staging-1 --prompt-file -
~/todo/open/T1.md
$ echo "Check the upgrade path on staging-1." |
    taskdock add --title "Check upgrade path" --resources staging-1 --prompt-file -
~/todo/open/T2.md
```

Now start two agent sessions and tell each: "pick up the next todo item". The agents learn the
commands from the workspace `AGENTS.md` (see [Using it with each agent](#using-it-with-each-agent)).
Here is what they run. Each session first gets an id, then the first one claims and starts T1:

```sh
$ taskdock session new --agent claude
claude-20261210-1552-e5db
$ taskdock session new --agent codex
codex-20261210-1552-0616

$ taskdock claim --by claude-20261210-1552-e5db
~/todo/in-progress/T1.md
$ taskdock start T1 --wait --by claude-20261210-1552-e5db
~/todo/in-progress/T1.md
locked: staging-1
```

The second session claims T2 and waits for `staging-1`. With `--timeout` it gives up after a
while and exits 2; run it again and it keeps its place in the queue:

```sh
$ taskdock claim --by codex-20261210-1552-0616
~/todo/in-progress/T2.md
$ taskdock start T2 --wait --timeout 3s --by codex-20261210-1552-0616
waiting for staging-1:
holder: claude-20261210-1552-e5db
item: T1
workspace: demo
since: 2026-12-10 15:52
why: Run migration tests
host: laptop
still waiting for staging-1, held by claude-20261210-1552-e5db for T1 (0m)
```

`taskdock status` is the overview to read when you come back:

```sh
$ taskdock status
NEEDS YOU (0)
IN PROGRESS (2)
  T1  working        0m  claude-20261210-1552-e5db  Run migration tests
  T2  waiting-locks  0m  codex-20261210-1552-0616   Check upgrade path
      waits for staging-1, held by claude-20261210-1552-e5db for T1 (0m)
READY (0)
WAITING ON ITEMS (0)
BLOCKED (0)
LOCKS (1)
  staging-1  T1  0m  claude-20261210-1552-e5db  (Run migration tests)
```

When the first session closes T1, its lock is freed and the waiting `start` gets it at once:

```sh
$ taskdock done T1 --result "All migration tests pass" --by claude-20261210-1552-e5db
~/todo/done/2026-12/T1.md
released: staging-1
```

```sh
$ taskdock start T2 --wait --by codex-20261210-1552-0616
waiting for staging-1:
...
waited 8s for staging-1
~/todo/in-progress/T2.md
locked: staging-1
```

```sh
$ taskdock status
NEEDS YOU (0)
IN PROGRESS (1)
  T2  working  0m  codex-20261210-1552-0616  Check upgrade path
READY (0)
WAITING ON ITEMS (0)
BLOCKED (0)
LOCKS (1)
  staging-1  T2  0m  codex-20261210-1552-0616  (Check upgrade path)
```

## Linking tickets

_To be written._

## Concepts

_To be written._

## Command reference

`taskdock -h` lists every command; `taskdock <command> -h` prints its usage line and flags.
Flags and positional arguments may come in any order, and `--` ends the flags. The text below
is generated from the same source as `-h` (run `bb docs` in a checkout after changing a
command), so the two always agree.

<!-- command reference: generated by `bb docs` from src/taskdock/cli.clj; do not edit by hand -->

Global flags work with every command, before, inside or after it:

| Flag | What it does |
|---|---|
| `--by` | who you are: a session id (env TASKDOCK_BY) |
| `-h, --help` | help |
| `--json` | print data as JSON |
| `-q` | no network: cached data only |
| `--root` | workspace folder |
| `--workspace, -w` | workspace name from the registry (env TASKDOCK_WORKSPACE) |

| Exit code | Meaning |
|---|---|
| 0 | ok (also: a draft was shown) |
| 1 | usage or other error |
| 2 | not available (held, nothing ready, timeout, no cache with -q) |
| 3 | state conflict (another session took the item, or another --by claimed it) |
| 4 | needs a manual fix |

### Items: lifecycle

#### `add`

New open item with a fresh id.

```text
taskdock add --title T [--related R] [--resources R] [--waits-on IDS] [--blocks IDS] [--needs T] [--done T] [--field NAME=VALUE]... [--prompt-file F] [--include BLOCK]...
```

| Flag | What it does |
|---|---|
| `--blocks` | make these items wait on the new one |
| `--done` | a check that tells the item is finished |
| `--field` | extra field NAME=VALUE; repeatable |
| `--include` | append blocks/&lt;name>.md to the prompt; repeatable |
| `--needs` | input to ask the user for first |
| `--prompt-file` | file with the prompt, or - for stdin |
| `--related` | tickets, MRs, items: context only |
| `--resources` | comma list of resource names |
| `--title` | title, one line |
| `--waits-on` | ids that must be done or dropped first |

#### `claim`

Claim the first ready item or name an open ID; prints its path.

```text
taskdock claim [ID] [--start] [--wait] [--timeout D] [--skip IDS] [--skip-version V] [--where N=V] [--why T]
```

| Flag | What it does |
|---|---|
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these; repeatable |
| `--start` | also lock its resources (start) in the same call |
| `--timeout` | with --wait: give up after 90, 90s, 30m or 2h (exit 2) |
| `--wait` | if a resource is held, block until you have it |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |
| `--why` | why, for the lock bodies |

#### `start`

Check item dependencies, then lock every resource, all or nothing.

```text
taskdock start ID [--wait] [--timeout D]
```

| Flag | What it does |
|---|---|
| `--timeout` | with --wait: give up after 90, 90s, 30m or 2h (exit 2) |
| `--wait` | wait for unfinished dependencies, then for held resources |

#### `ask`

Phase asking; notify the user.

```text
taskdock ask ID --note T
```

| Flag | What it does |
|---|---|
| `--note` | what you ask |

#### `await-approval`

Phase approval; notify the user.

```text
taskdock await-approval ID --note T
```

| Flag | What it does |
|---|---|
| `--note` | what waits for a yes |

#### `done`

Finished: to done/YYYY-MM; release its locks.

```text
taskdock done ID --result T
```

| Flag | What it does |
|---|---|
| `--result` | what changed, links, what is left |

#### `block`

To blocked; release its locks.

```text
taskdock block ID --reason T
```

| Flag | What it does |
|---|---|
| `--reason` | what it waits on |

#### `unblock`

Blocked to open.

```text
taskdock unblock ID
```

#### `release`

Give a claimed item back: to open; release its locks.

```text
taskdock release ID
```

#### `drop`

Given up: to dropped/YYYY-MM; release its locks.

```text
taskdock drop ID --result T
```

| Flag | What it does |
|---|---|
| `--result` | why |

#### `grant`

Record gates the user granted ahead for this item (none: nothing granted).

```text
taskdock grant ID GATES|none [--note T]
```

| Flag | What it does |
|---|---|
| `--note` | the user's words |

#### `move`

Move an open or blocked item to another workspace.

```text
taskdock move ID --to WORKSPACE [--apply]
```

| Flag | What it does |
|---|---|
| `--apply` | do it (else show a draft) |
| `--to` | target workspace |

### Items: content

#### `show`

Print the item.

```text
taskdock show ID
```

#### `path`

The item's current file path.

```text
taskdock path ID
```

#### `edit`

Replace an open item's title and prompt.

```text
taskdock edit ID --title T --prompt-file F
```

| Flag | What it does |
|---|---|
| `--prompt-file` | file with the new prompt, or - for stdin |
| `--title` | new title, one line |

#### `depend`

Add ids to, or remove them from, Waits on.

```text
taskdock depend ID --on IDS | --off IDS
```

| Flag | What it does |
|---|---|
| `--off` | ids to stop waiting on |
| `--on` | ids to wait on |

#### `link`

Add ticket and MR refs to Related.

```text
taskdock link ID [--ticket REF]... [--mr REF]...
```

| Flag | What it does |
|---|---|
| `--mr` | merge request ref; repeatable |
| `--ticket` | ticket ref; repeatable |

#### `set`

Set an extra field.

```text
taskdock set ID NAME VALUE
```

#### `unset`

Remove an extra field.

```text
taskdock unset ID NAME
```

### Views

#### `status`

The overview to read when you come back.

```text
taskdock status [--section S] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace |
| `--section` | only one section: needs-you, in-progress, ready, waiting, blocked, locks |

#### `list`

One line per item.

```text
taskdock list [--state S,...] [--all] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all` | add done and dropped |
| `--all-workspaces` | every registered workspace |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these; repeatable |
| `--state` | only these states |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |

#### `next`

The next N ready items, without claiming.

```text
taskdock next [-n N] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace |
| `-n` | how many (default 1) |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these; repeatable |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |

#### `refs`

The item's ticket and MR refs with their live state.

```text
taskdock refs ID
```

#### `tickets`

Tickets by version, with the items that cover them.

```text
taskdock tickets [--versions 8.1,9.0] [--query Q]
```

| Flag | What it does |
|---|---|
| `--query` | a native query, instead of :tickets :query |
| `--versions` | versions to show, comma list of whole version names as the ticket system has them |

#### `mrs`

Your open merge requests, with the items that mention them.

```text
taskdock mrs
```

### Ticket writes

#### `ticket create`

Draft or create a ticket.

```text
taskdock ticket create --title T (--text T | --text-file F) [--project P] [--type T] [--label L]... [--related REF]... [--item ID] [--apply] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--apply` | do it (else show a draft) |
| `--approved` | the user's approval in their words |
| `--item` | item for grants and audit |
| `--label` | label; repeatable |
| `--project` | project |
| `--related` | related ticket ref; repeatable |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | ticket title |
| `--type` | ticket type |

#### `ticket note`

Draft or post a ticket comment.

```text
taskdock ticket note REF (--text T | --text-file F) [--item ID] [--apply] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--apply` | do it (else show a draft) |
| `--approved` | the user's approval in their words |
| `--item` | item for grants and audit |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `ticket status`

Draft or change a ticket's status.

```text
taskdock ticket status REF STATUS [--note T] [--item ID] [--apply] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--apply` | do it (else show a draft) |
| `--approved` | the user's approval in their words |
| `--item` | item for grants and audit |
| `--note` | comment to post after the change |

#### `ticket assign`

Draft or change a ticket's assignee.

```text
taskdock ticket assign REF USER [--note T] [--item ID] [--apply] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--apply` | do it (else show a draft) |
| `--approved` | the user's approval in their words |
| `--item` | item for grants and audit |
| `--note` | comment to post after the change |

### Resources and locks

#### `lock take`

Lock by hand, all or nothing.

```text
taskdock lock take NAMES... [--item ID] [--why T] [--wait] [--timeout D]
```

| Flag | What it does |
|---|---|
| `--item` | the item the lock is for |
| `--timeout` | with --wait: give up after 90, 90s, 30m or 2h (exit 2) |
| `--wait` | if a resource is held, block until you have it |
| `--why` | why |

#### `lock release`

Release locks; --all = every lock this --by holds.

```text
taskdock lock release NAMES... [--all] [--force]
```

| Flag | What it does |
|---|---|
| `--all` | every lock this --by holds |
| `--force` | the user only: break a lock a dead session left |

#### `lock list`

Each held lock.

```text
taskdock lock list
```

#### `resources`

Every known resource: free or held.

```text
taskdock resources
```

### Sessions

#### `session new`

Print a fresh session id.

```text
taskdock session new --agent A
```

| Flag | What it does |
|---|---|
| `--agent` | claude, codex, copilot, opencode, antigravity or other |

#### `session list`

Live sessions.

```text
taskdock session list [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace |

#### `session end`

Release this session's locks and queue entries.

```text
taskdock session end
```

### Workspace and agents

#### `init`

Create a workspace.

```text
taskdock init DIR [--prefix P] [--name N] [--force]
```

| Flag | What it does |
|---|---|
| `--force` | add the missing parts to a non-empty folder |
| `--name` | register it under this name |
| `--prefix` | id prefix, 1-8 letters (default T) |

#### `config`

The config in effect, and where each value came from.

```text
taskdock config
```

#### `doctor`

Consistency check.

```text
taskdock doctor [--fix] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace |
| `--fix` | remove stale queue entries, add missing id markers |

#### `refresh`

Diff or rewrite workspace agent instructions.

```text
taskdock refresh [--apply]
```

| Flag | What it does |
|---|---|
| `--apply` | rewrite the files that differ |

#### `import`

Copy a taskdock root into this workspace.

```text
taskdock import DIR
```

#### `agent docs`

Lines for that agent's global instructions.

```text
taskdock agent docs AGENT
```

#### `agent spawn`

Start N agent sessions (tmux windows or Windows Terminal tabs).

```text
taskdock agent spawn -n N AGENT [--skip IDS] [--skip-version V] [--where N=V]
```

| Flag | What it does |
|---|---|
| `-n` | how many |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these; repeatable |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |

<!-- end of command reference -->

## Config reference

There are two config files, both [EDN](https://github.com/edn-format/edn). Every key is
optional. `taskdock config` prints the config in effect and where each value came from, and
`taskdock doctor` checks it. An unknown key in the workspace config is reported, so a typo
is not silently ignored.

### User config

`~/.config/taskdock/config.edn` (`$XDG_CONFIG_HOME/taskdock` if set; `%APPDATA%\taskdock` on
Windows). `taskdock init --name` writes it for you.

| Key | Default | What it does |
|---|---|---|
| `:workspaces` | `{}` | registered workspaces: `{"demo" "~/todo"}`. A relative path is relative to your home folder. Registered workspaces must have different id prefixes. |
| `:default-workspace` | none | the workspace to use when nothing else picks one. `init --name` sets it for the first workspace you register. |

Which workspace a command runs in: the first of `--root DIR`, `--workspace NAME`, env
`TASKDOCK_ROOT`, env `TASKDOCK_WORKSPACE`, a `.taskdock.edn` in this folder or a parent, then
`:default-workspace`. An item id with another registered workspace's prefix picks that
workspace for that one command.

A `.taskdock.edn` in a code checkout points its agents at a workspace. It holds one of:

```clojure
{:workspace "demo"}
{:root "../todo"}    ; relative to the file
```

Environment variables:

| Variable | What it does |
|---|---|
| `TASKDOCK_BY` | your `--by`, when the flag is not given |
| `TASKDOCK_ROOT`, `TASKDOCK_WORKSPACE` | pick the workspace, as `--root` and `--workspace` |
| `TASKDOCK_CONFIG_DIR` | the user config folder |
| `TASKDOCK_STATE_DIR` | where sessions are kept; default `~/.local/state/taskdock` (`$XDG_STATE_HOME/taskdock` if set; `%LOCALAPPDATA%\taskdock` on Windows). Use one folder for every session on a machine. |

### Workspace config

`config.edn` in the workspace folder. `taskdock init` writes it with every key and a comment
for each. Run `taskdock refresh --apply` after a change: the workspace `AGENTS.md` is built
from the config.

| Key | Default | What it does |
|---|---|---|
| `:id-prefix` | `"T"` | the letters before every id (`T1`, `T2`): 1-8 letters. `init --prefix` sets it; do not change it later. |
| `:locks-dir` | `"locks"` | the locks folder, relative to the workspace or absolute. Point several workspaces at one folder to share their locks. It must be on the same local file system as the workspace. |
| `:user` | `{}` | you: `{:name "alice" :by "alice"}`. `:name` is used in `AGENTS.md`; `:by` is the `--by` you use yourself. `init` fills both in. |
| `:resources` | `{:static [] :git-repos-under []}` | what can be locked; see below. |
| `:versions` | `{:token-regex "\\b\\d+\\.\\d+\\b" :from-resource []}` | how `--skip-version` finds an item's release lines; see below. |
| `:fields` | `[]` | extra item fields; see below. |
| `:tickets` | `{:adapter :none}` | the ticket system items mention; see below. |
| `:git-host` | `{:adapter :none}` | the git host for merge-request states; see below. |
| `:cache` | `{:max-age "2m"}` | how long `refs`, `tickets`, `mrs` and `status` reuse a server's answer. With `-q` they use it at any age. |
| `:gates` | `{}` | changes to the approval gates; see below. |
| `:done-at` | `:mr-open` | when code work counts as done, as `AGENTS.md` tells the agents: `:mr-open`, `:mr-merged` or `:manual` (the item's "Done when" line decides). |
| `:fairness` | `:fifo` | `:fifo`: lock waiters are served first come, first served. `:none`: whoever finds the lock free first takes it. |
| `:notify-cmd` | `nil` | a command `ask` and `await-approval` run, with the message as the last argument: `["notify-send" "taskdock"]`. |
| `:agents` | see below | per-agent settings for `AGENTS.md` and `agent spawn`. |

**`:resources`.** Resource names are case-insensitive. Workspaces that share a locks folder
also share the `:resources` map in `<locks-dir>/resources.edn`, which is merged with this one.

| Key | Default | What it does |
|---|---|---|
| `:static` | `[]` | names: `["staging-1" "staging-2"]` |
| `:git-repos-under` | `[]` | folders: `["~/code"]`. Each git checkout directly inside one is a resource, named after its folder. |
| `:pattern` | none | a regex: any name it matches is a resource too, for names made up on the spot |

**`:versions`.** A release line is a version such as `9.1`; `--skip-version 9.1` leaves out
items that are only for that line.

| Key | Default | What it does |
|---|---|---|
| `:token-regex` | `"\\b\\d+\\.\\d+\\b"` | finds versions inside the last `(...)` of an item's title: `Fix login (9.1)` |
| `:from-resource` | `[]` | when the title names none: `[regex replacement]` pairs that turn a resource name into a version, `[["^stage(\\d)(\\d)$" "$1.$2"]]` |

**`:fields`.** Extra fields an item may carry, set with `add --field NAME=VALUE` or `set`, and
used by `--where`. Fields not listed here are allowed too. Each entry is a map:

| Key | What it does |
|---|---|
| `:name` | the field name; must not clash with a built-in field |
| `:required` | `true`: `add` refuses an item without it, and `unset` refuses to remove it |
| `:values` | the allowed values: `add` and `set` refuse others, and `doctor` reports items that have one |
| `:default` | the value `add` uses when none is given |

```clojure
:fields [{:name "Product" :required true :values ["web" "mobile"]}
         {:name "Area" :default "infra"}]
```

**`:tickets`.** The ticket system items mention: `refs`, `tickets`, `link` and the `ticket`
commands use it. The adapter-specific keys and an example for each system are in
[Adapters](#adapters).

| Key | What it does |
|---|---|
| `:adapter` | `:none` (default), `:jira`, `:redmine`, `:github` or `:gitlab` |
| `:base-url` | the server, `https://example.atlassian.net`. GitHub: only for GitHub Enterprise. |
| `:token-file` | a file whose first line is the API token, `"~/tokens/jira.token"` |
| `:token-env` | or: an environment variable that holds the token |
| `:query` | the tickets `taskdock tickets` shows: JQL (Jira), a search string (GitHub), or a map of query parameters (Redmine, GitLab) |
| `:ref-regex` | the pattern for ticket refs in item text; default: the adapter's own (`PROJ-123`, `#12`) |
| `:email`, `:email-cmd` | Jira Cloud: the account email, or a command that prints it |
| `:deployment` | Jira: `:cloud` or `:datacenter`. Without it, an email or an `*.atlassian.net` URL means Cloud. |
| `:repo` | GitHub: the `owner/repo` a bare `#12` points to |
| `:project` | GitLab: the `group/project` a bare `#12` points to |
| `:in-progress-statuses` | Redmine: the statuses that count as in progress |
| `:create` | defaults for `ticket create`: `{:project "PROJ" :type "Task" :labels ["from-taskdock"]}` |
| `:statuses` | short names for `ticket status`: `{"wip" "In Progress"}` |
| `:resolutions` | Jira: the resolution to set per target status, `{"Done" "Done"}` |
| `:status-labels` | GitHub, GitLab: labels that stand for statuses, `["in progress" "blocked"]` |
| `:users` | short names for `ticket assign`: `{"bob" "bob.smith"}` |

**`:git-host`.** The git host for merge-request states in `refs`, `mrs` and `status`. See
[Adapters](#adapters).

| Key | What it does |
|---|---|
| `:adapter` | `:none` (default), `:gitlab` or `:github` |
| `:base-url` | the server; GitHub: only for GitHub Enterprise |
| `:token-file`, `:token-env` | the token, as for `:tickets` |
| `:project-aliases` | GitLab: short names for projects, `{"server" "group/server"}`, so items can say `server!123` |

**`:gates`.** Leave it empty for the built-in lists, which the workspace `AGENTS.md` prints in
full. Each key replaces one list:

| Key | What it does |
|---|---|
| `:approval` | gates that need your yes each time |
| `:grantable` | approval gates you may grant ahead for one item with `grant`; default `[:commit :push :deploy :ticket-update :ticket-note]` |
| `:forbidden` | actions agents never take |

In `:approval` and `:forbidden`, a keyword keeps a built-in gate (`:commit`) and a map adds
one: `{:id :db-migrate :desc "run a database migration"}`.

**`:agents`.** One map per agent, merged over the built-in settings. You can also add an agent
of your own.

| Key | What it does |
|---|---|
| `:cmd` | the command `agent spawn` starts: `["claude"]` |
| `:prompt-flag` | how the first prompt is passed: `nil` for a positional argument, or a flag such as `"-i"` |
| `:background-wait` | `true` if the agent can run `start --wait` in the background and is told when it ends |
| `:max-block` | otherwise: the longest one blocking command may take, `"4m"`, below the agent's own limit |

The built-in agents:

| Agent | `:cmd` | `:prompt-flag` | `:background-wait` | `:max-block` |
|---|---|---|---|---|
| `:claude` | `["claude"]` | | `true` | `"9m"` |
| `:codex` | `["codex"]` | | `false` | `"4m"` |
| `:copilot` | `["copilot"]` | `"-i"` | `false` | `"4m"` |
| `:opencode` | `["opencode"]` | `"--prompt"` | `true` | `"90s"` |
| `:antigravity` | `["agy"]` | `"-i"` | `false` | `"4m"` |

## Adapters

_To be written._

## Using it with each agent

_To be written._

## Safety

_To be written._

## Limits

_To be written._

## Why babashka

taskdock runs on [babashka](https://babashka.org), a Clojure scripting runtime, and needs nothing
else:

- **Easy to install.** `bb` is one file on your `PATH`.
- **Stable.** Its API rarely changes, so taskdock keeps working when you update `bb`.
- **Self-contained.** The HTTP client, JSON, file and process tools are built in: no packages
  to install.
- **The same everywhere.** It runs the same on Linux, macOS and Windows.
