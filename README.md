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

_To be written._

## Config reference

_To be written._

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
