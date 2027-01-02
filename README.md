# taskdock

**taskdock is a local command-line tool for running several coding agents from one shared
queue.** Give each agent a task, specify what needs to finish first, and name any shared
resources it needs. Agents can work in parallel without picking up the same task twice or
trying to use the same test server at once.

For example, have one agent fix a bug while another adds a feature in a separate Git
worktree. Queue a staging check for each change as a follow-up task. The agents can code in
parallel while the staging checks run one at a time.

Work interactively to answer questions along the way, or preview an unattended batch
and authorize local commits, pushes or draft pull requests up front.

[Quick start](#quick-start) · [Run a batch](#run-a-batch) · [Install](#install)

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
14. [Running the tests](#running-the-tests)

## What it is

taskdock keeps your queue in a folder of Markdown files. Each item holds a prompt, completion
criteria and local context such as checkout names and test instructions. You can link work to
Jira, Redmine, GitHub or GitLab while keeping those details on your machine.

Use Codex CLI, Claude Code, GitHub Copilot CLI, OpenCode or Antigravity CLI. Sessions can
share a queue even when they use different tools. Run `taskdock status` to see who is working,
what is waiting and where someone needs your input.

## The flow

**Unattended batches.** Preview the selection, locks, grants and expected outcomes with
`taskdock agent run draft`. Start it with `taskdock agent run`. The runner starts a fresh
session for each ready item, up to your parallel limit. It saves progress so you can inspect
a run with `agent report` and continue with `agent resume`. See [Run a batch](#run-a-batch).

**Interactive sessions.** Start agents yourself or use `taskdock agent spawn`. Each session
takes one item through these steps:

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
platform. taskdock waits for locks with the watcher and never polls for them.

| Platform | Watcher | Install |
|---|---|---|
| Linux | `inotifywait` | the `inotify-tools` package (`apt`, `dnf` or `zypper install inotify-tools`) |
| macOS | `fswatch` | `brew install fswatch` |
| Windows | PowerShell | nothing: Windows has it |

Repository batches require Git. The queue works without it. With Git, releasing a repo lock warns of
uncommitted changes and new untracked files in it, and `taskdock --version` can name the commit.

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

### Which version you have

taskdock has no release numbers. `taskdock --version` prints the commit it runs from, the date of
that commit and the babashka version. It works in any folder, with or without a workspace. Put
the line in a bug report:

```sh
$ taskdock --version
taskdock e5a7876 (2026-12-22), babashka 1.13.232
```

It says `(2026-12-22, uncommitted changes)` when tracked files in that checkout differ from the
commit, and `(2026-12-22, changes not checked)` when git could not tell. Without git data (no
`git`, or a copy that is not a checkout) it prints `unknown` in place of the commit and still
exits 0. With `--json` the keys are `commit`, `date`, `modified` and `babashka`.
`taskdock doctor` prints the same line first.

## Quick start

Create a workspace. `--name` registers it, so every command finds it from any folder:

```sh
$ taskdock init ~/todo --prefix T --name demo
workspace ~/todo
wrote: config.edn, AGENTS.md, CLAUDE.md, .github/copilot-instructions.md, blocks/example.md, .gitignore
registered as demo in ~/.config/taskdock/config.edn
next: add the lines from `taskdock agent docs AGENT` (claude, codex, copilot, opencode, antigravity) to that agent's global instructions (e.g. ~/.claude/CLAUDE.md), or agents will not know taskdock exists
```

Open `~/todo/config.edn`. Every key is optional and commented. Check `:user` (your name, and the
`--by` you use yourself), and add a resource that sessions must take turns on:

```clojure
:user {:name "alice" :by "alice"}
:resources {:static ["staging-1"]}
```

The workspace `AGENTS.md` names you. If you changed `:user`, rewrite it:

```sh
$ taskdock refresh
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
WAITING ON ITEMS OR DATES (0)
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
WAITING ON ITEMS OR DATES (0)
BLOCKED (0)
LOCKS (1)
  staging-1  T2  0m  codex-20261210-1552-0616  (Check upgrade path)
```

## Linking tickets

Items mention tickets; they do not live in them. An item may name no ticket, one or several,
and several items may name one ticket. With a ticket system set up, taskdock shows each item's
tickets with their live state, lists the tickets you have open, and can write to a ticket for
you: create one, comment, change its status or its assignee. This walkthrough uses Jira Cloud;
see [Adapters](#adapters) for Redmine, GitHub and GitLab.

### Set it up

Make an API token in your Atlassian account settings and put it in a file, alone on the first
line. Then add a `:tickets` map to the workspace `config.edn`:

```clojure
:tickets {:adapter :jira
          :base-url "https://example.atlassian.net"
          :token-file "~/tokens/jira.token"
          :email "alice@example.com"   ; Jira Cloud only; or :email-cmd ["git" "config" "user.email"]
          :query "project = \"PROJ\" AND statusCategory != Done ORDER BY Rank"
          :create {:project "PROJ" :type "Task"}}
```

- The token never goes on the command line. Instead of `:token-file` you can name an
  environment variable that holds it, `:token-env "JIRA_TOKEN"`, or a command that prints it,
  `:token-cmd ["pass" "jira"]`.
- Jira Cloud logs in with your email and the token. For Jira Data Center, use a personal access
  token and leave out `:email`.
- `:query` is plain JQL: the tickets `taskdock tickets` shows, in its order. Quote the project
  key: a key such as `IN` or `AND` is a JQL keyword. Without a query, taskdock shows the open
  tickets assigned to you.
- `:create` holds the defaults for `ticket create`.

### Link a ticket to an item

`link` adds a ticket to the item's `Related` line. It checks the ticket first and refuses one
the server does not know:

```sh
$ taskdock link T1 --ticket PROJ-123
~/todo/open/T1.md
$ taskdock link T1 --ticket PROJ-999
taskdock: PROJ-999: no such ticket
```

A ticket key in the title or in any field counts too, not only in `Related`; the prompt is not
read. `refs` shows them all with their live state:

```sh
$ taskdock refs T1
PROJ-123  ticket  In Progress  Login times out after 30 s  https://example.atlassian.net/browse/PROJ-123
```

### See your tickets

By default, `tickets` groups the query results by version (the Jira fix version). Each ticket
lists the items that mention it:

```sh
$ taskdock tickets
## 9.0: 2 open

| Ticket | Status | Last note | Items | Subject |
|---|---|---|---|---|
| PROJ-123 | In Progress | 2026-12-08 Bob Smith | T1 | Login times out after 30 s |
| PROJ-124 | To Do | - | - | Export drops the last row |

## 9.1: 1 open

| Ticket | Status | Last note | Items | Subject |
|---|---|---|---|---|
| PROJ-125 | To Do | - | - | Upgrade the HTTP client library |

## Items whose tickets are all done or closed: 0
```

A ticket with no item is work nobody has queued yet. The last part lists live items whose
tickets are all closed: candidates to close. taskdock never closes them itself.

`--versions` picks versions; a version with no tickets still gets a header. Answers are cached
for two minutes (`:cache :max-age`):

```sh
$ taskdock tickets --versions 9.0,9.2
(cached 0m ago)

## 9.0: 2 open
...
## 9.2: 0 open

Not shown: 9.1 1
...
```

### Find a ticket

Before `ticket create`, try `taskdock ticket find retry timeout`. It searches
for either term, includes closed tickets and lists each ticket once. Use `--state open` to
exclude closed tickets. Quote several words to send them as one search term.

By default the search covers only the project or repository configured for `ticket create`.
Use `--project PROJ` for another project or `--all-projects` for all accessible projects.
Without a configured project, the default is all accessible projects. The output names
the scope even when nothing matches. In JSON, the top-level `project` is `null` for all projects.

Each tracker searches titles and descriptions. Jira and Redmine can also match notes. Jira does
not index punctuation, so taskdock drops it: `"[export] fails"` finds tickets with both words.
`--limit` controls how many tickets you see, followed by a count of the others. A search stops
at the page that reaches the limit, so the count can read `at least 80 more`
(`"truncated": true` with `--json`). GitHub returns at most 1,000 results per term.
When more match, taskdock flags the result as truncated even if you display all 1,000.
The JSON `more` count covers only the tickets fetched. If GitHub reports a search timeout,
`ticket find` exits 1. Retry or narrow the search before creating a ticket.

### Write to a ticket

Seven commands write to a ticket: `ticket create`, `ticket edit`, `ticket status`,
`ticket assign`, `ticket note`, `ticket set` and `ticket link`. Each works in two steps, with two commands that take the
same arguments. `ticket draft VERB` reads the live ticket, prints the exact change as a draft,
and writes nothing. `ticket VERB` writes. It writes only when every gate the write needs is
passed, in one of two ways:

- `--item ID` names the item the session works on, the item names the ticket, and you granted
  the gate for that item (see [Grants](#grants)); or
- `--approved "..."` carries your yes, in your words. It also needs `--draft-hash HASH`, the
  hash below the gates of the draft you said yes to.

The hash ties the write to that draft. The write plans the change again and refuses with exit 3,
before it writes anything, when the operation, the ticket, a new value, a `--note` comment or
the old value of a changed field is different. So a text file that was edited after your yes, or
a description that someone changed on the server, needs a new draft and a new yes. The hash also
covers what a draft shows only by name or not at all: the project that a short ref such as `#12`
resolves to, account ids, the Jira transition, the formatting that Jira gets, files embedded in a replaced description, the
labels a status change adds and removes, the target branch of a merge, and the diff that a line
comment belongs to. The new draft can therefore look the same as the old one. The refusal does
not print the new hash. Values that can change without changing the write, such as
warnings or the list of duplicates, do not count. When grants cover every gate, the hash is
optional, but it is checked if given.
A draft with nothing to do has no hash. With `--json` the draft has it as `draft-hash`.

On Jira and Redmine, `ticket create --link` checks both `ticket-create` and `ticket-update`
before creating the ticket. For an item's `ticket-update` grant to cover the links, the
item must name every existing ticket involved. This includes both tickets for `ticket link`.
Taskdock reloads workspace gates before each ticket write, including retries.
With `--item`, it also rechecks the claim and grants. Merge-request writes do the same.
Releasing and reclaiming the item ends the original authorization, even for the same session.
If the server answered an earlier attempt with HTTP 503, that attempt may have taken effect.
When the recheck then stops the retry, the command exits 4 and the log marks the write as
`unconfirmed`: check the server before you write again.
If the tracker rejects a link after creation, taskdock stops, reports the new
ticket ID and marks the creation as partial in `writes.log`. The log
lists the links the tracker accepted. A link whose request timed out or got a server error may
exist, so the log lists it under `unconfirmed-links`: check the ticket first. Use `ticket link` to retry the remaining links.

Here a Claude Code session works on T1. You granted it `ticket-update` and `ticket-note` for
T1 when it asked its questions:

```sh
$ taskdock grant T1 ticket-update,ticket-note --note "alice: you may move and comment on PROJ-123" --by claude-20261210-1608-a744
~/todo/in-progress/T1.md
```

It finds a second bug on the way and drafts a ticket for it. `--mention` ends the description
with a `Related:` line, and `--item` adds the new ticket to T1's `Related` once it exists:

```sh
$ taskdock ticket draft create --title "Export drops the last row on empty files" \
    --text "Seen while fixing T1. Exporting an empty file drops the header row." \
    --mention PROJ-123 --item T1 --by claude-20261210-1608-a744
Draft
Create: Export drops the last row on empty files
Project: PROJ
Type: Task
Labels: none
Assignee: not set (the project's default is its lead, Alice Example)
Description:
Seen while fixing T1. Exporting an empty file drops the header row.

Related: PROJ-123
Gates:
ticket-create: not granted
Draft hash: 3f9c1a7be204
```

A new ticket is seen by the whole team, so `ticket-create` cannot be granted ahead. The session
shows you the draft and asks. Without your yes, the write refuses:

```sh
$ taskdock ticket create ... --item T1 --by claude-20261210-1608-a744
taskdock: missing or forbidden gates: ticket-create
$ taskdock ticket create ... --item T1 --by claude-20261210-1608-a744 \
    --draft-hash 3f9c1a7be204 --approved "yes, create the export ticket"
PROJ-126 https://example.atlassian.net/browse/PROJ-126
~/todo/in-progress/T1.md
```

The status change is covered by the grant. In Jira a status changes through a workflow
transition; taskdock finds the one that reaches the status you name:

```sh
$ taskdock ticket draft status PROJ-123 "In Review" --item T1 --by claude-20261210-1608-a744
Draft
PROJ-123 — Login times out after 30 s
Status: In Progress -> In Review
Gates:
ticket-update: granted
Draft hash: b07d52e8c316
$ taskdock ticket status PROJ-123 "In Review" --item T1 --by claude-20261210-1608-a744
PROJ-123 status: In Review
```

`assign` takes a name the ticket system knows, `me`, or `none`. `--note` posts a comment with
the change, so it needs `ticket-note` too:

```sh
$ taskdock ticket draft assign PROJ-123 bob --note "Ready for review: the fix is in server!2701." \
    --item T1 --by claude-20261210-1608-a744
Draft
PROJ-123 — Login times out after 30 s
Assignee: Alice Example -> Bob Smith
Comment:
Ready for review: the fix is in server!2701.
Gates:
ticket-update: granted
ticket-note: granted
Draft hash: 6a41f0d9927c
$ taskdock ticket assign PROJ-123 bob --note "Ready for review: the fix is in server!2701." \
    --item T1 --by claude-20261210-1608-a744
PROJ-123 assignee: Bob Smith
Comment: https://example.atlassian.net/browse/PROJ-123?focusedCommentId=200#comment-200
```

```sh
$ taskdock ticket draft note PROJ-123 --text "Fixed: the session timeout now comes from config." \
    --item T1 --by claude-20261210-1608-a744
Draft
PROJ-123 — Login times out after 30 s
Comment:
Fixed: the session timeout now comes from config.
Gates:
ticket-note: granted
Draft hash: e85b3c61d0fa
$ taskdock ticket note PROJ-123 --text "Fixed: the session timeout now comes from config." \
    --item T1 --by claude-20261210-1608-a744
Comment: https://example.atlassian.net/browse/PROJ-123?focusedCommentId=201#comment-201
```

On Redmine, Jira and GitLab, repeat `--attach FILE` on `ticket note` or `ticket create`
and its draft. GitHub issues do not support this option.

```sh
taskdock ticket draft note '#123' --text-file note.txt --attach result.log --attach test.sh --item T1
```

The draft lists each filename, byte count and SHA-256 digest without uploading anything.
The draft hash covers those details in order. Pass the same files to the write. A change
to the contents invalidates the hash even if the size stays the same. Attachments use
the same gate as the text and their metadata goes into `writes.log`.

Redmine uploads files before saving the issue. GitLab uploads to the project and appends
Markdown links to the text. If the ticket write fails, those uploads may remain on the
server. Jira attaches files to the issue after creating it or posting the comment. If
that step fails, check the issue before retrying to avoid duplicate tickets or comments.

After each write taskdock reads the ticket back to check the change took. Every applied write
gets a line in `writes.log` in the workspace: the time in UTC (`2026-12-22T12:18:53Z`), the
session, the item, the ticket, the change, and the grant or your words. For a new ticket, the
change holds the title, project, type, priority, assignee, labels, components, parent and links
that were sent. A field that was not given is left out; `"assignee":null` means
`--assignee none`. Lines from older versions have a local time without a zone.

The item now names both tickets:

```sh
$ taskdock show T1
State: in-progress (working, by claude-20261210-1608-a744)

### T1 - Fix login timeout (9.0)

- **Added:** 2026-12-10
- **Claimed:** claude-20261210-1608-a744, 2026-12-10 16:08
- **Phase:** working, 2026-12-10 16:09
- **Granted:** ticket-update, ticket-note (2026-12-10: alice: you may move and comment on PROJ-123)
- **Related:** PROJ-123, PROJ-126
...
```

Item commands such as `done` never write to a ticket. A session runs a `ticket` command when
the work calls for it, and a grant covers only the tickets the item names.

## Concepts

Every command and flag is in the [Command reference](#command-reference); this section says
what the parts are and how they fit.

### Workspaces

A workspace is a folder of items with a `config.edn`, made by `taskdock init`. Its locks folder
(`:locks-dir`) holds the locks; it may sit inside the workspace or be shared. A command finds its
workspace from `--root DIR`, `--workspace NAME`, the environment variables `TASKDOCK_ROOT` and
`TASKDOCK_WORKSPACE`, a `.taskdock.edn` file in the current folder or a parent, or
`:default-workspace` in your user config, in that order. `taskdock config` shows which one won.

For workspace-specific rules, create `RULES.md` next to the generated `AGENTS.md`. Taskdock
does not create or rewrite `RULES.md`. It may add requirements, but it cannot relax the
approval gates or prohibitions in `AGENTS.md`.

### Items

An item is one piece of work for one agent session: a Markdown file with a title, a few fields
and a prompt. The prompt must stand on its own, since the session that runs it shares neither
your context nor the memory of the session that wrote it. The fields are `Added`, `Related`,
`Waits on`, an optional `Not before`, `Resources`, optional `Checkout`, `Branch` and `Base`, `Needs from the user` and `Done when`.
Taskdock adds lines such as `Claimed`, `Phase` and `Result` as the item moves.
`Checkout` names a configured repo resource (`:git-repos-under`) to work in, or `none` for
repo-free work; it is locked on `start` and in-place batch runs, omitted from locks when a
batch uses `--worktrees`, and cannot change while the item is claimed. `Branch` and `Base`
optionally override the branch name and base ref in `--branch-per-item` runs. Set or clear
these fields with `add`, `set`, or `unset`.
`taskdock answer` adds your answers to an
agent's questions at the end, as a dated `**Answers:**` block, so the next session that takes the
item reads them. `taskdock release T1 --note-file F` appends a dated `**Status:**` block
for the next session as it returns the item to open. Grants end with the claim.
You may edit an item's text by hand, but never move, rename or create item files
by hand.

On `add` and `edit`, repeat `--needs` for each question and `--done` for each check. One value
stays on the field line, several become indented bullets. Commas stay in the text. On an open
item, `edit` replaces each list you supply and keeps the others. For example,
`taskdock edit T1 --done "Tests pass" --done "Docs match" --needs ""` replaces the checks
and clears the questions.

Five repeatable flags fill the `Related` line,
in this order and without duplicates: `--ticket REF`, `--mr REF`, `--produced-mr REF`,
`--related-item ID` and `--related TEXT`. The first four also take comma lists (`--ticket PROJ-1,PROJ-2`); `--related`
is one entry per flag. `link` takes the same flags, with the same checks.
`link` compares whole entries: it skips an entry that is already in `Related` and prints a
message for it on stderr. It refuses `--related-item` with the item's own id (no item can name
itself).
`add` checks them before it takes an id, so a refused `add` makes no item. A ticket or
merge-request ref must have the right form; with a ticket system or git host configured (and
without `-q`), a ref that the server says does not exist stops `add`, and a ref that cannot be
checked gets a warning and is kept. For a short GitLab MR ref without an alias, taskdock
must first find a unique project. `--related-item` must name an item of this or a registered
workspace. `--related` text is kept as given, commas included, with no check, but it cannot
hold a double quote: taskdock puts text that holds a comma in double quotes
(`Related: PROJ-1, "see thread, from Ann"`), so the line splits back into its entries.
With `--json`, `show`, `list`, `next` and `link` give `related` as a list of entries. A comma
outside double quotes separates entries, also in a `Related` line written by hand.

Use `taskdock link T1 --produced-mr 'widget!12'` to record an MR the item produced,
even if it already appears in `Related`. This appends it to `Produced MRs` and adds it to
`Related` if needed. If all mentions are background, use `--produced-mr -` to start an
empty list. This keeps any outputs already recorded. In `show`, `list`, `next` and `link`
JSON, `produced-mrs` is `null` for an absent field and `[]` for an empty list.

### Tickets and refs

A ref is a ticket key (`PROJ-123`, `#123`, `owner/repo#123`) or a merge-request ref
(`server!123`, a merge-request URL) in an item's title or fields. Refs link items and tickets
loosely: taskdock reads their live state (`refs`, `tickets`, `mrs`) but a ticket never owns an
item. See [Linking tickets](#linking-tickets).

`taskdock ticket show REF` reads one ticket from Redmine, Jira, GitHub or GitLab. It shows
the description, status, assignees, versions, and any custom fields, attachment names and
related tickets exposed by the tracker. It also shows the type and priority on Jira and Redmine
(where the type is the tracker), labels on Jira, GitHub and GitLab, and components on Jira.
A ticket without a value for one of these four has no line for it.

On GitHub and GitLab, uploaded files linked in the description or notes stay inline. Notes are
shown oldest first. Use `--notes N` to show only the latest N, or `--notes 0` to hide them.
Redmine journal field changes appear with their note, even if the journal entry has no text.
GitLab system notes are marked.

Use `--json` for structured output. Jira Cloud rich text is shown as Markdown-like text
in the terminal and kept as Jira's ADF in JSON. The command always reads from the server;
full tickets are unavailable with `-q`.

### States

The folder an item is in is its state: `open/`, `in-progress/`, `blocked/`, `done/YYYY-MM/` or
`dropped/YYYY-MM/`. Each change of state is one atomic rename, so when two sessions claim one
item, exactly one wins; the other gets exit 3.

`taskdock done ID --result TEXT` records the result and removes the `Blocked by` field.
You can close a blocked item directly without running `unblock` first.

When several items produced one MR, close them with the same result after opening it.

```sh
taskdock done --items T1,T3-T5 --items T8 --produced-mr 'widget!12' --result "Fixed export and added tests"
```

You can also pass the selection as positional arguments such as `T1 T3-T5,T8`.
Use one workspace and one `--produced-mr` for the selection. Taskdock checks the items
and your claims first, then checks the MR on the configured host unless you pass `-q`.
The `:mr-open` and `:mr-merged` completion policies require a verified MR state.
The command never writes to the host.

Each distinct item closes in input order with the MR in both `Related` and `Produced MRs`.
Taskdock prints each changed path. If a later item fails, earlier changes stand.
Retry the same command to skip matching completed items. A different result or missing
link on a completed item stops the selection before any changes.

`taskdock show ID` prints the state above the item text. It includes the phase and holder
for an item in progress and the archive month for finished items, as in `State: done (2026-12)`.
This line appears only in text output. `taskdock path ID` prints the path to the raw file.

In `taskdock show ID --json`, `prompt` holds just the unquoted prompt, or `null` if the
item has no prompt marker. You can edit that text and pass it to `taskdock edit ID
--prompt-file F` without copying the history. The `answers` and `status-notes` arrays
each list dated blocks in file order, with `at` (`YYYY-MM-DD HH:MM`) and multiline
`text`. Both arrays are present even when empty.

### Ids

An id is the workspace prefix and a number: `T26`, `OPS7`. The prefix is set by
`init --prefix` and never changes. Ids are never reused: each one leaves a marker in `ids/`,
even when its item is dropped. You may type an id without the prefix or in any case (`26`,
`t26`).

To share a batch across sessions, run `taskdock claim --items T3-T12,T15 --start` in each
session. Each picks a ready item by priority then numeric id, skipping held resources.
Use `next --items` to preview ready items or `list --items` to see the usual list within
the set. Repeat `--items` to include more ids and combine it with `--skip`, `--where` or
`--skip-version` to narrow the set. Unknown ids produce a warning. If nothing qualifies,
`claim` and `next` exit 2 and explain why each requested item was passed over.

### Waits

`Waits on` lists the items that must be done or dropped before this one can start: `T52, T53`
or a range `T73-T80`. An open item is ready once its waits are met and its start date has arrived.
`Related` is context and never holds an item back. Set
waits with `depend`, or with `add --waits-on` and `add --blocks`. taskdock warns about cycles.

### Start dates

If a weekly job runs on Monday, schedule the check when you add the item.

```sh
taskdock add --title "Check the weekly job" --prompt-file check.md --not-before 2030-01-07
taskdock set T12 not-before "2030-01-07 09:30"
```

The second command changes the start time, assuming the new item is T12. A date alone
means midnight. Times are local to the machine running taskdock. You can use a `T` between
the date and time and include seconds, as in `2030-01-07T09:30:15`.

Until then, `claim` without an id, `claim --start` and `next` skip the item. `claim T12 --start`
exits 2 and leaves it open. `claim T12` lets you take it early and warns you. The item becomes
eligible automatically at the specified time, with the usual dependency and priority rules.
To remove the date, run `taskdock unset T12 not-before`.

`list` adds `[not before 2030-01-07 09:30]` to the title. `status --section waiting` shows
the date alongside any unfinished dependencies. Both expose `not-before` in JSON.

```text
WAITING ON ITEMS OR DATES (1)
  T12  Check the weekly job
       not before 2030-01-07 09:30
```

### Priority

`claim` without an id takes the first ready item. `next` and the READY section of `status`
show the same order. High priority comes first, then normal, then low. Within each group
the lowest id goes first.

Use `taskdock set T30 priority high` to put a review ahead of older tickets. Each session
reads the priority from the item's extra fields. Items without a priority count as normal.
Use `taskdock set T30 priority normal` or `taskdock unset T30 priority` to reset it.
If `:fields` defines Priority itself, its `:values` replace the three built-in values. Without
`:values` it takes any text.
Any value other than high or low then sorts as normal.

### Resources

A resource is anything that only one session should use at a time: a test server, a shared
clone, a device, an account. You list them in `:resources` (names, git repos under a folder, or
a pattern), and an item names the ones it needs in its `Resources` line. An unknown name is an
error, which catches typos. Names ignore case.

Use `taskdock resource T1 --remove staging-1 --add staging-2` to change the list on an open
item or one you have claimed. You can remove a name even if it has left the config.
If the item is queued, stop the wait or let it time out first. If it holds locks, release
them first when safe. The command never takes or releases locks. A changed list gives up
the old queue place. Run `taskdock start T1 --wait` on the claimed item to lock the new set.

Use `taskdock add --title "Fix search" --checkout app --resources staging-1` when the work
belongs in the configured repo `app` and also needs the test server. Interactive `start` locks
both. A [batch](#run-a-batch) using private worktrees can work in separate copies of `app`
while still taking turns on `staging-1`. Change the checkout with `taskdock set T1 checkout app`
or remove it with `taskdock unset T1 checkout` before claiming the item.

### Locks

A lock is a file in the locks folder, named after the resource, that says who holds it, for
which item, since when and why. `start` locks all of an item's resources at once, or none of
them, so a session never holds some while it waits for others. `--wait` blocks until it has
them all, and waiters are served first come, first served. `done`, `block`, `release` and
`drop` free the item's locks. Use `lock take` for anything outside an item.

A repo lock (a resource from `:git-repos-under`) must not be freed while the clone holds
uncommitted changes. So `session end` keeps the repo locks of items still in progress, and
freeing a repo lock runs `git status` in it. With changed tracked files it prints
`app: uncommitted changes; commit or revert them before another session uses it`. With untracked
files that were not there when the lock was taken it prints
`app: 1 new untracked file (notes.txt); commit or remove what you added before another session uses it`.
Older untracked files are not mentioned: taking the lock records them in `.repo-status/` in the
locks folder. Without that record it only prints how many there are. An edit to a file that was
already untracked is not noticed. These are reminders only; nothing is refused, and when git
takes longer than 10 seconds the check is skipped.

### Phases

An item in progress has a phase that says what its session is doing: `asking` (waiting for
your answers), `waiting-items` (its waits are not met yet), `waiting-locks`, `working`, or
`approval` (waiting for your yes). `asking` and `approval` put the item under NEEDS YOU in
`taskdock status`, and run `:notify-cmd` if you set one.

When ready items have questions, `taskdock status` lists their count and IDs in the
`NEEDS YOU` heading. Their rows stay in `READY` because `claim` and `next` can still pick
them for interactive work. In `--json`, `ready-needs-answers` gives the `count` and `ids`
in claim order. Both summaries also appear with `--section needs-you` or `--section ready`.

Unattended `agent run` refuses items with questions in `Needs from the user`. Recording
an answer with `taskdock answer` leaves that field intact. Once the questions are resolved,
clear the field on the open item with `taskdock edit T1 --needs ""` or set it to `None known`.

### Agent sessions

A session id says who acts: every command that changes something takes `--by`. An agent gets
one from `taskdock session new --agent codex`, or uses its own session id when it has one; you
use `:user :by` from the config. The first change with a new id records the session, also when
that is a ticket or merge request write without an item; a draft records nothing. An id that
starts with a known agent name and a `-`, such as `claude-UUID`, is listed under that agent,
any other id under `other`. Sessions are kept in your state folder, not in a workspace, so
one id works in every workspace. `taskdock session end` releases a session's locks and queue
places everywhere and lists the items it still has in progress. It keeps the repo locks of
those items (`kept: app (T1, approval)`) until the item is closed, blocked or released, or the
lock is released by hand. An ended session that keeps locks still shows in `session list`,
marked `ended`.

### Gates

A gate is an action an agent must not take on its own: commit, push, open a merge request,
post on a ticket, deploy, and so on. Approval gates need your yes that names the action;
forbidden gates (approve a merge request, force-push, break a lock, skip checks, handle
secrets) are never done by an agent. The lists are written into the workspace `AGENTS.md`;
`:gates` in the config changes them. taskdock cannot see what an agent does outside it, so it
enforces gates only on its own ticket and merge request writes. The `mr approve` identity
check is advisory. It compares `--by` or `TASKDOCK_BY` with `:user :by` and gives an agent
running under its own ID the command to hand you. An agent that deliberately supplies the
configured user ID can pass the check. Deny `taskdock mr approve` in the agent's tool
permissions. You can still run it yourself, for example with `! taskdock mr approve ...`
in Claude Code. To enforce this at the Git host, give agents access only to accounts or
tokens without approval rights.

### Grants

A grant is a gate you allow ahead of time for one item, while the session asks its questions,
so it can finish without stopping. Only grantable gates can be granted: by default `commit`,
`push`, `deploy`, `ticket-update` and `ticket-note`. The session records your answer with
`taskdock grant`, in your words, as a `Granted:` line in the item. A grant ends with the item.

### Drafts

A command that needs a preview has a separate `draft` command. The draft takes the same
arguments, writes nothing and exits 0. The command without `draft` acts at once. No command
takes `--apply`.

Agents' permission rules match the start of a command, and a flag at the end cannot tell a
draft from a write. With a separate command, a rule can allow `taskdock ... draft` and ask
before the write.

- Ticket writes: `taskdock ticket draft note ...` shows the draft, `taskdock ticket note ...`
  posts it when its gates pass. A rule can allow `taskdock ticket draft` and ask before any
  other `taskdock ticket` command.
- Merge request writes: `taskdock mr draft note ...` shows the draft, `taskdock mr note ...`
  posts it when its gates pass. A rule can allow `taskdock mr draft`, `mr find`, `mr show`,
  `mr threads`, `mr checks` and `mr wait`, and ask before any other `taskdock mr` command.
- `taskdock move draft ID --to W` shows what a move does; `taskdock move ID --to W` moves the
  item. It changes only your own machine, but it is the gate `move-item`: agents show you the
  draft first.
- `taskdock agent run draft` previews a batch without claiming items or launching workers.
  `taskdock agent run` executes the plan with the grants you specify.
- `taskdock refresh draft` shows how the workspace agent files would change;
  `taskdock refresh` rewrites them.

### Line comments on merge requests

On GitLab and GitHub, preview a comment on the new side of a diff:

```sh
taskdock mr draft note REF --file src/main.clj --line 24 --text "Handle the empty input here."
```

For a deletion, use `--old-line` alone and the old path. For a context line, give the new
line; taskdock finds the old line. If you give both, they must refer to the same diff line.
Lines outside the available diff are refused.

To send several comments as one review, pass a JSON file such as `comments.json`:

```json
[
  {"file": "src/main.clj", "line": 24, "text": "Handle the empty input here."},
  {"file": "src/old.clj", "old-line": 17, "text": "Keep this fallback."}
]
```

You can also use `old_line` for `old-line` and `body` for `text`. Use one spelling per field.
With `--comments-file`, the review defaults to `--comment`. To request changes instead,
preview the review and check the file, line, code and text of each remark.

```sh
taskdock mr draft review REF --request-changes --text "Please revise" --comments-file comments.json
taskdock mr review REF --request-changes --text "Please revise" --comments-file comments.json --sha REVIEWED_SHA --item ITEM
```

GitHub requires overall review text. GitLab allows line comments without overall text.
Posting line comments needs the `mr-comment` gate and the head SHA shown by the draft. If the head changed,
review the new diff and draft again. If any pin is invalid, no remarks are published.
On GitLab, clear any existing draft notes on that MR first.
Older GitLab versions publish all drafts for the account on that MR, so avoid adding drafts in
another session while submitting the review.

#### Staging a private review

Use the same `comments.json` to leave private inline comments for a person to finish in
the host UI. Both `mr draft stage-review` and `mr draft review` are read-only previews.
`mr stage-review` creates private drafts. `mr review` submits a public review.
For unattended reviews, see [Private advisory reviews](#private-advisory-reviews-version-2).

```sh
taskdock mr draft stage-review REF --comments-file comments.json
taskdock mr stage-review REF --comments-file comments.json --sha REVIEWED_SHA --draft-hash HASH --approved "Stage these comments privately"
```

Check the account, lines, code and text in the preview. Use its head SHA and draft hash
after approval. To grant staging for an item, include `:mr-review-draft` in the workspace's
`:gates :grantable` and grant it on a claimed item naming the MR. Then use `--item ID`
in place of `--approved`. The hash is optional with a grant and checked whenever supplied.
The `mr-comment` grant cannot stage private drafts. The `mr-review-draft` grant cannot
publish comments, request changes, approve a review or act on threads.

Staging accepts only a nonempty array of new inline comments. Keep overall summaries,
advisory verdicts, replies and thread actions out of the file. Taskdock checks the pins
against the live diff and stops if the account already has drafts on this MR. On GitLab
the account must be an assigned reviewer. Taskdock verifies the private comments against
the account, revision, text and positions. If verification fails or only some drafts were
created, check the host before retrying. Taskdock leaves the drafts in place and records
the reviewed SHA and known IDs in `writes.log`.

Sign in as the **same host account** shown in the preview. The local `--by` ID does
not determine who can see the drafts.

- On GitHub, open **Files changed** on the pull request. Use each pending comment's
  menu to edit or delete it. Open **Review changes**, choose **Comment** and select
  **Submit review** when ready to publish.
- On GitLab, open **Changes** on the merge request. Edit or delete each draft comment
  from its menu. Open **Your review**, check the remaining comments and submit the
  review when ready to publish.

### Blocks

`blocks/` holds shared prompt text, such as "run the tests before you finish".
`taskdock add --include NAME` appends `blocks/NAME.md` to the new item's prompt. (An item that
is stuck on a person is in the blocked state instead: `taskdock block` puts it there and frees
its locks, `unblock` makes it open again.)

### Extra fields

Items can carry your own fields, such as `Product` or `Area`. Declare them in `:fields` with
an optional default, a required flag and a list of allowed values. Set them with
`add --field NAME=VALUE`, `set` and `unset`; filter on them with `--where NAME=VALUE` in `list`,
`next`, `claim`, `agent spawn` and `agent run`.

### Several workspaces

You can keep several workspaces, for example one per project and a personal one. `init --name`
registers each in your user config. Each has its own prefix, so an id names its workspace:
`taskdock show OPS7` works from anywhere. Workspaces that point `:locks-dir` at one folder
share their locks, so a test server is one resource for all of them. `Waits on` may name items
in other workspaces. `status`, `list`, `next`, `tickets`, `mrs`, `lock list`, `resources`,
`session list` and `doctor` take `--all-workspaces`, and `move` moves an open or blocked item
to another workspace. `lock list` and `resources` show one block per locks folder, so the locks
of a shared folder show once. `tickets` shows one block per ticket config and query, and `mrs`
one per git host: each block lists the items of every workspace that uses it. Workspaces
without a ticket system or git host are left out of those two views.

To share locks, set `:locks-dir` to the same folder in each workspace's `config.edn`, and list
the shared resources once, in `resources.edn` in that folder:

```clojure
:locks-dir "~/locks"                                  ; in every workspace's config.edn
{:static ["staging-1" "staging-2"]}                   ; ~/locks/resources.edn
```

`init` makes a `locks/` folder in each workspace; once `:locks-dir` points elsewhere it is
unused and you may delete it. A `Waits on` id from another workspace must exist when you add it.

## Command reference

`taskdock -h` lists every command; `taskdock <command> -h` prints its usage line and flags.
Flags and positional arguments may come in any order, and `--` ends the flags. A flag that takes
a value takes the next argument even when it starts with `-`. Repeating a single-value flag is a
usage error. An unknown flag, or a positional argument that the usage line does not name, is
also a usage error (exit 1), so `taskdock refresh drafts` writes nothing. The text below is generated from the same source as `-h` (run `bb docs` in a
checkout after changing a command), so the two always agree.

<!-- command reference: generated by `bb docs` from src/taskdock/cli.clj; do not edit by hand -->

Aliases: pr for mr, prs for mrs.

Usage errors may suggest a command or flag. Taskdock never runs a suggestion.

`taskdock --version`: print the commit, its date and the babashka version.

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
| 3 | state conflict (another session took the item, another --by claimed it, or the change differs from the approved draft) |
| 4 | needs a manual fix |

### Items: lifecycle

#### `add`

New open item with a fresh id.

```text
taskdock add --title T [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]... [--resources R]... [--checkout R] [--branch B] [--base REF] [--waits-on IDS] [--not-before D] [--blocks IDS] [--needs T]... [--done T]... [--field NAME=VALUE]... [--prompt-file F] [--include BLOCK]...
```

| Flag | What it does |
|---|---|
| `--base` | base Git ref for --branch-per-item runs |
| `--blocks` | make these items wait on the new one, comma list or ranges; repeatable |
| `--branch` | Git branch name for --branch-per-item runs |
| `--checkout` | repo resource name for the execution checkout, or none |
| `--done` | a check that tells the item is finished; repeatable |
| `--field` | extra field NAME=VALUE; repeatable |
| `--include` | append blocks/&lt;name>.md to the prompt, comma list; repeatable |
| `--mr` | merge request refs for Related, comma list, checked on the server unless -q; repeatable |
| `--needs` | input to ask the user for first; repeatable |
| `--not-before` | earliest time for automatic claims, local YYYY-MM-DD or YYYY-MM-DD HH:MM |
| `--produced-mr` | MRs this item produced, also added to Related; comma list, repeatable; - for none |
| `--prompt-file` | file with the prompt, or - for stdin |
| `--related` | any text for Related, one entry per flag, no double quote; repeatable |
| `--related-item` | ids of items of this or a registered workspace, for Related, comma list; repeatable |
| `--resources` | resource names, comma list; repeatable |
| `--ticket` | ticket refs for Related, comma list, checked on the server unless -q; repeatable |
| `--title` | title, one line |
| `--waits-on` | ids that must be done or dropped first, comma list or ranges; repeatable |

#### `claim`

Claim the first ready item by priority then ID. Naming an open ID without --start allows an early claim with a warning. Prints its path.

```text
taskdock claim [ID | --items IDS] [--start] [--wait] [--timeout D] [--skip IDS] [--skip-version V] [--where N=V] [--why T]
```

| Flag | What it does |
|---|---|
| `--items` | keep only these ids or ranges (T1,T3-T5), comma list; repeatable |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these, comma list; repeatable |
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

Move to done/YYYY-MM and release locks. For multiple items supply one shared produced MR.

```text
taskdock done [ID]... [--items IDS]... [--produced-mr REF] (--result T | --result-file F)
```

| Flag | What it does |
|---|---|
| `--items` | instead of positional ids, give ids or ranges in one workspace (T1,T3-T5), comma list, repeatable |
| `--produced-mr` | existing MR to record in Related and Produced MRs on each item |
| `--result` | what changed, links, what is left; one line |
| `--result-file` | file with the result on one line (to avoid shell quoting), or - for stdin |

#### `block`

To blocked; release its locks.

```text
taskdock block ID (--reason T | --reason-file F)
```

| Flag | What it does |
|---|---|
| `--reason` | what it waits on; one line |
| `--reason-file` | file with the reason on one line (to avoid shell quoting), or - for stdin |

#### `unblock`

Blocked to open.

```text
taskdock unblock ID
```

#### `release`

Return the item to open and release its locks; grants end with the claim, so the next session must ask again.

```text
taskdock release ID [--note T | --note-file F]
```

| Flag | What it does |
|---|---|
| `--note` | append a dated status for the next session |
| `--note-file` | file with the status (may span several lines), or - for stdin |

#### `drop`

Given up: to dropped/YYYY-MM; release its locks.

```text
taskdock drop ID (--result T | --result-file F)
```

| Flag | What it does |
|---|---|
| `--result` | why; one line |
| `--result-file` | file with the reason on one line (to avoid shell quoting), or - for stdin |

#### `grant`

Record gates the user granted ahead for this item (none: nothing granted).

```text
taskdock grant ID GATES|none... [--note T]
```

| Flag | What it does |
|---|---|
| `--note` | the user's words |

#### `answer`

Append the user's dated answers to an open, blocked or in-progress item.

```text
taskdock answer ID (--text T | --text-file F)
```

| Flag | What it does |
|---|---|
| `--text` | the answers |
| `--text-file` | file with the answers, or - for stdin |

#### `move draft`

Show the draft of a move to another workspace; writes nothing.

```text
taskdock move draft ID --to WORKSPACE
```

| Flag | What it does |
|---|---|
| `--to` | target workspace |

#### `move`

Move an open or blocked item to another workspace (gate move-item: show move draft first).

```text
taskdock move ID --to WORKSPACE
```

| Flag | What it does |
|---|---|
| `--to` | target workspace |

### Items: content

#### `show`

Print the item's state and text. --json separates prompt, answers and status-notes. Use taskdock path ID for the raw file path.

```text
taskdock show ID
```

#### `path`

Print the path to the raw item file.

```text
taskdock path ID
```

#### `edit`

Replace an open item's title, prompt, questions or checks (give at least one).

```text
taskdock edit ID [--title T] [--prompt-file F] [--needs T]... [--done T]...
```

| Flag | What it does |
|---|---|
| `--done` | replace Done when, one check per flag (empty string clears the list) |
| `--needs` | replace Needs from the user, one question per flag (empty string clears the list) |
| `--prompt-file` | file with the new prompt, or - for stdin |
| `--title` | new title, one line |

#### `resource`

Change resources for an open or claimed item after it leaves the queue and frees its locks.

```text
taskdock resource ID [--add R]... [--remove R]...
```

| Flag | What it does |
|---|---|
| `--add` | resource names to add, comma list, repeatable |
| `--remove` | resource names to remove, comma list, repeatable (removal wins) |

#### `depend`

Add ids to, or remove them from, Waits on.

```text
taskdock depend ID --on IDS | --off IDS
```

| Flag | What it does |
|---|---|
| `--off` | ids to stop waiting on, comma list or ranges; repeatable |
| `--on` | ids to wait on, comma list or ranges; repeatable |

#### `link`

Add tickets, MRs, items or text to the item's Related field, skipping entries already there; changes no ticket.

```text
taskdock link ID [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]...
```

| Flag | What it does |
|---|---|
| `--mr` | merge request refs, comma list, checked on the server unless -q; repeatable |
| `--produced-mr` | record MRs this item produced, also adding them to Related; comma list, repeatable; - initializes an empty list |
| `--related` | any text, one entry per flag, no double quote; repeatable |
| `--related-item` | ids of items of this or a registered workspace, comma list; repeatable |
| `--ticket` | ticket refs, comma list, checked on the server unless -q; repeatable |

#### `set`

Set not-before, checkout, branch, base or an extra field. For priority use high, normal (default) or low.

```text
taskdock set ID NAME VALUE
```

#### `unset`

Remove not-before, checkout, branch, base or an extra field.

```text
taskdock unset ID NAME
```

### Views

#### `status`

NEEDS YOU shows claimed items awaiting answers or approval and flags ready items with open questions. These stay in READY for interactive claim and next, but questions block unattended agent run.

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
taskdock list [--items IDS] [--state S,...] [--all] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all` | add done and dropped |
| `--all-workspaces` | every registered workspace |
| `--items` | keep only these ids or ranges (T1,T3-T5), comma list; repeatable |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these, comma list; repeatable |
| `--state` | only these states, comma list; repeatable |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |

#### `next`

The next N ready items in claim order, without claiming.

```text
taskdock next [--items IDS] [-n N] [--skip IDS] [--skip-version V] [--where N=V] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace |
| `--items` | keep only these ids or ranges (T1,T3-T5), comma list; repeatable |
| `-n` | how many (default 1) |
| `--skip` | leave out these ids or ranges (T52,T53 or T73-T80); repeatable |
| `--skip-version` | leave out items whose release lines are all these, comma list; repeatable |
| `--where` | keep items whose extra field NAME has VALUE (NAME=VALUE); repeatable |

#### `refs`

The item's ticket and MR refs with their live state.

```text
taskdock refs ID
```

#### `tickets`

Tickets by target version or project line, with the items that cover them.

```text
taskdock tickets [--versions 8.1,9.0]... [--query Q] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace that has a ticket system: one block per ticket config and query |
| `--query` | override :tickets :query: Jira: JQL; GitHub: search qualifiers; Redmine and GitLab: key=value&key=value (unencoded), JSON object or EDN map. Redmine tickets created since January 31, 2026: --query 'status_id=*&created_on=>=2026-01-31' |
| `--versions` | whole version or project line names to show, comma list; repeatable |

#### `mrs`

Your open merge requests grouped by who needs to act, with reasons, reviewers and items.

```text
taskdock mrs [--reviewing [--hide-approved]] [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace that has a git host: one block per git host |
| `--hide-approved` | omit merge requests you approved (only with --reviewing) |
| `--reviewing` | show first reviews, approvals, changes requested, reasons to re-check and requests waiting on the author |

### Merge requests

#### `mr import-reviews draft`

Preview live review candidates, groups, links, matching checkouts and skips without writing items or cache.

```text
taskdock mr import-reviews draft [--json]
```

#### `mr import-reviews`

Create or reuse open items for reviews needing your feedback. Use --json for selected IDs and skip reasons.

```text
taskdock mr import-reviews [--notify-empty JOB-ID] [--json]
```

| Flag | What it does |
|---|---|
| `--notify-empty` | use :review-completed-cmd once for this job if discovery succeeds with no eligible work. Reuse the job ID on restart |

#### `mr find`

Find merge requests by text, exact source branch or both. Without either, give --repo to list up to 100 per repository with a warning if truncated. A 401 stops the host search and names the token source. Exit 1 if any repository fails.

```text
taskdock mr find [--search TEXT]... [--source BRANCH] [--repo R]... [--state opened|merged|closed|all]
```

| Flag | What it does |
|---|---|
| `--repo` | paths or aliases, comma list; repeatable (default: GitLab alias projects or GitHub ticket repository) |
| `--search` | text in the title or description. Repeat to list each merge request matching any term once |
| `--source` | exact source branch name |
| `--state` | opened, merged, closed or all (default: all) |

#### `mr show`

Show one merge request in full or summarize several with --brief.

```text
taskdock mr show [--brief] REF...
```

| Flag | What it does |
|---|---|
| `--brief` | one line per ref (use - for stdin) with state, target, checks, mergeability, your review and title, then a count of unmerged requests. Exit 1 if any lookup fails |

#### `mr diff`

Show the head SHA and unified diff; warnings flag incomplete results.

```text
taskdock mr diff REF [--stat] [--file PATH]... [--since SHA | --since-review] [--json]
```

| Flag | What it does |
|---|---|
| `--file` | exact old or new path; repeatable |
| `--since` | compare an ancestor commit to the head |
| `--since-review` | compare from your last review or note; fails if its head is unknown |
| `--stat` | list paths and added and removed line counts only |

#### `mr threads`

Show a merge request's review threads and notes.

```text
taskdock mr threads REF [--unresolved] [--include-system]
```

| Flag | What it does |
|---|---|
| `--include-system` | show GitLab system notes in text output (--json always includes them) |
| `--unresolved` | show only unresolved review threads |

#### `mr checks`

List checks on a merge request or show one check's log.

```text
taskdock mr checks REF [--failed] [--log JOB] [--tail N]
```

| Flag | What it does |
|---|---|
| `--failed` | show only unsuccessful checks |
| `--log` | show the log for this check ID or exact name |
| `--tail` | with --log, show the last N lines (default: 100) |

#### `mr wait`

Wait until a merge request's checks are final: exit 0 passed, 1 failed or closed, 2 timeout; no checks yet counts as pending.

```text
taskdock mr wait REF [--timeout D] [--interval D]
```

| Flag | What it does |
|---|---|
| `--interval` | ask the host again after this long: 30s by default, at least 10s |
| `--timeout` | give up after 90, 90s, 30m or 2h (exit 2); default: wait until the checks are final |

### Merge request drafts

#### `mr draft open`

Show a draft to open a merge request.

```text
taskdock mr draft open --repo R --source BRANCH [--target BRANCH] --title T [--text T | --text-file F] [--draft] [--assignee USER]... [--reviewer USER]... [--item ID]
```

| Flag | What it does |
|---|---|
| `--assignee` | assignee usernames, comma list; repeatable |
| `--draft` | open as a draft |
| `--item` | item whose grants the draft checks |
| `--repo` | project path, GitLab alias or GitHub owner/repo |
| `--reviewer` | reviewer usernames, comma list; repeatable. GitLab Community Edition keeps only one reviewer |
| `--source` | pushed source branch |
| `--target` | target branch; defaults to the repository's default |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | merge request title |

#### `mr draft edit`

Show a draft to edit a merge request.

```text
taskdock mr draft edit REF [--title T] [--text T | --text-file F] [--draft | --ready] [--assignee USER]... [--reviewer USER]... [--item ID]
```

| Flag | What it does |
|---|---|
| `--assignee` | assignee usernames, comma list; repeatable |
| `--draft` | mark as draft |
| `--item` | item whose grants the draft checks |
| `--ready` | mark as ready for review |
| `--reviewer` | reviewer usernames, comma list; repeatable. GitLab Community Edition keeps only one reviewer |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | new merge request title |

#### `mr draft close`

Show a draft to close without merging or deleting the branch (mr-close), optionally commenting first (mr-comment).

```text
taskdock mr draft close REF [--text T | --text-file F] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr draft reopen`

Show a draft to reopen a closed merge request (mr-close), optionally commenting first (mr-comment).

```text
taskdock mr draft reopen REF [--text T | --text-file F] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr draft note`

Show a draft to post a merge request comment.

```text
taskdock mr draft note REF (--text T | --text-file F) [--thread | --file PATH (--line N [--old-line N] | --old-line N) [--sha SHA]] [--item ID]
```

| Flag | What it does |
|---|---|
| `--file` | file path in the diff |
| `--item` | item whose grants the draft checks |
| `--line` | line number on the new side |
| `--old-line` | line number on the old side; use alone for a deletion |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to post a line comment |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--thread` | start a resolvable general thread on GitLab; GitHub general comments cannot be resolved |

#### `mr draft reply`

Show a draft to reply to a review thread or a general GitLab comment.

```text
taskdock mr draft reply REF THREAD (--text T | --text-file F) [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr draft resolve`

Show a draft to resolve or reopen one or more merge request threads.

```text
taskdock mr draft resolve REF THREAD... [--unresolve] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--unresolve` | reopen all selected threads |

#### `mr draft stage-review`

Show a draft to stage private inline comments for the authenticated account without submitting a review (mr-review-draft).

```text
taskdock mr draft stage-review REF --comments-file F [--sha SHA] [--item ID]
```

| Flag | What it does |
|---|---|
| `--comments-file` | JSON array of {file, line and/or old-line, text} objects (also accepts old_line and body), or - for stdin |
| `--item` | item whose grants the draft checks |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to stage private comments |

#### `mr draft review`

Show a draft to submit a merge request review; GitHub requires overall text, GitLab allows line comments or --request-changes alone.

```text
taskdock mr draft review REF [--comment | --request-changes] [--text T | --text-file F] [--thread | --comments-file F [--sha SHA]] [--item ID]
```

| Flag | What it does |
|---|---|
| `--comment` | submit a comment (default with --comments-file, otherwise choose --comment or --request-changes) |
| `--comments-file` | JSON array of {file, line and/or old-line, text} objects (also accepts old_line and body), or - for stdin |
| `--item` | item whose grants the draft checks |
| `--request-changes` | request changes (on GitLab the token owner must be a reviewer) |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to post a review with line comments |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--thread` | post overall text as a resolvable GitLab thread in a review without line comments; GitHub overall text cannot be resolved |

#### `mr draft merge`

Show a draft to merge an open, approved, conflict-free merge request with passing checks (or --no-checks if none exist).

```text
taskdock mr draft merge REF [--sha SHA] [--no-checks] [--squash] [--delete-source-branch] [--item ID]
```

| Flag | What it does |
|---|---|
| `--delete-source-branch` | delete the source branch after merging |
| `--item` | item whose grants the draft checks |
| `--no-checks` | allow merging only when the host confirms no pipeline or checks for the head |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to merge |
| `--squash` | squash the source commits |

#### `mr draft approve`

Show a draft to approve merge requests as the configured user (--by USER). Accepts project !12. Omitted SHAs use the head just read.

```text
taskdock mr draft approve REF [SHA] [REF [SHA]]... [--sha SHA] [--resolve | --unapprove] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--keep-threads` | deprecated, threads now stay open by default |
| `--resolve` | resolve open review threads after approval |
| `--sha` | single REF only. Here or after each REF, give 7 to 64 hex digits of the reviewed head |
| `--unapprove` | withdraw one approval without a SHA |

### Merge request writes

#### `mr open`

Open a merge request; checks the gates first.

```text
taskdock mr open --repo R --source BRANCH [--target BRANCH] --title T [--text T | --text-file F] [--draft] [--assignee USER]... [--reviewer USER]... [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--assignee` | assignee usernames, comma list; repeatable |
| `--draft` | open as a draft |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--repo` | project path, GitLab alias or GitHub owner/repo |
| `--reviewer` | reviewer usernames, comma list; repeatable. GitLab Community Edition keeps only one reviewer |
| `--source` | pushed source branch |
| `--target` | target branch; defaults to the repository's default |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | merge request title |

#### `mr edit`

Edit a merge request; checks the gates first.

```text
taskdock mr edit REF [--title T] [--text T | --text-file F] [--draft | --ready] [--assignee USER]... [--reviewer USER]... [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--assignee` | assignee usernames, comma list; repeatable |
| `--draft` | mark as draft |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--ready` | mark as ready for review |
| `--reviewer` | reviewer usernames, comma list; repeatable. GitLab Community Edition keeps only one reviewer |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | new merge request title |

#### `mr close`

Close without merging or deleting the branch (mr-close), optionally commenting first (mr-comment); checks the gates first.

```text
taskdock mr close REF [--text T | --text-file F] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr reopen`

Reopen a closed merge request (mr-close), optionally commenting first (mr-comment); checks the gates first.

```text
taskdock mr reopen REF [--text T | --text-file F] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr note`

Post a merge request comment; checks the gates first.

```text
taskdock mr note REF (--text T | --text-file F) [--thread | --file PATH (--line N [--old-line N] | --old-line N) --sha SHA] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--file` | file path in the diff |
| `--item` | item for grants and audit |
| `--line` | line number on the new side |
| `--old-line` | line number on the old side; use alone for a deletion |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to post a line comment |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--thread` | start a resolvable general thread on GitLab; GitHub general comments cannot be resolved |

#### `mr reply`

Reply to a review thread or a general GitLab comment; checks the gates first.

```text
taskdock mr reply REF THREAD (--text T | --text-file F) [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `mr resolve`

Resolve or reopen one or more merge request threads; checks the gates first.

```text
taskdock mr resolve REF THREAD... [--unresolve] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--unresolve` | reopen all selected threads |

#### `mr stage-review`

Stage private inline comments for the authenticated account without submitting a review (mr-review-draft); checks the gates first.

```text
taskdock mr stage-review REF --comments-file F --sha SHA [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--comments-file` | JSON array of {file, line and/or old-line, text} objects (also accepts old_line and body), or - for stdin |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to stage private comments |

#### `mr review`

Submit a merge request review; GitHub requires overall text, GitLab allows line comments or --request-changes alone; checks the gates first.

```text
taskdock mr review REF [--comment | --request-changes] [--text T | --text-file F] [--thread | --comments-file F --sha SHA] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--comment` | submit a comment (default with --comments-file, otherwise choose --comment or --request-changes) |
| `--comments-file` | JSON array of {file, line and/or old-line, text} objects (also accepts old_line and body), or - for stdin |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--request-changes` | request changes (on GitLab the token owner must be a reviewer) |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to post a review with line comments |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--thread` | post overall text as a resolvable GitLab thread in a review without line comments; GitHub overall text cannot be resolved |

#### `mr merge`

Merge an open, approved, conflict-free merge request with passing checks (or --no-checks if none exist); checks the gates first.

```text
taskdock mr merge REF --sha SHA [--no-checks] [--squash] [--delete-source-branch] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--delete-source-branch` | delete the source branch after merging |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--no-checks` | allow merging only when the host confirms no pipeline or checks for the head |
| `--sha` | reviewed head SHA from the draft (40 or 64 hex digits) or a prefix of at least 7 digits, either case, required to merge |
| `--squash` | squash the source commits |

#### `mr approve`

Approve merge requests as the configured user (--by USER). Accepts project !12. Omitted SHAs use the head just read.

```text
taskdock mr approve REF [SHA] [REF [SHA]]... [--sha SHA] [--resolve | --unapprove] [--item ID] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--item` | item for grants and audit |
| `--keep-threads` | deprecated, threads now stay open by default |
| `--resolve` | resolve open review threads after approval |
| `--sha` | single REF only. Here or after each REF, give 7 to 64 hex digits of the reviewed head |
| `--unapprove` | withdraw one approval without a SHA |

### Tickets

#### `ticket find`

Search ticket titles and descriptions before creating a ticket; show each ticket once with the terms that matched.

```text
taskdock ticket find TEXT... [--project P | --all-projects] [--state open|all] [--limit N] [--json]
```

| Flag | What it does |
|---|---|
| `--all-projects` | search all accessible projects even when a default project is configured |
| `--limit` | maximum tickets to display (default: 20), then a count of the rest found |
| `--project` | project or repository (default: ticket create's project, otherwise all accessible projects) |
| `--state` | open or all (default: all, including closed tickets) |

#### `ticket show`

Show one ticket's description, details and notes from the server.

```text
taskdock ticket show REF [--json] [--notes N]
```

| Flag | What it does |
|---|---|
| `--notes` | show only the latest N notes (0 hides notes; default: all) |

#### `ticket statuses`

List status IDs, names and closed flags on Redmine or Jira (Jira's done category counts as closed).

```text
taskdock ticket statuses [--workspace NAME] [--json]
```

#### `ticket mrs`

Find merge requests that mention a ticket in the title, description or source branch.

```text
taskdock ticket mrs REF [--repo R]... [--state opened|all]
```

| Flag | What it does |
|---|---|
| `--repo` | repository paths or GitLab project aliases, comma list; repeatable |
| `--state` | opened or all (default: opened) |

### Ticket drafts

#### `ticket draft create`

Show the draft of a new ticket; writes nothing.

```text
taskdock ticket draft create --title T (--text T | --text-file F) [--attach FILE]... [--project P] [--type T] [--label L]... [--component C]... [--mention REF]... [--parent REF] [--link TYPE:REF]... [--priority P] [--assignee USER] [--field NAME=VALUE]... [--allow-duplicate] [--item ID]
```

| Flag | What it does |
|---|---|
| `--allow-duplicate` | create even when an open ticket in the project has the same title |
| `--assignee` | assignee: a name, an email, an alias from :users, me or none (Jira) |
| `--attach` | attach FILE (repeatable, Redmine, Jira and GitLab) |
| `--component` | components, comma list; repeatable (Jira) |
| `--field` | custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item whose grants the draft checks |
| `--label` | labels, comma list; repeatable |
| `--link` | links from the new ticket: blocks:REF, blocked-by:REF or relates:REF (Jira and Redmine; unavailable on GitHub and GitLab), comma list; repeatable; changes no item |
| `--mention` | related ticket refs, named in the description, comma list; repeatable |
| `--parent` | parent ticket (Jira, GitHub, Redmine) |
| `--priority` | priority by name, e.g. High (Jira and Redmine) |
| `--project` | project |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | ticket title |
| `--type` | ticket type (Redmine tracker name, required unless configured) |

#### `ticket draft note`

Show the draft of a ticket comment; writes nothing.

```text
taskdock ticket draft note REF (--text T | --text-file F) [--attach FILE]... [--item ID]
```

| Flag | What it does |
|---|---|
| `--attach` | attach FILE (repeatable, Redmine, Jira and GitLab) |
| `--item` | item whose grants the draft checks |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `ticket draft edit`

Show the draft of a title or description change; writes nothing.

```text
taskdock ticket draft edit REF [--title T] [--text T | --text-file F] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--text` | the new description, in full |
| `--text-file` | file with the new description, or - for stdin |
| `--title` | new ticket title |

#### `ticket draft status`

Show the draft of a status change; writes nothing.

```text
taskdock ticket draft status REF STATUS [--field NAME=VALUE]... [--note T] [--item ID]
```

| Flag | What it does |
|---|---|
| `--field` | custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item whose grants the draft checks |
| `--note` | comment to post after the change |

#### `ticket draft assign`

Show the draft of an assignee change; writes nothing.

```text
taskdock ticket draft assign REF USER [--note T] [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |
| `--note` | comment to post after the change |

#### `ticket draft set`

Show the draft of a Jira or Redmine field change (including Redmine custom fields by name or ID); writes nothing.

```text
taskdock ticket draft set REF FIELD VALUE [--field NAME=VALUE]... [--item ID]
```

| Flag | What it does |
|---|---|
| `--field` | additional custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item whose grants the draft checks |

#### `ticket draft link`

Show the draft of a new ticket link (Jira and Redmine; unavailable on GitHub and GitLab); writes nothing.

```text
taskdock ticket draft link REF TYPE:REF [--item ID]
```

| Flag | What it does |
|---|---|
| `--item` | item whose grants the draft checks |

### Ticket writes

#### `ticket create`

Create a ticket; checks the gates first.

```text
taskdock ticket create --title T (--text T | --text-file F) [--attach FILE]... [--project P] [--type T] [--label L]... [--component C]... [--mention REF]... [--parent REF] [--link TYPE:REF]... [--priority P] [--assignee USER] [--field NAME=VALUE]... [--allow-duplicate] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--allow-duplicate` | create even when an open ticket in the project has the same title |
| `--approved` | the user's approval in their words |
| `--assignee` | assignee: a name, an email, an alias from :users, me or none (Jira) |
| `--attach` | attach FILE (repeatable, Redmine, Jira and GitLab) |
| `--component` | components, comma list; repeatable (Jira) |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--field` | custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item for grants and audit |
| `--label` | labels, comma list; repeatable |
| `--link` | links from the new ticket: blocks:REF, blocked-by:REF or relates:REF (Jira and Redmine; unavailable on GitHub and GitLab), comma list; repeatable; changes no item |
| `--mention` | related ticket refs, named in the description, comma list; repeatable |
| `--parent` | parent ticket (Jira, GitHub, Redmine) |
| `--priority` | priority by name, e.g. High (Jira and Redmine) |
| `--project` | project |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |
| `--title` | ticket title |
| `--type` | ticket type (Redmine tracker name, required unless configured) |

#### `ticket note`

Post a ticket comment; checks the gates first.

```text
taskdock ticket note REF (--text T | --text-file F) [--attach FILE]... [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--attach` | attach FILE (repeatable, Redmine, Jira and GitLab) |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--text` | full text |
| `--text-file` | file with the full text, or - for stdin |

#### `ticket edit`

Replace a ticket's title or description; checks the gates first.

```text
taskdock ticket edit REF [--title T] [--text T | --text-file F] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--text` | the new description, in full |
| `--text-file` | file with the new description, or - for stdin |
| `--title` | new ticket title |

#### `ticket status`

Change a ticket's status; checks the gates first.

```text
taskdock ticket status REF STATUS [--field NAME=VALUE]... [--note T] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--field` | custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item for grants and audit |
| `--note` | comment to post after the change |

#### `ticket assign`

Change a ticket's assignee; checks the gates first.

```text
taskdock ticket assign REF USER [--note T] [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |
| `--note` | comment to post after the change |

#### `ticket set`

Change parent, priority or fix-versions on Jira or Redmine. Redmine takes one target version and also supports custom fields by name or ID. On Jira, labels, fix-versions and component take +x,-y (start with + or put -- before a first -y); checks the gates first.

```text
taskdock ticket set REF FIELD VALUE [--field NAME=VALUE]... [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--field` | additional custom field by name or ID, NAME=VALUE; repeatable (Redmine only) |
| `--item` | item for grants and audit |

#### `ticket link`

Add a typed link between two tickets: blocks:REF, blocked-by:REF or relates:REF (Jira and Redmine; unavailable on GitHub and GitLab); changes no item; checks the gates first.

```text
taskdock ticket link REF TYPE:REF [--item ID] [--draft-hash HASH] [--approved WORDS]
```

| Flag | What it does |
|---|---|
| `--approved` | the user's approval in their words |
| `--draft-hash` | hash from the draft the user saw, required with --approved unless grants cover every gate; the write refuses when the change differs |
| `--item` | item for grants and audit |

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
taskdock lock list [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace: one block per locks folder, so a shared folder shows once |

#### `resources`

Every known resource: free or held.

```text
taskdock resources [--all-workspaces]
```

| Flag | What it does |
|---|---|
| `--all-workspaces` | every registered workspace: one block per locks folder, so a shared folder shows once |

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

Release this session's locks and queue entries; keep repo locks of items in progress.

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

#### `refresh draft`

Diff workspace agent instructions against templates and config; writes nothing.

```text
taskdock refresh draft
```

#### `refresh`

Rewrite the workspace agent instructions that differ.

```text
taskdock refresh
```

#### `import`

Copy a taskdock root into this workspace; copy only blocks/*.md and list skipped block files.

```text
taskdock import DIR
```

#### `guide`

Print instructions for tickets, mrs or agents using workspace settings (defaults outside a workspace).

```text
taskdock guide TOPIC
```

#### `agent docs`

Lines for that agent's global instructions.

```text
taskdock agent docs AGENT
```

#### `agent preflight`

Check local CLI help for codex, claude, copilot, opencode or antigravity. Only --live starts a worker and may consume provider quota.

```text
taskdock agent preflight AGENT [--reasoning LEVEL] [--live] [--json]
```

| Flag | What it does |
|---|---|
| `--live` | test model response, file read and shell in a temporary directory (may consume quota) |
| `--reasoning` | Codex, Claude and Antigravity: reasoning effort (low, medium, high or xhigh; Claude and Antigravity also take max) |

#### `agent quota`

Show remaining quota and resets for codex, claude, antigravity, copilot or opencode (default all). Use -q for local snapshots only.

```text
taskdock agent quota [AGENT] [--claude-status FILE] [--copilot-quota FILE] [-q] [--json]
```

| Flag | What it does |
|---|---|
| `--claude-status` | Claude Code status line JSON file with rate_limits |
| `--copilot-quota` | GitHub Copilot SDK account.getQuota JSON file |

#### `agent run draft`

Preview a batch without claiming, locking, saving or launching workers. With --existing-mr, read the host and Git heads online. Show pool limits, exclusions and estimated assignments. Dispatch rechecks availability. Use -q to skip live quota reads or --json for structured output. Report questions in Needs from the user in selection order. Warn about explicit requests for user decisions in prompts without recorded answers.

```text
taskdock agent run draft AGENTS [--agent-strategy POLICY] [--quota-reserve PCT] (--items IDS | --where N=V) [--review-only [--existing-mr [--draft-review [--live-tests] [--review-import-file F]]] [--worktree-dir DIR] | --existing-mr [--worktree-dir DIR] | --branch NAME [--shared-mr --target BRANCH [--mr-title T] [--mr-text T | --mr-text-file F]] | --branch-per-item [--branch-prefix P] [--base REF] [--worktrees [--worktree-dir DIR]] [--target BRANCH] [--mr-draft] [--reviewer USER]... [--assignee USER]... [--ticket SPEC]...] [--checkout SPEC]... [--no-repo] [--parallel N] [--agent-limit NAME=N]... [--instructions-file F] [--skills-dir DIR] --grant SPEC... [--no-mr] [--reasoning LEVEL] [-q] [--json]
```

| Flag | What it does |
|---|---|
| `--agent-limit` | cap active workers for a pool member with NAME=N (positive integer, repeatable, saved on resume) |
| `--agent-strategy` | AGENTS is one name or a comma-separated pool. Select by most-quota (pool default, unknown last), round-robin, ordered or least-busy. Ties follow pool order |
| `--assignee` | MR assignee username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant) |
| `--base` | base Git ref for every --branch-per-item item (overrides item Base: and origin/HEAD) |
| `--branch` | required current Git branch in the checkout |
| `--branch-per-item` | create and work on a dedicated Git branch per repo item |
| `--branch-prefix` | prefix for generated branch names (requires --branch-per-item) |
| `--checkout` | override checkout per item: IDS=REPO or IDS=none (e.g. T1-T3=backend-other, T4=none); repeatable |
| `--draft-review` | with --review-only --existing-mr, save findings locally (--grant none) or let the runner stage new private inline comments (--grant mr-review-draft). Never submit a review |
| `--existing-mr` | review each linked open MR in a detached worktree. Imported groups require --review-only --draft-review. For single MRs grant commit,push for conflict resolution and mr-comment to publish findings |
| `--grant` | required: GATES (run-wide default) or IDS=GATES (per-item override, e.g. T1=commit,deploy or T2=none); repeatable |
| `--instructions-file` | UTF-8 file of shared instructions for every worker. Draft checks it and run saves the text for resume |
| `--items` | ordered ids or ranges, comma lists or repeated (T1,T3-T5); deferred items stop the batch before it starts |
| `--live-tests` | with --draft-review and --grant review-test, let the runner execute selected isolated checks on configured locked servers. Off by default |
| `--mr-draft` | open merge requests as draft (requires --branch-per-item and open-mr in --grant) |
| `--mr-text` | description for --shared-mr (default lists all commit subjects) |
| `--mr-text-file` | UTF-8 description file for --shared-mr instead of --mr-text. Run saves the text for resume |
| `--mr-title` | single-line title for --shared-mr (default uses the batch's commit subjects) |
| `--no-mr` | never open a merge request (already the default) |
| `--no-repo` | run all selected items without a Git repository, in private per-attempt scratch directories |
| `--parallel` | maximum active workers (1-20, default 1) |
| `--quota-reserve` | only dispatch above this remaining percentage (0-100). A positive reserve excludes unknown quota |
| `--reasoning` | Codex, Claude and Antigravity: reasoning effort (low, medium, high or xhigh; Claude and Antigravity also take max) |
| `--review-import-file` | with --draft-review, include discovery skips and errors from mr import-reviews --json in reports (- for stdin). Must match selected items |
| `--review-only` | review checkout HEAD with --grant none. Add --existing-mr to review the MR head and grant mr-comment to publish. Never resolve conflicts |
| `--reviewer` | MR reviewer username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant) |
| `--shared-mr` | with --branch and --target, push once and open one MR after all items succeed (grant commit,push,open-mr on every item) |
| `--skills-dir` | trusted external folder containing .agents/skills (overrides :agent :skills-dir, saved for resume) |
| `--target` | MR target branch for --shared-mr or --branch-per-item runs with open-mr (overrides derived remote base branch) |
| `--ticket` | override post-MR ticket note target per item: IDS=REF (e.g. T1=PROJ-123, T2-T3=#42); repeatable (requires --branch-per-item and open-mr,ticket-note in --grant) |
| `--where` | select matching open items (NAME=VALUE) in dependency order, ready items by priority (high, normal, low) then numeric ID; repeatable; skip deferred items |
| `--worktree-dir` | base directory for private Git worktrees (requires --worktrees, --review-only or --existing-mr; default &lt;state-dir>/worktrees) |
| `--worktrees` | run each --branch-per-item repo item in an isolated Git worktree (requires --branch-per-item) |

#### `agent run`

Run fresh Codex, Claude Code, GitHub Copilot CLI, OpenCode or Antigravity CLI sessions with private scratch directories per item (up to --parallel N active workers) on a shared branch, existing MRs in detached worktrees, dedicated branches per item (optionally in isolated worktrees and/or opening MRs), or without a repository. Report all unanswered questions before claiming any item. Confirmed quota exhaustion skips agents sharing the limit. Active workers finish. Retry safe work on another eligible agent or pause worker dispatch if none qualify. Resume with --agent to switch agents. With --branch-per-item, warn about target drift and merge conflicts before publication. Save publication failures and safe recovery steps for agent report. For BLOCKED replies, show the reason and point to the worker transcript. If a worker needs a decision, save the safe summary and fail without prompting. If Antigravity returns no final answer, report any confirmed tool denial and point to the session.

```text
taskdock agent run AGENTS [--agent-strategy POLICY] [--quota-reserve PCT] (--items IDS | --where N=V) [--review-only [--existing-mr [--draft-review [--live-tests] [--review-import-file F]]] [--worktree-dir DIR] | --existing-mr [--worktree-dir DIR] | --branch NAME [--shared-mr --target BRANCH [--mr-title T] [--mr-text T | --mr-text-file F]] | --branch-per-item [--branch-prefix P] [--base REF] [--worktrees [--worktree-dir DIR]] [--target BRANCH] [--mr-draft] [--reviewer USER]... [--assignee USER]... [--ticket SPEC]...] [--checkout SPEC]... [--no-repo] [--parallel N] [--agent-limit NAME=N]... [--instructions-file F] [--skills-dir DIR] --grant SPEC... [--no-mr] [--reasoning LEVEL]
```

| Flag | What it does |
|---|---|
| `--agent-limit` | cap active workers for a pool member with NAME=N (positive integer, repeatable, saved on resume) |
| `--agent-strategy` | AGENTS is one name or a comma-separated pool. Select by most-quota (pool default, unknown last), round-robin, ordered or least-busy. Ties follow pool order |
| `--assignee` | MR assignee username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant) |
| `--base` | base Git ref for every --branch-per-item item (overrides item Base: and origin/HEAD) |
| `--branch` | required current Git branch in the checkout |
| `--branch-per-item` | create and work on a dedicated Git branch per repo item |
| `--branch-prefix` | prefix for generated branch names (requires --branch-per-item) |
| `--checkout` | override checkout per item: IDS=REPO or IDS=none (e.g. T1-T3=backend-other, T4=none); repeatable |
| `--draft-review` | with --review-only --existing-mr, save findings locally (--grant none) or let the runner stage new private inline comments (--grant mr-review-draft). Never submit a review |
| `--existing-mr` | review each linked open MR in a detached worktree. Imported groups require --review-only --draft-review. For single MRs grant commit,push for conflict resolution and mr-comment to publish findings |
| `--grant` | required: GATES (run-wide default) or IDS=GATES (per-item override, e.g. T1=commit,deploy or T2=none); repeatable |
| `--instructions-file` | UTF-8 file of shared instructions for every worker. Draft checks it and run saves the text for resume |
| `--items` | ordered ids or ranges, comma lists or repeated (T1,T3-T5); deferred items stop the batch before it starts |
| `--live-tests` | with --draft-review and --grant review-test, let the runner execute selected isolated checks on configured locked servers. Off by default |
| `--mr-draft` | open merge requests as draft (requires --branch-per-item and open-mr in --grant) |
| `--mr-text` | description for --shared-mr (default lists all commit subjects) |
| `--mr-text-file` | UTF-8 description file for --shared-mr instead of --mr-text. Run saves the text for resume |
| `--mr-title` | single-line title for --shared-mr (default uses the batch's commit subjects) |
| `--no-mr` | never open a merge request (already the default) |
| `--no-repo` | run all selected items without a Git repository, in private per-attempt scratch directories |
| `--parallel` | maximum active workers (1-20, default 1) |
| `--quota-reserve` | only dispatch above this remaining percentage (0-100). A positive reserve excludes unknown quota |
| `--reasoning` | Codex, Claude and Antigravity: reasoning effort (low, medium, high or xhigh; Claude and Antigravity also take max) |
| `--review-import-file` | with --draft-review, include discovery skips and errors from mr import-reviews --json in reports (- for stdin). Must match selected items |
| `--review-only` | review checkout HEAD with --grant none. Add --existing-mr to review the MR head and grant mr-comment to publish. Never resolve conflicts |
| `--reviewer` | MR reviewer username(s), comma list; repeatable (requires --branch-per-item and open-mr in --grant) |
| `--shared-mr` | with --branch and --target, push once and open one MR after all items succeed (grant commit,push,open-mr on every item) |
| `--skills-dir` | trusted external folder containing .agents/skills (overrides :agent :skills-dir, saved for resume) |
| `--target` | MR target branch for --shared-mr or --branch-per-item runs with open-mr (overrides derived remote base branch) |
| `--ticket` | override post-MR ticket note target per item: IDS=REF (e.g. T1=PROJ-123, T2-T3=#42); repeatable (requires --branch-per-item and open-mr,ticket-note in --grant) |
| `--where` | select matching open items (NAME=VALUE) in dependency order, ready items by priority (high, normal, low) then numeric ID; repeatable; skip deferred items |
| `--worktree-dir` | base directory for private Git worktrees (requires --worktrees, --review-only or --existing-mr; default &lt;state-dir>/worktrees) |
| `--worktrees` | run each --branch-per-item repo item in an isolated Git worktree (requires --branch-per-item) |

#### `agent runs`

Show local batches for this workspace. For shared MR batches, show verified workers, completed items and the publication phase. For running batches, show lock waits, each active item's phase, elapsed time and latest worker event. Flag 10 minutes of silence without stopping the worker. A running checkpoint shows unknown if the run lock cannot be checked.

```text
taskdock agent runs [--json]
```

#### `agent report`

Show saved agent, claim owners and workload by actual executor, including attempts, retries, outcomes, failure categories, active time and observed quota. Show worker success and completed item totals, plus each item's executor, worker, push, MR, ticket-note and completion outcomes from the checkpoint. With --shared-mr, count the verified push and MR once and show the shared MR reference. Include durations, MRs, worker-reported tests, failures, decision summaries and external grants. For publication failures, show the operation, cause, HTTP status when known, write outcome and safe next action. For existing MR reviews, lead with outcomes and advisory verdicts, new and outstanding concerns, verified drafts and suggested thread actions. Both --full and --json include private review evidence. Check local worktree paths, changed file counts including untracked files and applicable resume flags. Read-only and offline. Use --json for all details.

```text
taskdock agent report RUN [--full] [--json]
```

| Flag | What it does |
|---|---|
| `--full` | show detailed item and attempt tables, including executors, claim owners, sessions, verification and publication failures from earlier attempts, plus private MR findings, evidence and thread recommendations |

#### `agent reconcile`

Record manually done or dropped items and release their sessions and scratch directories. Leave unfinished items alone. Runs offline without workers or publication.

```text
taskdock agent reconcile RUN [--json]
```

#### `agent resume draft`

Preview recovery without writes or workers. Show verified progress, worker reruns, publication steps, blockers and consent flags. Check remote branches and uncertain MR opens read-only. With -q remote facts stay unknown. Resume checks again.

```text
taskdock agent resume draft RUN [--existing-mr] [-q] [--json]
```

| Flag | What it does |
|---|---|
| `--existing-mr` | require a saved existing-MR run |

#### `agent resume`

Continue a stopped, waiting or failed batch from its saved progress. Resolve decisions before resuming. Workers that need a decision fail without prompting. Check all items before starting work and group required recovery flags in run order. With --branch-per-item, warn when targets differ from saved bases and check for merge conflicts before publication.

```text
taskdock agent resume RUN [--existing-mr] [--report-only | [--agent AGENT] [--reasoning LEVEL] [--recover-worktree IDS]... [--retry-item IDS]... [--skip-item IDS]... [--accept-commit ID=SHA]...]
```

| Flag | What it does |
|---|---|
| `--accept-commit` | accept a reviewed commit after a worker reports BLOCKED. Use ID=full-SHA, comma list, repeatable. Reuse the saved grants without rerunning the worker |
| `--agent` | use this agent for fresh workers on this resume only (defaults to the saved agent or pool) |
| `--existing-mr` | require a saved existing-MR run and continue its pinned revisions |
| `--reasoning` | Codex, Claude and Antigravity: reasoning effort (low, medium, high or xhigh; Claude and Antigravity also take max) |
| `--recover-worktree` | item ids or ranges whose uncommitted changes a replacement worker may inspect and finish; comma list; repeatable |
| `--report-only` | rebuild private Markdown and JSON review reports offline from a finalized checkpoint, without workers or publication |
| `--retry-item` | item ids or ranges to retry after checking stale results, state drift, worker exit, external effects, MR creation or ticket notes. For retained edits also pass --recover-worktree. Comma list, repeatable |
| `--skip-item` | item ids or ranges to drop from this run without changing workspace state; comma list; repeatable |

#### `agent stop`

Request a pause before the next item.

```text
taskdock agent stop RUN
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
| `--skip-version` | leave out items whose release lines are all these, comma list; repeatable |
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
| `:attention-cmd` | `nil` | command vector for [worker decisions](#notifications-for-worker-decisions) across your workspaces. |
| `:review-completed-cmd` | `nil` | command vector for [review completion](#notifications-for-review-completion), including clean runs. |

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
for each. Run `taskdock refresh` after a change: the workspace `AGENTS.md` is built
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
| `:done-at` | `:commit` | when code work counts as done, as `AGENTS.md` tells interactive agents and as `agent run` enforces when deciding whether to close as `done` or leave `blocked`: `:commit`, `:push`, `:mr-open`, `:mr-merged` or `:manual` (the item's "Done when" line decides). |
| `:fairness` | `:fifo` | `:fifo`: lock waiters are served first come, first served. `:none`: whoever finds the lock free first takes it. |
| `:notify-cmd` | `nil` | a command `ask` and `await-approval` run, with the message as the last argument: `["notify-send" "taskdock"]`. |
| `:agent` | `{}` | optional [external skills](#external-skills-for-unattended-workers) and [follow-up settings](#worker-follow-ups) for `agent run`. |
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
| `:token-cmd` | or: a command that prints the token, `["gh" "auth" "token"]` |
| `:text-format` | Jira Cloud: `:plain` (default) or `:markdown`, how `ticket create`, `edit` and `note` text becomes ADF |
| `:query` | the tickets `taskdock tickets` shows: JQL (Jira), a search string (GitHub), or a map of query parameters (Redmine, GitLab) |
| `:group-by` | group `tickets` by `:version` (default) or `:project` |
| `:project-lines` | in project mode, map project names or keys to release line names |
| `:ref-regex` | the pattern for ticket refs in item text; default: the adapter's own (`PROJ-123`, `#12`) |
| `:email`, `:email-cmd` | Jira Cloud: the account email, or a command that prints it |
| `:deployment` | Jira: `:cloud` or `:datacenter`. Without it, an email or an `*.atlassian.net` URL means Cloud. |
| `:repo` | GitHub: the `owner/repo` a short ref (`#12` or command argument `12`) points to |
| `:project` | GitLab: the `group/project` a short ref (`#12` or command argument `12`) points to |
| `:in-progress-statuses` | Redmine: the statuses that count as in progress |
| `:create` | defaults for `ticket create`: `{:project "PROJ" :type "Task" :labels ["from-taskdock"]}`; Jira also `:components ["Backend"]` |
| `:create :fields` | Redmine only: custom field defaults by project and optional tracker override |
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
| `:token-file`, `:token-env`, `:token-cmd` | the token, as for `:tickets` |
| `:project-aliases` | GitLab short names pinned to projects, e.g. `{"server" "group/server"}`. Aliases take precedence over search. |
| `:project-namespace` | Optional GitLab namespace, e.g. `"example-group"`. Limit short MR ref searches to this group and its subgroups, or to this user's projects. |
| `:review-instructions` | Optional text to append to the prompt of each new item created by `mr import-reviews`. |
| `:review-groups` | [Private review group limits](#small-private-review-groups), default `{:size 3 :lines 1200}`. |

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

taskdock talks to two kinds of server, both set in the workspace's `config.edn`:

- a **ticket system** (`:tickets`): Jira, Redmine, GitHub issues or GitLab issues. `refs`,
  `tickets` and `link` read from it; the `ticket` commands write to it.
- a **git host** (`:git-host`): GitLab or GitHub. `refs`, `mrs` and the BLOCKED part of
  `status` read merge request states from it; the `mr` commands read and write merge
  requests.

Both default to `{:adapter :none}`. Each can be set on its own. Run `taskdock config` to see
the config in effect, and `taskdock doctor` to check it.

### Tokens

Every adapter takes its token from one of:

- `:token-file "~/tokens/jira.token"`: the first line of the file (`~` works).
- `:token-env "JIRA_TOKEN"`: an environment variable.
- `:token-cmd ["gh" "auth" "token"]`: the first line of what a command prints. Use it for a
  CLI that already holds the token, or for a password manager.

They are tried in that order. When a key is set but the file cannot be read, the variable is
empty, or the command fails or prints nothing, the command fails. taskdock never shows what
`:token-cmd` prints, not even in an error. Keep
token files out of the workspace and out of git. taskdock removes tokens from its error
messages, and never stores them in its cache or in `writes.log`.

Which rights a token needs:

| System | Read (`refs`, `tickets`, `mrs`, `link`, `mr show`) | Write (`ticket` and `mr` commands) |
|---|---|---|
| Jira Cloud | an API token of an account that can browse the projects | the same token; the account needs Create, Add Comments, Transition and Assign Issues in the project |
| Jira Data Center | a personal access token; it has the rights of its owner | same as Cloud |
| Redmine | the API key from "My account"; the REST API must be enabled (Administration, Settings, API); the user's role needs View issues | the same key; the role needs Add issues, Add notes and Edit issues, and `assign` must be able to list the project's members |
| GitHub | fine-grained token: Issues and Pull requests, read, plus checks and commit statuses, read, for the state of the checks (without it `mrs` shows `checks unknown`); classic: `repo` (or `public_repo`). Public repos work without a token, at a low rate limit | fine-grained: Issues and Pull requests, read and write; to delete a branch on merge, also Contents, write. Classic: `repo` or `public_repo` |
| GitLab | `read_api` | `api` |

When a server answers HTTP 429, or 503 to anything but a POST, with a `Retry-After` header,
taskdock waits and tries again.
A 401 means a bad token (on Jira Cloud also check the email); a 403 means the token lacks rights.

### Refs in items

An item names tickets and merge requests in its title and fields, usually `Related` (`taskdock
link ID --ticket REF --mr REF` adds them there; `--related-item ID` and `--related TEXT` add
item ids and free text). The prompt is not searched: it often mentions
tickets only as background. `link` checks that each ref has the right form, and asks the
server: a ref it does not know exits 1; a ref it cannot check (server down, no rights) is kept,
with a warning. For GitLab, `add --mr` and `link --mr` save discovered refs in full and refuse
unresolved names. With `-q` they ask no server, so give a full ref or a configured alias.

When you write a GitLab merge request into an item by hand, use its full ref
(`group/project!12`) or a name in `:project-aliases`. With any other short ref, `taskdock mrs`
does not show the item next to the merge request, and a grant covers the merge request only if
a live project search finds exactly that project (see [Git hosts](#git-hosts)).

| System | Ticket refs | Merge request refs |
|---|---|---|
| Jira | `PROJ-123` | - |
| Redmine | `#123` | - |
| GitHub | `owner/repo#123`; `#123` in the repo `:repo` names | `owner/repo/pull/12`, a pull request URL |
| GitLab | `group/project#12`, `group/sub/project#12`; `#12` in the project `:project` names | `group/project!12`, `server!12` (alias or unique slug), a merge request URL |

`ticket` commands and `add` and `link` with `--ticket` also accept `123` for Redmine, or for
GitHub or GitLab with a default repo or project. Use `#123` in item text.

Taskdock matches refs offline, so a configured alias like `server!12` and the merge
request's URL match. To change the ticket pattern, set `:tickets :ref-regex` to a regex string.
With `:adapter :none`, any system's pattern is accepted.

On GitHub, issues and pull requests share numbers. When the ticket system is GitHub and
`owner/repo#12` turns out to be a pull request, `refs` shows it as `owner/repo/pull/12`.
Use that same spelling from MR lists, batch reports and review results with
`add --mr` or `link --mr`. The browser URL remains a separate field.

### What `:query` does

`taskdock tickets` shows the tickets of `:tickets :query`, or of `--query` on the command line.
Without either, it shows the open tickets assigned to you. The query is in the system's own
language:

| System | `:query` in config | `--query` |
|---|---|---|
| Jira | JQL, a string | JQL |
| Redmine | a map of `/issues.json` parameters, or `{"query_id" 12}` for a saved query | `key=value&key=value`, a JSON object or an EDN map |
| GitHub | search qualifiers, a string | the same |
| GitLab | a map of `/issues` parameters | `key=value&key=value`, a JSON object or an EDN map |

Give `key=value` values unencoded. For example, to list open and closed Redmine tickets
created on or after January 31, 2026, run

```sh
taskdock tickets --query 'status_id=*&created_on=>=2026-01-31'
```

Taskdock encodes values for the request. If you write `%3E%3D` for `>=`, it warns and
shows the decoded form. It still searches for the literal text `%3E%3D`.

In a map or JSON object, each value must be a single value. Write several values the way the
system expects them, such as `{"labels":"bug,ui"}` on GitLab; a list exits 1.

`refs`, `tickets`, `mrs` and `status` reuse an answer for `:cache {:max-age "2m"}`. With `-q`
they use the cached answer whatever its age, and never touch the network.

### Group tickets by project

If each release line has its own project, add these keys to `:tickets`:

```clojure
:group-by :project
:project-lines {"proj-a" "1.0" "proj-b" "2.0"}
```

Use the project display name for Redmine, the project key for Jira, `owner/repo` for GitHub,
or the full project path for GitLab (the project ID as a string if the issue has no full ref).
Projects without a map entry use their own name or key. Tickets with no project go under
**No project**. Several projects can share one line. `taskdock tickets --versions 1.0,2.0`
matches the line names exactly. Grouping does not change which tickets the query fetches.

Cached results from before project grouping was added have no project data. They appear under
**No project** until `tickets` refreshes the query. Once the cache expires (two minutes by
default), run `taskdock tickets` without `-q` to refresh it.

The `--json` keys stay the same: in project mode, each entry in `versions` has its line name
in `version`. The `not-shown` list also holds line names.

### Statuses, aliases and labels

`taskdock ticket statuses` lists each status's ID, name and closed flag in server order.
Redmine supplies `is_closed`, so a status can mean work is finished and still show
`closed=false`. Jira also shows the category key and counts only `done` as closed.
Use `--workspace NAME` to select another workspace's tracker and `--json` for structured
output. The list comes from the server and is unavailable with `-q`. A ticket's workflow
can limit which of these statuses it can move to.

`taskdock ticket status REF STATUS` takes a status name in any letter case, or an alias:

```clojure
:tickets {:statuses {"wip" "In Progress" "done" "Resolved"}   ; aliases
          :resolutions {"Done" "Done"}                        ; Jira: resolution per target status
          :status-labels ["in progress" "blocked"]}           ; GitHub, GitLab: statuses kept as labels
```

A ticket that already has the status gets no write unless a Redmine `--field` still needs an
update. How each system moves a ticket is under its own heading below.

For `tickets` and for the items whose tickets are all done, each status falls in one of three
groups: to do, in progress, done. In-progress tickets are listed first.

### Users for `ticket assign`

`taskdock ticket assign REF USER` takes:

- `me`: the token's user.
- `none`: no assignee.
- an alias from `:tickets :users`, such as `{"bob" "bob.smith"}`.
- a name the system knows (see each system below).

Names match without regard to case, a whole name before part of one. When no one matches, or
more than one person does, the command exits 1 and lists up to ten candidates, so the agent can
ask you. A ticket already assigned to that user gets no write.

### What `ticket create` needs

A project, and on Jira and Redmine a type. They come from config, and flags override them:

```clojure
:tickets {:create {:project "PROJ" :type "Task" :labels ["from-taskdock"]}}
```

`--project` comes first, then `:create :project`, then `:repo` (GitHub) or `:project` (GitLab).
Without a project anywhere the command exits 1. An unknown type exits 1 and lists the valid ones.
The text goes in as it is, in the system's own markup. `--mention PROJ-12` ends the text with a
line `Related: PROJ-12`. Without `--assignee` the draft shows `Assignee: not set (...)`, because
the server may still assign the ticket to someone by its own default. When creating a GitHub or
GitLab ticket in another project, a short mention such as `42` or `#42` is written as
`owner/repo#42` to keep it pointing to the default repo or project.

### Jira

Jira Cloud:

```clojure
:tickets {:adapter :jira
          :base-url "https://example.atlassian.net"
          :token-file "~/tokens/jira.token"
          :email "alice@example.com"          ; or :email-cmd ["git" "config" "user.email"]
          :query "project = \"PROJ\" AND statusCategory != Done ORDER BY Rank"}
```

Jira Data Center: leave out `:email` and `:email-cmd`. Cloud signs in with your email and an API
token; Data Center with a personal access token. taskdock picks Cloud when there is an email or
`:email-cmd`, or when the URL ends in `.atlassian.net`. Set `:deployment :cloud` or
`:deployment :datacenter` to choose yourself.

- **Query.** Quote project keys and other values in JQL: a key such as `IN` or `AND` is a
  reserved word, and the whole query fails.
- **Versions.** A ticket's version is its first fix version.
- **Status.** Jira changes a status only through a workflow transition. taskdock finds the
  transition from the current status to the one you name. If there is none, it exits 4 and lists
  the statuses it can reach. An unknown name exits 1 with the same list. If the transition asks
  for a resolution, taskdock takes it from `:resolutions`, keyed by the target status; without
  one there it exits 4 and lists the allowed resolutions. If the transition asks for any other
  field, it exits 4: make that change by hand. Groups come from Jira's status categories.
- **Assign.** taskdock searches the users who can be assigned to that ticket, and matches a name
  by display name or email. An alias in `:users` may also hold a username (Data Center) or an
  accountId (Cloud), which match exactly.
- **Create.** `--project` is the project key. `--type` is the issue type (`Task`, `Bug`), and it
  is required. `--label` sets labels. `--component` sets components (default:
  `:create :components`); taskdock checks each name against the project's components and exits
  1 with the known names when one is unknown. The draft shows `Components: ...`.
- **Create options.** `--parent REF` puts the new issue under REF; the draft shows
  `Parent: KEY summary`. Cloud uses the `parent` field in every project type; Data Center uses
  `parent` for a sub-task and the Epic Link field under an epic (not tested against a live Data
  Center server). `--priority` takes a Jira priority name, `--assignee` a name, an email, an alias,
  `me` or `none`. Without `--assignee`, Jira applies the default assignee of the project or
  component. The draft names the project lead when that is certain, and otherwise says
  `not set (the server applies its default)`: when a component may have its own default, the lead
  is inactive or your account cannot read the project. `--link TYPE:REF` (`blocks`,
  `blocked-by`, `relates`) links the new issue. Before a create, taskdock searches the project for an open issue with the same summary; the
  draft lists it and the write refuses unless `--allow-duplicate`.
- **Set.** `ticket set REF FIELD VALUE` changes `parent`, `priority`, `labels`,
  `fix-versions` or `component`. Labels, fix versions and components take `+x,-y` (a bare name
  adds); put `--` before a value that starts with `-`. A version or component to add must exist
  in the project. It needs `ticket-update`, and reads the value back.
- **Link.** `ticket link REF TYPE:REF` adds a typed link and reads it back in its direction. It
  needs `ticket-update`. A link that is already there is a no-op.
- **Text.** Data Center gets the text of `create`, `edit` and `note` as it is (wiki markup).
  Cloud takes Atlassian Document Format (ADF). By default each paragraph becomes a plain ADF
  paragraph and each newline a line break, so `**x**` stays literal. With
  `:text-format :markdown` the text is read as Markdown: headings, paragraphs, bullet and
  numbered lists (nested by indentation), fenced code blocks, block quotes, tables, rules, and
  inline code, bold, `*italic*`, `~~strike~~` and links. A single newline inside a paragraph is
  a space, as in Markdown.
- **Edit.** `ticket edit REF` replaces the summary (`--title`), the description (`--text` or
  `--text-file`), or both. It needs `ticket-update`. The draft shows the current and the new
  description, on Cloud rendered as Markdown-like text. A field that already has that value is
  not sent; with nothing to change the command exits 0 and writes nothing. The read-back
  compares the text, so Jira may split or join text nodes.
- **Your tickets** (no `:query`): assigned to you and not done.

### Redmine

```clojure
:tickets {:adapter :redmine
          :base-url "https://redmine.example.com"
          :token-file "~/tokens/redmine.token"
          :query {"project_id" "proj" "status_id" "open" "sort" "priority:desc,id"}
          :in-progress-statuses ["In Progress"]}
```

- **Versions.** A ticket's version is its target version.
- **Status groups.** Redmine has no status categories. A closed status counts as done, a name in
  `:in-progress-statuses` (default `["In Progress"]`) as in progress, the rest as to do.
- **Status.** taskdock sets the status by name. An unknown name exits 1 and lists every status.
  Redmine may accept a status its workflow does not allow and quietly keep the old one: then the
  read-back fails and the command exits 4.
- **Assign.** taskdock matches the members of the ticket's project, by login or full name.
  Listing all users would need admin rights.
- **Create.** `--project` is the project identifier (`proj`), `--type` the tracker (`Bug`),
  required. Redmine has no labels: `--label` exits 1. `--parent 123` sets the parent issue.
  `--priority High` sets the priority by name.
- **Set.** Use `ticket set 123 priority High`, `ticket set 123 fix-versions 'Release 2'`
  or `ticket set 123 parent 456`. Redmine accepts one target version. A parent can also be
  identified by its exact subject in the same project. Names ignore case. Use the numeric
  ID for a custom field whose name matches a built-in field.
- **Link.** `ticket link 123 blocked-by:124` and `ticket create --link blocked-by:124`
  require the Manage issue relations permission. Both accept `blocks`, `blocked-by` and
  `relates`. Taskdock skips existing links and checks the direction on read-back. If a link
  fails after creation, use `ticket link` with the reported issue number to retry.
- **Custom fields.** Pass `--field 'Release channel=stable'` to `ticket create` or
  `ticket status` to set a custom field in the same request. Repeat `--field` for other
  fields or to replace a multiselect with several values. Each value keeps its commas.
  To change one field, use `ticket set '#123' 'Release channel' stable`. Add `--field`
  to `ticket set` to change more fields in the same request.
  Field names ignore case. A numeric field ID also works. Use an empty value to clear a
  field if Redmine allows it. For existing issues, Taskdock accepts only fields listed
  on the issue. For new issues, it checks the selected tracker when Redmine exposes the
  field definitions. The create draft warns when Taskdock cannot check tracker support.
  Create drafts warn about blank required fields when the API exposes that information.
  Status and set drafts with custom field changes use the same check when they can read
  the field definitions. Redmine decides whether the workflow requires a field on save.
  If an English HTTP 422 error names a blank custom field, Taskdock shows the `--field`
  flag to retry with. For failed creates, it remembers the field IDs in your local
  state folder by server, project and tracker. Later create drafts flag fields still
  blank after defaults as “required last time” unless Redmine already marks them
  required. A successful create clears the hint for any field Redmine accepted blank.
  Taskdock reads each explicit field change back and exits 4 if Redmine did not save it.
- **Custom field defaults.** Under `:tickets :create :fields`, set defaults by project
  identifier and optionally override them by exact tracker name:

  ```clojure
  :create {:fields {"proj" {"Release channel" "stable"
                            :trackers {"Bug" {"Release channel" "preview"}}}}}
  ```

  Keys are field names or IDs as strings. Use a vector of strings for a multiselect.
  Create drafts show the defaults that will be sent. Taskdock skips fields that Redmine
  identifies as belonging to other trackers. When tracker scope is unknown, Redmine can
  ignore defaults for fields that do not apply. If the new issue lists a field but Redmine
  did not save its default, Taskdock warns and still reports the created issue. An
  explicit value (even an empty one) takes precedence.
- **Edit.** `ticket edit REF` replaces the subject (`--title`), the description (`--text` or
  `--text-file`), or both. It needs `ticket-update`. The text goes as it is, with no
  conversion. A field that already has that value is not sent; with nothing to change the
  command exits 0 and writes nothing. Redmine stores line breaks as CRLF, so the comparison and
  the read-back ignore line endings.
- **Your tickets** (no `:query`): open and assigned to you.

### GitHub issues

```clojure
:tickets {:adapter :github
          :token-file "~/tokens/github.token"
          :repo "owner/repo"                   ; where a bare #12 points
          :query "repo:owner/repo is:issue is:open label:taskdock"}
```

For GitHub Enterprise, add `:base-url "https://github.example.com/api/v3"`.

- **Query.** A search returns at most 1000 issues.
- **Versions.** A ticket's version is its milestone.
- **Status.** Issues are only open or closed, so the statuses are `open`, `closed` (completed)
  and `not planned` (closed as not planned), plus the labels in `:status-labels`. Such a label
  status sets that label, removes the other status labels, and opens the issue. Closing removes
  every status label. In the groups, open is to do and closed is done.
- **Assign.** USER is a GitHub login. taskdock checks that it can be assigned in that repo, then
  makes it the only assignee; `none` removes all. A login that cannot be assigned exits 1, with no
  list of candidates.
- **Create.** `--project` is `owner/repo` (default `:repo`). There is no type: `--type` exits 1.
  `--parent REF` makes the new issue a sub-issue of REF.
- **Edit.** `ticket edit REF` replaces the title (`--title`), the body (`--text` or
  `--text-file`), or both. It needs `ticket-update`. The text goes as it is, with no
  conversion. A field that already has that value is not sent; with nothing to change the
  command exits 0 and writes nothing. A body edited in the web UI is stored with CRLF line
  breaks, so the comparison and the read-back ignore line endings.
- **Writes** act on issues only: a ref that is a pull request exits 1.
- **Your tickets** (no `:query`): open issues assigned to you.

### GitLab issues

```clojure
:tickets {:adapter :gitlab
          :base-url "https://gitlab.example.com"
          :token-file "~/tokens/gitlab.token"
          :project "group/project"             ; where a bare #12 points
          :query {"project_id" "group/project" "state" "opened"}}
```

- **Query.** With `"project_id"` it reads that project's issues, with `"group_id"` a group's,
  else GitLab's `/issues`, which by default gives only the issues you created (add
  `"scope" "all"` for every issue you can see). The other keys are passed on as parameters.
- **Versions.** A ticket's version is its milestone.
- **Status.** As on GitHub, but without `not planned`: `open`, `closed`, and the labels in
  `:status-labels`.
- **Assign.** USER is a GitLab username. An exact username comes first; else taskdock searches,
  and keeps the users whose username contains USER.
- **Create.** `--project` is the project path (default `:project`). There is no type: `--type`
  exits 1. The issues REST API has no parent, so `--parent` exits 1.
- **Edit.** `ticket edit REF` replaces the title (`--title`), the description (`--text` or
  `--text-file`), or both. It needs `ticket-update`. The text goes as it is, with no
  conversion. A field that already has that value is not sent; with nothing to change the
  command exits 0 and writes nothing. The comparison and the read-back ignore line endings.
- **Your tickets** (no `:query`): open issues assigned to you.

### Git hosts

```clojure
:git-host {:adapter :gitlab
           :base-url "https://gitlab.example.com"
           :token-file "~/tokens/gitlab.token"
           :project-aliases {"server" "group/server"}}   ; so items can say server!123

:git-host {:adapter :github
           :token-file "~/tokens/github.token"}          ; :base-url only for GitHub Enterprise
```

- GitLab needs `:base-url`. Full refs, URLs and configured aliases skip project search.
  For an unknown short ref such as `'widget!123'`, taskdock searches the projects of the
  optional `:project-namespace`, or all visible GitLab projects without it. Exactly one
  must have the slug `widget` (case-sensitive). If several match, the error lists their full
  paths. GitLab also matches names and descriptions. When it finds more than 500 projects,
  taskdock stops and asks for the full ref. On a large server such as gitlab.com, set
  `:project-namespace`.
  Run `taskdock mr show 'widget!123'` and check the `Ref` line. You can use
  `'example-group/widget!123'` directly or pin the name with
  `:project-aliases {"widget" "example-group/widget"}`. A draft and a later write each
  resolve the name afresh. Use the full ref if project visibility might change.
  An item's grant also covers a merge request that the item names only by such a short ref, if
  the search finds exactly one project and it is the target's. If the name is ambiguous or the
  search fails, the grant does not count, and a warning shows how to link the full ref.
- `taskdock mrs` groups your open GitLab merge requests or GitHub pull requests by who
  needs to act. Each row shows the items that mention it, the reason and each reviewer's state.
  - **NEEDS YOU** lists requests with changes requested, a merge conflict, failed checks,
    an open thread where someone else spoke last, or a general comment since your last
    comment. A general comment also counts if you haven't replied yet. GitHub reviews
    with summary text count as general comments. System notes are ignored.
  - **WAITS ON THE REVIEWERS** lists everything else, including requests with no reviewers
    or with all reviewers approved.
  - **UNREADABLE** appears when the host refuses the details of a request, with the error. With
    `--json`, such an entry has `error` and no review fields. The list is then not cached.
    `--reviewing` has the same block. A bad token, a rate limit or an unreachable host still
    fails the whole command.
  - `checks unknown` means that the GitHub token cannot read the checks.
  - `1 unreadable reviewer` means that someone was asked for a review, usually a team, but the
    GitHub token cannot read who. With `--json`, `hidden-reviewers` has the count.
  - The final block lists in-progress and blocked items with at least one produced MR
    and all produced MRs merged or closed. If `Produced MRs` is absent, `mrs` checks
    every mention in the title and fields as before. An empty list excludes the item.
    Open items still appear alongside open requests they mention. With `--reviewing`, the
    final block is hidden and the JSON list `all-closed` is empty.
  - With `--json`, each entry in `mrs` includes `needs-you`, `reviewers` and `review-reasons`.
    Reasons include counts for `open-threads` and `general-comments` and flags for
    `changes-requested`, `conflicts` and `failed-checks`.
- `taskdock mrs --reviewing` uses the account behind the git-host token. GitLab lists open
  merge requests assigned to you for review. GitHub lists open pull requests that request
  your review or that you already reviewed. Each row links to the live items that mention it.
  - `requested` means a first review or, on GitHub, a new request after your last review.
    After you comment on a first request, the row shows `waiting on author`
    until there is something to check. GitLab can show `unknown` when it lacks reviewer information.
  - `approved` means you approved the request. On GitHub, a new review request replaces it. Use `taskdock mrs --reviewing --hide-approved`
    to omit those rows.
  - `changes-requested` means you asked for changes and are waiting on the author. When
    there is something to check, the row shows why, as in `changes-requested (re-check: 1 reply)`.
    On GitHub, `re-check: review requested again` means the author asked for a new review.
  - For example, `re-check: 2 new commits, 1 reply` counts commits and replies since
    your latest note or review. Replies count only in open threads you joined. System
    notes do not count. GitHub can also show `head changed` if the reviewed commit
    differs from the head but no commit has a later date.
  - A `resolved thread` is one you started and someone else resolved. GitLab reports
    when it was resolved. GitHub only reports who resolved it, so a resolved thread
    can stay in the count after another review.
  - With `--json`, `review-state` keeps the value `changes-requested` even when a re-check
    is due. For both `changes-requested` and `re-check`, look for `review-reasons` with
    counts (`new-commits`, `replies`, `resolved-threads`) or the
    `head-changed` and `review-requested` flags.
- A merge request is opened, merged or closed, and may be a draft.
- `taskdock mr find --repo R --source BRANCH` lists the repository's merge requests
  for that exact branch name, including requests from forks. Use `--search TEXT` alone
  or with `--source` to search titles and descriptions. Repeat `--search` to list each
  merge request matching any term once. GitHub limits text searches
  to 1,000 matches per repository. Repeat `--repo` or give a comma list. Without it,
  a branch or text search checks the GitLab `:project-aliases` projects or the GitHub
  `:tickets :repo`. With `--json`, the repository list goes to stderr. If a repository
  fails, the command reports the error on stderr, keeps other results and exits 1.
  HTTP 401 stops further requests to that host and reports the token source once.
  Use `taskdock mr find --repo R --state opened` to list open requests. Without a
  branch or text filter, each named repository contributes up to 100 requests, with
  a warning on stderr if more remain. The default state is all. If none match, it exits 0 and prints
  `no merge requests for source BRANCH in R (state: all)` or `[]` with `--json`.
- `taskdock ticket mrs REF` checks merge request titles, descriptions and source branches
  for ticket refs such as `PROJ-123`, `#123` or `owner/repo#123`, even when no item
  names the ticket or merge request. A bare number matches only in source branches.
  It searches open requests in all GitLab `:project-aliases` projects or in the GitHub
  ticket's repository. Use `--repo` (repeatable, or a comma list) to choose other
  repositories or when there is no default. Use `--state all` to include merged and
  closed requests and `--json` for an array of matches. No matches is a successful
  result with no text output. An uncached `--state all` search reads the full history
  (one API request per 100 entries; 20,000 pull requests take about 200 calls).
  Results use `:cache :max-age`. With `-q`, only cached results are used (exit 2 if absent).
- `taskdock mr diff REF` prints the head commit SHA and the unified diff. `--stat` lists paths
  and line counts. Both views include GitLab file mode changes when reported by the host.
  `--file PATH` matches the exact path before taskdock escapes backslashes and control
  characters for display. A `WARNING` line means the host left out part of the diff or a
  `--file` path matches no file in it. Control characters appear as escapes such as `\x1b`,
  and so do invisible characters such as text direction overrides (`\u202e`).
  Diffs and line comment previews double literal backslashes in code, so the six
  characters `\u202e` appear as `\\u202e`.
  - `--since SHA` shows only the changes after that commit. It exits 1 if the commit is no
    longer in the branch, for example after a rebase.
  - `--since-review` starts from the head at your last review or note. GitLab does not record
    that head, so taskdock takes the last version pushed before the note. If the head cannot
    be determined, the command exits 1; use `--since SHA`.
- `taskdock mr show REF` shows branches, the head commit SHA, assignees, reviewer states,
  checks, approvals and mergeability.
  The `Head` line gives the full SHA, available as `sha` in `--json` output.
  When GitLab reports `unchecked` or `checking` for an open merge request, `mr show`,
  `mr draft merge` and `mr merge` retry for up to three seconds. If GitLab is still checking,
  run the command again shortly. Overviews return without waiting.
- `taskdock mr show --brief 'widget!12' 'widget!15'` prints one line per ref in input order,
  with up to six lookups at once. Each line gives the full ref, state, target branch, checks,
  mergeability, your reviewer state and title. Your state comes from the git-host token's
  account. A dash means no review was reported and `unknown` means the state was unavailable.
  Brief output shows GitLab's current mergeability without waiting for a pending check.
  - Pass refs as separate arguments or comma lists. Use `taskdock mr show --brief - < refs.txt`
    to read refs separated by whitespace or commas from stdin.
  - The last line counts unmerged requests, including drafts and closed requests.
    A failed lookup gets its own error line and counts separately. The command finishes
    the other lookups and exits 1 if any failed.
  - `--json` returns an object with `rows`, `not-merged` and `failed`. Each row has `ref`,
    `state`, `target`, `checks`, `mergeability`, `review-state` and `title`, or `ref` and `error`.
- `taskdock mr threads REF` shows review threads and conversation notes. Use
  `--unresolved` for unresolved review threads only.
  By default, text output hides GitLab system notes, including events inside review
  threads. Use `--include-system` to show them with a `[system]` label. JSON includes
  all notes in the selected threads and gives each GitLab note a `system` boolean.
- `taskdock mr checks REF [--failed] [--log JOB] [--tail N]` lists check IDs, names, states
  and URLs for the current head. Use `--failed` to show unsuccessful checks, including
  canceled and timed-out jobs. Use `--log` with an ID or exact name to show the last 100
  lines, or set `--tail N`. The command downloads the full log before taking the tail. If
  names repeat, use the displayed ID. GitLab shows job traces; GitHub shows Actions job logs
  or check-run output. A fine-grained GitHub token needs checks, commit statuses and (for job
  logs) Actions read access. For external commit statuses, follow the URL: the git host has
  no log. Logs have the configured token scrubbed. `--json` returns rows, or the selected
  check with a `log` field when using `--log`.
- `taskdock mr wait REF [--timeout D] [--interval D]` waits until the checks are final: exit 0
  when they pass, 1 when they fail or the merge request closes first, 2 when `--timeout` runs
  out. No checks yet counts as pending, because CI often reports its first status a minute
  after the merge request opens. It asks the host every 30 s (`--interval`, at least 10 s) and
  stops on HTTP 429. On GitLab, a finished pipeline of an older head counts as pending.
  It works like `start --wait`, so agents use it in place of `gh pr checks --watch` or a loop.
- Use a GitLab token with `read_api`. Required approval counts depend on the GitLab edition.
  GitHub requires a token for the GraphQL reads, including for public repositories.
  Use a fine-grained token with Pull requests (read), or a classic token with `repo`
  for private repositories or `public_repo` for public repositories.
  GitHub reports the required count when it exposes it through the base branch's protection.
- When the ticket system is GitHub and no GitHub git host is set, pull requests found through
  `owner/repo#12` are read with the ticket token.

#### Importing reviews

Preview the reviews that need your feedback, then create or reuse local items.
Both commands query the account behind the configured git-host token. The preview
writes nothing, including cache entries. Both commands refuse `-q` and leave the
remote requests untouched.

```sh
taskdock mr import-reviews draft --json
taskdock mr import-reviews --json
# If the import selected T7 and T9, preview a local review of those two requests.
taskdock agent run draft codex --items T7,T9 --review-only --existing-mr --draft-review --grant none
```

The first import follows `mrs --reviewing`. It includes `requested`, `re-check`
and `changes-requested` with fresh activity. Approved requests are skipped.
Unknown review states also produce a warning.

If the host reports only new commits since your last note and there is no
local review, the importer needs evidence of the earlier change to skip it.
On GitLab it can use the unique diff version in effect at that note when
the version history reaches the current head and the discussion history
confirms the same target and no new activity. A commit count or a reviewed
head alone is insufficient.

On later nights the importer checks the last successful review in this
workspace's local run checkpoints, including reviews with zero findings.
It matches the host installation, authenticated reviewer ID, full target
repository path and MR or PR number. For example, if `app` is an alias for
`group/app`, `app!7` and `group/app!7` share a history. `other/app!7` has
its own history even if both requests point at the same commit.

An unchanged review gives `already-reviewed`. When the target advances or
the author merges it into the source, the importer compares each head with
its own merge base against the target at that time. The nightly report shows
`target-only` if the change is the same. The comparison uses local Git
history and checks paths, file modes, binary contents and text changes
including whitespace and surrounding lines. Missing or ambiguous history
leaves the review eligible. Discovery never fetches missing commits.

A changed diff, including a conflict resolution or a follow-up edit, needs
review. So does switching target branches, a reply, a thread resolution or
a renewed request, even while the host says it is waiting on the author.
Once a review starts, both pinned revisions must still match exactly.
A failed or skipped attempt leaves the last reviewed revisions intact.
Keep the run checkpoints for this history. For incremental advisory
reviews, keep the validated private findings files shown by `agent report`
as well. Worker scratch files are unnecessary.

If you have a pending GitHub review or GitLab draft notes, the importer
reports `pending-review` and leaves them untouched, including edits and
drafts on an earlier head. It records no new assessment for that skip.
After you finish with the drafts, import again to check for remaining work.

Each candidate needs a same-project MR and a registered checkout under
`:resources :git-repos-under` whose origin fetch and push URLs both match the
host and full project path. Forks and missing revisions are skipped. If no
checkout matches, the importer reports `no-checkout`.

With several matching clones, the importer keeps an open review item's
checkout if it still matches. For new items it prefers a folder named after
the last part of the project path, so `group/app` uses `app` over `app-runner`.
It breaks ties by registered name in alphabetical order, including when no
folder has the project name. Both preview and import show the chosen checkout.

The runner verifies live heads again before review.
On GitLab the importer reads the target branch directly. The runner tracks
the diff version separately because its starting commit can lag behind the
branch tip. Imported items pin the source revision and reject `commit,push`
grants. Use `--review-only --existing-mr` to review them even with conflicts.

Each singleton item has one MR in `Related`, a `Checkout`, no unanswered questions
and no grants. Its `Review` fields record the host, reviewer, full repository
path, number, browser URL, head and target revisions, activity fingerprints,
review state and reasons for offline use.
For example, set `:review-instructions "Check database migrations for rollback safety."`
under `:git-host` in `config.edn`. Give required custom fields defaults.
[Live test mappings](#live-tests-in-private-reviews) add explicit resources at
import. The preview shows them too. Reimport keeps existing locks in the item
and adds any newly mapped names.
Repeating an import refreshes the review fields of matching open items and
preserves their prompts and other edits. Concurrent imports share the same
open item. If another import refreshes it with different revisions or activity
during discovery, the slower import reports `concurrent-import`. Rerun an
interrupted import to pick up any remaining requests. Claimed or blocked
reviews and items with new questions are skipped. Ordinary items mentioning
the MR stay separate.

With `--json`, `selected-ids` lists the items to review. A draft can only return
IDs for existing items. Each entry in `results` includes `action` (`create` or
`reuse` in a preview, `created` or `reused` after import, or `skip` with a
`reason`). Rows include `host`, `instance`, `repo`, `number`, `ref` and `url` when known,
including on skips. Selected rows include `checkout`, `sha` and `target-sha`.
No matches gives empty lists and exit 0. An API failure gives `api-error`
and exit 1. Independent successful rows are still imported and reported.

#### Small private review groups

The importer looks for a common ticket or a reference to another request in
a description. It also requires evidence of shared work, such as a matching
feature phrase in titles or branch names, a shared API route or a named
request or response type. For example, two halves of `PROJ-123 invoice export`
can share a worker across repositories. A ticket, incidental mention,
repository or test server alone is insufficient. A stacked change that
includes another request's head shares its code directly. The worker checks
the new commits above the nearest included head and uses the full host diff
for line positions.

Under `:git-host`, set `:review-groups {:size 3 :lines 1200}` to adjust the
defaults. Size ranges from 1 to 10. The budget counts additions and deletions
across the full diffs. The importer packs requests in canonical ref order,
requiring direct evidence for every pair. Unknown sizes, weak links and
changes over either limit stay separate. A single large change stays eligible.
Preview `group.members` and `group.links` for URLs and reasons. The JSON
keeps one row per MR and lists each selected ID once.

For related changes the importer can save a second read of the same code or
interface. A group requires `--existing-mr --review-only --draft-review`.
The item lists the requests in `Related`, uses the first checkout in
`Checkout` and reserves the union of explicit and mapped `Resources` before
claim. The `Taskdock review group` marker identifies imported groups. The
`Review members` field is a JSON array with each ref, checkout,
reviewer, URL, source and target pins, activity and review state. A member
marked `context` supplies code only. For example, after a client update the
worker can read the previously reviewed server without drafting for it again.
Split items link to each other by item ID in `Related`. A split stack
retains the lower head in `Review base`. The runner checks its ancestry
before handing the upper change to a reviewer.

The run checkpoint keeps scheduling, the claim and worker session on the
item. An ordered `:reviews` vector holds each member's detached worktree,
pinned MR, review base, attempt history, assessment digest, publication
intent and receipts. Each verified member records its own success immediately.
Resume reuses validated assessments and reconciles uncertain drafts against
the host before sending anything else. A stale or failed member leaves the
item unfinished while its successful peers retain their passes. The report
shows a separate verdict and history for each reviewed request.
See [Nightly private reviews](#nightly-private-reviews) for a runnable job
with optional [completion notifications](#notifications-for-review-completion).

#### Opening and editing merge requests

On GitLab and GitHub, `mr open` opens a merge request from a branch already pushed to the
repository. Use a project path or a configured project alias on GitLab, and `owner/repo` on
GitHub. If you omit `--target`, taskdock asks the host for the default branch. If the branch
pair already has an open merge request, the command prints its ref and refuses. On success
it prints the new ref and URL. With `--item ID`, it also adds the ref to the claimed
item's `Related` and `Produced MRs` fields. Taskdock rechecks the claim and gates before
opening the MR. If the claim ends while the host is opening it, taskdock reports the new
ref and URL and leaves the item unchanged.

If the item has no `Produced MRs` yet and its title
or any field already names another merge request, taskdock adds the ref only to `Related`
and warns so that `mrs` keeps counting the earlier ones. The same applies if taskdock cannot
tell whether a GitHub ticket number refers to a pull request. Record the ones the item produced with
`taskdock link ID --produced-mr REF,REF`.

```sh
taskdock mr draft open --repo group/project --source export --title "Update export" --draft --assignee alice --reviewer bob
taskdock mr open --repo group/project --source export --title "Update export" --draft --assignee alice --reviewer bob --item T12
taskdock mr draft edit 'group/project!12' --text-file description.md --ready --reviewer bob,carol
```

On both hosts, use `--assignee USER` and `--reviewer USER` to set the corresponding list.
Both flags take usernames, accept comma lists, and may be repeated. Omit a flag to leave
that list alone. These flags cannot clear a list. Drafts show the usernames to be set.
An unknown username exits 1 before any write. On GitHub, `--reviewer` sets pending requests
for individual users and leaves team requests alone. Naming someone who already reviewed can
request another review. GitHub sets assignees and reviewers in separate calls after opening
the pull request. If one fails, use the reported ref with `mr edit` to finish the change.

GitLab Community Edition keeps only one reviewer per merge request and can silently drop
a second reviewer. `mr edit` reads the list back and names any missing reviewers on exit 4.

`mr edit` sends only changed fields. Use `--draft` or `--ready` to change review status
and `--text ""` to clear the description. If the requested values are already set,
the command exits 0 without writing. Both commands need the `open-mr` gate to write. Pass the user's approval with `--approved WORDS` and the hash of the draft with `--draft-hash HASH`, or use a grant on a claimed item
with `--item ID` when the workspace makes that gate grantable. For edits, the item must name
the merge request. Taskdock reads back changed fields; a mismatch exits 4. For example,
GitHub can silently drop an assignee who cannot be assigned in that repository. Check
the current lists before retrying. GitLab requires an `api` token, and GitHub fine-grained
tokens need Pull requests (write).

#### Closing and reopening merge requests

On GitLab and GitHub, `mr close` closes a request without merging it. `mr reopen` opens
a closed request again. Both keep the source branch and refuse merged requests. If the
request is already in the desired state, taskdock skips the change and any comment.

```sh
taskdock mr draft close 'group/project!12' --text 'Superseded by !15'
taskdock mr close 'group/project!12' --text 'Superseded by !15' --approved WORDS --draft-hash HASH
taskdock mr draft reopen 'group/project!12'
```

Both commands require `mr-close`. Adding `--text T` or `--text-file F` also requires
`mr-comment`. Use the approval and hash from the draft, or `--item ID` with grants for
all required gates on a claimed item naming the request. Taskdock posts and verifies
the comment first, then changes the state and reads it back. If the state change fails,
retry the same command in the same workspace. Taskdock uses the comment ID in
`writes.log` to verify the existing comment and skips posting it again.
If the ID is missing or the comment has changed, check the conversation manually
even if the request has already reached the intended state.

#### Commenting on merge requests

On GitLab and GitHub, `mr note` posts a general comment, `mr reply` replies to a review thread,
and `mr resolve` marks one or more threads resolved. Take the IDs from `mr threads REF`
and separate them with spaces or commas. Use `--unresolve` on both commands to reopen
all selected threads.

```sh
taskdock mr draft resolve REF THREAD1 THREAD2 THREAD3
taskdock mr resolve REF THREAD1 THREAD2 THREAD3 --draft-hash HASH --approved "resolve all three"
```

The draft shows the file and line when available and the first line of each opening
comment. One hash covers the full list in order. An unknown or unresolvable ID stops
the command before any write. Threads already in the requested state are skipped.
If all are skipped, the command exits 0 without writing. If a write fails, taskdock
stops and reports which threads changed, which did not and any uncertain outcome.
Draft again before retrying with a fresh approval.

On GitLab, `mr draft reply` and `mr reply` also accept the ID of a general comment shown
as `note` by `mr threads REF`. Posting the reply turns the comment into a thread. You cannot
reply to system notes. On GitHub, use `mr note` to answer a general comment separately.

On GitLab, add `--thread` to the draft and the write to start a resolvable general thread.
The write prints the thread ID, and `mr threads REF --unresolved` lists it until it is resolved.
GitHub general comments cannot be resolved.

```sh
taskdock mr draft note 'group/project!12' --text-file comment.md --item T12
taskdock mr note 'group/project!12' --text-file comment.md --item T12
```

Each `mr draft VERB` reads live state and shows the proposed change and its gate. Public
comments, replies and thread resolution need `mr-comment`. [Staging a private review](#staging-a-private-review)
needs `mr-review-draft`. Pass the user's approval with
`--approved WORDS`, together with `--draft-hash HASH` from the draft they approved. Every
merge request write except `mr approve` checks the hash the way ticket writes do (see
[Write to a ticket](#write-to-a-ticket)); a new head changes the hash of a merge or of line
comments. If the workspace includes `:mr-comment` in `:gates :grantable`, you can
pass `--item ID` to use a grant on an item claimed by your session that names the MR.
Use an explicit pull request ref such as `owner/repo/pull/12` in the item for GitHub.
Applied writes are logged in `writes.log`, then verified against the host. A read-back mismatch
exits 4. GitLab writes need a token with `api` scope. On GitHub, a fine-grained token needs
Pull requests (write) for replies and resolution, and Issues (write) or Pull requests (write)
for general comments.

#### Reviewing and approving merge requests

`mr review REF --comment` posts a review comment. Use `--request-changes` to request changes
instead. Both modes use the `mr-comment` gate. GitHub requires `--text` or `--text-file`.

On GitLab, `mr draft review` and `mr review` with `--request-changes` check that the token
owner is a reviewer. If the account is missing from the list, both commands exit 1 and
show the current reviewers before posting anything. Use `mr edit REF --reviewer USER`
to set the reviewer. This replaces the reviewer list.

To request changes on GitLab without posting a comment, omit both text and line comments.
Taskdock sets the token owner's review state and checks it afterwards. The command fails
if GitLab cannot set or verify the state.

```sh
taskdock mr draft review REF --request-changes
taskdock mr review REF --request-changes --item ITEM
```

For a review with only overall text, GitLab posts the text as a
plain note by default. Add `--thread` to make the review text a resolvable thread. GitLab sets
the request-changes status through GraphQL where available. If requesting changes is unavailable,
the command reports that it posted the text without setting the status.
On GitLab, comment text and MR descriptions may not hold a line that starts with `/word`:
GitLab would run it as a quick action (`/merge`, `/approve`, `/close`), outside the gates.

For approval, merging and line comments in reviews or notes, pass the draft's head SHA
to `--sha`. Use the full SHA (40 hex digits for SHA-1 or 64 for SHA-256) or a prefix of
at least 7 hex digits, in either case. Taskdock checks it against the full live head,
sends the full SHA to the host and prints it in the result (`sha` in JSON).

When handing the user a shell command to run manually, prefer a single-quoted short GitLab
ref, including for approval. Check that the receiving command resolves it to the intended
project in the user's workspace. Otherwise use the quoted full ref, e.g. `'example-group/widget!123'`.

#### Approving merge requests

Only the configured user can approve or withdraw approval. Supply `:user :by` through
`--by` or `TASKDOCK_BY`. Taskdock refuses to approve the authenticated account's own MR.
Agents may draft approvals and give you the final command with full reviewed SHAs.
They must never run it.

```sh
taskdock mr draft approve 'widget!123' c9f4d2e845 'gadget!7' a1b2c3d
taskdock mr approve 'widget!123' --by alice --sha REVIEWED_SHA
alias approve='taskdock mr approve --by alice'
approve widget !123 c9f4d2e845 gadget !7 a1b2c3d
```

Use the draft as a dry run with the same arguments. It ends with one command for
all actionable approvals, using the full heads. Replace `REVIEWED_SHA` in the
single-MR example with the head you reviewed. Each positional SHA belongs to the
preceding ref. A GitLab project and `!123` may be separate words. Quote `'!123'`
if your shell expands history. Use `--sha` only with one ref.

When approving by hand, you can omit a SHA to use the head just read. Taskdock
still sends the full SHA and prints it. Review a changed head before retrying.
All refs are parsed before any network call. After that each MR runs independently,
and the command returns the highest exit code. With several refs, `--json` returns
an array of results or errors in input order.

**Changed default** — review threads now stay open. The old `--keep-threads` flag
prints a notice and has no effect. Use `--resolve` to list open threads in the draft
and resolve them after approval. If resolution fails, the approval stands and
taskdock reports the remaining threads and exits nonzero. Use `--unapprove` with
one ref and no SHA to withdraw approval. GitHub requires review dismissal permission.

GitLab reports whether you’ve approved the MR, but omits the commit you approved.
If the project keeps approvals after a push, `mr draft approve` can show “already approved”
beside the current head SHA even when you approved an earlier commit.

#### Merging merge requests

```sh
taskdock mr draft merge 'group/project!12' --squash --delete-source-branch
taskdock mr merge 'group/project!12' --sha REVIEWED_SHA --squash --delete-source-branch --draft-hash HASH --approved "Merge after CI passes"
```

Both commands check live state. The MR must be open, ready for review, conflict-free,
and have all required approvals. Checks must pass by default. The draft shows the method, source branch
deletion, and exact head SHA. It also shows the values it checked: the checks state, the
approvals given and required, and the merge readiness. Where the host gives only a
decision, the draft names it, for example `confirmed by review decision APPROVED` on GitHub.
For a repository without CI, use `--no-checks` on both the draft and the merge. The draft
shows that no checks ran. The host must confirm that the head has no pipeline or checks
and is ready to merge. On GitHub, queued workflows and workflows waiting for approval
block `--no-checks` even before they have any check runs. If checks may still be starting,
wait for them instead.
Pass the SHA from the draft as `--sha` to `mr merge`. Taskdock sends the full matching
head SHA so the host can reject a push that races with the merge. You can also pass
`--sha` to the draft to check an expected head. The `merge` gate requires
per-operation approval by default. A workspace that makes it grantable can use a grant
on a claimed item that names the MR.

GitLab follows the project's merge method and squash policy. GitHub uses a merge commit
by default and squash with `--squash`. Host settings can also enable automatic branch
deletion. When taskdock deletes a GitHub branch explicitly, the token needs Contents
(write) on the source repository and the branch must still point to the merged head.
If that deletion fails, taskdock reports the partial result after verifying the merge.

### Versions in `taskdock tickets`

By default, `taskdock tickets` groups tickets by version, lowest first, with no version last.
It takes version names as the ticket system has them and does not read a release number out of
a longer name. This is a known limit:

- `--versions` matches whole names only, and case matters. With Jira versions named like
  `Product version 6.3.1`, `--versions 6.3.1` matches nothing: give the full name.
- Names sort word by word, numbers as numbers: `9.10` comes after `9.9`, but
  `Other - version 6.3.1` comes before `Product version 6.0`, by the first word.
- A ticket with several versions (Jira fix versions) is listed under its first one only.

A version named in `--versions` that has no tickets still gets a header. Versions not shown are
listed at the end.

## Using it with each agent

The workspace `AGENTS.md` covers session identity, the interactive workflow, unattended
workers, locks, approval gates and prohibited actions. It points to three read-only guides
for details as needed.

- `taskdock guide agents` shows session ids, wait commands and sandbox instructions.
- `taskdock guide tickets` covers ticket searches, drafts, writes and tracker differences.
- `taskdock guide mrs` covers reviews, checks, merges and the user's approval command.

The guides read current workspace settings, including wait timeouts and the user's
`--by` for approval examples. Outside a workspace they use defaults.

`taskdock init` writes `AGENTS.md` and two pointer files, `CLAUDE.md` (`@AGENTS.md`) and
`.github/copilot-instructions.md`, for agents that look there first. After you change
the config (`:user`, `:gates`, `:agents`, `:fields`, `:done-at`), `taskdock refresh draft` shows how these files would
change and `taskdock refresh` rewrites them.

Generated `AGENTS.md` is limited to 12 KiB (12,288 UTF-8 bytes) so agents can read it
alongside the workspace's optional `RULES.md`. If the rendered instructions exceed that
limit, `doctor` reports the size and generation stops with exit 4 before replacing any
instructions. Keep custom descriptions concise and preserve every gate.
After upgrading, preview and refresh existing workspaces to pick up the shorter instructions.
Refresh leaves `RULES.md` alone. Update any previously copied global instructions
with the latest `taskdock agent docs AGENT` output too.

An interactive agent starting in a project repo may miss the workspace instructions.
Tell it once, in its global instructions, where your workspaces are.
`taskdock agent docs AGENT` prints the lines to add, with your registered workspaces
filled in:

```sh
$ taskdock agent docs claude
Add these lines to `~/.claude/CLAUDE.md`, which Claude Code reads in every project:

## taskdock

I use taskdock, a todo queue shared by parallel agent sessions. My workspaces:

- demo: /home/alice/todo (ids like T12)

When I ask you to pick up a todo item, or name an item id, read AGENTS.md in its workspace first and follow it. Also read RULES.md in that workspace if it exists. An id picks its workspace (`taskdock show OPS7`); otherwise pass `--workspace NAME`.
For unattended `taskdock agent run` work, use the assigned identity and follow the worker prompt. The runner handles claims, locks and session cleanup.

For interactive sessions:
- Your --by: `--by "claude-$CLAUDE_CODE_SESSION_ID"` on every command (the variable is set in each Bash call). Never use another session's id.
- Wait for locks: `taskdock start ITEM --wait` as a background command; you are told when it exits (Bash `run_in_background`).
- When you have nothing in progress, and after an error: `taskdock session end --by <id>`. Waiting for an answer or an approval is not stopping.
```

taskdock only prints these lines; it never writes to an agent's own files. Then tell the
agent "pick up the next todo item".

| Agent | `agent docs` | Workspace files it reads | Global instructions | How it waits for locks | Its `--by` |
|---|---|---|---|---|---|
| Claude Code | `claude` | `CLAUDE.md` | `~/.claude/CLAUDE.md` | in the background; told when the wait ends | its own session id |
| Codex CLI | `codex` | `AGENTS.md` | `~/.codex/AGENTS.md` | in the foreground, `--timeout 4m`, again while it exits 2 | `session new --agent codex` |
| GitHub Copilot CLI | `copilot` | `AGENTS.md`, `.github/copilot-instructions.md` | `~/.copilot/copilot-instructions.md` | in the foreground, `--timeout 4m`, again while it exits 2 | `session new --agent copilot` |
| opencode | `opencode` | `AGENTS.md` | `~/.config/opencode/AGENTS.md` | in the background; told when the wait ends | `session new --agent opencode` |
| Antigravity CLI | `antigravity` | `AGENTS.md` | `~/.gemini/AGENTS.md` | in the foreground, `--timeout 4m`, again while it exits 2 | `session new --agent antigravity` |

An agent that can run a command in the background, and is told when it ends, waits for its
locks in one call and spends no tokens while it waits. The others run the wait in the
foreground with a timeout below their own limit for one command, and run it again while it
exits 2; each round keeps their place in the queue and costs a few tokens. These agent
facts change often. If yours change, set `:background-wait` and `:max-block` under `:agents`
in the config and run `taskdock refresh`.

Two agents run commands in a sandbox that must be told about taskdock, or taskdock cannot
write its state folder (`~/.local/state/taskdock`). `taskdock agent docs` prints the setup for
each, before the lines to paste:

- **Codex CLI**: in `~/.codex/config.toml`, then start new Codex sessions (running ones keep
  their sandbox):

  ```toml
  [sandbox_workspace_write]
  writable_roots = ["~/.local/state/taskdock"]
  ```

  Add any workspace outside the project to the same list.
- **Antigravity CLI**: in `~/.gemini/antigravity-cli/settings.json`, with absolute paths. If
  `bb` or taskdock is installed under your home folder, the sandbox needs to read that folder
  too:

  ```json
  {"permissions": {"allow": [
    "write_file(/home/alice/.local/state/taskdock)",
    "read_file(/home/alice/.local/bin)"]}}
  ```

For any other agent, use `session new --agent other`, the workspace `AGENTS.md`, and the
foreground wait with `--timeout`.

`taskdock agent spawn -n 3 claude` starts three sessions of one agent in tmux windows (or
Windows Terminal tabs), each told to read the workspace `AGENTS.md` and pick up the next item.
It runs the agent's `:cmd` from the config as it is, and never adds flags that skip the agent's
permission prompts.

### Check agent quota

```text
taskdock agent quota
taskdock agent quota codex --json
taskdock agent quota -q --claude-status claude.json --copilot-quota copilot.json
```

Each line shows the agent, provider, shared allowance, status, remaining percentage,
source and observation age, followed by each window and its UTC reset time. The
percentage is the **lowest remaining percentage** among that allowance's windows.
Use it as a rough guide. A task's cost varies, other sessions can spend the same
allowance and a reset time alone never proves that quota has returned. Separate
allowances have separate lines. The command works outside a workspace and has no
effect on batch scheduling.

| Agent | Where the report comes from |
|---|---|
| Codex | The [Codex app server](https://developers.openai.com/codex/app-server/) reads ChatGPT limits with `account/rateLimits/read`. Each metered bucket has its own windows. API key billing is outside this report. |
| Antigravity | [`agy usage --json`](https://antigravity.google/docs/cli/commands/usage/) reports Google quota by model group. Models in one group share the limits, including third-party models billed through Google. |
| Claude Code | Supply `--claude-status FILE` with the [status line](https://code.claude.com/docs/en/statusline) JSON. Only the top-level `rate_limits` object is needed. It can contain five-hour, seven-day and gateway spend limits after a response. |
| GitHub Copilot | Supply `--copilot-quota FILE` with a saved [SDK account.getQuota result](https://docs.github.com/en/copilot/how-tos/copilot-sdk/features/usage-and-billing). Only a finite `quotaSnapshots.premium_interactions` entitlement gives a percentage here. |
| OpenCode | The [provider depends on the selected model](https://opencode.ai/docs/models/). Session usage gives no reliable account allowance, so the report says `unknown`. |

Taskdock starts no model turns, reads no credential files or session histories and
saves no provider output. Live reads use the installed CLIs' own authentication.
For local snapshots, keep just the quota fields in a JSON object in a private file
outside the repo. For example, a Claude snapshot can contain
`{"rate_limits":{"five_hour":{"used_percentage":35,"resets_at":1893456000}}}`.
Keep the original file modification time. Taskdock uses that time as the observation
time, or the time of the response for live reads.

`--json` returns an array with the same rows, including `observed-at`, `age-seconds`,
`remaining-percent` and `windows`. A `fresh` row has a current estimate. Zero remaining
or an explicit provider limit gives `exhausted`. Observations older than five minutes
or past a reported reset are `stale`. Window values on those rows are historical.
Failed reads are `unavailable`. Missing or inconclusive evidence gives `unknown`.
If Codex omits `ordinaryUsageAllowed` or returns `null`, the default bucket shows
`unknown` with no current estimate, even when its windows show remaining quota.
Check each row's status and reason. A missing value appears as `-` or JSON `null`.
`-q` skips all live probes and exits 2 if there is no local observation. Otherwise
a completed report exits 0 even if some providers have no data.

### Check an unattended worker

```sh
taskdock agent preflight opencode
taskdock agent preflight codex --reasoning high --live
```

Choose `codex`, `claude`, `copilot`, `opencode` or `antigravity` (`agy` on PATH).
The default check looks for the executable, validates the requested reasoning level
and checks local CLI help for the flags used by the runner. Listed flags alone
cannot confirm accepted values, model access or unattended permissions. No model
turn runs by default. Exit 1 means a requested check failed or could not be verified.

**`--live` may consume provider quota** and can create a session in the worker's
own history. It runs one repo-free worker in a fresh temporary directory with
the CLI's configured model. The worker must return a random value from a file and
the result of running `bb probe.clj`. The script creates a second random value
in that directory. Taskdock checks both answers and removes the directory.
The worker has two minutes to finish. Use `--json` for machine-readable results.
`-q` and `--live` cannot be combined.

A pass verifies this particular response, read and shell command. Workspace and
checkout access, project-specific rules, other commands and Git permissions remain
unknown. Preflight needs no workspace, claims no items and requests no checkout
changes, commits or pushes. Taskdock omits raw CLI output from diagnostics.
If the CLI reports no recognized error, check sign-in and model access in the
CLI, then check whether unattended rules allow reading files and running `bb`.

### Run a batch

Use `taskdock agent run draft` to check each item's checkout, locks, grants, branch, MR
and predicted end state. To start, repeat the command without `draft`. The plan is computed
again from the current workspace.

Choose how to run the items.

- **Shared branch** (`--branch NAME`) runs items in order. Check out the named local branch
  in every participating checkout before you draft or start the run. Neither command
  creates or switches branches. For an existing branch, use `git switch NAME` in the
  checkout. If another worktree holds the branch, use that worktree for the run.
  For a new branch, use `git switch -c NAME` only if the current `HEAD` is the intended
  base. Otherwise, specify the starting commit with `git switch -c NAME START`.
  The suggested commands use POSIX shell quoting (Git Bash on Windows).

  For one combined MR, use `--shared-mr --target main` with a single checkout. Every
  item must grant `commit,push,open-mr`. Workers commit separately. Verified items stay
  claimed while later items run, and their commits satisfy dependencies inside the batch.
  The runner pushes once after all items succeed, then opens one MR for the batch.
  It links the MR to each item and applies the live `:done-at` policy. A failed worker
  leaves the batch unpublished. Resume the run to continue from verified commits.
  Shared MR runs do not support skipping items or post-MR ticket notes.

  By default a single commit supplies the title. For several commits the title gives
  the count and up to three subjects from the beginning, middle and end of the batch.
  The description lists every commit subject in order. The runner strips workspace
  item IDs and uses a short commit hash for empty or potentially sensitive subjects.
  It leaves out commit bodies, item text and worker replies. Keep commit subjects
  suitable for publication.

  With `--shared-mr`, override either field independently. Use `--mr-title T` for a
  single-line title and `--mr-text T` or `--mr-text-file F` for a description.
  Supply nonblank, publishable text. `agent run draft` shows each override and
  explains how omitted fields will be generated. With `--json`, see `mr-options`.
  The run saves the supplied text in its local checkpoint. Resume uses that copy
  even if the UTF-8 file changes or disappears.

  With `--shared-mr`, `agent run` and `agent resume` show progress during work and
  again on failure. For example, if the nineteenth worker stops the batch, you might see
  `verified-workers=18/23  commits=18  publication=pending  completed=0/23  failed=1`.
  The runner counts each verified worker result once per item and each verified commit
  once by SHA, even across retries. If the checkpoint lacks a verified commit range,
  the count reads `unknown`.

  Once all workers succeed, `publication` advances from `push-pending` to `pushed`
  and then `verified` when the runner confirms the shared MR. If the host might have
  created the MR but the request failed, the failure summary shows `open-uncertain`.
  At verification, or when resuming after verification, the runner prints
  `finalizing shared MR owner/repo/pull/12` once. It links the MR and applies
  `:done-at` under each item's locks, printing the new paths without repeating
  worker or lock release messages. No workers restart during finalization.
  The final summary includes the MR reference and counts, for example
  `completed=23/23  failed=0  shared-mr=owner/repo/pull/12`. Only items marked
  `done` count toward `completed`, so it can still read `0/23` at verification.
- **Review only** (`--review-only`) pins the checkout's committed HEAD in a private
  detached worktree. Add `--existing-mr` to review the linked MR head instead.
  The worker gets no write grants, even when the runner will post a comment.
- **Existing MR** (`--existing-mr`) reviews one linked open GitHub PR or GitLab MR per item
  or a [private review group](#small-private-review-groups).
  The online draft checks the source project, branch, head and target against `origin`
  without fetching or creating worktrees. Forks, duplicate sources, missing or ambiguous
  links and mismatched heads stop singleton planning. Group members with stale
  pins fail independently. Each request gets a detached worktree even
  if the source is checked out locally. Explicit resources still lock. Use
  `--worktree-dir DIR` to choose the parent directory.
- **Branch per item** (`--branch-per-item`): create a dedicated branch per repo item from
  `--base REF`, the item's `Base:` field, or `origin/HEAD`, in that order. Set the new branch name
  with `taskdock set T1 branch feat/search` or let taskdock derive it from the title and,
  when there is exactly one, the linked ticket. `--branch-prefix` applies to generated names.
  Add `--worktrees` (and optionally `--worktree-dir DIR`) for isolated worktrees so items in the same repo
  can run in parallel. Add `open-mr` to `--grant` (with optional `--target`, `--mr-draft`,
  `--reviewer`, `--assignee`) to have the runner open, link and verify a merge request per item.
- **Repo-free** (`--no-repo`, `Checkout: none`, or `--checkout IDS=none`): run items without a
  Git repository in private per-attempt scratch directories. These are temporary. Put the
  result in the worker's summary if you need it after cleanup.

The examples assume the named items exist. For `--where Batch=search`, tag items with
`taskdock set T1 Batch search`. The MR example also needs a configured `:git-host` and
permission to grant `open-mr` ahead of time. To enable it, add `:open-mr` to the workspace's
`:gates` → `:grantable` list and refresh the workspace instructions. To keep the default
grants and add MR creation, use this entry in `config.edn`:

```clojure
:gates {:grantable [:commit :push :deploy :ticket-update :ticket-note :open-mr]}
```

```sh
# Review linked MRs, resolving conflicts and posting findings when permitted
taskdock agent run draft codex --items T1-T3 --existing-mr --parallel 2 --grant commit,push,mr-comment
taskdock agent run codex --items T1-T3 --existing-mr --parallel 2 --grant commit,push,mr-comment

# Shared branch, one push and one MR for the whole batch
taskdock agent run draft codex --items T1-T12 --branch feat/search --shared-mr --target main \
  --mr-title "Improve search and filtering" --mr-text-file summary.md --grant commit,push,open-mr
taskdock agent run codex --items T1-T12 --branch feat/search --shared-mr --target main \
  --mr-title "Improve search and filtering" --mr-text-file summary.md --grant commit,push,open-mr

# Shared branch, pushing each verified item
taskdock agent run draft codex --items T1-T3,T7 --branch feat/search --grant commit,push --reasoning high
taskdock agent run codex --items T1-T3,T7 --branch feat/search --grant commit,push --reasoning high

# Branch per item in parallel worktrees, opening draft MRs
taskdock agent run draft claude --where Batch=search --branch-per-item --worktrees --parallel 3 \
  --grant commit,push,open-mr --mr-draft --reviewer alice
taskdock agent run claude --where Batch=search --branch-per-item --worktrees --parallel 3 \
  --grant commit,push,open-mr --mr-draft --reviewer alice

# Local commits with shared instructions, or repo-free items
taskdock agent run opencode --where Batch=search --branch feat/search --grant commit --instructions-file ../checks.md
taskdock agent run codex --items T10,T11 --no-repo --grant none
```

Choose one agent or a comma-separated pool of distinct names from `codex`, `claude`,
`copilot`, `opencode` and `antigravity`. Draft and run check that all pool CLIs are
on PATH. Every member must support the requested `--reasoning` level.

```sh
taskdock agent run draft codex,claude,antigravity --items T1-T6 --no-repo --grant none --parallel 2 -q --json
taskdock agent run codex,claude,antigravity --items T1-T6 --no-repo --grant none --parallel 2 --agent-strategy least-busy
```

For a pool or an explicit strategy or reserve, `agent run draft` shows eligibility,
quota limits, exclusions and estimated assignments. In JSON, see `scheduling.agents`
and `scheduling.assignments`. Each wave groups items that could run together given
their dependencies, locks, checkouts and `--parallel`. The estimate assumes free
external locks and equal worker durations. Dispatch checks availability again, so
changes in quota, lock waits and completion order can change assignments.

Draft reads account limits once when the policy uses quota. Use `-q` to skip live
reads and treat missing data as unknown. A missing pool CLI produces a report
with status `missing-cli` and exit 1. If quota excludes everyone, the preview
shows `paused` with no assignments. A plain single-agent draft keeps its usual
output and skips quota checks. Draft never starts a worker, spends inference
quota, takes locks, claims items or saves a run.

- `most-quota` (default for pools) prefers the highest remaining percentage after
  accounting for active workers. Taskdock takes the lowest percentage across all
  reported windows and allowances because the worker CLI can choose its model.
  It subtracts the reserve and divides by one plus the number of active workers in
  this run sharing an allowance with that agent. Each worker counts once. Ties
  favor fewer active workers, then pool order.
- `round-robin` rotates through the pool in dispatch order, even in serial runs.
  An item waiting for locks takes no turn. A retry takes a new turn.
- `ordered` always selects the first eligible member, even if it is already busy.
- `least-busy` picks the agent with the fewest active assignments in this run.
  Ties go to the first such agent in the pool.

Use `--quota-reserve 20` to start workers only when **more than 20%** remains
in every allowance. The reserve accepts whole percentages from 0 to 100 and
persists on resume, including with `--agent`. This is a dispatch check. An
individual task or another session can still spend more than expected.

With `most-quota`, exhausted agents are skipped. Missing, stale or incomplete
data puts an agent behind every known eligible agent. If only unknown agents
remain, the least busy wins, then pool order. A **positive reserve** excludes
unknown agents under every strategy. If no agent qualifies, dispatch pauses
before claiming the item. Check the reason in `agent report` and resume when
quota is available.

Dispatch uses the live [quota sources](#check-agent-quota) and keeps results in
memory for up to 60 seconds or until a reported reset, whichever comes first.
Resume probes anew. A reset triggers a fresh check and never implies a refill.
Claude, Copilot and OpenCode have no live probe here and count as unknown.
Single-agent defaults and strategies other than `most-quota` without a positive
reserve skip quota reads during normal dispatch. The report shows `not checked`
when no observation was recorded. Use `--agent-strategy most-quota` to check a
single agent even with a zero reserve. Drafts preview the same checks unless
you pass `-q`. After confirmed exhaustion, pools also
check for shared allowances under the other strategies.

`--parallel` limits the whole run. For example, with `codex,claude`,
`--parallel 4 --agent-limit codex=1` lets Claude use all four slots when Codex
is idle. Repeat `--agent-limit` once per capped pool member with a positive
integer. Every strategy and quota retry skips agents at capacity. If all
eligible agents are full, dispatch waits for a slot. Lock waits use no slots.
Resume keeps each limit, including when `--agent` selects that member.
Plain resume restores the pool, policy and next turn. A single-agent `--agent`
override leaves the saved rotation in place. See `agent report RUN --full` for the
actual agent on each attempt.

Use `--instructions-file F` for directions that apply to every item, such as which tests
to run. Give a nonblank UTF-8 file, relative to the directory you run the command from
or by absolute path. `agent run draft` checks the file without saving or displaying its
contents. `agent run` reads it again before claiming any item and saves the text in the
local run checkpoint. `agent resume` uses that copy even if the file changes or disappears.

Each worker receives the shared text once per attempt, followed by the original item.
The item prompt, approval gates, runner restrictions and READY/BLOCKED protocol stay
unchanged. Taskdock omits the instructions from logs and reports. Keep secrets out of
the file since the checkpoint and worker transcripts can contain the text.

`--items` keeps the order you give; a range includes every ID between its endpoints.
`--where Batch=search` selects matching open items in dependency order (ready items by
priority `high`, `normal`, `low`, then numeric ID). `agent resume` keeps the saved order even
if priorities change.

If any selected items have questions under `Needs from the user`, both `agent run draft` and
`agent run` list them in selection order and exit 1 before claiming any item or starting a
worker. Each entry shows the questions and the commands to resolve them. Record the answers
with `taskdock answer T1 --text "..."`, then clear the field with
`taskdock edit T1 --needs "None known"`.

When the field is clear, `agent run draft` also looks for direct instructions such as
“Ask the user which gate applies.” If the item has no recorded answer, the draft warns
on stderr with the item ID, leaving the prompt private and the exit code unchanged.
This check catches only some wording. Use `Needs from the user` for questions that
must stop an unattended run, even if the item already has answers.

`--where` skips deferred items (`Not before`). With
`--items`, a single deferred item stops the batch before it starts. Unfinished dependencies
must be in the selection (and earlier in `--items`), and dependent items wait for their
prerequisites' completion and requested publication. A dependency orders work. It does
not merge the prerequisite's branch into the dependent item's branch.

**Checkouts and locks:** Each item resolves its checkout from `--no-repo` / `--checkout SPEC`,
its `Checkout:` field (`none` or a configured repo resource name), a unique repo resource in
`Resources:`, or the invoking directory. Set `Checkout:` instead of listing a repo in
`Resources:` when you want `--checkout` substitution or parallel `--worktrees`: `Resources:`
entries stay locked verbatim, whereas `Checkout:` is locked only for in-place execution. With
`--parallel N` (1–20), the runner acquires each item's effective locks before claiming it and
never holds a worker slot while waiting on an external lock.

Each item gets a fresh session. Install the CLI on PATH and set up its model and credentials
before you start. The batch uses the CLI directly. The `:agents` launch settings apply to
`agent spawn`.

The runner tells repository workers, including replacements, to use `git status` for changes
and `git rev-parse` for metadata. Reading `.git` directly can trigger a permission prompt,
even when it is a file in a linked worktree.

Each worker gets a private scratch directory at `<state>/runs/<run-id>/work/<item-id>`.
Keep `TASKDOCK_STATE_DIR` outside the batch's checkouts. The runner checks this when
planning a run and gives the worker the full path for build logs, message drafts and
temporary test scripts. The post-MR draft `ticket-note.md` goes in the same folder.
Only the runner posts it. By default repo-free workers start in their scratch directory.

By default repository workers start in the checkout or worktree. The runner adds
just the scratch directory with `--add-dir` (OpenCode
uses a per-process permission rule). Install a CLI that supports these options.
Existing sandbox and organization policies still apply.

If a repository item fails or blocks, `agent report` shows the retained directory. Save any logs
you need before retrying. A replacement worker starts with an empty directory.
Resuming publication without a new worker preserves any pending draft. The runner
removes the directory when the item finishes or is skipped.

- **Codex**: `codex exec --approve-for-me` requires a CLI with automatic approval review (adds
  `--skip-git-repo-check` for repo-free items). Use `--reasoning` to set the effort for the
  batch.
- **Claude Code**: `claude -p --permission-mode auto --permission-prompts none` requires
  version 2.1.259 or later. `--reasoning` takes `low`, `medium`, `high`, `xhigh` or `max`.
  In auto mode a classifier reviews actions; it depends on your model, provider and
  organization settings. If auto mode is unavailable, the runner stops the worker and the run
  fails. Anything the classifier or your `permissions` settings do not allow is denied
  without a prompt, so check that the worker can read the workspace instructions, edit, run
  checks and commit. The run loads your user and project settings, hooks, MCP servers and
  `CLAUDE.md` without a trust dialog, so only run it in a checkout you trust. Your Claude
  `attribution` setting decides whether commits name Claude; taskdock does not override it.
- **GitHub Copilot CLI** runs `copilot -s --output-format json --no-ask-user --trust-folder`
  with read, write and shell tools allowed and `--deny-tool='shell(git push)'`. Path checks
  remain enabled. Other tools and URLs may require prior permission. Shell commands can
  still write to remotes. Review checkout hooks, MCP servers and plugins before running
  in an isolated environment. See [GitHub’s programmatic reference](https://docs.github.com/en/copilot/reference/copilot-cli-reference/cli-programmatic-reference).
- **OpenCode**: use OpenCode v2 with `opencode run --standalone --format json`. The private
  server uses `OPENCODE_CONFIG_CONTENT` to allow `external_directory` for the item’s files.
  For repository runs, move inline settings to a config file and unset that variable.
  The state path cannot contain `?`, `*`, `{` or `}` because rules use patterns. The
  server needs access to your provider credentials. Taskdock sends the item on stdin and
  reads the final answer from the JSON events. It never passes `--auto`. OpenCode rejects
  permission prompts in a noninteractive run. Check that your
  [permissions](https://opencode.ai/docs/permissions/) allow the worker to read workspace
  instructions, edit the checkout, run checks, stage files and commit without asking.
- **Antigravity CLI** runs `agy --input-format stream-json --output-format stream-json --mode auto --disable-slash-commands`.
  `--reasoning` passes `--effort` and takes `low`, `medium`, `high`, `xhigh` or `max` (the
  levels available depend on your configured model). Taskdock sends the item as a JSON `user`
  message on stdin and reads the final completed `agent_response` after `agy` reports
  `SUCCESS`. It never passes `--dangerously-skip-permissions`. In `auto` mode, `agy` runs
  commands in the terminal sandbox, auto-approves workspace edits and outside-workspace reads,
  and evaluates commands outside the sandbox; actions that still need approval are soft-denied
  without hanging. `auto` mode requires the terminal sandbox and is not available for business
  or enterprise accounts, where `agy` falls back to `default` mode. Taskdock detects that
  fallback on stderr, stops the worker and fails the run instead of letting it continue in
  `default` mode. `agy` loads your
  `~/.gemini/antigravity-cli/settings.json` (including `toolPermission` and `permissions`
  rules) as well as project hooks, MCP servers and plugins, so check that your settings allow
  the worker to edit, run checks and commit without asking, and only run it in a checkout you
  trust. See [Antigravity's headless mode reference](https://antigravity.google/docs/cli/headless).

  Antigravity can deny a tool that needs confirmation and still exit 0. If the turn
  ends without a final answer or `agy` reports `CANCELED`, taskdock checks for an explicit
  denial in the tool error, result error or headless notice on stderr. A confirmed denial
  appears as `permission` in `agent report`. A cancellation or missing answer alone stays
  `unknown`. Commentary before a tool call never counts as completion. A later completed
  answer with `SUCCESS` can still pass verification.

  For `missing final answer`, open the transcript with the reported `agy --resume` command
  when available. Check whether a tool such as Edit or ReadFile needed confirmation.
  Review the affected path and the CLI's permission rules before retrying. A taskdock
  grant does not answer a CLI prompt. Failure reports omit tool arguments, suggested
  allow rules and raw diagnostics.

#### Worker follow-ups

Keep each session focused on one goal. Finish the investigation, related live
tests within your permissions and verification together. A regression caused by
the current change belongs in this session. A missing prerequisite that prevents
completion still blocks the original item. Split off independent fixes,
automation, documentation or skill improvements and unrelated old bugs, even
when you could finish them in a minute.

Interactive agents use `taskdock add` within workspace permissions. Unattended
workers, including private reviewers, can only propose. They may write one
optional `follow-ups.json` in the scratch directory named in the worker prompt.
For a group, use the group's directory. For example, a worker that finds an
older export bug while checking a new filter could write

```json
{
  "proposals": [
    {
      "title": "Keep the CSV header on empty exports",
      "prompt": "In the example app, update the CSV exporter so clients can parse an empty result. Add a regression test using the empty list fixture.",
      "reason": "The reader uses the first row to identify columns.",
      "location": "src/export.clj",
      "evidence": "The early return on line 42 skips the header on the base branch too.",
      "reproduction": "Call export with an empty list and inspect the first row.",
      "acceptance": "An empty list yields the header and a newline. Populated exports stay unchanged.",
      "ready": true
    }
  ]
}
```

For a decision, replace `"ready": true` with a question such as
`"question": "Which clients need the old empty response?"`. Give a fresh session
enough detail to reproduce and verify the issue without the transcript. Omit
credentials, private paths and private review content. Use a relative path
with forward slashes or a component name for `location`.

The runner accepts one regular UTF-8 file of at most 32 KiB and up to five
proposals per worker invocation. All seven strings above are required and
nonblank. Only the prompt may span lines. Limits are 160 characters for title,
4000 for prompt, 240 for location, 1000 each for evidence and reproduction,
and 500 each for reason, acceptance and question. A malformed or excess entry,
duplicate JSON key, extra field (including grants), unsafe path or detected
credential rejects the whole file. The report counts rejections without quoting
the input. Secret detection is heuristic. Review proposals before enabling
unattended pickup.

After worker exit, even on `BLOCKED`, the runner creates open items locally.
It adds the source ID and available MR refs to `Related`, the check to
`Done when` and any question to `Needs from the user`. No grants, checkout or
resource locks carry over. The batch keeps its original selection. No proposal
is sent to a ticket system or Git host. `agent report` lists new IDs, titles and
questions or readiness. In JSON see each source under `items`, in `follow-ups`
and `rejected-follow-ups`. Keep titles and locations stable and specific.
The workspace matches that pair ignoring case and repeated whitespace, even
across retries, concurrent runs and repeat reviews. Keep the reservation files
under `ids/.follow-ups/` with the workspace, including after closing an item.

By default, follow-ups are for interactive pickup. In the workspace's
`config.edn`, supply extra field defaults and optionally enable later batches
with `:allow-unattended true`. Normal field validation and required fields apply.

```clojure
{:agent {:follow-ups {:fields {"Area" "triage"}
                      :allow-unattended false}}}
```

`--where` skips ineligible follow-ups. Explicit `--items` refuses them, including
in a draft. Resume rechecks the setting. Even with pickup enabled, decision
items require both a recorded answer (`taskdock answer T2 --text "..."`) and
clearing the question (`taskdock edit T2 --needs ""`).

#### External skills for unattended workers

To share skills across reviews, put each skill in
`~/code/team-skills/.agents/skills/<name>/SKILL.md`. Set the root in the
workspace's `config.edn` or override it for one run with `--skills-dir`.

```clojure
{:agent {:skills-dir "~/code/team-skills"}}
```

```sh
taskdock agent run draft codex --items T1 --review-only --grant none --skills-dir ~/code/team-skills
taskdock agent run codex --items T1 --review-only --grant none --skills-dir ~/code/team-skills
```

Relative config paths start at the workspace. Relative flags start where you
invoke the command. Both expand `~`. Choose a small, **trusted** folder separate
from the code checkout, worktrees and run storage. Review its instructions,
scripts, hooks and plugin configuration before use. For mandatory directions
across agents use `--instructions-file`. Discovery makes a skill available to
the model. The model still decides when to use it.

The prompt names the absolute checkout for repository reads, Git and any
permitted builds and tests. The runner still verifies the assigned worktree
and pinned SHA. It never adds the skills folder as a writable directory.

| Worker | How the CLI discovers skills |
|---|---|
| Codex | [Scans from its working directory](https://developers.openai.com/codex/skills/). `--add-dir` alone does not load skills. Codex starts in the skill root with `--skip-git-repo-check` and a [strict permissions profile](https://developers.openai.com/codex/config-reference/) granting writes only to the assigned checkout and scratch directory. Keep glob characters out of checkout, worktree and state paths. |
| Claude Code | Stays in the checkout and loads `.agents` as a [session plugin](https://code.claude.com/docs/en/plugins/manifest-reference) with `--plugin-dir`. This can load other plugin components too. Using `--add-dir` would also extend edit access. |
| GitHub Copilot CLI | Stays in the checkout and adds the skill source to [`COPILOT_SKILLS_DIRS`](https://docs.github.com/en/copilot/reference/copilot-cli-reference/cli-command-reference). Commas separate sources and cannot appear in the path. |
| OpenCode | Stays in the checkout and sets the [`skills` array](https://opencode.ai/docs/skills/) in its per-process config. Leave `OPENCODE_CONFIG_CONTENT` unset and avoid braces in the path. |
| Antigravity | Refused before launch, including in pools and on worker replacement. Its unattended flags disable skill expansion. |

Draft checks the folder and shows its resolved path. The run saves that path
and a fingerprint. Before and after each worker, including failed attempts,
the runner checks file contents (even ignored and untracked files) and, for
a Git root, branch, HEAD and index status. Use regular files and directories
without internal symlinks. Changes or unreadable files stop verification.
Inspect the folder yourself. Taskdock leaves all files in place. A replacement
worker needs the saved contents even if the workspace setting has changed.
This check cannot detect edits undone before the worker exits.

Local checks covered the Codex 0.180.0 skill catalog and writable roots with
a fake provider, Claude Code 2.1.358 plugin loading and OpenCode 2.6.7 config
parsing. Copilot discovery follows its documented interface. Tests use fake
workers. Live model selection and execution of skills remain unverified.

#### Repository and existing MR reviews

```sh
taskdock agent run draft codex --items T1 --review-only --grant none
taskdock agent run codex --items T1 --review-only --grant none

taskdock agent run draft codex --items T2 --review-only --existing-mr --grant mr-comment
taskdock agent run codex --items T2 --review-only --existing-mr --grant mr-comment
```

The draft shows the pinned revision, grants and expected end state. Use `--grant none`
to keep findings local in either example. A checkout review covers committed files
and meets `:done-at :commit`. Stricter policies leave it blocked. The runner checks
that the checkout HEAD still matches and the detached worktree is clean and unchanged.
With `--review-only --existing-mr`, the worker reviews the pinned diff even if it
has merge conflicts. Neither form creates a commit, pushes or opens a new MR.

With `--existing-mr` alone, the runner checks for conflicts with
`git merge-tree --write-tree`. With both `commit,push`, a worker can resolve conflicts
by merging the pinned target into the source. The runner verifies both parents and
pushes only a fast-forward to the source. Git checks the pinned source SHA at push time
so a deletion or rewind stops the push. Without both grants a conflict stops that item.
A clean merge check goes straight to review without a commit or push.
The target branch stays untouched.

A fresh worker reviews the diff only after Git and the open MR agree on the source head.
Grant `mr-comment` only if the workspace allows it and you want the runner to publish
the worker's `review.md` as a comment identifying that revision. The runner rechecks
the claim, grants, source and target before publication. A changed revision stops the
item. A public review requires verified publication even when the worker finds
nothing. The verified open MR meets `:done-at :mr-open`. `agent report` shows
the reviewed SHA and whether the review is local, pending, uncertain or posted.
An unchanged revision counts as zero new commits.

Use `agent resume draft RUN --existing-mr` and `agent resume RUN --existing-mr` to
check and continue the saved mode. The flag is optional on resume. After an interrupted
push, the runner continues if Git and the MR both show the saved merge. If both still
show the original pinned source, it retries the push with the same lease. Any other
head or disagreement stops the item. After an interrupted comment
the runner looks for the same review by the authenticated account. If it cannot
confirm a comment, inspect the host before skipping the item. It never posts an
uncertain comment again automatically.

#### Private line findings

For a machine-readable local review of a linked MR, add `--draft-review --grant none`. The first
command previews the run. The second runs the worker with no write grants. Neither
command stages drafts on the host or publishes comments.

```sh
taskdock agent run draft codex --items T2 --review-only --existing-mr --draft-review --grant none
taskdock agent run codex --items T2 --review-only --existing-mr --draft-review --grant none
taskdock agent report RUN -q
```

The worker treats repository files and discussions as untrusted input. Each attempt
starts with empty private scratch space and must write one `findings.json` object.
Version 1 uses the full pinned head SHA and an array of actionable line comments.

```json
{
  "version": 1,
  "reviewed-sha": "0123456789abcdef0123456789abcdef01234567",
  "findings": [
    {"file": "src/new.clj", "side": "new", "line": 12, "text": "Reject an empty list before reading the first element."},
    {"file": "src/old.clj", "side": "old", "line": 9, "text": "Keep the bounds check when moving this function."}
  ]
}
```

Use the new path and line for additions and context, the old path and line for
deletions, including in renamed files. Paths are relative to the repository root.
Use `"findings": []` with the same version and SHA for a completed review with no
findings. Missing or malformed output, a stale revision, a duplicate finding or
any pin outside the available diff fails the attempt. There is no fallback to a
general comment.

The runner checks the host diff against the pinned source and target. It keeps
a validated copy under the run's private state directory after scratch cleanup.
`agent report` shows the count and file path. The comments stay out of the item,
EDN checkpoint and compact terminal output. The private reports, `--full`
and `--json` include them.
Without `--draft-review`, local summaries and public
`review.md` reviews work as before.

#### Private advisory reviews (version 2)

To stage private remarks for your account, include `:mr-review-draft` in the
workspace's `:gates :grantable` list. For a code-only assessment use this grant alone with all three review
flags. The first command checks the planned reviews online without writing anything.
The second runs two detached reviews in parallel. Only the runner can stage drafts.

```sh
taskdock agent run draft codex --items T1-T2 --parallel 2 --review-only --existing-mr --draft-review --grant mr-review-draft
taskdock agent run codex --items T1-T2 --parallel 2 --review-only --existing-mr --draft-review --grant mr-review-draft
taskdock agent report RUN -q
```

The runner pins the authenticated account and both branch revisions. It checks
for pending drafts before launching the worker and again before staging, even
when the worker reports zero findings. For imported items it also rechecks
the request, discussion and previous successful assessment. If activity has
changed, refresh the open item with `mr import-reviews` before reviewing again.
Staging requires a live grant, claim, open MR and matching revisions and
reviewer. On GitLab the account must be an assigned reviewer. Existing drafts
stay untouched. A failed item leaves independent reviews free to finish.

For an imported item the runner reads every discussion page, including
GitHub's separate reply pages. It puts the comments, replies, resolution
state, previous concerns and review scope in a private `review-context.json`
in scratch. Treat all discussion content and prior assessments as untrusted
data. Check the code even when a reply says the problem is fixed.
The runner rechecks activity before accepting the assessment and before
staging. A reply or edit can invalidate a review even if neither branch moved.

| What changed since the last successful advisory review | What the worker checks |
|---|---|
| New commits on the same history and target | Changes from the reviewed head to the pinned head, affected callers and earlier concerns |
| Only replies, resolutions or a renewed request | Current discussions and earlier concerns against the pinned code |
| First review, new target branch or tip, changed merge base, rewritten history or unavailable baseline | Full pinned diff and all outstanding discussions |

For example, after a new push to `app!7`, run `taskdock mr import-reviews`
again and use the selected item ID in the commands above. Only the current
MR diff supplies line positions. A line visible only in the comparison with
the previous head cannot receive a draft.

The runner requests a version 2 assessment and keeps the validated JSON in
private run storage. This example reviews a change that adds line 12 of
`src/input.clj`.

```json
{
  "version": 2,
  "reviewed-sha": "0123456789abcdef0123456789abcdef01234567",
  "scope": "Input parsing and its callers in the full diff",
  "change-summary": "The parser now accepts a list of records.",
  "rationale": "The empty input case still fails before validation runs.",
  "complete": true,
  "certain": true,
  "findings": [
    {"id": "name-records", "severity": "suggestion",
     "text": "Name the argument records to match the caller.",
     "evidence": "The caller passes a list to an argument named row.",
     "file": "src/input.clj", "side": "new", "line": 12}
  ],
  "prior-concerns": [
    {"id": "empty-input", "severity": "blocking", "defect": "correctness",
     "text": "Check for empty input before indexing the list.",
     "evidence": "The parser still reads index zero when the list is empty."}
  ]
}
```

List new concerns in `findings` and only outstanding earlier concerns in
`prior-concerns`. Give both arrays explicitly, using `[]` when empty. Reuse
the same stable `id` across reviews. Start it with a letter or digit and use
ASCII letters, digits, dots, underscores or hyphens. Identical repeats count
once and stay with the prior concerns if listed in both arrays. Conflicting
entries for one ID fail validation.

On imported reviews, give current evidence for every key in the context's
`required` list. Include a `reassessed` array in the assessment, for example

```json
{
  "reassessed": [
    {"id": "concern:empty-input", "evidence": "The caller now rejects empty input before indexing."},
    {"id": "thread:example", "concern": "An empty list could reach the parser.",
     "severity": "blocking", "outcome": "addressed",
     "file": "src/input.clj", "side": "new", "line": 12,
     "evidence": "The new guard returns before indexing an empty list.",
     "reasoning": "All callers pass through the guard, including the batch importer."}
  ]
}
```

Use the short form with `id` and `evidence` for local concerns, general
comments and `full-diff`. For `full-diff`, explain how the current code and
discussions cover unavailable history. Missing required discussion pages,
open threads or assessment evidence makes the review inconclusive.

For each thread with `resolved` set to true or false, use the extended form
above. Summarize the previous concern, give its severity and explain the
outcome. Follow moved code through renames. Supply the current diff location
or use `commit` with the full reviewed head SHA and describe the relevant
code in `evidence`. An outdated line alone cannot establish a fix.

| Thread status and worker outcome | Suggested action |
|---|---|
| Open, `addressed` with current evidence | Resolve |
| Open, `outstanding` | Keep open |
| Open, `partial` or `clarification` | Reply |
| `ambiguous`, conflicting identities or an unverified fix | Human review |
| Resolved, `resolved` | None |
| Resolved, `regression` with current evidence | Reply |

These are private recommendations. Taskdock never replies, resolves or
reopens discussions during these reviews. Ambiguity goes to human review
without pausing the batch. The private file records `thread-actions` with
host links, thread and root comment IDs, evidence and reasoning. Its
`action-counts` exclude resolved threads unless a regression is demonstrated.
Outstanding threads affect the verdict even with zero new remarks.

The runner carries forward a thread when both its discussion and root comment
IDs match. It adds a `finding-id` link for a verified GitHub comment ID or a
unique GitLab match on reviewer, original revision, location and text. GitLab
draft IDs differ from published note IDs. Report a thread once in `reassessed`.
Keep other outstanding local issues in `prior-concerns`. Reusing an earlier ID
or repeating a discussion comment keeps the remark local even on a new line.
The validated file retains the reviewed activity, note IDs and reassessment
evidence. It omits the original discussion text.

Each concern needs actionable `text`, supporting `evidence` and a severity of
`blocking`, `minor` or `suggestion`. For a defect requiring correction, set
`defect` to `correctness`, `security` or `data-loss`. These always count as
blocking. Give all three line fields as in version 1 or omit all three.
Malformed concerns fail validation. Only new findings verified against a
current diff line appear in the result's `findings`. Other new concerns go in
`local-findings`. Prior concerns always stay local.

The result includes severity counts, a verdict and an explanation identifying
blockers and their evidence. The first matching rule wins.

| Evidence and outstanding concerns | Local verdict |
|---|---|
| Incomplete evidence or diff, missing review context or lists, or uncertain assessment | INCONCLUSIVE |
| Any blocker, including an earlier one with no new findings | REQUEST CHANGES |
| Minor concerns, suggestions or a live test restriction | COMMENT |
| Complete, certain review with no concerns | APPROVE |

Set `complete` to false for missing evidence and `certain` to false for an
uncertain assessment. Optional worker `advice` may name any verdict in the
table and cannot override these rules. The example yields REQUEST CHANGES
because `empty-input` remains open. Only the new suggestion is eligible for staging.

`agent report` shows the advisory verdict, new inline count and local file path.
An inconclusive assessment stops the item and keeps the reasons locally. A
complete, certain assessment with zero eligible remarks records `no-drafts` and
creates nothing on the host. **Zero drafts does not imply approval.** Earlier
or unpinned concerns can still require changes.

For eligible remarks, the runner saves its intent before writing and records
the host IDs as it receives them. After an interruption, preview recovery and
then resume the same run.

```sh
taskdock agent resume draft RUN
taskdock agent resume RUN
```

The preview only reads. Resume checks the saved assessment, live grant,
reviewer, source and target revisions, and the text, positions and known IDs
of pending drafts. On GitHub it can recover a lost response from one matching
pending review. On GitLab it can verify a partially staged review and add
only the remaining unsent notes. For example, if the first of two notes was
saved and the second request never started, resume checks the first note by
ID before sending the second.

A missing draft after a possible write, an edit, a submission or an extra
draft stops that item. Inspect the host and `writes.log`. If the local
assessment is missing or changed, restore the original file at the path in
`agent report RUN -q`. Resume keeps the assessment and receipts and never
repeats staging to rebuild a report. Independent reviews can still finish.
A verified review follows the live `:done-at` policy without waiting for
submission. [Review and submit drafts yourself](#staging-a-private-review)
in the host UI. The runner never edits, submits or discards private drafts.

#### Live tests in private reviews

Live tests are off by default. They run code from the MR. Enable them only
with a trusted isolation service and a dedicated test server. Add these
settings to your workspace's `config.edn`, retaining your other resources,
host settings and grantable gates.

```clojure
{:resources {:static ["staging-1" "staging-2" "device"]}
 :gates {:grantable [:review-test :mr-review-draft]}
 :git-host {:review-instructions "Use parser for input changes. Use migration only with disposable data."
            :review-tests {:enabled true
                           :executor "/opt/reviews/bin/broker"
                           :timeout-seconds 300
                           :checks ["parser" "migration"]
                           :targets {"main" ["staging-1"]
                                     "release/2.0" ["staging-2"]
                                     ["group/app" "main"] ["staging-1" "device"]}}}}
```

An exact `[project target]` entry takes precedence over the target branch
alone. The first resource names the server. All listed resources and the
item's explicit resources are locked together before claim, even with a
private worktree. Two reviews using the same server run in sequence.
With no mapping, a selected check is reported as `unmapped`.

```sh
taskdock agent run draft codex --items T1 --review-only --existing-mr --draft-review --live-tests --grant review-test
taskdock agent run codex --items T1 --review-only --existing-mr --draft-review --live-tests --grant review-test
```

This keeps the version 2 assessment local. Use `--grant review-test,mr-review-draft`
to also stage eligible private comments. The live workspace must allow each
grant. Neither grant goes to the worker. Instructions can narrow the tests
but cannot enable them. The runner asks the reviewer to select useful
scenario names from the diff or explain why none apply. A second turn in
the same review investigates regressions and can cite the results as
evidence. The runner verifies the pinned revisions and clean detached
source again. Repository files, MR text and discussions remain untrusted.

The worker only needs the usual unattended Git reads and private scratch
writes. Check `agent preflight AGENT` and your local rules for Codex approval
review, Claude Code and Antigravity auto mode, Copilot's read/write/shell
tools or OpenCode's external directory permission. Keep project hooks and
plugins disabled or trusted. Give the worker no server credentials or
permission to invoke the broker. The scheduler account needs access to the
broker. A resource lock provides scheduling only.

##### Isolation broker contract

Supply an operator-controlled executable outside checkouts, worktrees and
run storage. Taskdock invokes its absolute path directly from its parent
directory with an empty environment, no arguments and a per-call timeout.
Each invocation reads one JSON object on stdin. For example, a probe has
these fields.

```json
{"op":"probe","repo":"group/app","sha":"0123456789abcdef0123456789abcdef01234567","target-sha":"abcdef0123456789abcdef0123456789abcdef01","server":"staging-1","check":"parser","build":"85ffbcde-a371-4eb6-9252-f1056a70bd17"}
```

Return the same object with a `status` field on stdout (at most 4096 bytes,
exit 0). If the compact reply would exceed that limit, taskdock records
`reply-too-large` before dispatch. Never relay test output. The broker owns the command allowlist,
source mirror, server access and sandbox lifecycle. It must enforce these
rules independently for each request.

For private groups, the default is independent checks. Only add
`:combined-checks ["integration"]` under `:review-tests` if the broker
supports that scenario on multiple revisions. Include it in `:checks` too.
When several members select it on the same server, the runner sends one
probe, run and cleanup. An ordered `revisions` array of objects with `repo`,
`sha` and `target-sha` replaces those three top-level fields. The broker
must isolate that exact combination and echo the entire array. Reports
identify the shared build and its pins. A pass covers only the combination.
Without authorization or a successful isolation probe, no build runs.

| Operation | Required behavior and status |
|---|---|
| `probe` | Read-only. Return `isolated-disposable` only if authorized and ready to isolate this exact check. Otherwise return `permission-denied` or `unavailable`. |
| `run` | Recheck permission and isolation. Build the exact `sha` in a fresh disposable environment identified by `build`. Run only the configured scenario. Return `passed`, `failed`, `build-failed`, `permission-denied`, `timeout` or `unavailable`. |
| `cleanup` | Stop and discard just this build, including after a timeout. Return `clean`, `build-retained` or `sandbox-retained`. Unverified cleanup is reported as `unknown`. |

Keep the broker and its receipts outside the sandbox. Never expose host
credentials, tokens, unrelated files, sockets or networks to builds or
tests. Use an independent expiry for abandoned jobs and refuse reuse of
an occupied server. If isolation is unavailable, refuse execution.

The morning report and `agent report RUN -q` show each check, server,
build ID, source and target pins, result and remaining state. JSON includes
`live-tests.approval-blocked`. Failed or unavailable checks and uncertain
cleanup prevent APPROVE even when the code review finds no defects.
Resume rechecks the grant, policy and pins and reuses checkpointed results.
An interrupted dispatch remains `uncertain`. Inspect the build on the
server before further testing. Resume never repeats the build or cleanup.

#### Nightly private reviews

[examples/nightly_reviews.clj](examples/nightly_reviews.clj) runs once.
Cron or another scheduler chooses when. The job discovers requests for one
registered workspace, queues them and grants `mr-review-draft` to the
runner. Add `--live-tests` to the example job to also grant `review-test`
after [configuring isolation](#live-tests-in-private-reviews).
**Only you submit the review.**

1. Configure [`:git-host`](#git-hosts) for the account you will use in the
   browser. Point `:token-file` at a private file readable by the scheduled
   user. GitLab needs `api` access and the account assigned as a reviewer.
   On GitHub grant the account access to the repositories and Pull requests
   write permission for pending reviews. Check the requested reviews with
   `taskdock mr import-reviews draft --workspace demo --json`.
2. Register at least one matching clone per project under `:resources :git-repos-under`.
   If several match, check the [importer's choice](#importing-reviews) in the preview.
   Check that Git can read origin and the chosen agent can run unattended
   under the scheduler's account. Add `:mr-review-draft` to the workspace's
   `:gates :grantable`. Keep the state directory and logs private.
3. Run this from the taskdock checkout. Replace `demo` with the workspace
   name. The agent defaults to `codex` and parallelism to 1 (range 1–20).
   Omit the optional instructions file or supply a nonempty UTF-8 file,
   for example one asking reviewers to check migration rollback safety.
   The job uses the workspace's [external skills](#external-skills-for-unattended-workers)
   when configured. An optional `--skills-dir` replaces that path for both
   the per-item drafts and the combined review run.

```sh
bb examples/nightly_reviews.clj --workspace demo --agent codex --parallel 2 --instructions-file ~/review.md
```

For example, to run at 02:15 local time with a checkout at `/opt/taskdock`,
adapt this crontab entry. Set `PATH` for Babashka, Git and the agent.
Create the private log directory first. The job needs no terminal or stdin.

```cron
PATH=/usr/local/bin:/usr/bin:/bin
MAILTO=""
15 2 * * * umask 077 && bb --classpath /opt/taskdock/src /opt/taskdock/examples/nightly_reviews.clj --workspace demo --agent codex --parallel 2 --instructions-file "$HOME/review.md" >>"$HOME/private/reviews.log" 2>&1
```

The script calls the checkout's CLI in process. It reads `mr import-reviews --json`
even on partial failure, checks each selected ID with `agent run draft --json`
and runs one private batch with the eligible IDs. The runner checks the
combined plan again. To pass discovery results in your own job, give
`agent run` or its draft `--review-import-file F` with the JSON from the
actual import (`-` reads stdin). The selected IDs in order, requests, reviewer
and revisions must match. Only report fields survive in the checkpoint.
With this flag and `--json`, a failed worker still returns the run `id`.

The job prints the [morning report](#reading-the-morning-review-report)
after independent reviews finish. A discovery, plan or worker error gives
a nonzero exit even when other reviews succeed. With no eligible IDs it
prints totals and skip reasons and creates no batch. An empty successful
search exits 0. Check the log for failures even if the runner reported
success for every item it received.

Use the same machine and state directory for each invocation. A workspace
lock rejects overlaps and releases on process exit. Rerun an interrupted
import to reuse open items. An unfinished private run stops the next job
before discovery. Check `taskdock agent runs --workspace demo`, then
`taskdock agent report RUN --workspace demo`. Let active workers finish.
For an interrupted or failed run, inspect any host drafts and preview
`taskdock agent resume draft RUN --workspace demo` before using
`taskdock agent resume RUN --workspace demo`. Preserve the checkpoints and
findings for later passes. The job never resumes or resubmits work itself.

For optional [notifications](#notifications-for-review-completion), configure
`:review-completed-cmd`. The job passes `--notify-empty` with a local-date
ID like `night-2026-12-01`. Use `--job-id ID` to distinguish multiple jobs
on one date or to reuse the original ID after midnight. Only the runner
sends events for actual batches.

#### Reading the morning review report

```sh
taskdock agent report RUN
taskdock agent report RUN --full
taskdock agent report RUN --json
```

Start with the outcome and advisory verdict totals. Failed, stale, incomplete
or uncertain reviews and preserved drafts come first, followed by blockers,
other concerns and thread actions, skips and clean reviews. Ties keep the
selection order. For example, a second pass can have no new remarks while
an earlier blocker still needs work.

```text
group/subgroup/api!42  https://example.com/group/subgroup/api/-/merge_requests/42  T1  reviewer=9  reviewed  no-drafts
  pass=2  reviewed  aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa  advisory=REQUEST CHANGES  Blocking concerns remain.
  No new remarks. 1 concern remains.  findings=1  inline=0  verified-private-drafts=0
  New  blocking=0  minor=0  suggestion=0  Outstanding  blocking=1  minor=0  suggestion=0
  Suggested thread actions  Keep open=1  Resolve=1  Fixed threads awaiting manual resolution=1
  Next  Check the remaining concerns against the current head before responding.
other/api!42  https://example.com/other/api/-/merge_requests/42  T2  reviewer=9  reviewed  no-drafts
  pass=2  reviewed  bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb  advisory=APPROVE  Complete and certain with no remaining concerns.
  No remarks  findings=0  inline=0  verified-private-drafts=0
```

**No remarks** means the assessment is clean. **No new remarks** means
earlier concerns remain. Check the reviewed SHA before acting on any verdict.
Here the first project still needs changes. The other project's request
with the same number is clean. Neither verdict changes the host review.
For COMMENT, check the nonblocking suggestions. For INCONCLUSIVE, inspect
the missing evidence before deciding. Follow each full link as the reviewer,
verify suggested fixes, reply or resolve manually and leave outstanding
threads open. [Edit, delete and submit drafts](#staging-a-private-review)
in the host UI. Use `--full` for the change summary, findings, supporting
evidence and individual thread recommendations. Treat both `--full` and
`--json` output as private.

When an existing MR run finishes, pauses, waits or fails, the runner saves
two private files under `<state-dir>/runs/<run-id>/`. Resuming the run updates
that pair. Earlier runs keep their own reports.

- Open `review-report.md` for the findings, rationale, thread recommendations,
  staging receipts and failed attempts. Follow **Previous review** to the last
  successful pass for that workspace, host installation, reviewer and full MR
  reference. Retries and skips do not advance the pass number.
- Use `review-report.json` (version 1) for automation. It contains the review
  summary described below, plus `run-id`, `snapshot-id` and the attempts for
  each result. A worker's `attempt-id` connects the reviewed revision to the
  validated `assessment` even when another attempt finished staging it.

`agent report` shows both paths. In its JSON output, check `review-report.state`
for `ready` and compare `review-report.snapshot-id` with both files. Each file
is replaced atomically. An interruption between writes can leave a `pending`
pair with different snapshot IDs. Rebuild both files offline, even for a
completed or failed run, with this command.

```sh
taskdock agent resume RUN --report-only -q
```

This only rebuilds the reports and updates their checkpoint marker. It preserves
the original checkpoint time and starts no workers or host requests. Keep the
private findings files alongside the checkpoint. Missing or changed evidence
is marked unavailable. The verified draft counts remain as recorded. Treat
both reports as private because they may quote source code or review evidence.

The **MR reviews** section shows each full target reference, browser link,
reviewed SHA when available and outcome. The entire label links to the
request in Markdown, for example [owner/web#42](https://example.com/owner/web/pull/42).
When the same reference occurs on different hosts the label includes the host.
Linked findings point to a known discussion or the request itself. The report
uses only saved links matching the host, web root, repository and number.
If a link is missing or unsafe, use the full reference. JSON returns
`url: null` in that case.

In JSON, `summary.reviews.results` contains the rows, including `host`,
`repo`, `number`, `ref`, `label`, `url` and recovery `guidance`. The `totals` count each
request once per host installation and reviewer across retries. Read
`as-of` as the checkpoint time in epoch milliseconds.

- `outcome-counts` groups rows by `result`, separate from the item's `outcome`
  and publication `status`. `verdict-counts` excludes stale or failed attempts.
  A reviewed revision can have an `attempted-pass` without a completed `pass`.
  Check `paths` for the saved Markdown and JSON files.
- `findings` counts all known outstanding concerns. Version 2 includes
  local concerns and outstanding threads. `inline-findings` counts new
  line remarks. A missing assessment cannot establish `no-findings`.
  `new-counts` includes inline and local findings by severity.
  `outstanding-counts` covers remaining earlier concerns and threads.
  Older runs may lack this split if evidence is unavailable.
  See `verdict-reason`, `remarks`, `action-counts` and `fixed-awaiting-resolution`
  for the summary, and each attempt's `assessment` for evidence and thread links.
- `staged` counts reviews with verified private drafts. `private-drafts`
  counts the individual comments verified during the run. Partial or
  uncertain receipts contribute zero. `posted` counts public reviews
  confirmed by the runner. Later manual submission is unknown.
- A preserved review leaves existing drafts alone. For uncertain staging,
  inspect the host and `writes.log` before changing anything. Use
  `taskdock agent resume draft RUN` to preview recovery.

When a job saves the `mr import-reviews` results with the run, the separate
`discovery` section lists skipped requests, preserved reviews and API
failures. These do not increase execution totals. Runs without saved import
results cannot report discovery skips. Reading a report works offline,
writes nothing and never sends an attention notification.

#### Grants and completion

Give a default with `--grant GATES`. An item-specific list replaces that default, so repeat
every gate the item needs. For example, `--grant commit --grant T2=commit,push` allows only
T2 to publish in a branch-per-item run.

- Repo items outside `--existing-mr` and `--review-only` require `commit`. Items sharing a branch in the same checkout must agree on `push`.
- Repo-free items reject `commit`, `push` and `open-mr`. Use `--grant none` for read-only work.
- `open-mr` requires `push` and either `--branch-per-item` or `--shared-mr` and conflicts with `--no-mr`.
  With `--branch-per-item`, the runner asks for one commit and uses its subject and body as the MR title and description.
  Keep taskdock IDs out of commit messages.
- Combining `open-mr` and `ticket-note` on an item activates runner-owned post-MR ticket notes.
  Use `--ticket IDS=REF` to override the target ticket; otherwise the runner reads only the
  item's `Related:` field and requires exactly one ticket. The worker writes its note draft to
  a private file outside the checkout, using `{{MR_URL}}` where the MR link should go (if
  omitted, the runner prepends the verified MR URL at the top). After the MR is verified on
  the git host and before closing or blocking the item, the runner rechecks live workspace
  `:gates`, posts and audits the note via `writes.log`, verifies read-back, and removes the
  draft file. If the draft file is missing or blank, the runner keeps the MR, posts nothing,
  and fails the item without marking it done.
- `merge`, `add-item`, `move-item`, `approve-mr`, `force-push`, `break-lock`, `bypass-checks`
  and `secrets` are refused unconditionally in `agent run`, regardless of workspace `:gates`
  overrides.

Only worker grants appear in the item's `Granted:` field. The runner strips inherited
`TASKDOCK_BY`, `TASKDOCK_ROOT` and `TASKDOCK_WORKSPACE` from each worker and sets
`TASKDOCK_BY` only when the item grants a worker-owned Taskdock-mediated remote write
(`ticket-create`, `ticket-note` without `open-mr`, `ticket-update`, `mr-close` or `mr-comment`). The
runner handles pushes, MR creation, private review staging and post-MR ticket notes itself. It pushes verified
commits to origin's single push URL without force, checks the remote head, links and verifies
any requested MR, and posts and verifies any requested post-MR ticket note. Workers follow
their instructions on trust.

With `--branch-per-item`, a worker may amend only an unpushed commit it made in the
current attempt. Commits from earlier attempts or other items are off limits. Workers
may never amend on a shared branch. Keep the branch reflog enabled and intact across
attempts. The runner checks updates since the item's first attempt and stops if it
detects an amendment or the log no longer covers the checkpoint.

With `--branch-per-item`, before publishing and on resume, the runner checks that
the item's branch still contains the attempt's starting commit and the remote
branch tip. If either is missing, the runner stops the item without pushing. This check
reads origin's push URL even for commit-only runs when origin is configured.

For pending `--branch-per-item` work, `agent resume` compares the saved base commit
with the MR target on origin, or with the base ref when no MR is planned. Before
publication the runner checks again and uses `git merge-tree --write-tree` to simulate
merging the verified commit into that target. A changed target can still merge cleanly.
Warnings on stderr name the item, revisions and any conflicting paths. An unchanged
target that merges cleanly produces no warning.

The runner reads remote tips live and fetches missing objects without moving tracking
refs. If the remote target is unavailable, the warning labels any cached comparison as
possibly stale. Local bases are checked locally. If Git cannot simulate the merge, the
runner reports that separately. These checks are advisory. They never rebase, change
the saved base, index or working tree, or alter publication gates and retry rules.
For branch-per-item runs, `agent run draft` and `agent report` do no live target checks.

The runner performs all requested publication steps before applying the workspace's current
`:done-at` setting. Check `END-STATE` in the preview. A blocked item holds up its dependents.

| `:done-at` | When a successful repo item closes automatically |
|---|---|
| `:commit` (default) | After local verification and any requested publication |
| `:push` | After a verified push |
| `:mr-open` | After a verified MR open |
| `:mr-merged` | Never automatically. The runner leaves the item blocked for merging. |
| `:manual` | Never automatically. Check the item's completion criteria yourself. |

Successful repo-free items close automatically except under `:manual`.

#### When a worker needs a decision

`agent run` and `agent resume` never ask for a decision on stdin or wait for an
answer. The worker stops, the runner saves the failed attempt and the command
exits nonzero after independent work finishes. For interactive work, use
`agent spawn`.

A worker choosing between two gates can give this one-line reply.

```text
BLOCKED needs a decision: choose between ticket-note and ticket-update
```

Stderr and `agent report RUN` show the item and the choice. The runner accepts
only the short phrases in the worker prompt and built-in approval gate names.
Missing, sensitive or unrecognized details leave just `needs a decision`. The
runner never copies transcript text into the report. Use `--full` for earlier
attempts and the worker session reference.

Resolve the choice outside the batch. For example, clarify the instructions on
the claimed item so the next worker can read them. This does not grant permission
or change the saved grants. Review `agent resume draft RUN` and follow the
recovery command on stderr. Resume keeps completed work and starts a fresh
worker for the unfinished item.

#### Notifications for worker decisions

To get a local notification when a worker replies `BLOCKED needs a decision`, add
this entry to your [user config](#user-config). Only the user config can enable it.

```clojure
{:attention-cmd ["bb" "attention.clj"]}
```

Save this example as `attention.clj` next to that config. It appends a reminder to
`attention.log` in the same folder.

```clojure
(require '[cheshire.core :as json])
(let [{:keys [workspace item reason inspect]} (json/parse-string (slurp *in*) true)]
  (spit "attention.log" (str workspace " " item " " reason "  " inspect "\n") :append true))
```

`agent run` and `agent resume` call the command once per new decision after saving the
failed run checkpoint. A retried worker can request another decision. Rechecking an
old failure, ordinary progress, other blockers, review completion, reports and drafts
stay silent. The workspace's `:notify-cmd` for `ask` and `await-approval` is independent.

The command runs directly in the user config folder, without a shell. It receives
one UTF-8 JSON line on stdin. Run the inspection command in the named workspace.

```json
{"event":"attention","workspace":"demo","run":"12345678-1234-4321-8765-123456789abc","item":"T2","reason":"needs a decision","inspect":"taskdock agent report 12345678-1234-4321-8765-123456789abc"}
```

`workspace` is the registered name or the workspace folder name. Taskdock sends no
prompt, transcript, session ID or worker explanation. It passes only basic path,
home, temporary folder, locale and display environment variables. It discards both
output streams. A launch failure, nonzero exit or three-second timeout gives a
warning and leaves the exit code and recovery steps unchanged. Delivery is best
effort, with no retries. Omit the key or set it to `nil` or `[]` to disable it.

#### Notifications for review completion

To receive a `review-completed` event after an existing MR run, set
`:review-completed-cmd` in your [user config](#user-config). This is separate
from `:attention-cmd` and off by default. For example, to keep a local log,
add this entry and save the script beside the config.

```clojure
{:review-completed-cmd ["bb" "reviews.clj"]}
```

```clojure
(require '[cheshire.core :as json])
(let [{:keys [workspace run job status reviews no-findings outcome-counts verdict-counts inspect]}
      (json/parse-string (slurp *in*) true)]
  (spit "reviews.log"
        (str workspace " " (or run job) " " status
             (when (pos? reviews)
               (str " " no-findings "/" reviews " clean " outcome-counts " " verdict-counts))
             "  " inspect "\n")
        :append true))
```

The runner sends one JSON line after saving both [private reports](#reading-the-morning-review-report)
and marking them ready. It includes the run ID, `status` (`done` or `failed`),
`paths.markdown`, `paths.json`, the inspection command and the report's
`reviews`, `no-findings`, `outcome-counts` and `verdict-counts`. A successful
run can contain mixed verdicts. All reviews are clean only when `reviews`
is positive and every review counts toward `no-findings`. Partial failures
also notify. Pauses, waits, drafts, report reads and `resume --report-only`
stay silent.

For a nightly job, give each scheduled occurrence a stable, nonsecret ID
such as `night-2026-12-01`. Use 1–128 ASCII letters, digits, dots, underscores
or hyphens, starting with a letter or digit. Reuse it on restart with
[`--job-id ID` in the nightly example](#nightly-private-reviews).

Only a successful empty import sends `status: no-eligible-work`, with
`job`, zero reviews, empty counts and `taskdock mr import-reviews draft --json`
for inspection. There is no run or report path. API errors never send an empty event.
Once the import selects work, only the runner sends completion events, even
if repeating discovery for that job later finds nothing. Resume an existing
run by its run ID.

The event includes the workspace name when it is a safe identifier. It
omits titles, review text, credentials and transcripts. The same direct
invocation, environment limits, three-second timeout and nonfatal warnings
as for worker decisions apply. Taskdock saves a marker under
`<state-dir>/review-completed/` before invoking the command. Each workspace
job and each distinct terminal outcome of a run gets at most one attempt.
Resume can notify again if the status or individual review results change.
A crash can lose a notification, and a failed or timed-out command is never
retried for that outcome.

#### Monitoring and recovery

Any uncommitted change stops the item, and stderr names the files. Changes to taskdock's own
files do not count: the workspace folder and its locks folder, when they are inside the
checkout, and `.taskdock.edn`. If the workspace is the checkout itself, only its state folders,
`ids`, `cache`, `writes.log` and the locks folder do not count. The runner never commits
these files and tells the worker to leave them out. Keep a workspace inside a code checkout out
of Git, with `.gitignore` or `.git/info/exclude`, unless you want its history.

```sh
taskdock agent runs [--json]
taskdock agent report RUN [--full] [--json]
taskdock agent stop RUN
taskdock agent reconcile RUN [--json]
taskdock agent resume draft RUN [-q] [--json]
taskdock agent resume RUN [--agent AGENT] [--reasoning LEVEL] [--recover-worktree IDS]... [--retry-item IDS]... [--skip-item IDS]... [--accept-commit ID=SHA]...
```

Use the run ID printed at startup. Both `agent runs` and `agent report` are read-only and
work offline. When a checkpoint says `running`, both commands check the local run lock.
A held lock means `running`, even if a sandbox hides the runner's PID. A free lock means
`interrupted`, even if another process has reused that PID. If the lock file is missing or
cannot be checked, the status is `unknown` and the counts and attempts reflect the last
checkpoint. `agent resume` must acquire the exclusive lock before it can continue a run.

If you link a combined MR and close items by hand, the reports keep showing the saved
counts and suggest `agent reconcile RUN` (`reconcile-items` in JSON). This command takes
the same exclusive lock as resume. It records done items as completed and dropped items
as skipped, ends their worker sessions and removes their private scratch directories.
Save any logs you need first. The run becomes done once every item is completed or skipped.
You can repeat the command after an interruption or after closing more items.
For a `--shared-mr` run, reconciliation requires all items to be closed or dropped
until the runner has recorded the verified MR on every item. Publishing the combined
MR still requires the earlier items' claims.
If the runner was moving an item to done when it stopped, use `agent resume RUN`
to finish writing the result and clearing the phase. Reconciliation leaves that
item and its session intact.

Reconciliation leaves unresolved items, Git worktrees and publication history intact.
It never starts workers, pushes commits, opens MRs or posts ticket notes. A manual link
does not count as a runner-verified MR. If an interrupted worker left commits on a
shared branch with more work queued, reconciliation checks the local history and
records the new head offline. For runs with push permission, review and push those
commits yourself before resuming. `agent resume` checks the remote before starting
the next worker on that branch.

For `--shared-mr` batches, `agent runs` replaces the finished fraction with
`verified-workers=13/23  completed=0/23  publication=pending`, for example.
Each item counts once, even when resume reuses a verified result. Items can stay
open until the final worker finishes and the runner verifies the combined MR.

The phase comes from the final item's checkpoint. `push-pending` means the
publisher is ready but the runner hasn't confirmed the push. After `pushed`,
the MR progresses through `opening`, `opened` and `linked`. A failed or uncertain
step shows `push-failed`, `push-uncertain`, `open-failed` or `open-uncertain`.
`finalizing` means the MR is verified and items still need linking or closure.
Once all items are done or skipped, the verified publication shows `complete`.
Only done items count toward `completed`.

In `agent runs --json`, shared MR batches include `publication-phase` and the
same `outcomes` and `shared-publication` as the `agent report` summary. Read
`outcomes.worker-success` and `outcomes.completed` against `counts.total`.

`agent runs` lists activity below each running batch in item order, including all
parallel workers. `lock-wait` measures time waiting for external locks while a slot is
available. `worker` measures time since launch. During setup, verification, publication
and completion, elapsed time covers the current attempt.

Each worker shows the last observed CLI event category and UTC time. After **10 minutes**
without an event, `agent runs` flags that worker as `INACTIVE`. Silence starts at launch
until the first event. A new event clears the warning. A long tool call can be quiet.
The warning never fails a run or stops a worker. Taskdock saves only a fixed label and
the observation time for activity, combining bursts of events about once a second.
It computes silence when you read the run, without polling.

In `--json`, the run's `activity` array gives `item`, `phase` and `elapsed-ms`. Worker rows
also include `last-event`, `last-event-ms` (Unix milliseconds), `silent-ms` and `inactive`.
Before the first event the event fields are null. Older checkpoints without event
tracking show `unknown` with null silence and inactivity values.

`agent report` counts **worker success** when the runner verified the work, including
repo-free results and unchanged HEADs. **Completed** counts only items marked `done`.
Each item counts once toward these totals, even after retries. The header's finished count still
includes skipped items. For example, if the fifth MR request times out after all five
workers pass verification, the run stays `failed` with `Worker success: 5/5  Completed: 4/5`.

With `--shared-mr`, the final item publishes the whole branch. The report counts
one verified push and one verified MR for the run, even after a resume. If the MR
request times out after a verified push, the totals stay at `push=1  MR=0` and the
shared MR shows `uncertain` until the runner resolves the request. The **Shared
publication** line shows the full MR reference as soon as the runner saves it.
All rows show the same shared outcomes while each item tracks its own completion.
Without `--shared-mr`, the report counts verified steps per item.

The header's `saved-agent` (top-level `agent` in JSON) is the original agent or pool.
For example, after a failed Antigravity launch, Codex can retry under the same
Antigravity claim. The claim owner (`claim-owner`, also `by` on attempts) stays
the same. Use `executor` for the agent that actually ran each worker. Older attempts
with a session but no recorded executor can still show the saved single agent in
`attempts[].agent` for compatibility. Their executor is unknown.

**Workers by executor** (`summary.agents`) counts distinct items, worker launches,
retries, worker outcomes and failure categories. The retry counts toward the agent
that ran it, even on a switch. Both agents count the item in their workload.
Publication and completion recovery add no launches. Per-agent active time merges
overlapping worker intervals, while worker time adds them. Missing intervals leave
partial totals. Older runs may only have whole-attempt times.

When dispatch checks quota, the runner saves the chosen agent's normalized readings
with the attempt. Reports use only those saved observations. Each agent's `quota`
shows the last remaining percentage per provider, pool, window and reset time.
`change-pp` is the change in percentage points from the first to last distinct
observation within a known reset period. A single reading or missing reset leaves
the change unknown. Other sessions can share the account, so `attributable-usage-pp`
remains null. Missing or stale readings give no balance (`[]` in the
summary when none are available).

The **Outcomes** table shows the latest worker's executor and the saved outcome of
each step in run order. A verified push stays verified through an uncertain MR open.
An MR can be `opened` or `linked` and a ticket note can be `posted` before read-back
confirms it as `verified`. An unconfirmed write shows `uncertain`. A completion policy
can leave a verified item `blocked`.

- `pending` means the step is still ahead. `skipped` means the run moved past the item.
- `n/a` (`not-applicable` in JSON) means the runner has no such step. This includes
  publication for repo-free work and ticket notes without an `open-mr` grant.
- `unknown` means the checkpoint lacks enough evidence, as can happen with older runs.

The **Items** table gives the overall outcome, elapsed duration, MR, worker-reported
test status and the latest attempt's failure. A dash under `TESTS` means the worker
reported no test status. Long MR references and failure messages are shortened to fit
except that existing MR reviews always show the complete reference.

Workers can add one optional metrics block immediately after the test marker or
`BLOCKED tests failed`. For example, a worker that fixed a failure and reran the
suite could reply with the first line below. A worker whose rerun failed could use
the second.

```text
READY <full HEAD SHA> [tests=passed] [metrics tests=629 assertions=1842 rerun=passed] Fixed the parser
BLOCKED tests failed [metrics tests=629 rerun=failed]
```

Give nonnegative integer counts for the final run only. Omit unknown fields and
leave out logs. Use `rerun=passed` only when all checks that failed earlier in
this worker attempt passed on rerun and the final status is `passed`. Omit
`rerun` for a first-pass success. Invalid or conflicting fields are ignored.

The first example adds `Tests passed (629 tests, 1842 assertions, passed on rerun)`
below the table. In JSON, `item-summaries` shows the latest worker's `tests` status
and `test-metrics` with optional `tests`, `assertions` and `rerun` fields. Missing
counts stay unknown. A rerun adds no worker retries. A new worker starts with no
metrics, and earlier attempts remain visible in `--full` and the JSON `attempts` array.

A repository worker may report `READY <full HEAD SHA> [tests=baseline-failures] suite/a,suite/b`
only after running the same tests on the unchanged base commit and confirming that every
failure occurs there in the same way. The runner relies on the worker for this comparison.
Use comma-separated test identifiers without spaces or commentary. The report lists them
under `baseline-failures` (`baseline-tests` in JSON). Reporting `[tests=passed]` would be
incorrect. Any new, different or unconfirmed failure requires `BLOCKED tests failed`.

When a worker reports `BLOCKED`, the report shows the current local branch tip if it differs
from the base. This **unverified commit** (`blocked-sha` in JSON) is excluded from verified
commit counts. Review the item, the full diff and the test failures before accepting it.
Substitute the full SHA from the report in this command.

```sh
taskdock agent resume RUN --accept-commit T1=FULL_SHA
```

Resume checks the clean branch and exact SHA under the item's locks. It skips the worker
for T1 and continues publication and completion using the original grants and current
workspace gates. A failed test result stays visible. Other items resume as usual.
Repeat the flag for additional items. If resume requires `--retry-item`, inspect the
reported effects and include that flag too. You cannot combine acceptance with
`--skip-item` or `--recover-worktree` for the same item.

The **live worktree** lines show what is on disk now. Items sharing a checkout share
one line. The path is the private worktree when assigned, otherwise the checkout.
`dirty` counts distinct changed paths, including untracked files. A staged file edited
again counts once. A rename counts as a deletion and an addition. The same exclusions
as for the runner apply. `clean` means zero changes. A `missing` directory may have
been cleaned up or never created. An `inaccessible` tree, an `unknown` path in an old
checkpoint and a `no-repo` item have no count. The check leaves the Git index alone
and omits changed filenames and file contents.

For a stopped run, the report checks local items, worker liveness, Git and the write
audit using the same rules as resume. Review any listed blockers and inspect the edits
and external effects before passing `--retry-item` or `--recover-worktree`. Resume checks
again and may need more information from the server. The report never contacts it.

Below the table, each done item has a command such as `taskdock show OPS12`. Read the
item's **Result** for the worker's reply, including any caveats about testing. The report
omits reply text and worker logs in every format because they can contain credentials.
It lists external gates granted to the worker per item, such as `deploy`. The runner
cannot tell whether the worker used them.

Use `--full` for detailed item summaries and the full attempt history, including session
IDs and complete failure messages. Use `--json` for `summary`, `item-summaries` and
`attempts`, with durations in milliseconds. `summary.outcomes` gives `worker-success`,
`push-verified`, `mr-verified`, `ticket-note-verified` and `completed`. Each item summary
includes `executor` and an `outcomes` object with `worker`, `push`, `mr`, `ticket-note`
and `completion`. Attempt rows and the five slowest workers retain the attempt's
`outcome` alongside `worker-outcome`. Recovery attempts launch no worker and have a
null `worker-outcome`. The runner publishes for the item. Read the MR reference
from `item-summaries[].mr` instead of the former `attempts[].mr`.

For `--shared-mr`, `summary.shared-publication` gives the saved `push` and `mr`
outcomes and the MR `ref` (null until known). Each item summary has `shared-mr`
set to true and shows the shared reference even while its local link is pending.

Each item summary also includes `tests`, `failure` and `external-grants`.
The saved `worktree` path stays separate from `live-worktree`
(`path`, `state` and, when known, `changed-files` and `untracked`). Each summary also
includes `recovery-blocker` and `recovery-flags`. The flags are an array of option names
or `null` when unchecked, including for running, unconfirmed and completed runs.

- **Elapsed** runs from batch start to the last checkpoint, including waits and pauses. For
  an item it spans the first attempt's start through the last attempt's end, including gaps.
- **Active** counts time covered by closed attempts, including setup and recovery. Overlapping
  attempts under `--parallel N` count once. Missing end times leave the totals partial.
- **Worker** adds up worker durations, so it can exceed elapsed time. The ranking uses the
  same durations, excluding publication and completion. For older checkpoints that lack
  separate worker timestamps, the whole worker attempt serves as an estimate.
- **Attempt** (`ATTEMPT` in `--full`) starts at 0 for each item. Every row advances
  the index, including checks, worker launches, finalization and recovery. In JSON,
  `attempts[].attempt` and `summary.slowest-workers[].attempt` use the same index.
- **Worker retries** count only worker launches after the first for each item.
- **Finalization** applies to earlier items in a `--shared-mr` run. Once the last item
  publishes the MR, the runner returns to each staged item to link the MR and finish
  the item. This first pass appears as `finalization` in `--full` and `attempts[].kind`.
  For example, if the runner stages a verified worker result at `ATTEMPT 0`,
  routine finalization is `ATTEMPT 1` with zero worker retries and zero recoveries.
  Its duration counts toward active time only once and adds no recovery time.
- **Recovery** counts attempts to resume a failed or interrupted step using verified
  work. Retrying a push, MR creation, link, verification or ticket note counts as
  publication recovery. Resuming `done` or `block` counts as completion recovery.
  If the checkpoint lacks enough history to distinguish these steps, the report shows
  unknown retry totals. In JSON, `retries.complete?` is false and the counts are null.
- **Verified commits** cover each shared branch item since its previous checkpointed HEAD,
  or each `--branch-per-item` branch since its base. The runner records the commit IDs at
  verification. The run total counts each ID once, even across overlapping branches.
  An unchanged HEAD adds zero. A changed HEAD with no recorded range shows `1+` for that
  item. Partial runs and incomplete ranges leave the exact run total unknown.
  Commits are inapplicable for `--no-repo`.

Attempt rows include checkout, branch, worktree when used, attempt index, executor,
claim owner, session, UTC timestamps, SHA, verification, failure, duration and kind.
Missing values appear as `-` or JSON `null`.

When a worker replies `BLOCKED`, it must put a listed reason first. For example,
`BLOCKED cannot verify. The service timed out.` appears as `BLOCKED: cannot verify`.
An unlisted reason appears as `other blocker`. Taskdock keeps only recognized
[decision summaries](#when-a-worker-needs-a-decision) and discards free-form
explanations because they may contain credentials. The failure line points to
the worker session's transcript and shows the command to reopen it when available.
If the CLI supplied no session ID, the line gives the taskdock session ID instead.

When a worker process fails, the failure line includes a category and a session to check.
Use the worker's native session ID when available. Otherwise the line names the taskdock
session. In `agent report RUN --json`, each failed worker launch has a `provider-error`
object in `attempts`. `agent runs --json` shows it on the item if its latest attempt had one.

- `category` is `quota-exhausted`, `throttled`, `authentication`, `permission` or `unknown`.
  HTTP 429 alone indicates throttling. Quota exhaustion requires a more specific signal.
- `http-status` and `reset-at` appear when available. Reset times are absolute UTC
  timestamps such as `2030-01-02T03:04:05Z`. The runner doesn't estimate a reset from a
  retry delay, query the account or schedule a retry.

The runner keeps the failure string for older checkpoints. It records no raw provider
messages, request or response bodies, or worker stderr in failure reports.

When a worker reports `quota-exhausted`, the runner skips that agent and any
others known to share its provider and allowance. Active workers finish. Pending
items use the remaining eligible agents. A generic HTTP 429 affects only the
failed item. Runner publication and completion can continue without worker quota.

The runner retries the failed item on another agent only when the usual resume
checks allow it without consent. Each agent can exhaust quota on that item once
per invocation. Inspect dirty worktrees and possible external writes before using
`--recover-worktree` or `--retry-item`. Independent work can continue meanwhile.

If no agent qualifies, worker dispatch pauses. Unstarted items stay open and leave
the lock queue. `agent runs` and `agent report` show the earliest known reset
(`quota-pause.reset-at` in JSON). The runner rechecks availability on the next
scheduling pass after a reset. It does not wait for quota. After review, use
`taskdock agent resume RUN` to recheck the pool or `taskdock agent resume RUN --agent claude`
to change agents for this invocation. Include any required recovery flags. Earlier
errors remain in the attempt history.

When the runner fails to push, open or link an MR, post a ticket note, verify a write
or reconcile an uncertain MR, `agent report` shows the failed step and a safe next action.
For example, after a timeout during MR creation you might see

```text
T1  create-mr  timeout  write=unknown  Resume to reconcile against the host before retrying
```

In JSON, `attempts` retains each `publication-error`. The item summary and `agent runs --json`
keep the current failure visible if a local check blocks resume before work starts.
Use `--full` to see earlier failures after recovery.
Older checkpoints still show their saved failure messages.

- `operation` identifies the step. `category` distinguishes a timeout, transport failure,
  HTTP server error, confirmed rejection, local refusal or read-back mismatch. It is
  `unknown` when the runner has no reliable cause. `http-status` is optional.
- `outcome` describes the remote write. A write can be `not-sent`, `rejected`, `confirmed`
  or `unknown`. A confirmed MR or ticket note can still fail linking or verification.
- `next-action` gives recovery guidance. Resume checks the remote branch before pushing
  and looks up uncertain MRs before attempting another create. If no MR matches, confirm
  it was never created before using `--retry-item ID`. Resolve conflicting matches manually.
  For an uncertain note, inspect the ticket and `writes.log` first. Use `--retry-item ID`
  only if the note is absent. All writes still require their gates.

Use `taskdock agent resume draft RUN` before choosing recovery flags. It shows saved
worker, push, MR, ticket note and completion outcomes alongside live item, worktree
and remote branch checks. Each row says whether a worker would start, publication
would continue from verified work, or the item would finish, wait or need attention.
The draft shows the proposed completion as `target=` (JSON `target-state`) and the
checkpoint outcome under `saved` (JSON `outcomes.completion`). If the runner blocked
an item and you later marked it done or dropped it, the target is `done` or
`skipped`, respectively. The saved outcome stays `blocked` until reconciliation.
The draft never starts workers, changes local state or writes to a remote.

After an uncertain MR open, the draft searches the host by source and target branch.

| Observation | What to do |
|---|---|
| One matching open MR | Resume without a retry flag to adopt it and continue publication. |
| No match | Check for delayed creation. Only after confirming absence, use `--retry-item ID` to retry the open with the verified commit. |
| Conflicting or multiple MRs | Resolve the conflict before resuming. A retry flag cannot override it. |
| Lookup failed or skipped with `-q` | The result remains unknown. Run the draft again online. |

For an uncertain ticket note, inspect the ticket and `writes.log` yourself. Only if the
note is absent, use `--retry-item ID` to repeat just that step. Neither publication
retry starts another worker. A retry for stale work can start one.

With `--json`, `items` lists the saved `outcomes`, live checks, proposed `kind` and
`action`, `uncertainties`, `blockers` and `recovery-flags` in run order. Review the
guidance before using the workspace-qualified `command`. When a blocker or unknown
remote check prevents a recommendation, `command` is null and `draft-command` lets
you check again. A draft grants no permission. Actual resume reads the checkpoint
and checks live state again, including another host lookup for an uncertain open.

`agent stop` takes effect between items, letting in-flight workers finish cleanly. `agent resume`
reuses the saved agent or pool, strategy, checkouts and grants on the same machine and workspace.

If the saved CLI is unavailable, use `taskdock agent resume RUN --agent codex`. The chosen
CLI must be on PATH. The override applies only to fresh workers on this invocation. A later
plain resume uses the original agent again. Switching agents uses the new CLI’s default
reasoning unless you pass `--reasoning LEVEL`. Keeping the same agent preserves its saved
effort unless overridden. Each launch starts a fresh CLI session, even when the item keeps
its existing claim owner. The report header shows the run default. Older attempts without
a recorded agent show that default only when a CLI session was recorded. Recovery flags
are still required where applicable, and verified publication steps are reused.

- **Failure isolation (`--parallel N`):** A failed `--branch` item pauses only that checkout's
  shared branch while independent checkouts keep running. In `--branch-per-item` or `--no-repo`
  mode, a clean failure (or any private worktree failure) releases locks so sibling items can
  continue; a dirty in-place failure retains its locks until recovered.
- **Liveness and side effects:** The runner tracks each spawned worker's process identity and
  refuses to replace a still-running worker (exit 1). If liveness cannot be verified (e.g.
  different host/PID namespace), or an interrupted worker had remote-write or external grants
  (inspecting `writes.log` when available), resume stops with exit 4 until you confirm and pass
  `--retry-item IDS`.
- **Crash-safe publication and completion:** Verified commits, pushes, in-flight MR opens
  (reconciled read-only against the git host before ever retrying), and 3-state `done`/`block`
  transitions resume without re-running the worker. If an item was closed by hand, resume
  finishes any verified push and reconciles/verifies any opened MR before moving on.
- **Explicit overrides:** Pass `--retry-item IDS` to re-run after inspecting stale item edits,
  state drift, uncertain liveness, side effects or an unconfirmed MR open; pass `--skip-item IDS`
  to drop items from this run without changing workspace state.

Progress goes to stderr, with the final result on stdout.

When a batch fails, the runner groups recovery steps in saved order and prints one
resume command for the workspace. On resume it checks all items again before starting
workers or applying recovery actions. If a check fails, the command includes any
still-needed flags you already passed. Resolve the listed blockers first.

For example, suppose `T3` and `T1` have unfinished edits, `T1` and `T4` may have changed
an external service, and `T2` failed with a clean checkout and only local grants.
After reviewing the edits and checking the service, resume all four with

```sh
taskdock --workspace example agent resume RUN --retry-item T1,T4 --recover-worktree T3,T1
```

`T2` needs no flag. The two flags give separate permissions, so `T1` appears in both
lists. Neither flag overrides a live worker, an unreadable audit log or edits on the
wrong branch.

#### Recover uncommitted work

A worker that is interrupted, for example by a timeout, can leave uncommitted changes in a
checkout or private worktree. To let a replacement worker finish them:

1. Check that the old worker has exited (taskdock refuses to resume while a recorded worker
   process is still alive on this host).
2. Look at `git status` and `git diff` in the reported checkout or worktree. Move changes that
   do not belong to the item out yourself.
3. Resume with the item ID(s):

   ```sh
   taskdock agent resume RUN --recover-worktree T1
   ```

The replacement worker gets the list of staged, unstaged and untracked changes. It must check
each one against the item before it goes on. If a change is unrelated or unclear, it leaves
everything in place and the run stops. Move that change out and use the same command again.

- The flag applies only to named items on which a worker started and left no verified result
  (and whose uncommitted changes sit on that item's own branch).
- It covers one replacement worker per named item and is not saved in the checkpoint.
- If the item also requires `--retry-item ID` (for example, uncertain liveness or remote-write
  grants), pass both `--retry-item ID --recover-worktree ID`.
- All other checks stay: claim, locks, grants, branch, commits and remote. The new worker must
  end with a clean working tree, and its commits must include every listed path; otherwise
  nothing is pushed and stderr names what is missing.
- Ignored files are not listed. Taskdock itself never stashes, discards, stages or commits the
  changes.

## Safety

### What locks do and do not prevent

A lock keeps two sessions that both use taskdock from using one resource at the same time.
Taking a lock is atomic: when two sessions try at once, exactly one gets it. A session takes
all of an item's locks at once or none, in a fixed order, and never holds some while it waits
for others, so two sessions cannot deadlock each other.

Locks are a convention, not a fence. Nothing stops a session, a script or a person that does
not take the lock from using the resource anyway. They work only if every session takes them,
which is why the workspace `AGENTS.md` tells agents to lock anything they change that another
session could use. Reading needs no lock.

Gates work the same way: taskdock writes them into `AGENTS.md` and checks them on its own
ticket and merge request writes, but it cannot see a commit, a push or a deploy an agent runs outside taskdock.

### Never break another session's lock

`lock release` refuses a lock held by someone else:

```sh
$ taskdock lock release staging-1 --by alice
taskdock: staging-1 is held by claude-20261210-1608-a744 for T1. Only the user breaks a lock, with --force.
```

A held lock usually means a session is still at work, maybe waiting for your answer. Breaking
it lets a second session use the resource at the same time. `--force` is for you alone, and
only for a lock that a dead session left behind. Agents never break a lock or delete lock or
queue files: that is a forbidden gate.

### Cleaning up after a crashed session

When an agent session stops without `taskdock session end` (it crashed, or you closed its
window), its claim and locks stay. To clean up:

1. Find the session and what it holds:

   ```sh
   $ taskdock session list
   claude-20261210-1608-a744  claude  demo  T1 working  0m  locks: staging-1
   $ taskdock lock list
   staging-1  demo  T1  0m  claude-20261210-1608-a744  Fix login timeout (9.0)
   ```

2. Make sure the session is really gone: its window is closed, or the agent no longer
   answers. Then end it for it. This releases its locks and queue places in every workspace
   and lists the items it still has:

   ```sh
   $ taskdock session end --by claude-20261210-1608-a744
   released: staging-1
   still in progress: T1 (demo). Close, block or release them, or tell the user.
   session claude-20261210-1608-a744 ended
   ```

3. Run `taskdock doctor`. It reports what is left, such as an ended session that still claims
   an item, a lock whose item is no longer in progress, or a queue entry from another host:

   ```sh
   $ taskdock doctor
   taskdock e5a7876 (2026-12-22), babashka 1.13.232
   warn: session claude-20261210-1608-a744 has ended but still claims T1: release or close them
   ok
   ```

   `taskdock doctor --fix` removes stale queue entries and adds missing id markers, nothing
   else.

4. Give its items back, so another session can claim them, or close them:

   ```sh
   $ taskdock release T1 --by claude-20261210-1608-a744
   ~/todo/open/T1.md
   $ taskdock doctor
   taskdock e5a7876 (2026-12-22), babashka 1.13.232
   ok
   ```

If a lock is left with no session to end (it was taken by hand, or on another machine), break
it yourself:

```sh
$ taskdock lock release staging-1 --force --by alice
released: staging-1
```

A waiter that dies leaves a queue entry. On the same machine taskdock sees that its process is
gone and drops the entry the next time anyone reads the queue. An entry from another machine,
or from another PID namespace on this one (a container or sandbox has its own process ids), is
never judged by its process; `doctor` reports it for you to remove.

## Limits

- **One local file system per locks folder.** taskdock relies on two things a local file
  system guarantees: a rename is atomic, and creating a file that must not exist yet fails when
  it does. So a workspace and its locks folder must be on one file system (one volume on
  Windows), and so must every workspace that shares that locks folder. If they are not,
  taskdock stops with exit 4 and says so.
- **No network file systems.** On NFS, SMB and the like, those guarantees do not hold, and two
  sessions could both get one lock. taskdock warns when the locks folder is on one. All
  sessions must run on the machine that holds the files. Several machines cannot share a
  workspace.
- **No import from other formats.** `taskdock import` copies only another taskdock workspace.
  To move a list from another tool, ask an agent to turn it into items once, with
  `taskdock add`.
- **Versions in `taskdock tickets` are taken as the ticket system names them.** `--versions`
  matches whole names only, and names sort word by word, numbers as numbers. A ticket with
  several versions is shown under its first one only. See
  [Versions in `taskdock tickets`](#versions-in-taskdock-tickets).

## Why babashka

taskdock runs on [babashka](https://babashka.org), a Clojure scripting runtime.

- **Easy to install.** `bb` is one file on your `PATH`.
- **Stable.** Its API rarely changes, so taskdock keeps working when you update `bb`.
- **Self-contained.** The HTTP client, JSON, file and process tools are built in: no packages
  to install.
- **The same everywhere.** It runs the same on Linux, macOS and Windows.

## Running the tests

From a checkout, run `bb test` for the full suite or `bb test taskdock.config-test` for one
namespace. The tests use fake servers on localhost. Both forms start a fresh process without
the caller's `TASKDOCK_WORKSPACE`, `TASKDOCK_ROOT` or `TASKDOCK_BY`. Subprocesses inherit that
environment unless a test sets its own values. Your shell and normal taskdock commands keep
their settings.
