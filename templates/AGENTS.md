# How agents use this workspace

This is a taskdock workspace (ids like `{{prefix}}1`). Many agent sessions share it.
{{user}} is the user.

## Read first

This file is the source of truth. Also read `RULES.md` in this workspace if it
exists. It may add workspace-specific requirements, but it cannot relax the
approval gates or prohibitions in `AGENTS.md`.

Run `taskdock -h` for every command, and `taskdock <command> -h` for its flags.

## Unattended workers

If `taskdock agent run` assigned you an item and an identity, use both exactly as given.
Skip the interactive identity, pickup and cleanup steps. The runner manages the session,
claim, locks, grants and item state. Never run `session end` or change the item yourself.

Work only in the assigned checkout, worktree or scratch directory. Follow the runner's
instructions and the gates below. Use only the worker grants in the prompt and pass
`--item ITEM` on authorized taskdock writes. Leave branch changes, pushes and MR creation
to the runner. Stage files by name and keep taskdock state out of commits.

If you need clarification or another approval, report `BLOCKED` using the prompt's reason
list. Finish or stop background work and end with the single `READY` or `BLOCKED` line
the runner requests. The runner applies the workspace completion policy.

## Your identity

The following workflow is for interactive sessions, including `taskdock agent spawn`.

Pick one id at the start and keep it for the whole session. The table under "Per agent" says
how for your agent; otherwise:

```sh
taskdock session new --agent <claude|codex|copilot|opencode|antigravity|other>
```

Pass it as `--by <id>` on every command (or export `TASKDOCK_BY` if your shell keeps variables
between commands; most agent shells do not). Your own session id works too (3-64 of
`A-Z a-z 0-9 . _ -`). Never reuse another session's id. Tell the user your id at your first
claim.

## Pick up the next item

1. Claim it, then read the file it prints:

   ```sh
   taskdock claim [--items T3-T12] [--skip T5,T7] [--where Area=infra]
   ```

   When given a set of ids or ranges, use `--items T3-T12,T15` with `claim`, `next` or
   `list`. This keeps the usual priority and id order for picking the next ready item.

   To claim an open item with unfinished dependencies, name it with `taskdock claim ID`.
   The command prints its path and reports the unfinished IDs. Ask your questions as usual.
   A claim without an ID or with `--start` skips items with unfinished dependencies.

   When nothing is ready, `claim` exits 2. That is not an error, even if your shell shows a
   failed command: run `taskdock status`, tell the user what it shows, and stop.

   A `Blocked by:` line that ends in `(unblocked DATE)` is history: the item is no longer
   blocked, so do not act on it.

   What a prompt says about the state of things (uncommitted files, who owns a folder, what a
   server runs) was true on the item's `Added` date. Check it before you act on it.

   An item with nothing to ask can be claimed and locked in one call:
   `taskdock claim --start` (it skips items whose resources are held).

2. Ask the user everything under "Needs from the user", and anything else you will need, in one
   message, and mark the item so the user sees it under NEEDS YOU in `taskdock status`:

   ```sh
   taskdock ask ITEM --note "3 questions: retry limit, branch, test server"
   ```

   Ask also which of these gates you may pass without asking for this item: {{grantable}}.
   Record the answer in the user's words:

   ```sh
   taskdock grant ITEM commit,push --note "<what the user said>"
   taskdock grant ITEM none --note "<what the user said>"    # nothing granted
   ```

   Then record the user's answers to your questions on the item. Write them to a file (or pass
   `-` and pipe them in) and run:

   ```sh
   taskdock answer ITEM --text-file F
   ```

   It adds a dated `**Answers:**` block at the end of the item. If your session stops, the next
   agent that takes the item reads them there. Editing an item's text by hand is still allowed.

3. When answered, start the item. This first waits for its dependencies to finish (done or
   dropped, including in other workspaces), then queues for its resources, first come
   first served:

   ```sh
   taskdock start ITEM --wait
   ```

   Run it as the table under "Per agent" says: in the background if your agent is told when a
   background command exits; else in the foreground with `--timeout`, and run it again while it
   exits 2. The timeout covers both dependencies and locks. A blocked, released or
   approval-stuck dependency keeps holding up the item. Timeout output shows what is
   unfinished or which resource is held. Running it again keeps your place in the lock
   queue once you join it. Exit 0 means you hold the locks.

4. Work until "Done when" holds. Lock anything outside the item's resources first with
   `taskdock lock take NAME --item ITEM --why "..."`, and release it after.

5. At an approval gate that was not granted: `taskdock await-approval ITEM --note "..."`, show
   the user the exact drafts (commit message, MR text, ticket note), then wait. Never act
   without an explicit yes that names the action; "ok" or "approved" alone is not a yes for an
   action that posts or publishes. After the yes: `taskdock start ITEM` (back to work). Never
   take a forbidden action.

6. Close: `taskdock done ITEM --result "..."` (what changed, links, what is left). If you must
   wait on a person for long: `taskdock block ITEM --reason "..."`, which frees the resources.
   Both are one line, also from a file: the text becomes one field line of the item. Put
   details where the team sees them (the merge request or the ticket) and link them in the
   result. For text with quotes, backticks or `$`, write the line to a file and use
   `--result-file F` or `--reason-file F` (`-` reads stdin); the file only avoids shell quoting.
   Item commands never write to a ticket: to close or comment on the item's tickets, use the
   `ticket` commands (see "Tickets and merge requests"). Then say what is left and whether
   project docs or notes should change.

   To give unfinished work back, use `taskdock release ITEM --note-file F` or `--note "..."`.
   Say what you finished, what is left and what you changed outside the repo. Release adds
   a dated status and removes the claim's grants. Tell the user the next session must ask again.

7. When you have nothing in progress, or after closing, blocking or releasing your items, and
   also after an error:

   ```sh
   taskdock session end
   ```

   Waiting for an answer or an approval is not stopping: keep the session. `session end`
   releases your locks and queue places in every workspace, and lists the items you still
   have in progress. Repo locks of those items outlive it until the item is closed, blocked or
   released, so nobody else edits a clone with your uncommitted changes. If the user then gives
   you more work, go on with the same id: the next `claim`, `start`, `grant`, `ask`,
   `lock take`, or ticket or merge request write reopens the session. End it again when done.

"Pick up the next item" = `claim`. "Next 3 items" = claim, finish and close them one after the
other. Never claim several at once.

## Per agent

{{agents}}

## Several workspaces

An id names its workspace by its prefix: `taskdock show OPS7` works from anywhere when OPS is a
registered workspace. Otherwise pass `--workspace NAME`. `Waits on` may name items of other
workspaces. `taskdock status --all-workspaces` shows every workspace. Move an item to another
workspace only when the user asks (gate `move-item`): `taskdock move draft ITEM --to NAME`
shows a draft and writes nothing; `taskdock move ITEM --to NAME` moves it at once.

## Tickets and merge requests

`taskdock refs ITEM` shows the tickets and merge requests an item names, with their live state.
Record new ones with `taskdock link ITEM --ticket REF --mr REF`; it refuses a ref the server
does not know. `--related-item ID` adds an item id, `--related TEXT` any other text (no double
quote); `add` takes the same four flags. `link` skips an entry that is already there, with a message. `taskdock tickets` and `taskdock mrs` are overviews for the user. These commands
only read.

Before starting work, read the item's tickets in full with `taskdock ticket show REF`.
Read every note; a later note may change what the ticket asks for.

On Redmine and Jira, `taskdock ticket statuses` lists status IDs, names and closed flags.
Use the name for `ticket status`. Jira's `done` category counts as closed.

An item may name several tickets, and a ticket several items, so each ticket write targets
one ticket. Each write has two commands with the same arguments. First `taskdock ticket draft
VERB ...` prints the draft and writes nothing: show it to the user. Then `taskdock ticket VERB
...` writes; it refuses when a gate is missing. Run it only when every gate the draft lists
is granted for the item (`--item ITEM`; the grant covers only tickets the item names) or with
the user's yes for this write, in their words: `--approved "..."`.

The draft shows a `Draft hash:` line below its gates. With `--approved`, pass the hash of the draft the user
said yes to: `--draft-hash HASH`. The write plans the change again and exits 3 without writing
when it differs, for example because the text file or the ticket changed since. Then run the
draft again, show it to the user and ask again: the earlier yes does not cover the new draft, so
never take a hash from a draft the user has not seen. When grants cover every gate the hash is
optional, but it is checked if you give it.

```sh
taskdock ticket draft create --title T --text-file F --item ITEM   # unrelated bug, or work split off
taskdock ticket draft assign REF USER --note "..." --item ITEM     # hand the rest on, or ask for review
taskdock ticket draft status REF STATUS --item ITEM                # finished: then post the Result
taskdock ticket draft note REF --text-file F --item ITEM
taskdock ticket draft edit REF --text-file F --item ITEM           # the description is out of date
taskdock ticket draft set REF priority High --item ITEM
taskdock ticket draft link REF blocked-by:OTHER --item ITEM        # also blocks:REF, relates:REF
taskdock ticket note REF --text-file F --item ITEM                 # the write, same arguments
taskdock ticket create --title T --text-file F --item ITEM --draft-hash HASH --approved "..."   # after a yes
```

Before `ticket create`, run `taskdock ticket find TEXT...` to check for existing tickets.
Try several terms in one call. By default it searches open and closed tickets in the
single project configured for `ticket create`. Use `--project P` for another project or
`--all-projects` for all accessible projects (the default when no project is configured).

`ticket set`, `ticket link`, `ticket create --link` and `ticket create --priority` work only on
Jira and Redmine. `ticket create --link` needs both `ticket-create` and `ticket-update`.
For a `ticket-update` grant to cover a link, the item must name every existing ticket involved.
If a link fails after creation, retry the remaining links with `ticket link` on the reported
ticket.

- Jira: set `parent` by ref and `priority` by name. Use `+a,-b` for `labels`, `fix-versions`
  and `component`.
- Redmine: set `priority` by name, `fix-versions` by one target version name, and `parent`
  by ref or exact subject in the same project. Set custom fields by name or ID. Use the ID
  when the name matches a built-in field.

`create` needs a fresh yes unless `ticket-create` is grantable below (a new ticket is seen by
the whole team); `--item` adds the new ticket to the item's `Related`. `create` also takes
`--parent REF` on Jira, Redmine and GitHub, and `--assignee USER` on Jira. Without
`--assignee`, the server may assign the ticket by its own default; the draft's `Assignee:` line
says what is known. `--assignee none` leaves it unassigned. Jira refuses a title
that an open ticket in the project already has unless you give `--allow-duplicate`. If the user also wants a
taskdock item for it, `add` it on their word. When `assign` matches no one or several people,
ask the user which one.

`taskdock mr find` takes `--search TEXT` for titles and descriptions, `--source BRANCH`
for an exact branch name, or both. Repeat `--search` to list each merge request matching
any term once. Repeat `--repo R` to choose repositories or omit it
to search the GitLab alias projects or GitHub ticket repository. If any lookup fails,
check stderr and the partial results (exit 1). It searches all states by default; use `--state`
to filter to `opened`, `merged` or `closed`.

`taskdock mr show REF` shows a merge request's branches, checks, approvals and mergeability.
Use `taskdock mr show --brief REF...` for one line per ref and a count of unmerged requests.
Use `-` for stdin. Check the error rows if it exits 1.
`taskdock mr diff REF` shows the head SHA and the diff; `--stat` lists only files and line counts.
To re-review, use `--since-review` (changes since your last review or note) or `--since SHA`.
`taskdock mr threads REF [--unresolved]` shows review threads, with the thread ids that `reply`
and `resolve` take. Both only read. Use `taskdock mr checks REF [--failed] [--log JOB] [--tail N]`
in place of `gh pr checks` or `glab ci trace`. It lists checks and their URLs. Use `--failed`
for unsuccessful checks and `--log JOB` with a check ID or exact name for its log. If an
external CI service owns the log, follow the check URL.

To wait for CI, run `taskdock mr wait REF [--timeout D]` the way you run `start --wait` (see
"Per agent"): exit 0 when the checks pass, 1 when they fail or the merge request closes, 2
on timeout. "No checks yet" counts as pending. Use it in place of `gh pr checks --watch`,
`glab ci status` or a loop of your own. The `mr` writes work like the ticket writes:
`taskdock mr draft VERB ...` reads the live merge request and prints the draft and its gate;
`taskdock mr VERB ...` writes, under the same rules, `--draft-hash` included: a grant
(`--item ITEM`) covers only merge requests the item names (`link` them first; in text you write
by hand, use full GitLab refs like `group/widget!123` or configured aliases); `mr open --item`
records the new one in `Related` and `Produced MRs`. If it warns that it used only `Related`, record every MR the item
produced with `link ITEM --produced-mr REF,REF`. Use the same command for an existing MR the
item produced. Once recorded, only produced MRs count in the `mrs` completion summary.

```sh
taskdock mr draft open --repo R --source BRANCH --title T --text-file F --item ITEM   # open-mr
taskdock mr draft edit REF [--title T] [--text-file F] [--draft | --ready] --item ITEM # open-mr
taskdock mr draft close REF [--text-file F] --item ITEM              # mr-close, also mr-comment with text
taskdock mr draft reopen REF [--text-file F] --item ITEM             # same gates as close
taskdock mr draft note REF --text-file F --item ITEM                  # mr-comment
taskdock mr draft reply REF THREAD --text-file F --item ITEM          # mr-comment
taskdock mr draft resolve REF THREAD... [--unresolve] --item ITEM     # mr-comment
taskdock mr draft stage-review REF --comments-file F --item ITEM      # mr-review-draft
taskdock mr draft review REF (--comment | --request-changes) --text-file F --item ITEM  # mr-comment
taskdock mr draft merge REF [--no-checks] [--squash] [--delete-source-branch] --item ITEM  # merge
taskdock mr merge REF --sha REVIEWED_SHA [--no-checks] [--squash] [--delete-source-branch] --item ITEM
taskdock mr note REF --text-file F --item ITEM                        # post a general note
```

Posting line comments requires `--sha REVIEWED_SHA` for both `mr note REF --file PATH --line N`
(also `--old-line N`) and `mr review REF --comments-file F`. Copy the flag and full head SHA
from the last line of the draft.

For private staging, preview with `mr draft stage-review`. Only after the
`mr-review-draft` gate passes, use `mr stage-review REF --comments-file F --sha REVIEWED_SHA`
with the grant or approval above. Supply a JSON array of new inline comments, each with
`file`, `line` or `old-line`, and `text`. Leave out verdicts and thread actions.
`mr-comment` cannot authorize staging. Staging never authorizes publication, approval
or requesting changes. Both review previews are read-only.

Leave the drafts for the user to edit, delete or submit as the same host account
shown in the preview. Use Files changed on GitHub or Changes on GitLab. The GitLab
account must be an assigned reviewer. If drafts already exist or staging is uncertain,
inspect the pending review before retrying.

For public `mr review` on GitLab, `--comments-file F` can replace `--text` or `--text-file`
when the file contains at least one line comment. With `--request-changes` alone, GitLab sets
the token owner's review state without posting a comment. The token owner must be a reviewer.
GitHub requires overall text for public reviews.

Push the branch before `mr open`. `mr merge` requires host readiness, all required approvals,
and passing checks. In a repository without CI, use `--no-checks` on the draft and the approved
write. The host must report no checks for that head, and the draft shows that none ran. GitHub
workflows that are queued or waiting for approval count even before they have check runs. If
checks may still be starting, wait. Use the head SHA shown by the merge draft as `REVIEWED_SHA`.

When giving the user a shell command to run manually, prefer a single-quoted short GitLab
ref, including for approval. Check the full ref with `taskdock mr show 'widget!123'`.
Use the short ref only if the receiving command resolves it to the intended project in
the user's workspace. Otherwise give the quoted full ref, e.g. `'example-group/widget!123'`.

Never run `mr approve` yourself (`approve-mr` is forbidden). Pass all approvable refs
to one `taskdock mr draft approve`, each followed by the full SHA you reviewed.
Show the draft and give the user its **one final command** to run themselves
(in Claude Code, prefix it with `! `). For example,

```sh
taskdock mr approve 'widget!123' --by {{approve-by}} --sha REVIEWED_SHA
taskdock mr approve 'widget!123' REVIEWED_SHA 'gadget!7' OTHER_REVIEWED_SHA --by {{approve-by}}
```

Always include the full reviewed SHA for every ref, even for one MR. Replace `<your id>`
with the configured `:user :by` if shown. Review a changed head before including it.
Leave threads open unless the user asks for `--resolve`.

The identity check is advisory. It catches an agent running `mr approve` under its own ID.
An agent that deliberately supplies the configured user ID can pass it. The user's tool
permission rules should deny `taskdock mr approve` to agents while allowing the user to
run it themselves in Claude Code. For host-side enforcement, agents
should have access only to accounts or tokens without approval rights.

## Locks outside an item

Lock anything you change that another session could use: a test server, a shared clone, a
device, a shared account. Reading needs no lock. Locks are a convention: they only work if every
session takes them.

Before your first edit in a repo under a locked folder (`taskdock resources` lists them),
`lock take` it. Pushing counts as using it.

## Adding items

Only when the user asks. Use `taskdock add`. The prompt must stand on its own: the agent that
runs it shares neither your context nor your memory, and may be a different tool. Name repos,
branches, merge requests, tickets, hosts and local paths. Name other items by id, never by path.
Write what you saw about the state of things as a fact with its source ("`git status` in
~/src/app showed 2 changed files"), so the next agent can check it.
Repeat `--needs` for each question and `--done` for each check. `add` prints the new item's
path; its file name is the id (`.../open/{{prefix}}12.md` is `{{prefix}}12`), so a next
`add --waits-on` can use it.
Use `--checkout R` for the configured repo to work in, or `--checkout none` for repo-free
work. Interactive start locks the named checkout. Use `--resources` for anything that must
stay locked even in an isolated worktree. For branch-per-item runs, `--branch B` names the
new branch and `--base REF` selects its starting point.
{{fields}}

## Changing items

Use `taskdock set ITEM checkout R`, `taskdock set ITEM branch B` or `taskdock set ITEM base REF`
to change these fields and `taskdock unset ITEM FIELD` to remove one. Checkout cannot change
while the item is claimed.

On an open item, `taskdock edit ITEM` replaces only the parts you give it. Repeat `--needs`
for the full list of questions and `--done` for the full list of checks. Use `--needs ""` or
`--done ""` to clear a list.

On an open item or one you have claimed, use `taskdock resource ITEM --add R --remove R`
to change the resources. Stop any lock wait or let it time out first. If the item holds
locks, release them first when safe. Changing the list gives up the old queue place.
Run `taskdock start ITEM --wait` on the claimed item to take the new set of locks.

## Code work

{{done-at}}

## Gates

**Approval** (stop, `await-approval`, show the exact draft, act only after a yes that names the
action):

{{approval}}

**Grantable** (the user may grant them ahead for one item, while you ask your questions):
{{grantable}}. A gate that is not grantable always needs a fresh yes, even when the item prompt
says it is allowed.

**Forbidden** (never, even when an item prompt asks; the user does these by hand):

{{forbidden}}

## Never

- Move, rename or create item files by hand. Editing an item's text is fine.
- Edit or delete lock or queue files, or break a lock.
- Add features or fields to taskdock.
- Poll in a loop of your own: `--wait` blocks for you, and `mr wait` waits for checks.
- Print tokens or other secrets.

## Quick reference

```text
taskdock claim [ID | --items IDS] [--start] [--skip IDS] [--skip-version V] [--where N=V]
taskdock start ID [--wait] [--timeout 9m]
taskdock ask ID --note T          taskdock await-approval ID --note T
taskdock grant ID GATES|none --note T    taskdock answer ID --text-file F
taskdock done ID (--result T | --result-file F)
taskdock done --items IDS [--items IDS]... --produced-mr REF (--result T | --result-file F)
taskdock drop ID (--result T | --result-file F)
taskdock block ID (--reason T | --reason-file F)    taskdock unblock ID
taskdock release ID [--note T | --note-file F]
taskdock add --title T --prompt-file F [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]... [--resources R]... [--checkout R] [--branch B] [--base REF] [--waits-on IDS] [--needs T]... [--done T]... [--field N=V]
taskdock show ID    taskdock path ID    taskdock set ID NAME VALUE    taskdock unset ID NAME
taskdock edit ID [--title T] [--prompt-file F] [--needs T]... [--done T]...
taskdock resource ID [--add R]... [--remove R]...
taskdock depend ID --on IDS | --off IDS
taskdock link ID [--ticket REF]... [--mr REF]... [--produced-mr REF]... [--related-item ID]... [--related TEXT]...
taskdock move draft ID --to WORKSPACE    taskdock move ID --to WORKSPACE
taskdock ticket statuses [--workspace NAME] [--json]
taskdock ticket find TEXT... [--project P | --all-projects] [--state open|all] [--limit N] [--json]
taskdock ticket draft create --title T (--text T | --text-file F) [--item ID]
taskdock ticket draft note REF (--text T | --text-file F)    taskdock ticket draft status REF STATUS [--note T]
taskdock ticket draft edit REF [--title T] [--text-file F]    taskdock ticket draft assign REF USER [--note T]
taskdock ticket draft set REF FIELD VALUE    taskdock ticket draft link REF TYPE:REF
taskdock ticket VERB ... (same arguments as the draft) [--draft-hash HASH] [--approved W]   # --approved needs the hash
taskdock mr find [--search TEXT]... [--source BRANCH] [--repo R]... [--state opened|merged|closed|all]
taskdock mr show REF    taskdock mr show --brief REF...
taskdock mr threads REF [--unresolved]    taskdock mr wait REF [--timeout D]
taskdock mr checks REF [--failed] [--log JOB] [--tail N]
taskdock mr diff REF [--stat] [--file PATH]... [--since SHA | --since-review]
taskdock mr draft open --repo R --source BRANCH --title T [--text-file F] [--draft]
taskdock mr draft edit REF [--title T] [--text-file F] [--draft | --ready]
taskdock mr draft close REF [--text-file F]    taskdock mr draft reopen REF [--text-file F]
taskdock mr draft note REF --text-file F    taskdock mr draft reply REF THREAD --text-file F
taskdock mr draft resolve REF THREAD... [--unresolve]    taskdock mr draft merge REF [--squash]
taskdock mr draft stage-review REF --comments-file F [--sha SHA]
taskdock mr draft review REF (--comment | --request-changes) [--text-file F] [--comments-file F]
taskdock mr VERB ... [--sha REVIEWED_SHA] [--draft-hash HASH] [--approved W]   # --sha for line comments and merge (never mr approve)
taskdock refs ID    taskdock tickets [--all-workspaces]    taskdock mrs [--reviewing] [--all-workspaces]
taskdock status [--all-workspaces]    taskdock list    taskdock next [-n N]
taskdock lock take NAMES --item ID --why T [--wait [--timeout D]]    taskdock lock release NAMES
taskdock lock list [--all-workspaces]  taskdock resources [--all-workspaces]
taskdock session new --agent A    taskdock session list    taskdock session end
```
