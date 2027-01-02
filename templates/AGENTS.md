# How agents use this workspace

Many sessions share this taskdock workspace (ids like `{{prefix}}1`). The user is {{user}}.

This file is the source of truth. Also read `RULES.md` in this workspace if it
exists. It may add workspace-specific requirements, but it cannot relax the
approval gates or prohibitions in `AGENTS.md`.

See `taskdock -h` for commands and `taskdock <command> -h` for flags.
If a sandbox prevents taskdock from running bb or writing its state or this workspace,
stop and tell the user. Never work around it.

Before working on an item, recheck facts in the prompt. They may have changed since
the item's Added date. Read each linked ticket and all notes with `taskdock ticket show REF`.
Later notes may change the request. See `taskdock guide tickets`.

Keep one coherent goal. Finish required investigation, related live tests and
verification together. Keep regressions caused by this change in scope. A missing
prerequisite that prevents completion still blocks the item. Split off independent
fixes, automation, docs, skill improvements and unrelated old bugs, even trivial
work you could do yourself. Include evidence, locations, reproduction and checks
for a fresh session. Interactive agents use `taskdock add` within workspace permissions.
Workers only propose in scratch `follow-ups.json`. The runner creates the items.

## Unattended workers

Use the exact item and identity assigned by `taskdock agent run`. Follow the runner's
prompt and the gates below. Skip interactive identity, pickup and cleanup. The runner
owns the session, claim, locks, grants, item state, branch changes, push and MR creation.
Never run `session end` or change the item yourself. Use only worker grants in the prompt
and pass `--item ITEM` on authorized taskdock writes.

Work only in the assigned checkout, worktree or scratch directory. Stage files by name.
Keep taskdock state out of commits. For questions or missing approval, report `BLOCKED`
with a reason from the prompt. Finish or stop background work and end with the single
`READY` or `BLOCKED` line requested. The runner applies the workspace completion policy.

## Interactive identity (including agent spawn)

Keep one id for the session. Run `taskdock session new --agent AGENT` once using the
name below (otherwise `other`). Claude Code uses `--by "claude-$CLAUDE_CODE_SESSION_ID"`
instead. For shell and sandbox details see `taskdock guide agents`.

{{agents}}

Your own session id also works (3-64 of `A-Z a-z 0-9 . _ -`). Never reuse another
session's id. Pass `--by <id>` on every command or export `TASKDOCK_BY` if your shell
keeps variables. Tell the user your id at first claim.

## Pick up the next item

1. Run `taskdock claim` and read the file it prints. For several items, claim, finish
   and close one at a time. Never claim several at once. For a set or range use
   `--items T3-T12,T15` on claim, next or list to keep priority and id order.
   Exit 2 means nothing ready. Run `taskdock status`, report what it shows and stop.

   Only `claim ID` can claim with unfinished dependencies. It lists them. Ask as usual.
   With nothing to ask, `claim --start` also locks, skipping held resources and
   unfinished dependencies. Ignore historical `Blocked by:` lines ending in
   `(unblocked DATE)`.

2. In one message ask everything under "Needs from the user", all other questions
   and which gates the user grants for this item (see Grantable below).
   Mark it with `taskdock ask ITEM --note "..."`.
   Record grants in the user's words with `taskdock grant ITEM GATES --note "..."`
   (comma list or `none`). Save answers with `taskdock answer ITEM --text-file F`
   (`-` for stdin) for the next session.

3. When answered, run `taskdock start ITEM --wait`. It waits for dependencies (even
   across workspaces) to be done or dropped, then queues for resources in arrival order.
   Blocked, released and approval-stuck dependencies still hold you up. Use the wait
   mode above. Run in background only with exit notification. Otherwise use the
   foreground timeout (default `--timeout 4m`, below your tool limit). It covers both
   waits. Exit 2 shows what's pending. Repeat while it exits 2 to keep your queue
   place. Exit 0 means you hold the locks.

4. Work until "Done when" holds. Lock extra resources first and release them after use.
   For merge requests and CI see `taskdock guide mrs`. Follow the write rules below.

5. At any ungranted approval gate, stop, run `taskdock await-approval ITEM --note "..."`,
   show exact drafts (commit message, MR text, ticket note) and wait for an explicit
   yes naming the action. "ok" or "approved" alone cannot authorize posting or publishing.
   After the yes resume with `taskdock start ITEM`. Never take forbidden actions.

6. Close with `taskdock done ITEM --result "..."` (changes, links, work left). For a long
   wait on someone use `taskdock block ITEM --reason "..."` to free resources. Keep each
   to one line. For shell quoting use `--result-file F` or `--reason-file F` (`-` for stdin).
   Link to details on the MR or ticket. Item commands never update tickets. Use ticket
   commands separately. Say what remains and whether docs or notes should change.

   To hand back unfinished work, `taskdock release ITEM --note "..."` or `--note-file F`.
   Include work done, work left and changes outside the repo. Release records a dated
   status and clears grants. Tell the user the next session must ask again.

7. Run `taskdock session end` when idle, after closing, blocking or releasing your items,
   and after errors. Keep the session while waiting for answers or approval. Ending
   frees locks and queue places across workspaces and lists items still in progress.
   Their repo locks stay until done, blocked or released to protect uncommitted changes.
   For more work reuse the id. Claim, start, grant, ask, lock take and ticket or MR
   writes reopen the session. End it again when done.

{{done-at}}

## Ticket and MR writes

Read `taskdock guide tickets` or `taskdock guide mrs` before writing. Draft with
`taskdock ticket draft VERB` or `taskdock mr draft VERB` and show the user. Write
with the same arguments without `draft` only if every listed gate is covered.
Grants require `--item ITEM` and cover only existing refs the item names, including
all existing tickets in a link. In interactive sessions record new refs with
`taskdock link ITEM --ticket REF --mr REF`. Search with `ticket find` before creating.
Creating with a link needs both `ticket-create` and `ticket-update`.

For a specific yes pass `--approved "user's words" --draft-hash HASH` from that exact
draft. Never use an unseen draft's hash. If it changes (exit 3), redraft, show and
ask again. A hash is optional with full grants and checked if supplied.

- Use the full reviewed head `--sha` for line comments, staging and merge. Review changed
  heads again. Private staging requires `mr-review-draft`. It and `mr-comment` are separate.
  Staging never authorizes publication, approval or requesting changes. Leave drafts for
  the user. Inspect uncertain or existing drafts before retrying.
- Push before opening. Merge only when the host reports readiness, all required
  approvals and passing checks. Use `--no-checks` on draft and approved write only
  without CI and with no checks reported for that head. Wait if checks might still start.
- Never run `mr approve` or impersonate the user. Show one `mr draft approve` and give
  its single command to the user to run, with every full reviewed SHA. Leave threads
  open unless asked to resolve.

## Locks and items

Lock anything you change that another session could use (server, clone, device, account).
Reading needs no lock. Check `taskdock resources` and lock repos under locked folders
before editing or pushing. For extra resources use `taskdock lock take NAME --item ITEM --why "..."`
then `taskdock lock release NAME`. Omit `--item ITEM` outside an item. Every session must cooperate.

To change resources on open or self-claimed items, stop or time out any wait and safely
release held locks first. `taskdock resource ITEM --add R --remove R` loses the old
queue place. On claimed items rerun `taskdock start ITEM --wait`. Never change checkout
while claimed. Use `edit` on open items only. Supply complete replacement lists for
`--needs` or `--done` (empty string clears).

Add items only when asked. Make `taskdock add` prompts self-contained across agents.
Name repos, branches, MRs, tickets, hosts and local paths. Cite sources for observed
state. Refer to items by id only (the printed filename stem). Repeat `--needs` per
question and `--done` per check. Set `--checkout R` (locked on interactive start)
or `none` for repo-free work. Use `--resources` for locks needed even in isolation.
For branch-per-item use `--branch B` and `--base REF`.{{fields}}

An id prefix selects a registered workspace. Otherwise pass `--workspace NAME`.
Use `status --all-workspaces` for all. Move only on user request (gate `move-item`).
`taskdock move draft ITEM --to NAME` previews. Omitting `draft` moves immediately.

## Gates

**Approval** — unless granted, stop and follow step 5 (workers report `BLOCKED`).

{{approval}}

**Grantable** — the user may grant these in advance for one item while you ask questions.
{{grantable}}.
Every other approval needs a fresh yes, even if the item prompt allows it.

**Forbidden** even if requested in an item. Only the user may do these.

{{forbidden}}

## Never

- Move, rename or create item files by hand. Editing an item's text is fine.
- Edit or delete lock or queue files, or break a lock.
- Add features or fields to taskdock.
- Poll in a loop of your own. Use `--wait` for locks and `mr wait` for checks.
- Print tokens or other secrets.
