# Merge requests

`taskdock mr find` takes `--search TEXT` for titles and descriptions, `--source BRANCH`
for an exact branch name, or both. Repeat `--search` to list each merge request matching
any term once. Repeat `--repo R` to choose repositories or omit it
to search the GitLab alias projects or GitHub ticket repository. If any lookup fails,
check stderr and the partial results (exit 1). It searches all states by default. Use `--state`
to filter to `opened`, `merged` or `closed`.

`taskdock mr show REF` shows a merge request's branches, checks, approvals and mergeability.
Use `taskdock mr show --brief REF...` for one line per ref and a count of unmerged requests.
Use `-` for stdin. Check the error rows if it exits 1.
`taskdock mr diff REF` shows the head SHA and the diff. `--stat` lists only files and line counts.
To re-review, use `--since-review` (changes since your last review or note) or `--since SHA`.
`taskdock mr threads REF [--unresolved]` shows review threads, with the thread ids that `reply`
and `resolve` take. Both only read. Use `taskdock mr checks REF [--failed] [--log JOB] [--tail N]`
in place of `gh pr checks` or `glab ci trace`. It lists checks and their URLs. Use `--failed`
for unsuccessful checks and `--log JOB` with a check ID or exact name for its log. If an
external CI service owns the log, follow the check URL.

To wait for CI, run `taskdock mr wait REF [--timeout D]` the way you run `start --wait`
(see `taskdock guide agents`). Exit 0 means the checks passed, 1 means they failed or
the merge request closed, and 2 means timeout. "No checks yet" counts as pending.
Use it in place of `gh pr checks --watch`, `glab ci status` or a loop of your own.

## Draft and write

Show the user the read-only preview and gates from `taskdock mr draft VERB ...`.
For authorized writes run `taskdock mr VERB ...` with the same arguments. Follow
the workspace AGENTS.md gates. Either cover every gate with grants for `--item ITEM`
or pass `--approved "user's words" --draft-hash HASH` for the exact approved draft.
If the draft changes, show the new draft and ask again.

Grants cover only existing MRs the item names. Use `taskdock link ITEM --mr REF`
first. In hand-written text use full GitLab refs like `group/widget!123` or configured
aliases. `mr open --item` records the new one in `Related` and `Produced MRs`.
If it warns that it used only `Related`, record every MR the item produced with
`link ITEM --produced-mr REF,REF`. Use the same command for an existing MR the item
produced. Once recorded, only produced MRs count in the `mrs` completion summary.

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

## Reviews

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

## Opening and merging

Push the branch before `mr open`. `mr merge` requires host readiness, all required approvals,
and passing checks. In a repository without CI, use `--no-checks` on the draft and the approved
write. The host must report no checks for that head, and the draft shows that none ran. GitHub
workflows that are queued or waiting for approval count even before they have check runs. If
checks may still be starting, wait. Use the head SHA shown by the merge draft as `REVIEWED_SHA`.

## User commands and approvals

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
