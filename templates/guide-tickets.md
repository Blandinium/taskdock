# Tickets

`taskdock refs ITEM` shows the tickets and merge requests an item names, with their live state.
`taskdock tickets` and `taskdock mrs` give read-only overviews for the user.
Record new refs with `taskdock link ITEM --ticket REF --mr REF`. It refuses unknown refs
and reports duplicates without adding them. Use `--related-item ID` for an item id or
`--related TEXT` for other text (no double quote). `add` takes the same four flags.

Before starting work, read the item's tickets in full with `taskdock ticket show REF`.
Read every note. A later note may change what the ticket asks for.

On Redmine and Jira, `taskdock ticket statuses` lists status IDs, names and closed flags.
Use the name for `ticket status`. Jira's `done` category counts as closed.

## Draft and write

An item may name several tickets and a ticket several items. Target one ticket per write.
First show the user the read-only preview from `taskdock ticket draft VERB ...`. Then
use `taskdock ticket VERB ...` with the same arguments. It refuses missing gates.
Run it only with grants covering every listed gate (`--item ITEM` covers only tickets
the item names) or with the user's yes for this write in their words (`--approved "..."`).

With `--approved`, pass `--draft-hash HASH` from the exact draft the user approved.
Find the hash below its gates. The write plans the change again and exits 3 without
writing if it differs, for example after a text file or ticket change. Show the new
draft and ask again. Never take a hash from an unseen draft. With full grants the
hash is optional and checked if supplied.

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

## Creation and links

Before `ticket create`, run `taskdock ticket find TEXT...` to check for existing tickets.
Try several terms in one call. By default it searches open and closed tickets in the
single project configured for `ticket create`. Use `--project P` for another project or
`--all-projects` for all accessible projects (the default when no project is configured).

`ticket set`, `ticket link`, `ticket create --link` and `ticket create --priority` work only on
Jira and Redmine. `ticket create --link` needs both `ticket-create` and `ticket-update`.
For a `ticket-update` grant to cover a link, the item must name every existing ticket involved.
If a link fails after creation, retry the remaining links with `ticket link` on the reported
ticket.

- On Jira set `parent` by ref and `priority` by name. Use `+a,-b` for `labels`, `fix-versions`
  and `component`.
- On Redmine set `priority` by name, `fix-versions` by one target version name, and `parent`
  by ref or exact subject in the same project. Set custom fields by name or ID. Use the ID
  when the name matches a built-in field.

The whole team sees new tickets. Ask for a fresh yes unless the workspace allows
and the user has granted `ticket-create` for this item.
`--item` adds the new ticket to the item's `Related`. `create` also takes
`--parent REF` on Jira, Redmine and GitHub, and `--assignee USER` on Jira. Without
`--assignee`, the server may assign the ticket by its own default. The draft's `Assignee:`
line says what is known. `--assignee none` leaves it unassigned. Jira refuses a title
that an open ticket in the project already has unless you give `--allow-duplicate`. If the user also wants a
taskdock item for it, `add` it on their word. When `assign` matches no one or several people,
ask the user which one.
