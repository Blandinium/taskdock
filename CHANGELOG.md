# Changelog

## Unreleased

- Phase 1: file-backed core. Config, ids, item format, extra fields, files store, dependencies,
  locks with a blocking wait on the native file watcher; `add`, `claim`, `done`, `block`,
  `unblock`, `release`, `drop`, `show`, `path`, `depend`, `link`, `set`, `unset`, `list`, `next`,
  `status`, `lock take/release/list`, `resources`, `init`, `config`, `doctor`, `import`.
- Ticket-backed workspaces are dropped: every workspace keeps its items in files, and tickets
  are only linked from items (`Related`). Gone with them: the `:items` config key, `init
  --items/--adapter`, `list --query`, `--apply` on item commands (`move` keeps it), and ticket
  keys as ids in `Waits on`. Any `AB2-5` in `Waits on` is now a range.
- A file taskdock cannot read or write (a read-only sandbox, for one) is reported in plain words
  with the file, not as a Java exception. When it is in the state folder, the message says that
  sessions live there and how to fix it (allow writes, or `TASKDOCK_STATE_DIR`).
- `taskdock lock -h`, `session -h` and `agent -h` list the group's commands; a group word alone
  names them.
- `unblock` keeps `Blocked by:` as history but marks it `(unblocked YYYY-MM-DD)`, so an agent
  that claims the item later does not read the old reason as an order still in force.
- Codex CLI's sandbox is documented: `agent docs codex` starts with the `writable_roots` line
  for `~/.codex/config.toml`, and the workspace AGENTS.md tells Codex to stop and tell the user
  when taskdock cannot write its state folder.
