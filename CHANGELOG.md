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
