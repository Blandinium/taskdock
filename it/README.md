# Live adapter tests

`bb test` uses fake servers on localhost only. The adapters are also tested against real
servers here.

## Containers: `bb it redmine`, `bb it gitlab`

Each starts the official image with Docker or podman (`TASKDOCK_CONTAINER=podman` to choose),
seeds it through its API, runs the read checks, and removes the container.

- `bb it redmine`: `redmine:6` with SQLite, about one minute. Also runs in CI on Ubuntu.
- `bb it gitlab`: `gitlab/gitlab-ce:latest`, about 4 GB of RAM and several minutes to boot. Not
  in CI.

Flags: `--record` rewrites `test/resources/fixtures/<adapter>/` from the responses (people,
hosts and tokens replaced); `--keep` leaves the container running. Override the image with
`TASKDOCK_IT_REDMINE_IMAGE` or `TASKDOCK_IT_GITLAB_IMAGE`.

## Your own server: `bb smoke <adapter>`

Read-only: it calls every read function once and prints `ok`, `FAIL <reason>` or
`skip <why>` per check. It never writes unless you pass `--write` (below). Exit 0 only if
nothing failed.

| Env var | Meaning |
|---|---|
| `TASKDOCK_SMOKE_<A>_URL` | server root; GitHub: API root, default `https://api.github.com` |
| `TASKDOCK_SMOKE_<A>_TOKEN_FILE` | file whose first line is the token (GitHub: optional for public repos) |
| `TASKDOCK_SMOKE_<A>_PROJECT` | Jira project key, Redmine project identifier, `owner/repo`, `group/project` |
| `TASKDOCK_SMOKE_<A>_QUERY` | optional native query; an EDN map for Redmine and GitLab |
| `TASKDOCK_SMOKE_JIRA_EMAIL` | Jira Cloud account email; leave unset for Data Center (bearer token) |
| `TASKDOCK_SMOKE_<A>_MR` | optional, GitHub and GitLab: a merge request ref to look up |

`<A>` is `JIRA`, `GITHUB`, `REDMINE` or `GITLAB`. Example:

```sh
TASKDOCK_SMOKE_JIRA_URL=https://example.atlassian.net \
TASKDOCK_SMOKE_JIRA_EMAIL=alice@example.com \
TASKDOCK_SMOKE_JIRA_TOKEN_FILE=~/tokens/jira.token \
TASKDOCK_SMOKE_JIRA_PROJECT=PROJ \
bb smoke jira
```

### Write checks: `bb smoke jira|github --write --project KEY|owner/repo`

These run the read checks, then create a ticket in a test project, comment on it, assign it to
`me` and to `none`, and move it through the statuses you list. The ticket's URL is printed first,
so you can delete it afterwards. Use a project where test tickets do no harm.

The run refuses unless the project is named twice: in `--project` and in
`TASKDOCK_SMOKE_WRITE_PROJECTS`. Redmine and GitLab run the same checks in their containers.

| Env var | Meaning |
|---|---|
| `TASKDOCK_SMOKE_WRITE_PROJECTS` | comma list of projects the write checks may write to |
| `TASKDOCK_SMOKE_<A>_STATUSES` | comma list of statuses to move the ticket through; the last should close it. Jira: required, or the status checks are skipped. GitHub: default `closed,open,not planned` |
| `TASKDOCK_SMOKE_JIRA_TYPE` | issue type of the test ticket; default `Task` |

```sh
TASKDOCK_SMOKE_WRITE_PROJECTS=TEST \
TASKDOCK_SMOKE_JIRA_STATUSES="In Progress,Done" \
bb smoke jira --write --project TEST
```

(plus the `TASKDOCK_SMOKE_JIRA_*` vars above). If a status transition requires fields other
than a resolution, the check fails with the field names: pick statuses whose transitions need
none.

`--record it/recorded/jira` also saves each response with people, the host and the token
replaced. Read through the files before you share them: field values such as summaries and
comments are kept.
