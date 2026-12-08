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
`skip <why>` per check. It never writes. Exit 0 only if nothing failed.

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

`--record it/recorded/jira` also saves each response with people, the host and the token
replaced. Read through the files before you share them: field values such as summaries and
comments are kept.

`bb smoke <adapter> --write --project TEST` (ticket-backed checks) comes in phase 4.
