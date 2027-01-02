---
name: github-credentials
description: Recover missing, expired, or insufficient GitHub credentials inside a pylon box. Use when ordinary gh or Git HTTPS commands need authentication or a task needs additional repository access.
---

# GitHub credentials in a pylon box

Use ordinary `gh` and Git commands. The host holds the GitHub App private key;
`pylon github-credentials acquire` installs a short-lived App login for subsequent
commands. Obtain credentials when needed, not before every command.

## Obtain or renew a login

Use this workflow only in a box with `pylon`, its credential socket, and an explicit
`GH_CONFIG_DIR` supplied by the box entry. If those inputs are absent, report the
missing setup; do not change the host's login or start a credential service.

For a missing or expired login, identify the target repository and run:

```sh
pylon github-credentials acquire --repository OWNER/REPO
```

The host checks current box authorization and signs a new token. Existing grants
need no further human approval. The command reports scope and expiry without
printing the token. Native `gh` then reuses the login. For Git HTTPS, configure the
standard helper once inside the box:

```sh
gh auth setup-git --hostname github.com
```

One login is active at a time. Acquiring another repository or the issue-only
purpose replaces it; reacquire the original target before returning to that task.
The temporary login disappears when the box runtime is rebuilt. Tokens normally
expire after one hour; an authentication failure can require reacquisition.

If token environment variables override the temporary login, report the conflict;
do not print their values or silently switch identities. Do not inspect or quote
`hosts.yml`, run `gh auth token`, or pass tokens through command arguments or chat.

## Request additional authorization

An `acquire` response of `denied` means this box lacks the requested grant.
Use the `pylon-box` skill to check the assignment before requesting access.
If unclear, ask the human first. If the work belongs in another box (keep
repository development in an ordinary box), follow `pylon-box`'s cross-box
handoff flow (submitting directly via `pylon approvals request` when the
approval service is available, or providing the manual handoff brief
otherwise) and stop without filing a permission Issue for this box.

Only request access for work assigned to this box after confirming `acquire`
returned `denied` for the intended repository. File the permission request
Issue directly (creating an Issue grants no access; the human decides on
approval) using the configured policy issue repository and its separate
issue-only purpose—stating the task, repository, required operation, and why
it is needed—then share the Issue URL and stop waiting for authorization:

```sh
pylon github-credentials acquire --repository POLICY_REPO --purpose permission-issue
gh api --method POST repos/POLICY_REPO/issues -f title='...' -F body=@/tmp/permission-request.md
```

Use `gh api` rather than `gh issue create` here: the `permission-issue` token intentionally grants only `issues: write` (without `contents: read`), so `gh issue create`'s GraphQL lookup of `repository.defaultBranchRef` is rejected by GitHub.

If that channel is unavailable or its target is unknown, give the request to the
human in the current conversation. Wait for the human's policy approval and host
policy update, then acquire the development login again. Creating or closing an
issue does not grant access; do not clone or modify the policy to approve yourself.

A GitHub 403 or 404 alone does not prove a missing box grant. If the active login
may belong to another target, acquire for the intended repository once; a host
`denied` response identifies the missing grant. Distinguish token
expiry, repository restrictions, unsupported App permissions, and network/service
failures. Renew once for an authentication failure; if it persists, report the
error instead of repeatedly acquiring or requesting broader permissions.

If acquisition fails, stop GitHub operations until it is resolved. A
`login_cleanup_failed` error means the old login could not be removed; report it
and do not continue with that login. After recovery, continue the authorized task.
Before retrying a write with an
uncertain outcome, check whether it succeeded already. Never automatically replay
it, fall back to the human's token, or expand the App installation.
