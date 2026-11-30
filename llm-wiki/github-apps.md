---
description: GitHub App installation tokens: scope, revocation, workflow secrets, rulesets, and forks
category: agents
sources:
  - https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation
  - https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app
  - https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/choosing-permissions-for-a-github-app
  - https://docs.github.com/en/rest/apps/installations#revoke-an-installation-access-token
  - https://docs.github.com/en/rest/pulls/pulls#merge-a-pull-request
  - https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/about-rulesets
  - https://docs.github.com/en/actions/how-tos/deploy/configure-and-manage-deployments/manage-environments
  - https://docs.github.com/en/actions/reference/workflows-and-actions/deployments-and-environments
  - https://docs.github.com/en/actions/reference/security/secure-use
  - https://docs.github.com/en/rest/repos/forks#create-a-fork
checked: 2026-11-30
---

# GitHub App installation tokens

## Identity and scope

An installation access token acts as the App, not as a user. GitHub attributes API
operations to the App. Git commit author and committer fields are a separate matter
and cannot establish who approved a repository change. See
[installation authentication](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation).

The App authenticates with a JWT to request a token from
`POST /app/installations/{installation_id}/access_tokens`. Tokens expire after one
hour. The request can restrict repositories and permissions to a subset of the
installation's grants. Omitting either restriction inherits that part of the full
installation grant; the endpoint is not a policy boundary by itself. See
[token generation](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app).

HTTP Git access needs Contents permission; editing `.github/workflows/` also needs
Workflows. The
[permission guide](https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/choosing-permissions-for-a-github-app)
does not imply that these grants cover Issues, Actions logs, or every gh command.

## Revocation and branch protection

Refusing to issue another token leaves previously issued tokens usable until expiry
unless revoked. `DELETE /installation/token` revokes the token authenticating the
request. A service that wants to revoke issued tokens needs those token values, not
just their hashes. See
[revocation](https://docs.github.com/en/rest/apps/installations#revoke-an-installation-access-token).

Contents write permission also permits the
[merge PR API](https://docs.github.com/en/rest/pulls/pulls#merge-a-pull-request).
Withholding Administration alone does not stop merges; repository rules must impose
that boundary. [Rulesets](https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/about-rulesets)
are available for public repositories on Free, and private repositories on Pro,
Team, or Enterprise Cloud. A Free private repository cannot rely on them.

## Actions secrets and plan limits

Someone who can write executable workflows can make them consume repository secrets.
Protecting only the default branch does not prevent a workflow on another branch
from doing this. Workflows using privileged triggers to execute unreviewed code can
also expose secrets; see the
[secure use reference](https://docs.github.com/en/actions/reference/security/secure-use).

[Environment feature availability](https://docs.github.com/en/actions/how-tos/deploy/configure-and-manage-deployments/manage-environments):

| Feature | Public repository | Private repository |
|---|---|---|
| Environment secrets and deployment branch restrictions | Current Free and paid plans | Pro, Team, Enterprise |
| Required reviewers | Current Free and paid plans | Enterprise |

An environment name in YAML does not itself establish protection. Rules must be
configured in settings. Deployment branch rules inspect the triggering ref; they
do not verify the trustworthiness of code the job executes. See
[deployment restrictions](https://docs.github.com/en/actions/reference/workflows-and-actions/deployments-and-environments).

## Forks outside an installation

The [fork endpoint](https://docs.github.com/en/rest/repos/forks#create-a-fork)
accepts installation tokens, but the App must be installed on the source account
with source repository access, and on the destination account with access to all
repositories. It also needs Contents read plus Administration write or Repository
creation write. This does not provide a general-purpose identity for forking
arbitrary upstream projects whose owners have not installed the App.

These are documentation checks, not live App integration tests. Test API and gh
operations with the actual permissions and repository rules before relying on them.
