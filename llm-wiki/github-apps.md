---
description: GitHub credentials: App scope, workflow writes and secrets, and public contributions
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
  - https://docs.github.com/en/rest/repos/contents#create-or-update-file-contents
  - https://docs.github.com/en/rest/git/refs#update-a-reference
  - https://docs.github.com/en/rest/issues/issues#create-an-issue
  - https://docs.github.com/en/authentication/keeping-your-account-and-data-secure/managing-your-personal-access-tokens
  - https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps
  - https://docs.github.com/en/apps/using-github-apps/installing-your-own-github-app
  - https://docs.github.com/en/apps/using-github-apps/installing-a-github-app-from-a-third-party
  - https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/making-a-github-app-public-or-private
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

A single App can be installed on a personal account and multiple organizations, but
its visibility must allow those installations: `Only on this account` is limited to
the App owner's account; `Any account` permits other accounts even when the same
human controls them. See [installing your own App](https://docs.github.com/en/apps/using-github-apps/installing-your-own-github-app).
Public App visibility controls who may install it, not repository visibility.
Marketplace listing is optional; see [App visibility](https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/making-a-github-app-public-or-private).

Organization owners can install an App. Repository admins may also install it for
their repositories under specific permission and organization-policy conditions;
otherwise they request owner approval. Each installation selects its own repositories.
See [installation requirements](https://docs.github.com/en/apps/using-github-apps/installing-a-github-app-from-a-third-party).
An installation token is issued for one installation ID. Clients accessing repositories
under multiple accounts need to select the correct installation and its token for
each target rather than treat one token as universal.

HTTP Git access needs Contents permission; editing `.github/workflows/` also needs
Workflows. The
[permission guide](https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/choosing-permissions-for-a-github-app)
does not imply that these grants cover Issues, Actions logs, or every gh command.

Workflows permission controls publishing workflow file changes, not merely merging
them. Local edits are possible without credentials, but proposing a changed workflow
through a PR normally first requires permission to publish it to the head branch.
The [Contents API](https://docs.github.com/en/rest/repos/contents#create-or-update-file-contents)
and [reference updates](https://docs.github.com/en/rest/git/refs#update-a-reference)
include the additional Workflows permission. Withholding it is not a
"workflow PRs allowed, execution waits for merge" mode. The
[classic workflow scope](https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps)
has an exception for an identical workflow already present on another branch in the
same repository; that is not a general path for proposing new workflow contents.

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
Withholding Workflows alone does not establish secret isolation: existing workflows
may execute contributor-controlled test or build scripts in jobs that have secrets.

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

## Public contributions with a user identity

Creating an issue does not require a fork. The
[issue endpoint](https://docs.github.com/en/rest/issues/issues#create-an-issue)
allows users with pull access to create issues, subject to token permissions and the
repository allowing issues. Installation tokens remain limited to their installation;
adding Issues write alone does not give an App access to arbitrary upstreams.

GitHub currently lists contributing to public repositories where the user is not a
member as a [fine-grained PAT limitation](https://docs.github.com/en/authentication/keeping-your-account-and-data-secure/managing-your-personal-access-tokens).
A classic PAT with the
[`public_repo` scope](https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps)
provides a user identity for public contributions without private repository access.
Editing workflow files in that user's forks additionally needs `workflow`. This
scope is broad across the user's accessible public repositories, not a per-repository
allowlist. Giving it to an agent under the human's own identity also gives access to
the human's writable public repositories and attributes those actions to the human.

A separate machine account with no write grants to the human's repositories can
limit where that broad public scope can push code. That is an identity boundary,
not a narrower token scope; the account can still post to public projects, and the
PAT does not inherit installation tokens' one-hour lifetime or repository restrictions.
Account setup and periodic PAT replacement are additional operational work.

These are documentation checks, not live App integration tests. Test API and gh
operations with the actual permissions and repository rules before relying on them.
