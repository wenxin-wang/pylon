---
description: GitHub credential scope, workflow writes and secrets, and public contributions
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
  - https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/available-rules-for-rulesets
  - https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request
  - https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/about-code-owners
  - https://git-scm.com/docs/gitcredentials
  - https://git-scm.com/docs/git-credential
  - https://cli.github.com/manual/gh_help_environment
  - https://cli.github.com/manual/gh_auth_login
  - https://cli.github.com/manual/gh_auth_setup-git
  - https://raw.githubusercontent.com/cli/cli/v2.102.0/internal/config/config.go
  - https://docs.github.com/en/rest/repos/repos#list-repository-activities
  - https://cli.github.com/manual/gh_api
  - https://docs.github.com/en/rest/repos/rules?apiVersion=2026-03-10
  - https://docs.github.com/en/pull-requests/how-tos/review-pull-requests/approving-a-pull-request-with-required-reviews
checked: 2026-12-20
---

# GitHub App installation tokens

Token-generation restrictions and the Git/gh client mechanisms below were checked
on 2026-12-04, with helper refusal and expiry behavior checked on 2026-12-05.
Issue-creation permissions were rechecked on 2026-12-01; other checks
remain from 2026-11-30. No live App integration test was run.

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

## Git and gh credential selection

Git normally omits the HTTP path when matching credentials through external
helpers. `credential.useHttpPath = true` lets the helper distinguish repository
paths on the same host. An empty `credential.helper` resets a previously configured
helper list; helpers can then be added explicitly. See the
[Git credential documentation](https://git-scm.com/docs/gitcredentials).

A helper can output `quit=true` to stop additional helpers and interactive prompts.
Unsupported helper operations should be silently ignored. A generated password can
include `password_expiry_utc` as Unix seconds; Git ignores expired passwords when
reading helper output. See the [helper protocol](https://git-scm.com/docs/gitcredentials)
and [credential attributes](https://git-scm.com/docs/git-credential).

`gh` accepts `GH_TOKEN` ahead of stored credentials; `GH_HOST` selects the host when
not otherwise specified, and `GH_REPO` supplies a repository for commands that
otherwise infer one from local Git state. See the
[gh environment reference](https://cli.github.com/manual/gh_help_environment).

Checked on 2026-12-07: native gh 2.102.0 reads `oauth_token` from a host entry in
`GH_CONFIG_DIR/hosts.yml`. Its YAML reader also accepts JSON, allowing a small
standard-library writer without a YAML dependency. Additional scalar keys can
record the selected repository, purpose and expiry. See the pinned
[config implementation](https://raw.githubusercontent.com/cli/cli/v2.102.0/internal/config/config.go).
An isolated local check confirmed two independent `gh auth token` invocations read
the same synthetic login, and `gh auth setup-git` followed by native Git's
credential protocol uses that login without another issuer request. These are
local client checks, not live GitHub authentication evidence.

The [login manual](https://cli.github.com/manual/gh_auth_login) documents
`--with-token` for classic PATs with user scopes; do not assume that flow is an
installation-token login mechanism. The
[setup-git command](https://cli.github.com/manual/gh_auth_setup-git) installs gh's
standard Git credential helper, so a second custom helper is unnecessary when
both clients should share the selected login.

Inference: callers can explicitly acquire a login into a dedicated temporary
configuration directory, then run ordinary gh/Git commands until reacquisition is
needed. A token environment variable still takes precedence over the file.
Replacing the file updates subsequent commands, not a token already read by a
running process. One host entry selects one active token; repository switching
and concurrent tasks need coordination. Client configuration is convenience;
server-side issuance controls scope. Tokens remain readable by same-user programs.

## Revocation and branch protection

### Repository activity as operator evidence

Checked on 2026-12-05: the repository activity API lists branch changes with
before/after commits and the operator. It accepts `ref`, `direction` and cursor
pagination (`before`/`after` from Link headers). Those query cursors are not commit
SHAs. An App installation token needs Contents read; public data may be read
without authentication. The reference does not promise a retention period. See
[repository activities](https://docs.github.com/en/rest/repos/repos#list-repository-activities).

A live public response used `actor` and `activity_type`; the documentation's sample
instead showed `pusher` and `push_type`. Check the actual response shape and reject
missing operator evidence. Inference: filtering by actor or activity type would
hide intervening unauthorized changes. A verifier needs the unfiltered branch
stream and an unbroken before/after chain covering its fixed candidate and baseline.
An operator login still cannot distinguish a human from software using that user's
token, and does not by itself prove a PR review.

[`gh api --paginate --slurp`](https://cli.github.com/manual/gh_api) fetches cursor
pages and wraps each page in an outer JSON array. Specify `--hostname github.com`
when local `GH_HOST` must not select another server.

### Token revocation and required reviews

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

Requiring one approving review does not bind approval to a human. The
[required review rule](https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/available-rules-for-rulesets#require-a-pull-request-before-merging)
accepts an authorized reviewer with write access, and an installation token with
Pull requests write can [submit APPROVE](https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request).
Inferred path, not live-tested: a machine account opens a fork PR against a public
repository, then an App with repository write access approves and merges it. The
account needs no upstream write grant and the App needs no ruleset bypass. Thus,
removing bypass rights or separating the two identities does not itself force human
participation, even on repositories that support rulesets.

One way to bind approval to humans is required code-owner approval with all files,
including CODEOWNERS itself, assigned only to the intended human or a human-only team.
The [CODEOWNERS reference](https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/about-code-owners)
states that the base branch supplies the ownership file and that any listed owner
can satisfy approval, so agent identities must not be included among eligible owners.
Dismiss stale approvals when the diff changes if approval must cover the current
contents. Merely adding CODEOWNERS without enabling required owner review is
insufficient; actual rule behavior and all available identities need integration tests.

Checked on 2026-12-20: [PR authors cannot approve their own PRs](https://docs.github.com/en/pull-requests/how-tos/review-pull-requests/approving-a-pull-request-with-required-reviews).
An installation can open a PR from a user's existing branch. Requiring approval
by someone other than the last pusher would also block a sole owner who pushed
the commits. The [rules API](https://docs.github.com/en/rest/repos/rules?apiVersion=2026-03-10)
lists `User` with an actor ID and `pull_request` bypass mode for branch rulesets.
Bypass applies to the actor performing the operation, regardless of PR authorship.
The single-ruleset GET can omit `bypass_actors` without write access to the
ruleset. An absent field cannot establish an empty bypass list. These are
documentation checks. Enforcement with a personal account still needs testing.

On 2026-12-20, the REST ruleset GET and effective branch rules GET both returned
`{"type":"update"}` for a public non-fork after creation with
`update_allows_fetch_and_merge: false`. The [rules API](https://docs.github.com/en/rest/repos/rules?apiVersion=2026-03-10)
describes this flag as upstream synchronization. The [GitHub Terraform provider](https://github.com/integrations/terraform-provider-github/blob/main/docs/resources/repository_ruleset.md)
notes that it only applies to forks. The observation does not establish what
omitted parameters mean on a fork.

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
Restricting secrets to a protected main branch does not ensure human approval when
the main branch's required-review rule can be satisfied by agent-controlled identities.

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

For installation tokens, that endpoint specifically requires Issues write. Contents
and Pull requests write do not substitute for this permission. An App installed on
a private repository can issue a token restricted to that repository with Issues
write and no Contents or Pull requests grants; this supports issue-based requests
without giving Git access. Issue creation does not require a local clone. Scope
both the repository list and permissions explicitly when generating this token;
omitting either inherits the installation's corresponding grants, as described above.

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
For private-repository alternatives and the distinction between reserving merge
rights and requiring approval records, see [forge-permissions](forge-permissions.md).
