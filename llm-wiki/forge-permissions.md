---
description: Private repository merge restrictions and scoped credentials on GitLab and Forgejo
category: agents
sources:
  - https://docs.gitlab.com/user/project/repository/branches/protected/
  - https://docs.gitlab.com/user/project/repository/branches/protection_rules/
  - https://docs.gitlab.com/user/project/merge_requests/approvals/
  - https://docs.gitlab.com/user/project/settings/project_access_tokens/
  - https://docs.gitlab.com/user/free_user_limit/
  - https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens/
  - https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_rest/
  - https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_other/
  - https://docs.gitlab.com/security/tokens/access_token_scopes/
  - https://git-scm.com/docs/git-receive-pack
  - https://git-scm.com/docs/git-config
  - https://forgejo.org/docs/latest/user/repository/protection/
  - https://forgejo.org/docs/latest/user/collaboration/repo-permissions/
  - https://forgejo.org/docs/latest/user/authentication/token-scope/
  - https://codeberg.org/swagger.v1.json
checked: 2026-11-30
---

# Private repository permissions on other forges

The relevant capability is letting automation push working branches and propose
changes while denying it every path to merge or push to the authoritative branch.
Requiring a human to click merge and requiring a separate human approval record are
different guarantees. GitHub's installation tokens and human-approval limitations
are covered in [github-apps](github-apps.md).

## GitLab

[Protected branches](https://docs.gitlab.com/user/project/repository/branches/protected/)
are available on Free, including private projects. Configure `Allowed to merge` as
Maintainers and `Allowed to push and merge` as No one; force push stays disabled.
Grant automation Developer and keep Maintainer/Owner credentials with humans.
Under the documented role model this should prevent multiple automation identities
from merging, even when they approve each other's merge requests. This is an inference
from permissions, not a live test.

Audit inherited roles, other credentials and all matching protection patterns. The
most permissive matching rule applies to push and merge permissions; see
[protection-rule interactions](https://docs.gitlab.com/user/project/repository/branches/protection_rules/).

On Free, [approvals are optional](https://docs.gitlab.com/user/project/merge_requests/approvals/).
Required approvals and Code Owner approval are Premium/Ultimate capabilities. A Free
configuration can reserve the final merge action for a human Maintainer, but must
not be presented as enforcing a separate human APPROVE record.

[Project access tokens](https://docs.gitlab.com/user/project/settings/project_access_tokens/)
are project-scoped and have an assigned role. They require Premium/Ultimate on
GitLab.com, but are available with any license on Self-Managed. On GitLab.com Free,
a separate automation user with only the intended project memberships is a different
credential option; its user token must not be described as a project access token.
Token scope, expiry and Git/API behavior still require validation.

[GitLab.com Free limits](https://docs.gitlab.com/user/free_user_limit/) include five
users in top-level private namespaces and three top-level groups for accounts created
after January 27, 2026. A small deployment must still count the intended automation
identities rather than assume unlimited private-namespace membership.

## GitLab read-only code with issue creation

[Fine-grained personal access tokens](https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens/)
are documented for all tiers, GA in 19.2 (beta in 18.10, feature flag removed in 19.6).
Check the target instance rather than assuming a third-party GitLab supports them.
Tokens constrain both resource boundaries and operations; the owner's permissions
must also authorize each request. They are not installation tokens or project tokens.

For [Git over HTTPS](https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_other/),
Code: Download permits clone/pull and LFS download; Code: Push is separate. For the
[REST issue creation endpoint](https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_rest/),
POST /projects/:id/issues is covered by Work Item: Create. That grant includes other
creation endpoints (including discussions), so it is not an issue-only permission.
The documented separation suggests a project-bound token can support read-only Git
and issue creation without code writes; CLI discovery/read permissions and enforcement
through all write APIs still require an integration test.

Legacy [read_repository](https://docs.gitlab.com/security/tokens/access_token_scopes/)
is suitable for Git reads, while api is broad read/write access, including Git over
HTTP for personal tokens. Do not give a broadly privileged user's api token to a
worker merely to enable issue creation. A constrained issue endpoint with credentials
outside the worker is an alternative when native scopes are insufficient.

## Local Git receiving and publication boundaries

[git-receive-pack](https://git-scm.com/docs/git-receive-pack) invokes server hooks;
pre-receive can reject updates before refs change. It supplies the proposed object
IDs and refs; its documentation recommends using the supplied IDs because refs can
change concurrently. [Git configuration](https://git-scm.com/docs/git-config) controls
hook lookup through core.hooksPath, normally under the repository's hooks directory.

Security inference: restricting commands to Git does not make a writable repository
directory safe for a privileged publisher. Keep repository metadata and server hooks
outside worker filesystem writes, bind the receiving endpoint to an authorized
repository/ref namespace, and isolate receiving from remote write credentials.
Pin publication to an object ID; do not execute submitted checkout content or inherit
worker-controlled Git configuration. A fixed publishing API restricts its callers,
but does not reduce what the remote credential could do if the publisher is compromised.
These are design deductions from Git behavior, not an implemented or tested service.

## Forgejo

[Repository permissions](https://forgejo.org/docs/latest/user/collaboration/repo-permissions/)
distinguish Write from Admin: a writer can normally push and merge, while branch
configuration requires Admin/Owner. Thus ordinary Write access alone does not reserve
merging for humans. [Branch protection](https://forgejo.org/docs/latest/user/repository/protection/)
can require approvals and restrict branch operations.

The Codeberg service's [published API schema](https://codeberg.org/swagger.v1.json),
read on the checked date, includes these fields in branch-protection creation/editing:

- `enable_merge_whitelist`, `merge_whitelist_usernames`, `merge_whitelist_teams`.
- `enable_approvals_whitelist`, `approvals_whitelist_username`,
  `approvals_whitelist_teams`, `required_approvals`.
- `dismiss_stale_approvals`, `enable_push`, `apply_to_admins` and
  `protected_file_patterns`.

These support a candidate configuration that limits mergers and counted approvers to
humans, disables direct pushes and expires approvals after changes. Field presence is
verified; interactions, bypass behavior and enforcement on a private repository have
not been tested. Do not turn that schema check into a claim that any Forgejo version
already meets the whole policy. In particular, protected-file patterns are not proof
of an equivalent to GitHub's Workflows permission on every branch.

[Access tokens](https://forgejo.org/docs/latest/user/authentication/token-scope/) can
select specific repositories, including private repositories accessible to the user.
Specific-repository tokens permit repository and issue read/write scopes and restrict
administrative operations. Account permissions and branch rules remain separate
boundaries; give automation a non-admin identity and verify Git plus API behavior.

Self-hosting adds service operation, backups, upgrades and availability work. Choosing
an existing hosted instance would instead require checking that operator's private
repository policy and service limits; Forgejo capability alone does not establish
what a hosted instance offers.

## Candidate validation

Use a disposable private repository, a human identity and two automation identities.
Verify working-branch push and PR/MR creation, denied direct/force push and merge by
either automation identity, reviews from both identities, and a human's final action.
Where required approvals are selected, verify that agent approvals do not count and
that a new change requires human approval again. Include rule edits, inherited roles,
all credential paths and secret-bearing jobs in the boundary check.

These are documentation and schema checks. No accounts, tokens, repository transfers
or deployments were created for this comparison.
