---
name: workshop
description: Shared conventions for repos whose AGENTS.md declares them workshops. Read this file in full before work there. Load the linked rules only when their tasks arise.
---

# Workshop conventions

A workshop is a repo that agents advance and the human reviews and merges.
**The human must always be able to understand it.** Its `AGENTS.md` holds standing
rules and workshop-specific choices, taking precedence over this skill.

Never modify `vendor/`. Maintained code, tests, commands and deployment configuration
must not depend on `exp/` or its archive.

Workshops use PARA (Projects, Areas, Resources, Archives) to organize work and
information by current use. Before creating or moving files, working on experiments,
or changing skills, repo entry points or layout, read
[the layout rules](references/layout.md).

## Finding work

Read the area's standards in the root `README.md` area table and its linked entry.
Find relevant projects in `docs/projects/README.md` and read their outcomes,
`TODO.md` and decisions. When choosing work, follow the outcome links in
`docs/priorities.md`, recommend the highest-priority feasible action and identify
useful work while blocked. A bounded task can proceed without priorities or
replanning. Ask about unresolved scope or design choices. Do not reconfirm
authorized work.

## Areas and levels

An area's entry states scope, maintenance standard, usage, guides and relevant
projects. Areas describe responsibility; code modules describe implementation and
may serve several areas. Routine maintenance need not start a project.

| Level | What the human understands | Required evidence |
|---|---|---|
| use | Purpose and use | Guide and appropriate checks; replace if broken |
| operate | Permissions, secrets, data, network, hosts; failure and recovery | A "Blast radius" section in the area entry |
| explain | Design and key decisions, as well as operation | The human participates in design; blast radius documented |

Levels propagate down **implementation dependencies**: shared code and automation,
and their responsible area, carry at least the highest dependent area's level.
Keep one shared implementation. A resource citation or area label does not propagate
levels.

Unless already authorized, stop and ask the human before:

- Adding or removing an area, changing its scope, standard or level. For a dependency
  that raises a level, name the dependent and the old and required levels.
- Widening an operate or explain area's blast radius; update its entry with approval.
- Choosing an explain area's design: present options, costs and a recommendation.
- Adding an implementation language outside `AGENTS.md` (experiments under `exp/`
  may choose freely), an external dependency (package, service or third-party repo),
  or changing the declared layout.

Routine branch/PR work that is reversible and stays within the boundaries above
(such as tidying directories, adding files, or archiving an inactive independent
experiment) needs no upfront confirmation—include it in the PR with clear
rationale for the human to review on merge.

Outcomes and priorities do not themselves grant deployment, permission or design
authority. Bring new work back for prioritization before expanding agreed scope.

## Docs and knowledge

- Agents call the owner "the human" (中文“人”) and the AI "agent", never write in
  the human's voice. Preserve any explicitly designated human-written passages.
- `docs/glossary.md` fixes one name per concept and one concept per name for
  repo-specific terms and local names that could conflict across docs; register
  those before reuse, and explain ordinary domain terms inline on first mention.
- Root `README.md`, `AGENTS.md` and skills are English; `docs/` is Chinese. Keep
  identifiers, commands and paths as written.
- Write for human reading, not telegraphic compression: keep complete sentences
  (subject, verb, cause/effect) in `docs/`, `TODO.md` and PR bodies, and explain
  abbreviations or internal terms so a reader need not open the code to follow.
  Keep one point per bullet; when a record covers three or more dimensions (such
  as checks, failure handling, and remaining gaps), split it into labeled
  sub-bullets or a short table instead of packing them into one dense line.
- Update the guide in the same PR as a usage change. Before writing docs or
  researching a topic, read [the documentation rules](references/docs.md).
  Consult related resources first. Keep repo facts and decisions in human-facing
  docs. A public workshop retains only public material.

**Docs may cite `llm-wiki/` only in a References (参考) section at their end. Write every
conclusion a doc relies on in that doc itself for human review. `src/` and `env/`
never reference the wiki.** This boundary applies even when only editing a doc.

At startup, on resume and after compaction, if the repo has `llm-wiki/` and no index reached
context, run `python3 <this skill>/scripts/llm_wiki_index.py` from the repo. Skip a
duplicate if a hook supplied it. Installed paths include
`~/.agents/skills/workshop/` and `~/.claude/skills/workshop/`.
Before researching with, editing or archiving wiki material, read
[the wiki rules](references/llm-wiki.md), then relevant pages. The wiki holds reusable
**external knowledge** for agents.

## Projects and priorities

Before creating, planning, advancing or closing a project, or changing priorities,
read [the project workflow](references/projects.md). Use the
[project template](project-template/README.md). Outcomes, acceptance criteria and
scope are the human's choices; an explicit request can settle them without another
confirmation. Progress and acceptance evidence have one home: the project's
`TODO.md`. Completing steps alone does not complete an outcome.

## Archives

Before archiving or reviving material, read [the archive rules](references/archives.md).

## Memory, skills and collaboration

A tool's private memory holds nothing another agent needs. Shared knowledge and
progress belong in the locations above. An agent may work across workshops and
linked repos within the authorized task; the brief is `TODO.md` and its handoff,
the report is the PR. For delegating implementation or review to another agent
via Paseo MCP or CLI, use the global `agent-collaboration` skill.

## Submitting

- One worktree per session, on a branch. Rebase onto latest `main` before submitting;
  create the PR with `gh pr create`. One change per PR, readable in one sitting.
- When you open a PR as a bot, including a draft, request the human's review.
  Default to `wenxin-wang` only for base repositories under `github.com/wenxin-wang/`.
  Elsewhere, use the human's confirmed account for the base repository or ask
  if unknown. Skip the request if that account authored the PR or already has
  a pending request. Verify the request on GitHub and report any failure with
  the reason and PR link. Do not seek extra access to add a reviewer.
  <!-- TODO: Configure the human's reviewer account per GitHub host and repository
       so work repositories use the human's work account. -->
- Title: `<area>: <short description>`, using the primary area in `README.md`.
  Link related projects and other affected areas in the body. For workshop-wide
  changes without an area, use a fallback prefix declared in `AGENTS.md`.
- Write concisely for the human: first line states the effect, followed by what
  was verified and any decisions, blast-radius changes, or deployment steps needed.
  Avoid boilerplate disclaimers. Wiki changes get a separate skippable section.
  Link related project docs instead of repeating details.
- PRs stacked on unmerged branches stay draft; when their base merges, promptly
  retarget them to `main`.

## Reviewing

Never push to the PR under review. Run experiments in `/tmp` outside the author's
worktree. Before reviewing or responding to review, read
[the review rules](references/reviewing.md).

## Running and verifying

- Keep full failing-test output; measure before performance conclusions.
- Long tasks must survive the session: provide start/status commands for the human
  to launch.
