---
description: Codex and OpenCode skill descriptions, explicit mentions and initial request contents
category: agents
sources:
  - https://learn.chatgpt.com/docs/build-skills
  - https://opencode.ai/docs/skills/#loading
checked: 2026-12-22
---

# What reaches the first model request

Codex CLI's default skill list dropped descriptions in 0.176.0, according to
Build skills. The model can still select a skill by name. OpenCode advertises
the description and lets the model request the body through the `skill` tool.

Local HTTP fixtures captured the first request for a version query with an
installed `report-lint` skill whose description explicitly matched that query.
The repository's `AGENTS.md` asked the agent to follow the skill by name.

| Client | Initial list | What included the body |
|---|---|---|
| Codex 0.177.3, `codex exec` | Name and path | Only `$report-lint` in the user prompt. A plain name there or `$report-lint` in `AGENTS.md` did not. |
| OpenCode 2.5.1, `opencode --standalone run` | ID, name and description | None of the tested forms, including literal `@report-lint` in the CLI argument or in `AGENTS.md`. |

The fixtures stopped at the first request. They did not test a subsequent
tool call or selecting a mention in an interactive client.

# Local Codex skills

The official Build skills page documents user skills at `~/.agents/skills` and
repository skills in `.agents/skills` directories from the working directory up
to the repository root. Codex follows symlinked skill directories. Same-name
skills are not merged; both can appear in selectors.

The page says changes are detected automatically, with a restart if an update
does not appear. This is current documentation, not evidence for a particular
installed version or an already-running session.

Inference: writable discovery directories can contain local skills alongside
links to a read-only source. Discovery alone does not establish that a skill's
scripts, binary dependencies or runtime permissions are available; verify an
actual invocation in the target execution environment.
