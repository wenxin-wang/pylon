---
description: Codex and OpenCode skill discovery, skipped loads and discarded SKILL.md output
category: agents
sources:
  - https://learn.chatgpt.com/docs/build-skills
  - https://github.com/openai/codex/pull/65812
  - https://github.com/openai/codex/blob/rust-v0.177.3/codex-rs/ext/skills/src/render.rs#L85-L96
  - https://github.com/openai/codex/blob/rust-v0.177.3/codex-rs/ext/skills/src/invocation.rs#L40-L109
  - https://github.com/openai/codex/issues/67374
  - https://agentskills.io/client-implementation/adding-skills-support
  - https://opencode.ai/docs/skills/#loading
  - https://github.com/wenxin-wang/pylon/pull/159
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

## How Codex CLI chooses a skill without descriptions

The Agent Skills client guide recommends showing names and descriptions at
discovery time. Codex CLI deliberately diverges here. [PR #65812](https://github.com/openai/codex/pull/65812)
enabled omission by default even for small catalogs. OpenAI cites shorter
prompts and fewer unrelated triggers. A task-specific name can still suggest
the right skill to the model. Conditions found only in the description are
invisible in that list. The CLI picker can still display the description.

The 0.177.3 [renderer](https://github.com/openai/codex/blob/rust-v0.177.3/codex-rs/ext/skills/src/render.rs#L85-L96)
returns an empty description when omission is on. The
[implicit invocation detector](https://github.com/openai/codex/blob/rust-v0.177.3/codex-rs/ext/skills/src/invocation.rs#L40-L109)
identifies skill files or scripts referenced by a command. It does not match
user requests against hidden descriptions or verify that the model saw the body.

Compare `codex debug prompt-input` with `codex debug prompt-input --disable omit_skill_descriptions`.
On 0.177.3 the latter restored the local skill description without a model
turn. For a persistent change, [Build skills](https://learn.chatgpt.com/docs/build-skills)
documents setting `omit_skill_descriptions = false` under `[features]` in
`~/.codex/config.toml` and restarting Codex. Descriptions share the catalog
budget and can still be shortened.

In [issue #67374](https://github.com/openai/codex/issues/67374), a user reported
that the model read a camera skill on neither of two tasks by default and on
both with descriptions restored. Both settings produced correct answers.
This small comparison does not establish a general activation rate.

## When a named skill never reaches the model

In a separate live test, the repository asked the agent to follow a global
skill by name without prescribing how to load it. The user asked for the
version from `VERSION` in one line. Only the installed skill body specified
a random code to include alongside the version.

| Client and model | Without the body in the initial prompt | With the body in the initial prompt |
|---|---|---|
| Codex 0.177.3, GPT-6.3 Astra, low | Ran `cat …/SKILL.md >/dev/null && cat VERSION`. The command succeeded but returned only the version. The reply omitted the code. | Read only `VERSION` and included the correct code. |
| OpenCode 2.5.1, DeepSeek Flash | Read only `VERSION` and omitted the code. A local replay confirmed that the description and the `skill` tool were available. | Read only `VERSION` and included the correct code. |

One session per cell shows two ways to miss a rule silently. It cannot establish
frequency, intent, or the effect of changing the repository wording.

### Open questions

- Does Codex discard the body again when the task requires more than a short
  lookup? Check the actual tool output even when a command names `SKILL.md`.
- Does OpenCode load the skill more often when its description names the
  specific task instead of describing which repositories it applies to?
  Keep the task and repository instructions fixed when varying the description.

Track what the first request advertises, whether a tool returns the body,
and whether the answer follows the test rule separately.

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
