---
description: OpenCode rule discovery, context hooks, DeepSeek cache counters and config reload
category: agents
sources:
  - https://opencode.ai/docs/rules/
  - https://github.com/anomalyco/opencode
  - https://opencode.ai/docs/instructions/
  - https://opencode.ai/docs/plugins/
  - https://opencode.ai/docs/build/plugins/server/#hooks
  - https://api-docs.deepseek.com/guides/kv_cache/
checked: 2026-12-21
---

# OpenCode

## Rules and instructions

- OpenCode reads global rules from `~/.config/opencode/AGENTS.md`; when Claude
  compatibility is enabled it also loads `~/.claude/CLAUDE.md`. Both may be loaded
  together; it is not a fallback that only applies when `AGENTS.md` is missing.

## Request order and DeepSeek usage (2.5.1)

In a standalone run against a local Chat Completions fixture, global rules
preceded the project file path, project rules and environment. Two global
instruction paths symlinked to the same file yielded one copy in this test.
The heading used the resolved target path of a symlink.

- `api.session.hook("context", ...)` edits a single outgoing agent-loop call.
  Checkpoint summaries use `compaction` separately. A local server test
  omitted an insertion during manual compaction and saw it again on the
  first regular request after the summary. Titles and transient generation
  have their own hooks.
- A system text part can combine Code Mode, skill guidance, rules, date
  and environment. Its `metadata.experimental.instructions` lists copies
  of the sources. In 2.5.1, `core/instructions` held global and project
  files together. To preserve everything before the first project path,
  locate the exact global heading and file within that source and edit
  the matching `part.text`, leaving other plugins' edits intact. Inserting
  before the entire part also precedes tool guidance. Check boundaries
  again on upgrade.
- A nested directory's rules can precede the repository root's rules.
  After replacing the root `AGENTS.md`, two further prompts in an existing session
  still exposed its old text to the hook. A fresh session saw the change.
  Check the file too before relying on a declaration to enable a plugin.

With DeepSeek usage reporting 5,555 prompt tokens, 2,048 cache hits and 3,507
misses, the assistant message stored 3,507 in `tokens.input` and 2,048 in
`tokens.cache.read`, even without `prompt_tokens_details`. Adding these
recovers total input in this case. The DeepSeek guide describes persisted
prefix units: a second request may identify a shared prefix that only a third
request can reuse. A longer common string alone does not establish a hit.

## Config reload

- OpenCode 2.5.1 provides `opencode reload` to reload configuration. In a 2026-12-17
  session, editing custom models in `opencode.json` while a serve process was
  running did not refresh the model list; restarting OpenCode (or Paseo) restored
  it. If `opencode reload` does not refresh custom models, restart instead. Paseo's
  stale `service.json` connection issue is recorded in [paseo](paseo.md).
