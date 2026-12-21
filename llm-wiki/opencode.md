---
description: OpenCode rule discovery, context hooks, DeepSeek cache counters and config reload
category: agents
sources:
  - https://opencode.ai/docs/rules/
  - https://github.com/anomalyco/opencode
  - https://opencode.ai/docs/instructions/
  - https://opencode.ai/docs/plugins/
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
A project plugin in `.opencode/plugins/` could insert text through
`api.session.hook("context", ...)` before the first `ctx.system` block
containing the project rules path. Appending to the array put the text after
the environment. A single block can also contain Code Mode and global rules.
Treat block boundaries as version-specific.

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
