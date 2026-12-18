---
description: OpenCode rule discovery and model config reload behavior
category: agents
sources:
  - https://opencode.ai/docs/rules/
  - https://github.com/anomalyco/opencode
checked: 2026-12-18
---

# OpenCode

## Rules and instructions

- OpenCode reads global rules from `~/.config/opencode/AGENTS.md`; when Claude
  compatibility is enabled it also loads `~/.claude/CLAUDE.md`. Both may be loaded
  together; it is not a fallback that only applies when `AGENTS.md` is missing.

## Config reload

- OpenCode 2.5.1 provides `opencode reload` to reload configuration. In a 2026-12-17
  session, editing custom models in `opencode.json` while a serve process was
  running did not refresh the model list; restarting OpenCode (or Paseo) restored
  it. If `opencode reload` does not refresh custom models, restart instead. Paseo's
  stale `service.json` connection issue is recorded in [paseo](paseo.md).
