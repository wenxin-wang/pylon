---
description: OpenCode rules, hooks, DeepSeek cache, config reload and model discovery
category: agents
sources:
  - https://opencode.ai/docs/rules/
  - https://github.com/anomalyco/opencode
  - https://opencode.ai/docs/instructions/
  - https://opencode.ai/docs/plugins/
  - https://opencode.ai/docs/build/plugins/server/#hooks
  - https://api-docs.deepseek.com/guides/kv_cache/
  - https://github.com/anomalyco/opencode/blob/v2.6.7/packages/core/src/session/prompt.ts
  - https://github.com/anomalyco/opencode/blob/v2.6.7/packages/core/src/config/plugin/provider.ts
  - https://github.com/anomalyco/opencode/blob/v2.6.7/packages/core/src/plugin/provider/discovery.ts
  - https://github.com/anomalyco/opencode/blob/v2.6.7/packages/core/src/shared-cache.ts
  - https://github.com/anomalyco/opencode/blob/v2.6.7/packages/schema/src/config/provider.ts
  - https://github.com/anomalyco/opencode/issues/71458
checked: 2026-12-30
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

## Cold-location catalog and provider model discovery (2.5.1–2.6.7)

Checked against `v2.5.1` (`SessionPrompt.prepare`) and `v2.6.7` source on 2026-12-30.

- **Static models vs. raw catalog HTTP reads**: `SessionPrompt.prepare` awaits
  `Plugin.awaitActivation` before triggering `session.hook("prompt")` and before
  `SessionRunnerModel.select` resolves the session's model. Built-in
  `opencode.config.provider` registers its `ctx.provider.transform` synchronously during
  activation, so models declared statically under `providers.<id>.models` are already in
  the catalog by the first turn's `SessionPrompt.prepare`. Raw HTTP catalog endpoints
  (`GET /api/model`, `GET /api/provider`, `GET /api/plugin`) can still return `200` with
  partial data before a cold Location finishes activating
  ([#71458](https://github.com/anomalyco/opencode/issues/71458)), so probing with
  `opencode api get /api/model` does not reflect first-turn prompt readiness.
- **Native gateway discovery (`2.6.7`)**: Custom providers can configure
  `providers.<id>.discovery` with `format` (`"openai"`, `"openrouter"`, or `"litellm"`)
  and optional `path` (defaulting to `baseURL`'s path plus `/models`, or for LiteLLM
  `baseURL`'s path with any trailing `/v1` stripped plus `/v1/model/info`). Built-in
  `GatewayDiscoveryPlugin` forks `refresh()` in a background `FiberHandle` rather than
  blocking `Plugin.awaitActivation`, backed by an in-process `SharedCache` (10-minute
  freshness, 24-hour eviction when unread, 3 transient HTTP retries) shared across
  Locations.
- **Practical boundaries**: Once an `opencode serve` process has fetched a gateway list
  and the cache entry is still fresh under the same cache key (provider, endpoint,
  credentials/headers/TLS, and format), new worktrees hit `SharedCache` instead of
  repeating cold HTTP discovery, though an immediate prompt right after server restart
  can still race the first async fetch. Native `format: "openai"` reads model IDs only
  (inheriting metadata for known IDs from OpenCode's built-in catalog) and lacks regex
  filters or alias-to-`models.dev` metadata remapping. For renamed/custom model IDs that
  need explicit `limit`, `capabilities`, or `variants`—and zero cold-start race even
  right after server restart—declare them under `providers.<id>.models`.
