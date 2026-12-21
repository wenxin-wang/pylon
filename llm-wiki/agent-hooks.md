---
description: Claude Code and Codex hooks, Codex request order and prompt cache boundaries
category: agents
sources:
  - https://code.claude.com/docs/en/hooks
  - https://github.com/anthropics/claude-code/issues/16538
  - https://learn.chatgpt.com/docs/config-file/config-reference
  - https://learn.chatgpt.com/docs/hooks
  - https://learn.chatgpt.com/docs/app-server
  - https://www.turboai.dev/docs/codex/hooks
  - https://codex.danielvaughan.com/2026/04/15/codex-cli-hooks-complete-guide-events-policy-patterns/
  - https://learn.chatgpt.com/docs/config-file/config-sample
  - https://developers.openai.com/api/docs/guides/prompt-caching/
checked: 2026-12-21
---

# Agent hooks

## Claude Code

- `SessionStart`: plain stdout (exit 0) is added to the context; the JSON form uses
  `hookSpecificOutput.additionalContext` with `hookEventName: "SessionStart"`.
  Matchers include the source (startup, resume, clear, compact), so the same hook can
  run again after compaction.
- `PreCompact`: stdout becomes instructions for the compaction summary; it does not
  add context or let the agent act first.
- A reported bug (issue 16538) dropped `additionalContext` from hooks defined in a
  plugin; the workaround was defining them in settings instead. May be fixed.

## Codex CLI

- Hooks are on by default; `features.hooks = false` (old name
  `features.codex_hooks`) turns them off.
- Hooks live in `hooks.json` or inline `[hooks]` in `config.toml`, per layer:
  user `~/.codex/` (`$CODEX_HOME`), system `/etc/codex/`, project `.codex/`, and
  plugins. Matching hooks from all layers run; project layers load only when the
  project is trusted. `hooks.json` has the same shape as
  Claude Code's settings: `{"hooks": {event: [{"matcher", "hooks": [handler]}]}}`.
- User and project hooks run only after the human trusts them in `/hooks`; trust is
  recorded per hook hash, so a changed hook is skipped until trusted again. Managed
  hooks (system, MDM, cloud, `requirements.toml`) are trusted by policy.
- Events: PreModelRequest, PostModelRequest, PreToolUse, PermissionRequest,
  PostToolUse, PreCompact, PostCompact, SessionStart, SessionEnd, SubagentStart,
  SubagentStop, UserPromptSubmit, Stop, Interrupt.
- Only command and MCP tool handlers run; prompt and agent handlers are skipped.
- `SessionStart` can return `hookSpecificOutput.additionalContext`; guides say plain
  stdout also works. Its `source` is startup, resume, clear, compact, or fork.
- `additionalContextLimit` per handler defaults to 2500 tokens: larger context is
  saved to disk and the model sees a preview; `0` passes everything.
- `PreCompact` can't shape the compaction summary: plain stdout is ignored, JSON can
  only stop compaction with `continue: false`, and `hookSpecificOutput` is rejected
  for this event. Claude Code, by contrast, uses PreCompact stdout as instructions
  for the summary.
- Project-scoped `.codex/` config, hooks included, loads only for trusted projects.
  Trust is stored in the user's own config (`[projects."<path>"]` with
  `trust_level = "trusted"`), not in the repo; when the project is untrusted, the
  startup log says so and project hooks are disabled. A sandbox that throws away
  config changes on exit loses the trust too.
- Not supported with cloud orchestration.

### Local client observations (0.163.0)

On 2026-12-03, checked the official Hooks and App Server pages and exercised the
installed 0.163.0 client against a deterministic local Responses endpoint. This
check covers trust, SessionStart, manual compaction and resume; the other event
details above retain their earlier source basis.

- `hooks/list` reports the hook's `key`, `currentHash` and `trustStatus`. An
  untrusted project has no project hooks in the list; trusting the project exposes
  them as `untrusted`, and that alone does not run them.
- In this version, hook trust is saved in the user's `config.toml` at
  `hooks.state."<key>".trusted_hash`, separately from
  `projects."<path>".trust_level`. `config/value/write` can persist these values;
  it writes to the current `CODEX_HOME`, not the project config.
- Keeping that config and the same project path across client restarts preserves
  both trust layers. A changed command produces a different hash and `modified`
  status, so a new session skips it until trusted again. Do not infer this from
  the project trust flag alone or bypass hook trust in a persistence test.
- Plain stdout from a trusted project SessionStart command reached the actual
  request as developer context at startup, after manual compaction, and on resume.
  Changing input data before each event distinguishes fresh execution from an
  old index surviving in history. The model need not run the command itself.
- A loopback Responses fixture can check these client behaviours without provider
  credentials, model fees or assertions about model reasoning. It does not test
  authentication, automatic compaction, or the quality of a generated summary.

### Codex request order (0.177.3)

A local app-server Responses fixture showed the worktree path in the
`AGENTS.md` heading before even the global instructions. SessionStart output
followed the environment. The official Hooks guide limits PreModelRequest to
diagnostics. Neither event offers a way to move those instructions ahead of
the heading.

In a second loopback check, SessionStart output persisted in history.
Starting with A, changing the file to B and sending another prompt still
showed A. Resuming the thread across two app-server restarts produced
A+B and then A+B+B. Returning nothing on resume did not clear old text.
Manual compaction with a fixed summary that omitted the markers left
only the new compact hook output in the next turn. When the fixture
instead returned the old text as the summary, the next request carried
both versions (old in user context, new in developer context). A fork
also inherited prior hook text and ran SessionStart again. UserPromptSubmit
already accumulated A+B on the second prompt. Neither replaces prior
context like [OpenCode's request hook](opencode.md).

A 7,928-byte command output arrived intact. Prepending a 2,643-byte
index to the same handler triggered a preview at the default limit.
Both boundary markers survived even though the middle was truncated.
Setting `additionalContextLimit` to 5,000 delivered this sample intact.
These byte counts are observations, not thresholds.

In a trusted project's `.codex/config.toml`, `developer_instructions` reached
the request before the heading, replacing the user config's value for that
key. It also placed text in a developer message while repository instructions
remained in a user message. Check precedence before moving any guidance.
Fresh threads had distinct `prompt_cache_key` values. The OpenAI API guide
describes automatic routing from GPT-5.6 and later. Implicit caching can
reuse the boundary after the initial consecutive developer messages.
A loopback test cannot identify
a hosted cache boundary or predict reuse.

In five sequential fresh hosted Codex threads (0.177.3, GPT-6.3 Astra),
both baseline requests and all three with the same extra ~2,000 tokens in
`developer_instructions` reported 9,856 cached input tokens on the first
request. Moving static text there did not extend reuse in this sample.
This does not establish a fixed limit or identify a server checkpoint.
Measure a SessionStart preload separately by counting requests and uncached
input through the first request that contains the complete required text.
