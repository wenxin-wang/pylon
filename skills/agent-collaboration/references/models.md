# Model & Harness Capability Notes

Notes on model and harness behavior for tuning `~/.config/agent-collaboration/models.toml` or handling unfamiliar tasks and harness quirks.

## How to Use and Update

- **Do not log routine tasks.** Update this file only on notable outliers (surprisingly strong win, unexpected failure, or systematic quirk) or explicit head-to-head comparisons.
- **Update flow**: Append a concise dated bullet under `## Observations & Comparisons` (via a normal `pylon` PR, or flag it to the human). Periodically fold recurring patterns into `## Model & Harness Profiles`, prune folded bullets, and propose priority-list adjustments for `~/.config/agent-collaboration/models.toml` (editing a running host's local config still requires the human's approval).
- **Keep `Profiles` and `Observations` non-overlapping**: `## Model & Harness Profiles` holds current capability conclusions plus coverage/sample size (e.g., `review-only, n=1`) without single-run timings, activity counts, or volatile pricing multipliers. `## Observations & Comparisons` holds dated single-run metrics and conditions until folded and pruned.
- **Record task kind and control conditions**: Each comparison states `task kind` (`exec` / `search` / `review`), `harness + mode` (especially whether test/script execution was allowed), and sample size so mode limits or single-task quirks are not over-generalized into model traits.
- **Soft size cap (~100 lines)**: Keep the file scannable; past ~100 lines, fold and prune older `Observations` rather than letting it grow into a chronological log.
- **Privacy boundary**: Never record secrets, tokens, or work-confidential details here (`pylon` is a public repo and syncs to all boxes); keep host-only or confidential remarks in local `~/.config/agent-collaboration/models.toml` comments.

## Model & Harness Profiles

### `gemini-4-neon` (Antigravity / OpenCode)
- **Strengths**: Strongest current choice for design, research, synthesis, and decision-making as main agent.
- **Constraints**: Subject to tighter budget limits.
- **Harness notes**:
  - `antigravity`: Official harness with lazy-loading MCP tools (~185 tokens upfront for 44 Paseo tools); unavailable on some work hosts; `plan` mode is soft-read-only; `delegate.py` sets `write_mode = "full-access"` unconditionally for `exec`/`spawn` because `accept-edits` prompts on commands/tools and Paseo rejects switching to or from `full-access` while a turn is active (override via `models.toml` or `--mode` on unsandboxed host daemons); known Paseo question-reply friction.
  - `opencode`: Works consistently across home, work, and boxes; `plan` mode restricts normal code edits but still allows plan-file edits and permissioned shell commands (verified via `opencode debug agent plan --pure` on `1.17.14`), so treat it as soft-read-only and keep snapshot verification; loads full MCP schemas (~7k tokens for 44 tools unless trimmed via `paseoTools`). Head-to-head feel vs. `antigravity` is still pending.

### `gpt-6.3-astra` (`codex`, default `effort = xhigh`)
- **Strengths**: Capable of hard, multi-file implementation when given a clear design/handoff, and strong at independent PR/design review (catches edge cases, cross-service bugs, guardrail bypasses, and source discrepancies with low false-positive rate).
- **Watch-outs (`review`, `codex` `xhigh`, `n=1`)**: Tends to over-classify narrow-window races and pre-existing edge cases as `Blocker` on low-frequency single-user changes. Keep `xhigh` for high-risk security, isolation, or concurrency audits; for routine changes, state concurrency non-goals explicitly in the brief and consider `--effort high` or a single lighter reviewer.
- **Harness notes (`codex`)**:
  - Soft-read-only in `auto` mode (maps to `workspace-write`, and its inner sandbox blocks `AF_INET` sockets and Unix sockets such as `/run/box/paseo.sock` with `EPERM`, so shell-level `paseo --host unix:///run/box/paseo.sock` CLI fallback fails inside `auto` while native Paseo MCP still works via the parent `app-server` loopback endpoint with per-tool approval prompts). Use `full-access` for sandboxed/in-box writable tasks, and `snapshot --compare` for reviews.
  - Under overly strict "no writes" wording in review briefs, it may skip running unit tests; keep the explicit `/tmp` test allowance in review briefs.
  - Full 44 Paseo MCP tools + global instructions + `workshop` skill took ~16.1k input tokens (~6.2% of 258k window, ~98% cache hit).

### `claude-opus-5-5` (`claude` / `opencode`, default `effort = high`)
- **Strengths**: Strong alternative for independent review and repository-level implementation.
- **Harness notes (`claude`)**:
  - `plan` mode is read-only; Paseo MCP injection requires Claude Code `>= 2.1.326` (failed on `2.1.287`; verified on `2.1.358` + Paseo `0.23.0` with 47 deferred Paseo MCP tools loaded via `ToolSearch`).

### `qoder` models (`qoder` ACP, `mode = auto`)
- **Tier split (`review` `n=1`, `search` `n=1`, `vision chart reading` `n=1`, `main-agent handoff` `n=1`; bounded `exec` still pending)**:
  - `qoder/ultimate` (top tier, effective `xhigh`): Strongest `qoder` option for independent review (traces cross-service/end-to-end call chains comparably to `gpt-6.3-astra` with zero false positives and proactive `/tmp` reproductions, at higher latency) and for high-rigor `search` audits (only model citing exact `file:line` references and surfacing subtle routing/protocol edge cases).
  - `DeepSeek-Flash` (budget tier via `qoder`, effective `high`): Fastest with high information density on routine `search` (including exact bundle offset/line pinpointing). For `review`, strong on localized diff checks and unit-test/repro verification, but misses cross-service gaps when used alone. As a `main-agent` on execution/wrap-up (`n=1`), reliable at repo gates and approval boundaries, but rougher on communication hygiene and pre-publish confirmation (heavy shell probing on cold handoff, occasional unverified metadata or skipping PR title/body confirmation)—usable for supervised wrap-up, not yet hands-off main-agent autonomy. Supports vision via `qoder` (chart reading, `n=1`), suitable for delegated batch chart/screenshot inspection; under `opencode`, `deepseek/deepseek-flash` also advertises `supportsAttachments: true` (direct `opencode` vision quality not yet tested).
  - `qoder/auto` (low-mid tier): Broadest `search` coverage and most complete enumerations (though slower when mid-run compaction triggers re-reads); in `review`, stays close to the diff and is dominated by `qoder/ultimate` and `DeepSeek-Flash`.
  - `DeepSeek-V4-Pro` (mid tier via `qoder`): Dominated by `DeepSeek-Flash` (value) and `qoder/ultimate` (depth) in both `review` and `search`, with occasional conditional-branch misreads in `search`. Under `opencode`, `deepseek/deepseek-v4-pro` advertises `supportsAttachments: false` (do not use for vision tasks).
  - `Kimi-K3.1-Pro` (high-mid tier via `qoder`): Very narrow `review` recall with slow/noisy tool retries; in `search`, accurate on boundaries but step-heavy and partly reliant on existing docs—worse value than `DeepSeek-Flash` / `qoder/auto`.
- **Harness notes (`qoder` ACP)**:
  - `mode = auto` ran parallel review/search agents with zero permission deadlocks and clean `snapshot --compare` checks.
  - `lastUsage` reports `0` tokens/cost via ACP; higher tool-call volume than `opencode`/`codex` adds wall-clock latency. Keep `paseoTools` enabled unless latency becomes an issue.
  - **Background subagent quirk** (Qoder CLI `1.1.109` `--acp` + Paseo `0.21.3` `GenericACPAgentClient`):
    - When a model invokes Qoder's internal background `Agent` tool (common on `DeepSeek-V4-Pro`, `Kimi-K3.1-Pro`, and `qoder/ultimate` in multi-question search), Qoder's ACP adapter returns `stopReason: "end_turn"` before background `taskRegistry` finishes (awaiting only exists in the headless `-p` path) and drops later events, causing Paseo to end the run with no final summary.
    - Injected background events also omit `parent_tool_use_id` and `messageId`, causing Paseo to interleave main and subagent text under one fallback ID.
    - **Workaround**: Pass `--disallowed-tools Agent` in `~/.paseo/config.json` under `qoder.command` (do *not* use Paseo's `disallowedTools` field—`0.21.3` `GenericACPAgentClient` ignores it); if not disabled at provider level, explicitly forbid internal background subagents in the prompt.

### OpenCode cost accounting
- **Static cost-accounting quirk** (verified on OpenCode `v2.5.1` with `deepseek/deepseek-flash`): `opencode.db` (`session_v2.cost` and `session_message.data` `cost`) applies a static set of USD token rates—for `deepseek/deepseek-flash` on `v2.5.1`, the off-peak USD rate set—across both peak and off-peak calls, ignoring time-of-day pricing tiers and non-USD billing currencies.
- **Estimating spend from local logs**: For providers with time-of-day tiers or non-USD billing (such as DeepSeek), do not rely on stored `cost`. Instead, estimate spend from retained `session_message` rows using `data` `tokens` (`input`, `cache.read`, `cache.write` if non-zero, plus `output` and `reasoning`, which are disjoint completion buckets for `deepseek/deepseek-flash`) and `time_created` (millisecond Unix timestamp) against the provider's pricing schedule and billing currency in effect at the time of each request. Cross-check message totals against `session_v2` totals when auditing historical sessions (the two can diverge on some sessions), and treat the provider's billing statement as authoritative.

## Observations & Comparisons

- **2026-12-16 · Blind `review` (`n=1`, 10-file multi-module PR; `qoder` ACP `auto` [tests allowed] vs. `opencode/github-copilot/gpt-6.3-astra` `plan`/`xhigh` [static-only])**: Only `gpt-6.3-astra` (2m11s) and `qoder/ultimate` (5m44s, 2.00x) caught all three cross-service bugs with zero false positives. `DeepSeek-Flash` (8m50s, 0.10x) caught two localized bugs missed by both top models via tests/repros, beating `qoder/auto` (10m33s, 0.30x), `DeepSeek-V4-Pro` (11m30s, 0.50x), and `Kimi-K3.1-Pro` (20m23s, 1.00x). Detailed conclusions folded into Profiles above.
- **2026-12-16 · Architecture `search` (`n=1`, multi-service backend + onboard client; `qoder` ACP `auto` vs. OpenCode `explore` [`gemini-4-neon`])**: In R1, `DeepSeek-Flash` and `qoder/auto` avoided internal subagents and finished cleanly while the three reasoning models hit the Qoder ACP internal-subagent bug; in R2 (subagents forbidden), those three reasoning models finished in one pass. `DeepSeek-Flash` (0.10x, 56 updates) was fastest with high density and beat the built-in `explore` baseline on accuracy and coverage, `qoder/auto` (0.30x, 71 updates) had broadest enumeration, and `qoder/ultimate` (2.00x, 188 updates) had the deepest `file:line` protocol audit. Detailed conclusions folded into Profiles above.
- **2026-12-28 · Multi-round `review` (`n=1`, ~70-line single-user host-config switch PR; `codex` `gpt-6.3-astra` `auto`/`xhigh` [tests allowed] vs. `opencode` `deepseek-flash` `plan`/`high` [tests allowed])**: Across rounds 1–2, `gpt-6.3-astra` flagged 4 `Blocker` items by injecting deterministic pauses for microsecond TOCTOU races, mid-fetch config edits, and a pre-existing `origin/main` race, expanding the core diff ~5x when fixed uncritically; `deepseek-flash` reported 0 `Blocker` items across all 3 rounds, caught a real user-facing doc bug in R1, and classified the narrow `readlink` `EINVAL` race as `Deferrable` in R2. Folded into `gpt-6.3-astra` Watch-outs above.
- **2026-12-29 · Vision chart reading (`n=1`, 5 PNG charts during a redraw `exec` task; `qoder` ACP `auto` / `DeepSeek-Flash`)**: Accurately extracted titles, axes, numbers, and styling from local PNG charts, showing multi-chart reading/triage can be delegated instead of loading all images into the main-agent context (end-to-end redraw comparison not yet separately benchmarked). Folded into Profiles above.
- **Pending comparison**: `gemini-4-neon` on `antigravity` vs. `opencode` (same design/research task: tool reliability, interaction smoothness, and token cost).
- **Pending evaluation**: Head-to-head `exec` (bounded implementation) benchmark for `qoder/ultimate`, `qoder/auto`, `DeepSeek-Flash`, and `DeepSeek-V4-Pro` (via `qoder`) vs. `gpt-6.3-astra` on the next suitable implementation task.
