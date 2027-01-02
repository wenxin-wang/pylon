---
name: agent-collaboration
description: Delegate repo edits and bounded execution (exec), codebase search, or independent review via Paseo MCP or CLI with per-host model priorities, parallel search/review, worktree checks, and three-round review limits. Spawn an independent visible main session when the human explicitly requests one. Load linked reference files only when their topics arise.
---

# Agent Collaboration

Delegate well-bounded tasks to a **delegated agent** via **Paseo MCP** (with `scripts/delegate.py` handling model resolution, hidden workspace/project setup, snapshots, and completion checks) while keeping the main agent accountable for understanding, verification, and explaining results to the human.

> **Paseo delegated agents vs. built-in subagents**: Use Paseo MCP (`create_agent`) for independent delegation, including across providers. A harness's built-in subagent (e.g., `invoke_subagent`) runs inside the current harness and its provider account/quota.

**Load linked references only when needed:**
- Spawning an independent visible main session (`spawn`): [references/spawn.md](references/spawn.md)
- Editing `models.toml`, overriding `--harness`, host-provider guardrails, MCP-without-CLI (`resolve --no-preflight`), or Paseo CLI fallback (`delegate.py run`/`send`/`collect`): [references/cli-and-config.md](references/cli-and-config.md)
- Model capability notes and harness quirks: [references/models.md](references/models.md)

## Principles and Task Kinds

- **Main agent owns the outcome and handoff.** Keep delegation tree-shaped (**max depth 2**: main agent -> delegated agent; delegated agents must not delegate further). **Delegated output is evidence, not authority**: verify claims, diffs, and test runs firsthand before presenting a PR or answer to the human; read pinpointed files directly for critical architecture or security decisions. For multi-image factual triage or mechanical redraw checks, prefer a structured per-image text report over loading every image into main context, opening individual images firsthand only on disputes or spot-checks (keep creative visual quality review with the main agent).
- **Choose the task kind**:
  1. **`exec` (repo edits & bounded execution)**: Writable. Use a separate hidden worktree for repo edits, or reuse an existing workspace for non-repo work. Reuse the same agent for follow-ups (`send_agent_prompt`).
  2. **`search` (codebase search / fact-finding / visual inspection)**: Non-mutating, targets an existing checkout. No round limit; reuse the same instance for follow-ups.
  3. **`review` (code/PR or design review)**: Non-mutating, targets an existing checkout. **Fresh instance per round** (never reuse via `send_agent_prompt`): routine = 1 round default (max 2 if a confirmed Blocker needs re-check); high-risk = max 3 rounds cumulative. Unit tests and `/tmp` scratch scripts are encouraged (`PYTHONDONTWRITEBYTECODE=1` or a `/tmp` copy), while **never modifying, committing, or pushing inside the target worktree**.
  4. **`spawn` (independent main session)**: Visible session only when the human explicitly asks; see [references/spawn.md](references/spawn.md).

## Delegation Workflow (`delegate.py` + Paseo MCP)

Use Paseo MCP tools together with `delegate.py prepare` / `verify` / `cleanup` (if Paseo MCP or `paseo` CLI is unavailable, see [references/cli-and-config.md](references/cli-and-config.md)).

### 1. Prepare (`delegate.py prepare`)

`prepare` resolves per-host `~/.config/agent-collaboration/models.toml` defaults (using `full-access` for `codex`/`antigravity` inside pylon boxes and `auto`/`plan` on host daemons, plus host-provider guardrails), ensures proper project ownership and a hidden background workspace when needed, captures a before-run snapshot for `search`/`review`, and emits ready-to-call `mcp_create_agents` payloads plus a `run_id`:

```bash
# Routine (single-model) or high-risk (parallel) review of a checkout
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py prepare \
  --kind review --tier <routine|high-risk> --round <1|2|3> [--cwd <target_cwd>] [--title "<title>"]

# Non-mutating search (add --vision for image/chart tasks; omit --model for defaults)
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py prepare \
  --kind search [--cwd <target_cwd>] [--vision] [--model <alias>...]

# Writable exec in a new hidden worktree (or --current-workspace / --workspace <id> for non-repo work)
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py prepare \
  --kind exec --base refs/remotes/origin/main --new-branch <branch> [--path <repo_dir>] [--title "<title>"]

# Refill one failed parallel slot while keeping the same workspace and before-snapshot
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py prepare \
  --kind review --run-id <run_id> --slot <n> --exclude-model <failed_model>
```

- **Explicit model wins**: Pass `--model <alias>` (repeatable for parallel `search`/`review`) whenever the human names specific model(s); pass `--avoid-family <family>` only when requested.

### 2. Launch via Paseo MCP (`create_agent`)

Call MCP `create_agent` for each entry in `mcp_create_agents`, adding `initialPrompt`. Keep `background` omitted (so it stays hidden from the sidebar while visible in Paseo's Subagents panel) and `subscribe: true` (already set in the payload). **Do not poll**—wait for the subscription completion notification.

- For `exec` or `search` follow-ups, reuse the same instance via `send_agent_prompt(agentId=..., prompt=...)` (if `subscribed` is `false`, call `subscribe_agent`). Never reuse a `review` agent.

### 3. Verify and Clean Up (`delegate.py verify` / `cleanup`)

Require a normal completion notification (`event="finished"` / settled idle—never `errored`, `cancelled`, or `closed`). After all launched agents finish normally (and after every `search`/`exec` follow-up turn), run:

```bash
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py verify <run_id> <agent_id...> [--keep-workspace]
```

`verify` checks all completion invariants (`status == "idle"`, `nextTurnPending`, `pendingPermissions`, `backgroundWork`, `waitingOn`, `workspaceId`, `cwd`, `kind`/`round`/`run`/`slot` labels, no turn errors/cancellations, non-empty reply), fetches the full untruncated reply from Paseo logs, and verifies target-worktree immutability for `search`/`review` (exits `3` if modified, `2` if incomplete).

- **Cleanup**: For `review`, `verify` automatically archives a temporary workspace it created (and removes the run state) once every prepared slot passes; pass `--keep-workspace` if you see a plain-text safety refusal and plan to refill via `prepare --run-id <run_id>`. For `exec` (only after local integration/verification) and finished `search` runs, run `delegate.py cleanup <run_id>` (or pass `--cleanup` on a complete final `search` `verify`). Never delete Paseo projects; report any stray project to the human.

## Delegation Brief Checklists

Include in **all** briefs: max 2 delegation levels (do not delegate further); no secrets, credentials, tokens, pairing URLs, or host-private config in prompts, args, or logs. For image-heavy tasks, pass `--vision` to `prepare` and ask for a structured per-image text report (path, extracted labels/values/issues, pass/fail).

- **`exec`**: Goal, context/docs/`TODO.md`, exclusions, rejected approaches, acceptance criteria and required tests. For repo edits, state `base_ref`, commit/diff delivery, and no push/PR unless asked; request branch, commit, worktree path, changed files, and test output. For non-repo work, state target state, allowed/prohibited actions, temp cleanup, and verification evidence.
- **`search`**: Concrete factual questions, target scope (repo/dirs/refs), read-only rule, expected `path:line` citations, verbatim signatures/quotes, and unchecked areas.
- **`review`**: Branch/commit/design scope, actual stakes and risk tier (**routine** vs. **high-risk**), realistic usage/concurrency assumptions and non-goals (for routine changes, rule out artificial microsecond TOCTOU races, theoretical-concurrency refactors, and pre-existing edge cases as blockers), proportionality (zero findings is a good outcome; skip churny polish), worktree immutability with `/tmp` tests encouraged (`PYTHONDONTWRITEBYTECODE=1`), round focus (R2 converges on R1 fixes + newly discovered independent Blockers; R3 may diverge on structural issues), and expected structure (verdict, factual discrepancies, `Blocker`/`Deferrable`/`Low-impact` findings with location/trigger/impact, human decisions, unverified items).

## Stop Rules and Boundaries

1. **Require verified completion and immutability**: Never treat `timeout`, `permission`, `error`, `cancelled`, `closed`, an empty reply, or a non-zero `verify` exit (`2` incomplete / `3` mutated) as "no findings" (MCP requires `event="finished"` plus exit `0` from `verify`; CLI requires `completed_normally == true`). For parallel reviews, synthesize and deduplicate findings while attributing source models.
2. **Do not absorb failed delegations**: Never take over a failed delegation's multi-turn work in the main session or a built-in subagent without the human's approval.
   - **Stop and ask the human** on quota, billing, auth, permission, config, or other non-transient errors.
   - **Exceptions — transient errors** (5xx/timeouts) and **model safety/content-policy refusals** (e.g., false-positive cybersecurity flag on security/credential code): first verify the prior run failed, stopped, and is safe to repeat (especially for `exec`). Then for transient errors, retry once or—unless a specific model was requested—refill only the failed slot via `prepare --run-id <id> --slot <n> --exclude-model <model>`. For safety refusals (unless a specific model was requested), refill only the failed slot with the next unused same-tier or lower-cost candidate and report the refusal and fallback in your summary. Stop and ask if no suitable candidate remains or the fallback fails.
   - **Parallel fan-out partial failure**: If one slot fails and needs human input while sibling slots are still running, let running siblings finish first (do not cancel them), verify their results, and present them alongside the failed slot's error so the human can decide whether to proceed as-is or refill only the failed slot.
3. **Review stop rules**:
   - **Risk tier and budget**: Default to **routine** (`--tier routine`, single model, 1 round default, max 2 if a confirmed Blocker needs re-check). Escalate to **high-risk** (`--tier high-risk`, parallel fan-out, max 3 rounds cumulative across the task, never reset) only when touching security/permission boundaries, credentials/privacy, irreversible data writes, concurrent/multi-tenant shared state, or when the repo's `AGENTS.md` requires stricter review.
   - **Impact tiers and fix thresholds**: **Blocker** = silent wrong result, irreversible/data damage, or broken core functionality introduced or materially worsened by the change and realistically triggerable under its risk profile. **Deferrable** = non-blocking detectable failure, pre-existing edge case, or minor miss. **Low-impact** = contrived edge case or style nit. Round 1 fixes confirmed Blockers and clearly worthwhile Deferrables (skip Low-impact nits and churny polish, noting skipped items); rounds 2–3 fix confirmed **Blockers** only.
   - **Independent Blocker check and scope pause**: Reviewer severity labels are recommendations, not authority. Verify each claimed Blocker before fixing; downgrade contrived or pre-existing items, stop if no fix-threshold items remain, and report both the original finding and your downgrade rationale. Pause and ask the human before editing or launching another round if addressing feedback would add new locks/abstractions or roughly double the core diff.
   - **Early stop and round limit**: Stop immediately after any valid round when any reviewer raises a human decision or no fix-threshold items remain. At the tier's round limit (2 routine / 3 high-risk), stop and summarize unresolved issues and trade-offs without starting another round.
4. **Output hygiene and merge boundary**: Never paste unfiltered delegated-agent logs into public docs or PRs. The main agent integrates locally and opens the PR; the human merges.
