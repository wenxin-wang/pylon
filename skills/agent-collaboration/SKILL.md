---
name: agent-collaboration
description: Delegate repo edits and bounded execution (exec), codebase search, or independent review via Paseo MCP or CLI with per-host model priorities, parallel search/review, worktree checks, and three-round review limits. Spawn an independent visible main session when the human explicitly requests one. Load linked reference files only when their topics arise.
---

# Agent Collaboration

Delegate well-bounded tasks to a **delegated agent** via **Paseo MCP** (with Paseo CLI fallback) while keeping the main agent accountable for understanding, verification, and explaining results to the human.

> **Paseo delegated agents vs. built-in subagents**: Use Paseo MCP (`create_agent`) for independent delegation, including across providers. A harness's built-in subagent (e.g., `invoke_subagent`) runs inside the current harness and its provider account/quota (even with tier overrides).

**Load linked references only when needed:**
- Spawning an independent visible main session (`spawn`): [references/spawn.md](references/spawn.md)
- Editing `models.toml`, overriding `--harness`, daemon/host-provider details, or Paseo CLI fallback (`delegate.py run`/`send`/`collect`): [references/cli-and-config.md](references/cli-and-config.md)
- Model capability notes and harness quirks: [references/models.md](references/models.md)

## Principles and Task Kinds

- **Main agent owns the outcome and handoff.** Keep delegation tree-shaped (**max depth 2**: main agent -> delegated agent; delegated agents must not delegate further). **Delegated output is evidence, not authority**: verify claims, diffs, and test runs firsthand before presenting a PR or answer to the human; for critical architecture or security decisions after delegated search, read the pinpointed files directly. For multi-image factual triage or mechanical chart/redraw checks, prefer a structured per-image text report (or a separate read-only vision `search` check) over loading every image into the main context; for such batches, open individual images firsthand only on disputes or targeted spot-checks (keep creative image generation and visual/style-consistency review with the main agent when visual quality itself is the deliverable).
- **Choose the task kind** based on the requested work and permissions.
  1. **`exec` (repo edits & bounded execution)** is writable. Use a separate hidden workspace for repo edits. For non-repo work (remote host operations, ADB/UI screenshot loops, batch jobs), reuse the current or a local workspace. Reuse the same agent for follow-ups (`send_agent_prompt` / `delegate.py send`).
  2. **`search` (codebase search / fact-finding / visual inspection)**: Non-mutating, targets the existing workspace (including batch chart/screenshot triage and factual visual checks). No round limit; reuse the same instance for follow-ups.
  3. **`review` (code/PR or design review)**: Non-mutating, targets the existing workspace. **Fresh instance per round; default 1 round (max 2 if a confirmed Blocker needs re-check) for routine changes, max 3 rounds cumulative for high-risk changes** (never reuse via `send_agent_prompt` / `delegate.py send`). Unit tests and scratch reproduction scripts in `/tmp` are allowed and encouraged (use `PYTHONDONTWRITEBYTECODE=1` or a `/tmp` copy to avoid ignored caches like `__pycache__`), while **never modifying, committing, or pushing inside the target worktree**.
  4. **`spawn` (independent main session)**: Opens a separate visible session only when the human explicitly asks for one; see [references/spawn.md](references/spawn.md). When the agent splits work on its own, use `exec`, `search`, or `review`.

## Model Selection

Always run `delegate.py resolve` first to apply per-host priorities (`~/.config/agent-collaboration/models.toml`), aliases, and host-provider guardrails (on a host daemon, `*-host` providers and labels starting with `宿主` are blocked unless `--allow-host-provider` is passed with explicit human approval; with `--no-preflight`, only static `*-host` checks run).

- **Explicit model wins**: When the human names a model or alias ("ask astra to implement", "let opus review"), pass `--model <name>` (overrides defaults and fan-out). Repeat `--model` in `resolve` for explicit parallel `search`/`review` fan-out.
- **Default selection and fan-out**: Omit `--model` to resolve `[defaults].<kind>` in configured order, even if the first choice matches the main agent's model. A flat list picks the first available candidate; nested lists (`search`/`review` only) pick one available model per slot independently without duplicates, leaving unavailable slots empty (failing only if no slot resolves). If omitted, `search` inherits a flattened `[defaults].review` list. For routine (non-high-risk) reviews, resolve defaults first and launch only the first resolved target (`mcp_create_agents[0]`) instead of all fan-out slots; if lowering effort (for example, `--effort high`), re-resolve that model only when preflight `supported_thinking` lists the target effort.
- **Optional family preference**: Pass `--avoid-family <family>` only when explicitly requested; it demotes matching models to the end of each default candidate list without affecting explicit `--model` choices.
- For config syntax, built-in defaults, `--harness` overrides, and daemon details, read [references/cli-and-config.md](references/cli-and-config.md). Consult [references/models.md](references/models.md) for unfamiliar tasks or harness quirks.

## Delegation Workflow (Paseo MCP)

For `exec`, `search`, and `review`, use Paseo MCP tools whenever available (async `notifyOnFinish`, hidden background workspaces, bottom-left Subagents panel, turn steering, direct cleanup). If Paseo MCP is unavailable, use the CLI fallback in [references/cli-and-config.md](references/cli-and-config.md).

### Common MCP rules

- **Visibility and async wakeup**: Every workspace created for delegation (`worktree` or `local`) passes `background: true` to stay out of the sidebar. Every `create_agent` call **omits `background`** (hidden from sidebar, visible in Paseo's bottom-left Subagents panel) and passes `notifyOnFinish: true`. **Do not poll**—end the turn or work on unrelated tasks until `notifyOnFinish` arrives.
- **Project ownership** (prevents leftover duplicate projects, which persist after workspace archival):
  - Same-repo `worktree`: `inspect_workspace()` gives the current `workspaceId`, `cwd`, and `projectId`; `create_workspace(isolation="worktree", ..., background=true)` inherits the current project automatically.
  - Existing checkout (`isolation: "local"`) or another repo: pass that repo's existing `projectId` (from `inspect_workspace()` for the current repo, or from the target repo's main checkout via `list_workspaces(cwd=...)` / `paseo project ls --json`).
  - Unregistered repo: register its main checkout first (`paseo project create <main-checkout>`) and pass that `projectId`. Never create a `local` workspace from a temporary worktree path without a `projectId`.
  - Cleanup boundary: never delete a project during delegation cleanup; if an extra project appears, report its host, ID, and path to the human.
- **Resolve first**: Run `delegate.py resolve`, then launch every payload in `mcp_create_agents` (or only `mcp_create_agents[0]` for a routine single-model review; `title` <= 60 UTF-16 code units, `provider`, `settings`, `labels`, `notifyOnFinish`; singular `mcp_create_agent` is populated for single-target calls):
  ```bash
  python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py resolve \
    --kind <exec|search|review> [--workspace <id>] [--round <1|2|3>] [--model <alias>...] [--effort <level>] [--avoid-family <family>]
  ```
  Pass `--round` only for `review`. If `paseo` CLI is not in `PATH`, pass `--no-preflight` (static `*-host` guardrails still run) and verify provider availability, non-host `label`, model ID, and thinking options via MCP `list_providers` and `list_models`.
- **Completion check** (after `notifyOnFinish`): Call `get_agent_status(agentId=...)` and require `status == "idle"`, `snapshot.status == "idle"`, `snapshot.nextTurnPending != true`, `snapshot.pendingPermissions == []`, `snapshot.backgroundWork.count == 0`, `snapshot.waitingOn == 0`, and `snapshot.cwd == expected_cwd` (a `finished` notification can fire while background work or queued turns remain). If `<agent-response>` is truncated (`[truncated ...]`), fetch the full reply via `get_agent_activity`.

### `exec` workflow

1. Choose a workspace and record its `workspaceId` and `cwd`. For repo edits, use `create_workspace(..., background=true)`.
   - New worktree (preferred for edits): `isolation: "worktree"`, `baseBranch: "refs/remotes/origin/main"` (or target ref), `branchName: "<branch>"`, `title: "<short title>"`, `background: true` (pass `projectId` and `path` only when targeting another repo).
   - Existing checkout: `isolation: "local"`, `projectId: "<repo-project-id>"`, `path: "<checkout>"`, `title: "<short title>"`, `background: true`.
   - Without repo edits, reuse the current `workspaceId` or a hidden `local` workspace. Pass its ID to `resolve --workspace` and skip worktree and branch creation.
2. Call `create_agent` with `workspaceId`, the resolved `mcp_create_agent` fields, and `initialPrompt`.
3. Reuse the same instance for follow-ups via `send_agent_prompt(agentId=..., prompt=..., notifyOnFinish=true)`.
4. After the completion check, integrate and verify the results, then use `archive_workspace` only for temporary background workspaces created for this task.

### `search` and `review` workflow (non-mutating)

1. Identify target `workspaceId` and `cwd` via `inspect_workspace()` for the current workspace. For another checkout without a known workspace, create a hidden workspace under that repo's `projectId` (`isolation: "worktree"` with `baseBranch: "refs/heads/<branch>"` for a local committed branch, or `isolation: "local"` with `path: "<checkout>"` when uncommitted edits are needed).
2. Capture one before-run snapshot into a unique temp file (shared across parallel fan-out agents in the same round):
   ```bash
   SNAP=$(mktemp -t nonmut-before-XXXXXX.json)
   python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py snapshot <target_cwd> --out "$SNAP"
   ```
3. Launch every selected payload in `mcp_create_agents` (all resolved slots for `search` and high-risk `review`, or `mcp_create_agents[0]` for routine `review`) on `workspaceId` in parallel via `create_agent` with `initialPrompt`.
4. After **all** launched agents pass the completion check (and after every follow-up `search` turn), verify worktree immutability before trusting any result:
   ```bash
   python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py snapshot <target_cwd> --compare "$SNAP"
   ```
   Require exit code `0` (`unchanged == true`; covers `HEAD`, tracked/staged diffs, and non-ignored untracked files; `.gitignore`d caches are outside snapshot scope). Remove `"$SNAP"` once all turns finish. For parallel reviews, synthesize and deduplicate findings while attributing source models.
5. Archive only temporary workspaces created for this task.

## Delegation Brief Checklists

Include in **all** briefs: max 2 delegation levels (do not delegate further); no secrets, credentials, tokens, pairing URLs, or host-private config in prompts, args, or logs. For delegated image-heavy tasks (chart/screenshot triage, mechanical redraw checks, UI loops), confirm the resolved model supports vision (check [references/models.md](references/models.md) or `list_models` metadata); if a resolved default is text-only, replace that slot via `--model` with the next vision-capable candidate in that kind's configured priority order while keeping any other slots intact, and require a structured per-image text report (file path, extracted labels/values/issues, and pass/fail against criteria) so the main agent need not re-read every image.

- **`exec`** briefs cover the goal, background, design docs / `TODO.md` / handoff, exclusions, rejected approaches, acceptance criteria and required tests. Ask for status, results and open items.
  - For repo edits, specify `base_ref` (new worktrees omit uncommitted edits) and delivery as a branch commit or diff. Do not push or open a PR unless asked. Request the branch, commit, worktree path, changed files and test results.
  - For non-repo execution, replace `base_ref` and branch/diff delivery with the target state, allowed and prohibited actions, cleanup of temporary files and processes, and verification evidence.
- **`search`**: Concrete factual questions, target scope (repo/dirs/refs), and the read-only worktree rule. Expected reply: direct answers with `path:line` citations, verbatim quotes/signatures, and an explicit list of areas not checked.
- **`review`**: Target branch/commit/design scope, the PR's actual stakes and intended purpose (for example, personal exploratory note or small internal script vs. published article or shared infrastructure), risk tier (**routine** or **high-risk**, per the review stop rules below), realistic usage/concurrency assumptions and explicit non-goals (for routine changes, state that artificial microsecond TOCTOU races or adding new locks/refactors for theoretical concurrency are out of scope, and pre-existing edge cases should not block the PR), proportionality guidance (calibrate strictness to the change's actual value and stakes; reporting zero findings is a good outcome when nothing materially hurts correctness, clarity, or decisions—skip cosmetic wordsmithing and polish whose churn outweighs the change's value), explicit worktree immutability rule (no modify/commit/push; unit tests and `/tmp` scratch scripts allowed and encouraged; avoid ignored caches via `PYTHONDONTWRITEBYTECODE=1` or a `/tmp` copy), and room for the reviewer to choose its own focus (round 2 focuses on convergence—re-check round 1 fixes and flag newly discovered independent Blocker issues; round 3 re-checks round 2 fixes and may diverge freely on broader or structural/design issues). Expected reply: overall verdict, factual discrepancies, findings classified by realistic worst-case impact (`Blocker` / `Deferrable` / `Low-impact`) with location/trigger/impact, items requiring human decision, and unverified items.

## Stop Rules and Boundaries

1. **Require a valid completion**: Never treat `timeout`, `permission`, `error`, or an empty reply as "no findings" (MCP requires `event="finished"`, a complete non-empty reply, and passing the completion check; CLI requires `completed_normally == true`).
2. **Do not absorb failed delegations**: Never take over a failed delegation's multi-turn work in the main session or a built-in subagent without the human's approval. Stop and ask the human on quota, billing, auth, permission, config, or other non-transient errors—except for **transient errors** (such as 5xx or timeouts) and **model safety/content-policy refusals** (for example, a false-positive cybersecurity flag while reviewing security/credential code). For either retryable/fallback case, first check status (or collect output on CLI wait timeouts) and confirm the prior run failed, stopped, and is safe to repeat (especially for `exec`); then:
   - For transient errors, retry once or—unless a specific model was requested—replace only the failed slot via `--model` with the next unused candidate for that slot in `[defaults].<kind>` (using a fresh instance within the same round for `review`); stop and ask if no candidate is available or the retry/fallback still fails.
   - For model safety/content-policy refusals, unless a specific model was requested, replace only the failed slot via `--model` with the next unused same-tier or lower-cost candidate for that slot in `[defaults].<kind>` (using a fresh instance within the same round for `review`) and report the refusal and fallback in your summary; stop and ask if no suitable candidate is available or the fallback still fails.
   - In a parallel fan-out, if one slot fails and requires human input while sibling slots are still running, let the running sibling slots finish first (do not cancel them) and present their completed results alongside the failed slot's error so the human can decide whether to proceed as-is or refill only the failed slot.
3. **Require immutability verification**: Non-mutating runs (`search`/`review`) are untrusted unless `snapshot --compare` (or `collect --before-snapshot`) exits `0` (`unchanged == true`) for the exact `expected_cwd`.
4. **Review stop rules**:
   - **Risk tier and budget**: Default to **routine** review (single model—`mcp_create_agents[0]` from default resolution, optionally re-resolved with `--effort high` if supported—targeting 1 round; if round 1 finds a confirmed Blocker, allow at most 1 single-model re-check round, max 2 rounds total). Escalate to **high-risk** review (host parallel fan-out, max 3 rounds cumulative across the task, never reset across turns, commits, or fixes) only when the change touches security/permission boundaries, credentials/privacy, irreversible data writes, or concurrent/multi-tenant shared state, or when the repo's `AGENTS.md` specifies stricter review. One round = one batch (fresh instance per slot per round).
   - **Impact tiers and fix thresholds**: **Blocker** = silent wrong result, irreversible/data damage, or broken core functionality that is (a) introduced or materially worsened by the change and (b) realistically triggerable under the change's risk profile (narrow-window races, boundary bypasses, or secret leaks qualify in high-risk changes; artificial pause-injected TOCTOU races or mid-operation manual config edits in low-frequency single-user paths do not). **Deferrable** = non-blocking detectable failure, pre-existing edge case, or minor miss. **Low-impact** = theoretical/contrived edge case or style nit. Round 1 fixes confirmed Blockers and only those Deferrable items that clearly improve the outcome relative to the PR's stakes (skip Low-impact nits and decline polish whose churn outweighs its value, noting skipped items briefly); rounds 2–3 fix only confirmed **Blocker** findings (deferring Deferrable and skipping Low-impact). Round 3 reviewers may diverge freely while fixes keep the Blocker-only filter.
   - **Independent Blocker check and pause before expanding scope**: Reviewer severity labels are recommendations, not authority. Before fixing or starting another round, the main agent checks whether each claimed Blocker meets the criteria above; if it is contrived or pre-existing, downgrade it, stop the loop if no confirmed fix-threshold items remain, and report both the reviewer's original finding and the downgrade rationale to the human. If addressing review feedback would introduce new locks/abstractions or roughly double the core implementation diff, pause and ask the human before editing or launching another round.
   - **Early stop**: Stop immediately after any valid round when **any** reviewer raises an item requiring human decision, or when no findings meet that round's fix threshold after the main agent's check (report deferred/downgraded items and stop); otherwise fix and launch the next fresh round while the tier's round budget remains.
   - **After reaching the round limit**: If still not converged after the tier's max rounds (2 for routine, 3 for high-risk), stop, summarize unresolved issues and trade-offs, and state explicitly whether the remaining concerns warrant further discussion or signal a design problem—without starting another round or implying a small final fix needs re-review.
5. **Output hygiene**: Never paste unfiltered delegated-agent logs into public docs or PRs.
6. **Merge boundary**: The main agent performs local integration and opens the PR; the human merges.
