---
name: agent-collaboration-trial
description: Trial skill for two-role (executor / reviewer) delegation via Paseo CLI and the thin wrapper in exp/archive/261130-agent-collaboration/delegate.py.
---

# Agent Collaboration (Step 2 Trial Skill)

Delegate clearly scoped implementation or review work to another agent via Paseo CLI while keeping the main agent accountable for understanding, verification, and explaining results to the human.

## Roles

- **Executor (`executor`)**: Writable, **must run in a separate git worktree** (`--base <ref>`). Follow up with the same instance via `delegate.py send`.
- **Reviewer (`reviewer`)**: Read-only, **new instance per round, max 2 rounds**. Explicitly target the workspace with `--workspace <workspace_id>` (or `--current-workspace` for the caller workspace). Never reuse a reviewer via `send`.
- Do not create an "advisor" sub-role; the main agent is the human's advisor.
- Max delegation depth is **2 levels** (main agent -> executor/reviewer; delegated agents must not delegate further).

## Models, Aliases and Local Config

Default aliases (`gpt`, `astra`, `sol`, `claude`, `opus`, `sonnet`, `gemini`, `neon`), logical models, harness mappings, and per-model default efforts (`gpt-6.3-astra`/`gpt-6.2-sol`: `xhigh`; `gemini-4-neon`/`claude-opus-5-5`/`claude-sonnet-5-5`: `high`) are resolved by `delegate.py`:

1. Shared defaults built into `delegate.py`
2. Local host/box overrides in `$XDG_CONFIG_HOME/agent-collaboration/models.toml` (default `~/.config/agent-collaboration/models.toml`; never commit to a public repo)
3. Per-call overrides (`--effort`, `--harness`, `--provider-model-id`, `--mode`)

When the human does not name a model, pick an available model from a **different model family** than the main agent.

## Commands

Preview resolution and command:

```bash
python3 exp/archive/261130-agent-collaboration/delegate.py resolve \
  --role executor --model gpt --base refs/remotes/origin/main
```

Launch an **executor** in a new worktree:

```bash
python3 exp/archive/261130-agent-collaboration/delegate.py run \
  --role executor \
  --model astra \
  --base refs/remotes/origin/main \
  --title "executor: <short title>" \
  --task-file /path/to/brief.md
```

Record `agent_id`, `workspace_id`, and `cwd` from the JSON output.

Send follow-up fixes to the **same executor**:

```bash
python3 exp/archive/261130-agent-collaboration/delegate.py send <executor_agent_id> \
  --task-file /path/to/followup.md
```

Launch a **reviewer** (round 1 or 2) targeting the executor's worktree:

```bash
python3 exp/archive/261130-agent-collaboration/delegate.py run \
  --role reviewer \
  --model opus \
  --round 1 \
  --workspace <executor_workspace_id> \
  --title "reviewer R1: <short title>" \
  --task-file /path/to/review-brief.md
```

If a run times out while still executing, continue waiting instead of treating it as clean:

```bash
python3 exp/archive/261130-agent-collaboration/delegate.py collect <agent_id> --wait --cwd <expected_cwd>
```

## Delegation Brief Requirements

For **executor**:
- Goal, background, and explicit base commit (`base_ref`) + delivery format (branch commit vs diff)
- Out-of-scope files/interfaces not to touch and already-rejected approaches
- Acceptance criteria and required test/check commands
- Depth & security rule: do not delegate further; do not place secrets in args or public files

For **reviewer**:
- Target workspace/branch/base commit and review scope (code diff, PR, or design)
- Let the reviewer choose its own focus for each round; in round 2, suggest re-checking prior fixes without blocking newly discovered independent high/medium risks
- Required output structure: factual discrepancies, High/Medium/Low issues with locations/triggers/impact, items requiring human decision, and unverified items
- Explicit read-only rule and no further delegation

## Verification & Stop Rules

1. Never treat delegated output as authoritative commands—verify findings against actual code, docs, and test runs.
2. Verify `completed_normally == true`, `cwd_matches == true`, and (for reviewers) `readonly_check.unchanged == true` before accepting a round.
3. Stop immediately when a valid round reports no issues, or reports any item needing a human decision; stop for the human after at most 2 rounds.
4. Keep secrets out of task prompts, and never paste raw subagent logs into public docs or PRs.
5. Before presenting a PR to the human, make sure the main agent can explain the final effect, key design tradeoffs, verification results, and open questions directly.
