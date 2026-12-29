# Spawning an Independent Main Session (`spawn`)

Use `spawn` only when the human explicitly asks to open a separate visible main session. When the agent splits work on its own, use `exec`, `search`, or `review` delegation instead.

## Model Selection

Main sessions resolve `[defaults].spawn`, a flat single-slot priority list independent of `exec` (built-in order: `["gemini-4-neon", "claude-opus-5-5", "gpt-6.3-astra"]`). Each launch selects one model with its write mode. Parallel fan-out is unavailable for `spawn`.

## Preferred Path: `delegate.py spawn`

Use `delegate.py spawn` even when Paseo MCP is available. The CLI wrapper strips caller identity from the environment during workspace creation and launch so Paseo attaches neither `parentWorkspaceId` nor `ParentAgentId`. It creates visible workspaces with `--no-background`, launches with `--no-wait` and no delegation labels, and verifies `ParentAgentId` (running `paseo agent detach` and re-checking if still attached).

Give the new main agent the goal, background, relevant files or docs, and the human's constraints. Omit delegation boilerplate such as depth caps, bans on delegating, pushing, or opening PRs, and instructions to report back to the caller. Keep private configuration and secrets out of the handoff.

```bash
# New worktree in the current repo
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py spawn \
  --base refs/remotes/origin/main --new-branch feature/import \
  --title "Add CSV import" --task-file /path/to/handoff.md

# Existing checkout in another repo, using that repo's Paseo project
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py spawn \
  --isolation local --path /path/to/checkout --project "$PROJECT_ID" \
  --task-file /path/to/handoff.md
```

- **New worktree in another repo**: Add `--path <source-checkout> --project <project-id>` to the first example.
- **Reuse an existing visible workspace**: Pass `--workspace <id>` alone in place of all workspace creation flags. The wrapper checks the exact workspace ID and requires `background=false` before launch.
- **Failure handling**: If launch or verification fails, check the reported workspace and agent IDs before retrying because an agent may already be running. The wrapper archives a newly created worktree only when launch returned no agent ID and the agent list confirms the workspace is empty; it leaves local checkouts and reused workspaces intact.
- **Handoff to the human**: Report the title, model, workspace ID, branch, cwd, and agent ID to the human, then stop (look up the branch in the workspace if needed). Leave the workspace open without waiting for completion or archiving it.

## Fallback When Paseo CLI Is Unavailable

If `paseo` CLI is not in `PATH`:

1. Run `delegate.py resolve --kind spawn --no-preflight` and verify provider availability, non-host `label`, model ID, and thinking options via MCP `list_providers` and `list_models`.
2. Call MCP `create_workspace(..., background=false)` if a new workspace is needed, then `create_agent(..., background=false, notifyOnFinish=false, labels={})` with the resolved settings and handoff.
3. Explain the limitation to the human: MCP cannot clear `parentWorkspaceId` or detach `ParentAgentId`. Detaching the agent requires CLI `paseo agent detach <agent_id>` and leaves the workspace link in place.
