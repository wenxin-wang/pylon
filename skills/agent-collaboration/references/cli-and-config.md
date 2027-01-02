# Configuration, Guardrails, and Paseo CLI Fallback

## Configuration Layers and `models.toml`

`scripts/delegate.py` layers three configuration levels (lowest to highest priority):

1. **Built-in defaults**: `gpt-6.3-astra` and `gpt-6.2-sol` (`xhigh`); `gemini-4-neon`, `claude-opus-5-5`, and `claude-sonnet-5-5` (`high`); aliases `gpt`, `astra`, `sol`, `claude`, `opus`, `sonnet`, `gemini`, `neon`; `codex` and `antigravity` default to `write_mode = "full-access"`, and inside pylon boxes (`/run/box/paseo.sock`) also default to `read_mode = "full-access"` (keeping `auto`/`plan` on host daemons; setting `[harnesses.<name>].read_mode` in local `models.toml` or passing `--mode` overrides both, and `box_read_mode` can be set separately if needed).
2. **Per-host / per-box config**: `$XDG_CONFIG_HOME/agent-collaboration/models.toml` (default `~/.config/agent-collaboration/models.toml`; never commit to a public repo). Model entries also accept optional `vision = true|false` (per model or under `[models.<name>.harnesses.<h>]`) used by `--vision` (note: Paseo `0.23.0` CLI `provider models --thinking --json` omits `supportsAttachments`, so unknown models not marked `vision = false` pass `--vision` unless checked via MCP `list_models`).
3. **Per-call CLI overrides**: `--effort`, `--harness`, `--provider-model-id`, `--mode`, `--tier`, `--vision`, `--exclude-model`, `--slot` (`prepare --kind review` defaults to `--tier routine`; `resolve --kind review` keeps all configured slots when `--tier` is omitted for backward compatibility).

In existing host and box configs, rename `[defaults].write` to `[defaults].exec` and keep harness `write_mode` unchanged. Every `delegate.py` command that loads the config rejects the old key. There is no alias.

Example `~/.config/agent-collaboration/models.toml`:

```toml
[defaults]
exec = ["gpt-6.3-astra", "claude-opus-5-5"]
# spawn = ["gemini-4-neon", "claude-opus-5-5", "gpt-6.3-astra"]
# Single-slot fallback list OR nested lists for parallel fan-out slots (search/review only):
review = [
  ["claude-opus-5-5", "gpt-6.3-astra"],
  ["gemini-4-neon", "gpt-6.2-sol"],
]
# Optional: search = [...] (when omitted, inherits [defaults].review flattened to one fallback list)

[aliases]
gpt = "gpt-6.3-astra"
claude = "claude-opus-5-5"
gemini = "gemini-4-neon"

[models."gemini-4-neon"]
harness = "opencode"
model = "<upstream>/gemini-4-neon"
effort = "high"  # optional for new models; set effort = "" to clear a built-in default when a provider has no thinking options
```

## Harness Overrides and Daemon Boundaries

- **Harness-first resolution**: If `--harness` overrides the configured harness, pass `--provider-model-id` (or configure `[models.<name>.harnesses.<h>]`); never reuse a backend model ID or mode from a different harness.
- **Daemon socket inside boxes**: Inside a v2 box (`/run/box/paseo.sock`), Paseo v0.21.3+ binds an internal `127.0.0.1:0` loopback MCP endpoint with per-agent Bearer tokens, and `delegate.py` auto-passes `--host unix:///run/box/paseo.sock`.
- **Host-privileged providers**: On a host daemon, providers matching `*-host` or host-only labels starting with `宿主` are blocked unless `--allow-host-provider` is passed with explicit human approval.

## Fallback Delegation Paths

### Paseo MCP without `paseo` CLI in `PATH`

If `paseo` CLI is unavailable (so `prepare`/`verify` cannot query Paseo directly):

1. Run `delegate.py resolve --kind <exec|search|review> [--tier <routine|high-risk>] [--vision] --no-preflight` (static `*-host` checks still run).
2. Verify provider availability, non-host `label`, model ID, and thinking/attachment metadata via MCP `list_providers` and `list_models`.
3. Manage workspaces and snapshots manually: use `inspect_workspace()` / `list_workspaces()` to pass the repo's `projectId` to `create_workspace(..., background=true)`, capture `delegate.py snapshot <cwd> --out "$SNAP"` before `search`/`review`, check `get_agent_status` (`status`/`snapshot.status == "idle"`, `nextTurnPending != true`, `pendingPermissions == []`, `backgroundWork.count == 0`, `waitingOn == 0`, `cwd == expected_cwd`), fetch truncated replies via `get_agent_activity`, compare `"$SNAP"` with `snapshot --compare`, remove `"$SNAP"`, and archive only temporary workspaces created for the task.

### Paseo CLI without Paseo MCP (`delegate.py run`/`send`/`collect`)

When Paseo MCP tools are unavailable (for example, an external harness without MCP injection or a daemon with tools disabled), use `delegate.py` directly (requires `paseo` CLI in `PATH`).

- `delegate.py run` always launches a single agent (first available slot). For parallel fan-out without MCP, run `delegate.py resolve` first and launch each resolved target separately with `--model <name>`.
- For CLI `exec` runs in another repo, invoke `delegate.py` from that repo's main checkout so Paseo attaches the worktree to that repo's project.

```bash
# Repo edits in a new hidden worktree
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py run \
  --kind exec --base refs/remotes/origin/main --new-branch <branch-name> \
  --title "exec: <short title>" --task-file /path/to/brief.md

# Non-repo execution inside Paseo. Outside Paseo, replace --current-workspace with --workspace <id>.
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py run --kind exec --current-workspace --task-file /path/to/brief.md

# Follow-up to an existing exec or search instance
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py send <agent_id> \
  --task-file /path/to/followup.md

# Fresh review (round 1, 2, or 3) targeting an existing workspace
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py run \
  --kind review --round 1 --workspace <target_workspace_id> \
  --title "review R1: <short title>" --task-file /path/to/review-brief.md

# Collect reply after timeout or --no-wait (save `before_snapshot` from run/send JSON
# to "$SNAP" — required for search/review — and pass `--after-index <before_item_count>` after `send`)
# Pass the intended workspace ID from the original request or the workspace_id from run --no-wait.
python3 ~/.agents/skills/agent-collaboration/scripts/delegate.py collect <agent_id> \
  --wait --cwd <expected_cwd> [--workspace <workspace_id>] [--after-index <n>] [--before-snapshot "$SNAP"]
```
