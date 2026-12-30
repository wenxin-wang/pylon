---
description: Paseo terminal QR login, pairing secrets, workspaces, session forks, connected hosts and auth
category: agents
sources:
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/cmd/cc-connect/weixin.go#L254-L389
  - https://github.com/getpaseo/paseo/blob/v0.19.1/SECURITY.md#trust-model
  - https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/daemon-keypair.ts
  - https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/server-id.ts
  - https://github.com/getpaseo/paseo/releases/tag/v0.17.3
  - https://github.com/getpaseo/paseo/blob/v0.15.4/docs/development.md#L395-L408
  - https://github.com/getpaseo/paseo/pull/2848
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/screens/new-workspace-picker-item.ts#L160-L172
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/utils/worktree.ts#L1838-L1905
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/resolve-worktree-creation-intent.ts#L116-L125
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/utils/checkout-git.ts#L1601-L1630
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/file-explorer/preview-target.ts#L60-L108
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/utils/assistant-image-source.ts#L9-L35
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/provider-image-output.ts#L31-L48
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/codex-app-server-agent.ts#L3288-L3291
  - https://github.com/getpaseo/paseo/blob/v0.17.6/packages/app/src/hooks/use-fork-agent.ts#L93-L193
  - https://github.com/getpaseo/paseo/blob/v0.17.6/packages/server/src/server/agent/activity-curator.ts#L239-L388
  - https://github.com/getpaseo/paseo/blob/v0.17.6/packages/server/src/server/agent/prompt-attachments.ts#L7-L38
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/claude/rewind.ts#L123-L140
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/codex/rewind.ts#L44-L112
  - https://github.com/getpaseo/paseo/blob/v0.15.4/CHANGELOG.md#L198-L213
  - https://github.com/getpaseo/paseo/blob/v0.15.4/docs/connected-hosts.md
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/runtime/host-runtime.ts#L2452-L2500
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2613-L2661
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2399-L2433
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/runtime/host-runtime.ts#L2939-L2970
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/types/host-connection.ts#L343-L374
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/connected-hosts/index.ts#L195-L241
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/protocol/src/hosts.ts#L5-L13
  - https://github.com/getpaseo/paseo/blob/v0.15.4/SECURITY.md#L49-L55
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/config.ts#L476-L490
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/auth.ts#L81-L85
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/auth.ts#L136-L155
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/opencode/v2/capabilities.ts
  - https://github.com/getpaseo/paseo/blob/v0.15.4/public-docs/mcp.md
  - https://github.com/getpaseo/paseo/blob/v0.15.4/public-docs/orchestration.md
  - https://github.com/getpaseo/paseo/blob/v0.18.1/public-docs/orchestration.md
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/bootstrap.ts#L229-L248
  - https://github.com/getpaseo/paseo/blob/v0.18.1/docs/terminal-activity.md
  - https://github.com/getpaseo/paseo/blob/v0.18.1/docs/connected-hosts.md
  - https://github.com/getpaseo/paseo/pull/10944
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/desktop/browser/proxy/internal/classify.ts
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/desktop/browser/proxy/internal/classify.ts
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/desktop/browser/proxy/internal/use-host-browser-proxy.ts
  - https://github.com/getpaseo/paseo/blob/v0.18.1/docs/service-proxy.md
  - https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/agent/providers/codex-app-server-agent.ts#L2829-L2851
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/terminal/terminal-worker-processes.ts
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/terminal/terminal-worker-process.ts
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/speech/speech-config-resolver.ts
  - https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/terminal/terminal-worker-processes.ts
  - https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/speech/speech-config-resolver.ts
  - https://github.com/getpaseo/paseo/blob/v0.15.4/docs/permissions.md#L32-L55
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/tools/paseo-tools.ts#L873-L893
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/tools/paseo-tools.ts#L1589-L1660
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/tools/paseo-tools.ts#L1945-L1975
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/tools/paseo-tools.ts#L3215-L3280
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/runtime-mcp-config.ts#L29-L58
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/bootstrap.ts#L1692-L1700
  - https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/agent-stream/view.tsx#L1699-L1731
  - https://reactnative.dev/docs/text#selectable
  - https://github.com/getpaseo/paseo/blob/v0.21.3/public-docs/mcp.md
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/loopback-agent-endpoint.ts
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/runtime-mcp-config.ts
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/bootstrap.ts
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/tools/paseo-tools.ts
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/create-agent/intent.ts
  - https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/subagents/select.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/providers/opencode/v2/readiness.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/providers/opencode/v2/agent.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/session/provider/provider-catalog-session.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/provider-refresh-schedule.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/cli/src/commands/provider/ls.ts
  - https://github.com/getpaseo/paseo/blob/v0.23.0/packages/cli/src/commands/provider/models.ts
  - https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/paseo/daemon-guide.md
  - https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/container-guide.md
  - https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-connected-hosts-review-20261115.md
checked: 2026-12-30
---

# Paseo

Paseo (https://github.com/getpaseo/paseo) is the app and daemon the human uses to run
Claude Code and Codex agents. Checked against source at v0.15.4 (2026-11-10, the
deployed version) and v0.17.3 (2026-11-23 01:46 UTC+8); each fact holds in both unless
noted. v0.17.4 followed on 2026-11-24 and does not touch the checked code paths beyond
small refactors. Links below point at the v0.15.4 tag, except the fork section,
rechecked at v0.17.6 (2026-11-27), and terminal activity, checked at v0.18.1
(2026-11-30). Connected-host hop semantics and CLI independence from MCP were also
rechecked in the v0.18.1 docs; discovery/removal was rechecked in its source on
2026-12-01. Other sections were not rechecked for that version.
What uraj does around Paseo
(daemon container, broker, mounts) is in uraj's own docs, linked where needed.

## Relay pairing links are secrets

Checked the v0.19.1 [security model](https://github.com/getpaseo/paseo/blob/v0.19.1/SECURITY.md#trust-model)
and identity-generation source on 2026-12-04.

- Treat pairing URLs (`#offer=...`), relay connection URIs, QR codes and `paseo pair`
  JSON output as secrets. Upstream says to treat the pairing link like a password:
  it carries the daemon public key needed to establish a trusted relay connection.
  The label "public key" does not make a live pairing payload safe to publish.
- Do not paste live pairing material into chat, tool results, PRs or documentation.
  Have the human retrieve it in their own terminal. Automation should redirect it
  into a mode-0600 file inside a mode-0700 directory and report sanitized status.
  Daemon diagnostics and logs can also contain relay URLs; filter them before output.
- To invalidate an exposed identity, stop the owning daemon, retire both
  `$PASEO_HOME/server-id` and `$PASEO_HOME/daemon-keypair.json`, then restart it.
  The [server ID](https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/server-id.ts)
  and [keypair](https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/daemon-keypair.ts)
  are generated when absent. Preserve configuration, application data and provider
  credentials. Replace the old identity in any deployment allowlist and verify its
  rejection without printing either identity or the new pairing material.
- Clients may show a host-identity-change warning after a reset; a daemon password,
  when configured, remains an additional admission check.

## Show a login QR code in a named Paseo terminal

Verified with Paseo 0.21.3 and [cc-connect 1.5.5 Weixin login](https://github.com/chenhg5/cc-connect/blob/v1.5.5/cmd/cc-connect/weixin.go#L254-L389)
on 2026-12-19. The human scanned the code in the workspace terminal and the
login process confirmed the binding. This also works when the human has no SSH
session open on the machine running the login.

1. In a trusted workspace, use Paseo MCP `create_terminal` with a recognizable
   name such as `微信扫码`. Use `send_terminal_keys` to run a local display
   script, then send `Enter`. Tell the human which terminal to open.
2. Keep the login process running separately. Read its output through a pipe.
   For cc-connect, each `URL: ` line supplies a new QR payload. Feed the payload
   via stdin to `qrencode -t ANSIUTF8 -m 2`. Redraw in the terminal's alternate
   screen on each refresh so the human sees only the current code.
3. Keep payloads out of command arguments, chat, logs and terminal captures.
   If the display reads a file, replace it atomically with mode 0600 inside a
   private 0700 directory. Anyone with terminal access may see the code.
4. Check the login result separately from the scan. On confirmation, timeout
   or cancellation, clear the display and remove temporary QR files. Report
   only the status. Verify message delivery separately.

## New worktrees from the app start from origin, not local main

- The app's New workspace picker defaults the base to the **upstream of the project
  checkout's current branch** (`refs/remotes/origin/main`; the local branch if it has no
  upstream), "because branching off the local ref silently carries unpushed commits into
  the new workspace"
  ([picker code](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/screens/new-workspace-picker-item.ts#L160-L172),
  [docs](https://github.com/getpaseo/paseo/blob/v0.15.4/docs/development.md#L395-L408),
  PR 2848, in every release since v0.3.0). The picker offers a second row "main (local)"
  when local and origin differ, or when it can't tell.
- The daemon then fetches that one branch (15 s timeout, falls back to the cached ref)
  and runs `git worktree add -b <new> --no-track refs/remotes/origin/main`, so the new
  branch has no upstream and its reflog says `Created from refs/remotes/origin/main`
  (seen in a real workspace on 2026-10-26;
  [worktree.ts](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/utils/worktree.ts#L1838-L1905)).
  Commits on local `main` that were never pushed are absent; uncommitted changes are
  never copied.
- **The agent-facing path (changed between v0.15.4 and v0.21.3)**:
  - At v0.15.4, MCP `create_workspace` and CLI `--base` resolved a bare branch name
    local-first (`refs/heads/main`, then `refs/remotes/origin/main`)
    ([intent](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/resolve-worktree-creation-intent.ts#L116-L125),
    [default branch](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/utils/checkout-git.ts#L1601-L1630)).
  - By v0.21.3, MCP `create_workspace` documents that a bare `baseBranch` resolves
    **remote-first** (`origin/<name>`), and callers should pass `refs/heads/<name>` to
    branch from local commits; explicit `origin/main` or `refs/...` names are taken
    as given.
- Diagnose a missing commit: `git rev-list --left-right --count main...origin/main` in
  the main checkout and `git reflog` of the worktree branch. Fix: push `main`, or pick
  "main (local)" when creating, or `git merge main` in the worktree (linked worktrees
  share refs).

## File paths are passed through, never remapped

- An absolute path in an assistant message (link, inline-code path, markdown image) makes
  the app ask the daemon to read exactly that path (`file_rpc`; relative paths are taken
  from the workspace root); the daemon reads it in its own filesystem, and may read any
  file its process can read
  ([preview-target.ts](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/file-explorer/preview-target.ts#L60-L108),
  [assistant-image-source.ts](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/utils/assistant-image-source.ts#L9-L35),
  [SECURITY.md](https://github.com/getpaseo/paseo/blob/v0.15.4/SECURITY.md#L55)).
  v0.17.3 has no path mapping for file reads either.
- So a screenshot an agent saves in a `/tmp` that only its own container sees (private
  tmpfs) is "not found" for the daemon and the app. A shared location must have the
  **same absolute path on both sides**; the agent's cwd already works this way (Paseo
  passes host paths).
- The other direction: for Codex, Paseo writes an image attachment to
  `os.tmpdir()/paseo-attachments-*/<sha256>.<ext>` in the daemon and passes that path as
  `localImage`; Codex must be able to open the same path
  ([code](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/provider-image-output.ts#L31-L48)).
  The daemon's `TMPDIR` therefore decides where those files go.
- uraj's choice of daemon `TMPDIR` and mounts:
  [daemon-guide, image attachments](https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/paseo/daemon-guide.md#image-attachments)
  and [container-guide](https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/container-guide.md).

## "Fork" is a text summary; Rewind forks the session

- Fork in a new tab or new workspace (the split icon under a reply) does **not** copy
  the provider session. The app asks the daemon for a `<chat-history-summary>` text
  attachment and puts it in a draft for a fresh agent with the same provider, mode,
  model, thinking option and cwd (a new workspace gets the cwd moved into it)
  ([use-fork-agent.ts](https://github.com/getpaseo/paseo/blob/v0.17.6/packages/app/src/hooks/use-fork-agent.ts#L93-L193)).
- How the summary is built (v0.17.6,
  [activity-curator.ts](https://github.com/getpaseo/paseo/blob/v0.17.6/packages/server/src/server/agent/activity-curator.ts#L239-L388)):
  - It takes the timeline up to the chosen reply, or up to now when forked from a
    running turn; a tool call that spans the cut is copied as still running.
  - Only three kinds go in, one line each: `[User] <text>`, `[Assistant] <text>` (the
    visible reply, in full), and tool calls as `[<tool name>] <summary>` (the summary,
    usually the command, at most 200 characters). Tool output, reasoning, todos,
    errors and compactions are left out.
  - An English header wraps it: `Chat history from a previous Paseo agent.`, then
    `Source agent: <title>` and `Source directory: <cwd>`.
  - The whole text is capped at 100,000 characters: the oldest entries are dropped and
    `[Earlier chat history omitted]` is put first; if even the newest entry does not
    fit, its middle is cut to `[Message truncated]`.
- When the human sends the draft, the summary and the typed text go into the **same
  first user message**, summary first
  ([prompt-attachments.ts](https://github.com/getpaseo/paseo/blob/v0.17.6/packages/server/src/server/agent/prompt-attachments.ts#L7-L38)).
  The new agent starts a new Claude Code session (new session id, SessionStart hooks
  and CLAUDE.md run again; seen in a transcript on 2026-11-27). It sees which commands
  ran but not their results, and its earlier replies only as quoted text inside a
  user message, not as its own turns. One effect: an agent forked from a Chinese
  session that slips into English has no Chinese turns of its own to pull it back,
  and may stay in English for the rest of the session (seen 2026-11-27).
- Rewind (conversation or both, at a user message) is the real fork, and it keeps the
  **same Paseo agent**, rebinding it to the fork. Claude: the Agent SDK `forkSession`
  with `upToMessageId` writes a new transcript beside the old one
  ([code](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/claude/rewind.ts#L123-L140)).
  Codex: `thread/fork` (older threads fork, then roll back); the old thread stays on
  disk, and Codex rollback is chat-only, so file edits remain
  ([code](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/codex/rewind.ts#L44-L112)).
  OpenCode supports only rewinding conversation and files together, through its own
  `session.revert`, which is not a fork; ACP providers support no rewind (v0.15.4 and
  v0.17.3).
- The daemon writes the Claude fork, so it needs write access to the transcript folder;
  see uraj's [daemon-guide](https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/paseo/daemon-guide.md).

## Connected hosts (0.13.0 and later)

- Added in 0.13.0 (2026-10-24): `paseo host add <target>` makes one daemon (A) register
  others (B) in A's own `hosts.json`; agents on A reach them through MCP tools with
  `serverId`. The app, once connected to A, discovers B automatically and saves it as a
  routed connection in its own host list
  ([doc](https://github.com/getpaseo/paseo/blob/v0.15.4/docs/connected-hosts.md),
  [app discovery](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/runtime/host-runtime.ts#L2452-L2500),
  [changelog](https://github.com/getpaseo/paseo/blob/v0.15.4/CHANGELOG.md#L198-L213)).
- One hop only: a routed session cannot select a second hop, and saving a host grants no
  reverse access (same doc). The app skips discovery on hosts it already reaches by a
  routed connection. The hop is A → B; the app's connection to A, including via relay,
  does not consume it. This is not by itself a barrier between B and another host:
  their network/socket access and saved registrations still matter
  ([v0.18.1 doc](https://github.com/getpaseo/paseo/blob/v0.18.1/docs/connected-hosts.md)).
- uraj's detailed review of the routing and authority model:
  [paseo-connected-hosts-review](https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-connected-hosts-review-20261115.md).
- At v0.18.1, app discovery still only upserts the returned hosts; it does not remove
  a saved route when the origin's directory stops listing it
  ([syncHostDiscovery](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2613-L2661)).
  The app has separate `removeHost` and `removeConnection` operations
  ([code](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2399-L2433)).
  Inference from source: removing the daemon's registration alone leaves a saved app
  connection. Manual removal and restored-host display need desktop/mobile testing;
  the code paths do not establish which UI entry is available on each device.
- At v0.21.3, use `paseo host update <registration-id> --label <name>` alone to rename
  a registration. Supplying even the same `--connection` restarts the link
  ([server](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/connected-hosts/index.ts#L195-L241)).
  A label-only update between two temporary Unix-socket daemons preserved
  `registrationId`, `serverId` and `connectedAt`. The [schema](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/protocol/src/hosts.ts#L5-L13)
  limits labels to 256 UTF-16 code units.
  [App discovery](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/runtime/host-runtime.ts#L2939-L2970)
  uses the label for a new profile, but [keeps an existing label](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/types/host-connection.ts#L343-L374)
  unless it equals the server ID. Checked in source, without a device test.

## Remote service links and browser network routing

At v0.21.3 the desktop workspace browser supports routed hosts. The local
v0.21.3 desktop bundle (`app.asar` and `app-dist`) dates `routedNetworkTunnel`
to v0.18.3 and matches the [routing classifier](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/desktop/browser/proxy/internal/classify.ts#L167-L203).
Both the origin and destination daemons must advertise `routedNetworkTunnel`,
and the destination must also advertise `networkTunnel`. This does not supply
a general-purpose URL for external browsers. Desktop and mobile behavior still
need device testing.

Historical behavior checked against v0.18.1 docs and source on 2026-12-01:

- Desktop workspace browser routing was merged in
  [#10944](https://github.com/getpaseo/paseo/pull/10944). It covers remote TCP,
  SSH and relay connections. At v0.18.1 it excluded mobile, external browsers and routed hosts.
- The fixed-version [classifier](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/desktop/browser/proxy/internal/classify.ts#L130-L182)
  returns `routed_unsupported` for an active routed connection, even if its origin
  uses a supported transport. The [pane state](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/desktop/browser/proxy/internal/use-host-browser-proxy.ts#L136-L149)
  reports that state in host mode. The `routed_unsupported` result no longer applies to v0.21.3.
- The separate [service proxy](https://github.com/getpaseo/paseo/blob/v0.18.1/docs/service-proxy.md)
  registers workspace `type: service` scripts. `publicBaseUrl` adds aliases; reachable
  DNS and a network listener/proxy must still be arranged. It is not an automatic
  tunnel for arbitrary links in agent messages. Its docs explicitly say daemon
  password authentication does not protect the proxied service.

## The API has no auth unless a password is set

- The daemon listens on `127.0.0.1:6767` by default
  ([config.ts](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/config.ts#L476-L490)).
  With no password, "anything that can reach the daemon socket can control the daemon";
  loopback is reachable by other local users and some forwarding tools
  ([SECURITY.md](https://github.com/getpaseo/paseo/blob/v0.15.4/SECURITY.md#L49-L55)).
  The HTTP middleware lets every request through when no password is configured
  ([auth.ts](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/auth.ts#L81-L85)).
- Even with a password, a process running as the daemon's user can read
  `$PASEO_HOME/local-credential` (SECURITY.md, same lines). Permissions are daemon-wide
  today and agents use the same authority as a client
  ([permissions.md](https://github.com/getpaseo/paseo/blob/v0.15.4/docs/permissions.md#L32-L55)).
- Any agent that can run the `paseo` CLI or open a socket to the daemon therefore has the
  tool set below without MCP at all
  ([orchestration.md](https://github.com/getpaseo/paseo/blob/v0.15.4/public-docs/orchestration.md):
  the CLI route "does not require enabling tool injection").

## Paseo MCP tools reach every agent and workspace

Rechecked source, docs and live behavior at v0.21.3 on 2026-12-16 (replacing earlier v0.15.4 defaults where noted).

- **Enabled by default at v0.21.3**: `daemon.tools.enabled`
  defaults to `true` (superseding the older v0.15.4 `daemon.mcp.injectIntoAgents` default
  `false`), with tool groups `orchestration`, `schedules`, and `changeRequests` on by
  default and `browser` off ([mcp.md](https://github.com/getpaseo/paseo/blob/v0.21.3/public-docs/mcp.md),
  [bootstrap.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/bootstrap.ts#L555-L586)).
- **Per-agent Bearer token authentication (v0.21.3)**: each local agent receives a
  per-agent 256-bit random capability token (`AgentMcpTokenRegistry`, kept strictly in
  memory and revoked on close, archive, delete, or daemon shutdown) sent via
  `Authorization: Bearer <token>`, binding caller identity server-side rather than
  trusting a spoofable `callerAgentId` query parameter
  ([runtime-mcp-config.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/runtime-mcp-config.ts),
  [bootstrap.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/bootstrap.ts#L770-L774)).
  (Earlier v0.15.4 used `/mcp/agents?callerAgentId=<id>` with a daemon-wide token and
  skipped checking when no password was set.)
- **Dedicated internal loopback endpoint for Unix-socket daemons (v0.21.3)**: when the
  primary listener is not a loopback TCP interface (including Unix sockets such as
  `/run/box/paseo.sock`), `createLoopbackAgentEndpoint` automatically binds a dedicated
  internal `127.0.0.1:0` HTTP server serving `/mcp/agents` and `/api/terminal-activity`,
  enforcing loopback remote address and loopback `Host` header validation
  ([loopback-agent-endpoint.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/loopback-agent-endpoint.ts#L146-L155)).
  A unix-only daemon inside a box's own netns therefore still exposes Paseo MCP to
  in-box agents without adding external TCP listeners or `socat`.
- **Tool scope in v0.21.3 (agent-scoped MCP vs owner/shell)**:
  - `create_agent` still accepts any existing `workspaceId`, `create_workspace` accepts a
    `path`, and `send_agent_prompt` accepts any `agentId`.
  - For agent-scoped MCP callers, `list_pending_permissions` only returns pending requests
    for descendant agents (`callerPolicy.isDescendant`), and `respond_to_permission`
    enforces `callerPolicy.assertDescendant` rather than allowing approval for arbitrary
    unrelated agents
    ([paseo-tools.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/tools/paseo-tools.ts#L3923-L4002)).
  - An agent with shell access as the same OS user can still reach the daemon socket or
    read `$PASEO_HOME/local-credential` directly as an owner client, so MCP scoping is
    not a substitute for container/box isolation.
- **UI visibility (`background` on workspaces vs agents, v0.21.3)**:
  - `create_workspace(background=true)` hides a temporary worktree from default
    `list_workspaces` and the sidebar while linking `parentWorkspaceId`.
  - `create_agent` inherits its caller's `background` when omitted
    ([intent.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/agent/create-agent/intent.ts#L14-L28)).
    The app's bottom-left Subagents panel filters on `agent.background` rather than
    `workspace.background`
    ([select.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/subagents/select.ts#L78-L93)).
    Passing `background: true` to `create_agent` hides the subagent from both the sidebar
    and the Subagents panel; keeping `create_workspace(background=true)` while omitting
    `background` on `create_agent` hides the temporary worktree from the sidebar while
    keeping the subagent inspectable in the bottom-left Subagents panel.
- **Per-provider catalog policy**: `paseoTools.enabled: false` or
  `paseoTools.disabledTools: [...]` limits the catalog presented to an agent (not
  inherited across `extends`; upstream still warns this is not a security boundary for
  an agent with shell access).
- **Live v0.21.3 observations (2026-12-16 through 2026-12-18)**:
  - `create_workspace(isolation="worktree", background=true)` hides the worktree from
    default `list_workspaces` and the sidebar while linking `parentWorkspaceId`;
    `archive_workspace` archives owned agents and removes the worktree directory.
  - `create_agent(..., background=true, notifyOnFinish=true)` and `send_agent_prompt`
    return immediately and push async finish/error/permission notifications back to the
    parent agent (unlike `paseo run` CLI, which exits on `permission` without later
    callbacks).
  - The default 44-tool catalog is ~28 KB (~7k tokens raw; core 14 collaboration tools
    are ~13.3 KB / ~3.3k tokens). On a live Codex `gpt-6.3-astra` subagent, turn 1 with
    all 44 tools plus system prompt, `AGENTS.md`, `preferences.md`, and `workshop/SKILL.md`
    used 16,102 input tokens (15,834 cached) out of a 258,400-token window; lazy-loading
    clients (such as Antigravity) only load tool names (~185 tokens) upfront.
  - Claude Code provider on Paseo v0.21.3 requires Claude Code `>= 2.1.326` when MCP is
    injected (observed failure on `2.1.287`).
  - In one 2026-12-17 incident, connections to an OpenCode service recorded in
    `~/.local/state/opencode/service.json` repeatedly returned `ECONNREFUSED`;
    removing or renaming the stale file and restarting Paseo recovered it. This
    observation does not establish the internal reason Paseo kept using the stale
    endpoint.
  - On 2026-12-16–17, schedules and heartbeats persisted under `~/.paseo/schedules`
    across box stop/start and rebuild. `paseo schedule ls` hides schedules and
    heartbeats for existing-agent targets unless `--all` is given, while
    `paseo schedule delete <id>` removed one. `paseo restart` interrupts running
    turns and marks them `closed`; `agents.resumeOnStartup` defaults to false.
  - Provider `extends` accepts the built-in providers (`claude`, `codex`, `copilot`,
    `opencode`, `pi`, `omp`) and `"acp"`; `"antigravity"` is not accepted, and
    registering it with `"acp"` drops the dedicated Antigravity adapter. OpenCode
    model dropdown labels can be overridden in `opencode.json` under
    `provider.<id>.models.<id>.name`; preserve the model's `variants`, since Paseo
    builds `thinkingOptions` from them.

## Terminal activity hooks and Unix-socket listeners

- At v0.18.1, `createTerminalActivityUrl` and `createAgentMcpBaseUrl` returned `null` for
  non-TCP listeners ([v0.18.1 bootstrap.ts](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/bootstrap.ts#L229-L248)).
  At v0.21.3, `createLoopbackAgentEndpoint` binds an internal `127.0.0.1:0` endpoint for
  both `/mcp/agents` and `/api/terminal-activity` when the primary listener is a Unix
  socket ([loopback-agent-endpoint.ts](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/loopback-agent-endpoint.ts)).
- In a Paseo terminal, provider hooks run `paseo hooks` and POST activity to the local
  `/api/terminal-activity` endpoint. This drives terminal dots and finished notifications;
  the generated hooks no-op without `PASEO_TERMINAL_ID`, even when installed
  ([terminal-activity.md](https://github.com/getpaseo/paseo/blob/v0.18.1/docs/terminal-activity.md)).
- Agents launched directly by Paseo have their own status path. Its Codex provider
  consumes app-server `turn/started` and `turn/completed` notifications
  ([provider](https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/agent/providers/codex-app-server-agent.ts#L2829-L2851)).
  A managed agent's working status does not verify terminal hooks; missing terminal
  variables in that session do not establish the host daemon's hook setting either.
- Hook installation is opt-in: `daemon.enableTerminalAgentHooks` defaults to false.
  It writes provider configs in the daemon user's home, preserving unrelated hooks.
  Install/report failures silently leave activity unavailable, without preventing daemon
  startup. Verify actual transitions, not just that the daemon and terminal start
  (same doc).
- The orchestration CLI remains independent of MCP tool injection
  ([orchestration.md](https://github.com/getpaseo/paseo/blob/v0.18.1/public-docs/orchestration.md)).

## Permission popups on the phone

- The permission card shows its title and description as plain text: no markdown, no
  links, and no `selectable` prop (React Native's `Text` is not selectable by default,
  [docs](https://reactnative.dev/docs/text#selectable)). The tool input below it is
  selectable but capped at 200 px height
  ([view.tsx](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/app/src/agent-stream/view.tsx#L1699-L1731)).
- Assistant messages and plan cards render through `react-native-enriched-markdown`;
  whether it turns a bare URL into a link was not checked. To give the human a link or a
  path to copy, put it in a normal message before the request, not in the permission
  text.
- This is app source at v0.15.4 and v0.17.3, not tested on a device.

## Starting with a minimal environment

Checked source and exercised a clean-HOME daemon at v0.15.4 on 2026-12-03.
On 2026-12-04, rechecked process-table and speech configuration source at v0.19.1;
startup, Codex provider discovery and shutdown also passed with a clean HOME.
The missing-`ps` failure below was observed at v0.15.4 only.

- The terminal worker invokes `ps` to inspect process identity
  ([process table](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/terminal/terminal-worker-processes.ts),
  [startup check](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/terminal/terminal-worker-process.ts)).
  At v0.15.4, without it the daemon still runs but reports terminals unavailable. Supplying
  Linux procps resolved the observed `spawn ps ENOENT`; daemon readiness alone
  therefore does not establish that terminals work. The v0.19.1
  [process table](https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/terminal/terminal-worker-processes.ts)
  still invokes `ps`, now explicitly using `LC_ALL=C` for process timestamps.
- Dictation defaults to enabled and local speech; voice mode defaults to disabled
  ([resolver](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/speech/speech-config-resolver.ts)).
  A fresh daemon attempted a background model download. Explicitly setting
  `features.dictation.enabled` and `features.voiceMode.enabled` to false prevented
  that download in both runtime checks. The v0.19.1
  [resolver](https://github.com/getpaseo/paseo/blob/v0.19.1/packages/server/src/server/speech/speech-config-resolver.ts)
  retains those defaults. Disabling relay alone does not disable speech.
- A fresh provider snapshot can still say `loading` after the socket exists.
  Wait for the requested provider and check its diagnostic's resolved path and
  version; a successful CLI `--version` check is insufficient.

## OpenCode v2 provider readiness (0.23.0)

Checked against v0.23.0 source on 2026-12-30.

- `paseo provider ls` ([ls.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/cli/src/commands/provider/ls.ts))
  maps snapshot status `"ready"` to `"available"` and leaves `"loading"` as `"loading"`.
- `paseo provider models` ([models.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/cli/src/commands/provider/models.ts))
  sends `list_provider_models_request`, which reads the daemon's provider snapshot
  ([provider-catalog-session.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/session/provider/provider-catalog-session.ts)):
  it awaits `warmUpSnapshotForCwd` only when the entry is missing or `"loading"`. Once
  the snapshot entry is `"ready"` (or `"error"`), repeated `paseo provider models` calls
  return the cached snapshot directly without re-running `fetchCatalog`. Refreshing an
  already-cached partial catalog requires an explicit `refresh_providers_snapshot_request`
  (available to app/RPC clients, not exposed as a `paseo provider` CLI flag) or the
  30-minute background refresh schedule
  ([provider-refresh-schedule.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/provider-refresh-schedule.ts)).
- When `fetchCatalog` does run for OpenCode v2
  ([agent.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/providers/opencode/v2/agent.ts)),
  it waits via `waitForLocationReady`
  ([readiness.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/providers/opencode/v2/readiness.ts)),
  which returns as soon as `plugin.list` reports `data.length > 0`. It does not wait for
  all plugins to finish activating or for asynchronous gateway model discovery to finish;
  if `provider.list` is still empty, `fetchCatalog` throws `"OpenCode has no connected
  providers..."`, causing `paseo provider models` to exit non-zero.
- `createSession` ([agent.ts](https://github.com/getpaseo/paseo/blob/v0.23.0/packages/server/src/server/agent/providers/opencode/v2/agent.ts))
  does not call `waitForLocationReady`; it creates the session directly on the target
  `cwd`, leaving first-turn model readiness to OpenCode's own prompt preparation
  (see [opencode](opencode.md)).
