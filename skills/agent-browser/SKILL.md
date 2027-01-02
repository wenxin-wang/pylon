---
name: agent-browser
description: Browse websites inside a pylon box with independent per-box browser-profile logins and task profiles, and hand over sessions to the human via dashboard and localhost box-publish.
---

# Browser tasks in a pylon box

Read `agent-browser skills get core` for browser commands. The lifecycle rules
below override its generic session and profile examples inside a box. Use
`browser-profile` for all browser operations; never invoke raw
`agent-browser open`, choose your own session or profile, use `--restore`, or
download a browser with `agent-browser install`.

## Ordinary browsing

```sh
browser-profile create
# Save the returned task ID and use it for every operation of this task.
browser-profile run TASK_ID open https://example.com
browser-profile run TASK_ID snapshot -i
browser-profile run TASK_ID screenshot /tmp/result.png
browser-profile finish TASK_ID
```

Each box keeps its own browser state in `~/.local/state/agent-browser` inside
the box HOME: `identity/` holds persistent logins for this box, `published/`
holds snapshots published from this box's `identity/`, `tasks/` holds
independent per-task profiles, `daemons/` holds browser sockets, and `runtime/`
holds logs. Nothing is shared with the host or other boxes.

Each `browser-profile create` copies this box's last published snapshot
(`~/.local/state/agent-browser/published/current`). If no snapshot has been
published in this box yet, `create` returns `"logins": false` and starts from an
empty profile; public sites need no login.

Task profiles stay in this box's HOME until `finish`, which closes the browser
and deletes that task directory; save screenshots and outputs outside
`~/.local/state/agent-browser` first. Browser processes exit after 30 minutes
idle; reuse the task ID to resume. Changes made inside a task never write back
to `identity/` or `published/`. Never copy profiles or cookies out of
`~/.local/state/agent-browser`, and never print cookies, credentials, signed
login URLs, or private page contents as a readiness check.

## Logins

Every process running as the box user can read and write
`~/.local/state/agent-browser` (including `identity/` and `published/`). Only
sign in to accounts that this box is allowed to use. Never enter human
credentials, solve CAPTCHAs, or bypass anti-bot challenges on the human's
behalf.

Choose between temporary and persistent login:

- **One-off login for the current task only**: Open the site in the task
  (`browser-profile run TASK_ID open https://example.com`) and hand over
  `task-TASK_ID` using the dashboard handover flow below. The login stays in
  that task only and is deleted on `finish`.
- **Persistent login for future tasks in this box** (when the human asks or
  approves saving the login for this box):
  1. Open the target site in this box's identity browser (session
     `role-identity`):
     ```sh
     browser-profile login https://example.com
     ```
  2. Hand over `role-identity` to the human using the dashboard handover flow
     below (`browser-profile handover start identity`) and pause automation
     until the human confirms they finished signing in.
  3. After the human confirms login is done, publish a new snapshot:
     ```sh
     browser-profile publish
     ```
     This closes `role-identity` and updates `published/current`.
  4. Stop the handover (`browser-profile handover stop HANDOVER_ID`), then
     create a new task (`browser-profile create`) to pick up the new snapshot.
     Already-running tasks keep their earlier copy. Login state can still
     expire or rotate on the site.

## Human control (dashboard handover)

When handing over a task session (`TASK_ID`) or the identity session
(`identity`) to the human, use `browser-profile handover` (if an older box's
`browser-profile` lacks the `handover` subcommand, stop and ask the human to
rebuild/upgrade the box rather than improvising port forwards):

```sh
browser-profile handover start TASK_ID      # or: browser-profile handover start identity
# Optional: pass --port PORT to request a specific loopback port.
```

`handover start` enforces every safety and readiness check in code before
returning JSON with `handover_id`, `url`, `host_port`, and `ssh_forward_hint`:

- Checks `pylon box-publish list` column 1 (`guest_port`) and refuses any port
  with a non-`localhost` forward (failing closed if `list` fails or returns
  empty/malformed output).
- Reuses a safe existing dashboard or starts one on a free loopback port,
  verifies the target session on `/api/sessions`, synchronizes the viewport
  (preserving active mobile/device emulation), and confirms an actual WebSocket
  `frame` message before publishing.
- Publishes with `--scope localhost` only (never `--scope lan`; the dashboard
  has no authentication) and re-checks `pylon box-publish list` afterward,
  automatically rolling back anything it started if a non-`localhost` forward
  appears, the post-check fails, or saving state fails.

If `handover start` or `handover stop` aborts with an alert (for example, an
existing dashboard is exposed on the LAN, post-check could not be verified, or
rollback/cleanup failed), alert the human immediately and do not share the URL.

After `handover start` succeeds:

1. Give the human the returned loopback `url` (`http://127.0.0.1:HOST_PORT`).
   If the box host is remote, include the returned `ssh_forward_hint`
   (`ssh -N -L 4848:127.0.0.1:HOST_PORT USER@HOST`) so they can open
   `http://127.0.0.1:4848`.
2. Pause all automation while the human interacts with the page until the human
   explicitly tells you to continue (do not test clicks on the human's page).
3. When the handover ends, run:

```sh
browser-profile handover stop HANDOVER_ID
```

   `handover stop` stops the dashboard and unpublishes the `localhost` forward
   only if this handover owns them (transferring ownership cleanly if another
   live handover shares the same instance, without closing the browser). If
   another session bypassed `browser-profile handover` and invoked
   `pylon box-publish` directly, ownership of that forward is uncertain—leave
   it in place and tell the human.

## Display, GPU, and nested sandboxes

Chromium runs headed inside a private Cage/Wayland display inside the box, so
all interactive viewing and sign-in go through the dashboard (even on desktop
hosts). It uses hardware Vulkan when a render node is present and falls back to
SwiftShader only when no render node is detected; verify actual GPU use via the
page's WebGL renderer.

Inside a nested Codex `read-only` or `workspace-write` sandbox, `/dev/dri`,
network, or `~/.local/state/agent-browser` writes may be blocked. Do not treat
failures inside that nested sandbox as a broken box setup; request targeted
approval to run the specific `browser-profile` command outside the Codex
sandbox without loosening permissions for the entire session.
