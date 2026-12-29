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
     below (using `browser-profile identity` in place of
     `browser-profile run TASK_ID` during readiness checks) and pause automation
     until the human confirms they finished signing in.
  3. After the human confirms login is done, publish a new snapshot:
     ```sh
     browser-profile publish
     ```
     This closes `role-identity` and updates `published/current`.
  4. Clean up any dashboard and `localhost` port forward started for this
     handover, then create a new task (`browser-profile create`) to pick up the
     new snapshot. Already-running tasks keep their earlier copy. Login state
     can still expire or rotate on the site.

## Human control (dashboard handover)

When handing over a task session (`task-TASK_ID`) or the identity session
(`role-identity`) to the human:

1. Check existing port forwards before choosing or reusing a dashboard port:

```sh
pylon box-publish list
```

   If `pylon box-publish list` fails, **stop immediately**—do not start a
   dashboard or publish a port when you cannot verify whether a `lan` forward
   already exists.

   When forwards exist, each output line of `pylon box-publish list` reports
   `guest_port / scope / url` (when none exist, it prints `no published ports`).
   Always compare the **first column**
   (`guest_port`) against `PORT`, not the host port in the URL (when `PORT` is
   already busy on the host, the URL uses an allocated host port such as
   `40000-49999` while `guest_port` is still `PORT`).

   **Never start or reuse a dashboard on a port that already has a `lan`
   forward** (even if the previous service on that port has exited, the stale
   `lan` forward remains active and publishing `localhost` does not remove it).
   Reuse this box's existing dashboard only if its `guest_port` has no `lan`
   forward, or pick a free loopback port (4848 is a default, not a requirement)
   with no `lan` forward and start it inside the box without stopping another
   dashboard:

```sh
browser-profile dashboard start --port PORT
```

   Record whether this task started the dashboard (only stop it later if this
   task started it) and whether `PORT` already had a `localhost` forward before
   step 3.

2. Verify dashboard readiness before publishing:
   - Poll `http://127.0.0.1:PORT/api/sessions` briefly with header
     `Origin: http://127.0.0.1:PORT` and confirm `task-TASK_ID` (or
     `role-identity`) is listed; read that session's `port` field from the API
     response and use it as `STREAM_PORT` below (the dashboard port differs from
     a session's stream port).
   - Synchronize the viewport using
     `browser-profile run TASK_ID eval '[innerWidth, innerHeight]'` followed by
     `browser-profile run TASK_ID set viewport WIDTH HEIGHT` (retain intentional
     device emulation). For `role-identity`, use `browser-profile identity` in
     place of `browser-profile run TASK_ID`.
   - Confirm an actual `frame` message on
     `ws://127.0.0.1:PORT/api/session/STREAM_PORT/stream`. HTTP success or
     `screencasting: true` alone is insufficient; do not treat startup output
     alone as readiness, and do not test clicks on the human's page.
   - Diagnose task sessions only through `browser-profile run TASK_ID` (and
     `role-identity` through `browser-profile identity`). If session lookup,
     viewport sync, or WebSocket frame verification fails, stop the dashboard
     immediately (`browser-profile dashboard stop`) **only if this task started
     it** and report failure.
3. Publish the dashboard port to the **host loopback only**:

```sh
pylon box-publish publish PORT --scope localhost
```

   **Never use `--scope lan`**: the `agent-browser` dashboard has no
   authentication and must not be exposed on the LAN.

   If `pylon box-publish publish` fails, stop the dashboard immediately if this
   task started it and report the error.

4. Re-run `pylon box-publish list` immediately after publishing and confirm the
   first column (`guest_port`) has no `lan` forward for `PORT`.
   - If a `lan` forward is present on `PORT`, **abort the handover
     immediately** (do not share the port or URL): stop the dashboard right
     away if this task started it, unpublish the `localhost` forward if this
     task created it, and if the dashboard belongs to another session, alert
     the human immediately that `PORT` is exposed on the LAN.
   - If the post-check `pylon box-publish list` fails, **abort the handover
     immediately**: stop the dashboard if this task started it, unpublish the
     `localhost` forward if this task created it, and if the dashboard belongs
     to another session, alert the human immediately that exposure status on
     `PORT` could not be verified.
5. Give the human the returned host loopback URL (`http://127.0.0.1:HOST_PORT`).
   If the box host is remote, remind the human to forward it from their own
   machine first:

```sh
ssh -N -L 4848:127.0.0.1:HOST_PORT USER@HOST
```

   and open `http://127.0.0.1:4848`.
6. Pause all automation while the human interacts with the page until the human
   explicitly tells you to continue.
7. When the handover ends, clean up only what this task created:
   - Run `browser-profile dashboard stop` only if this task started the
     dashboard (`dashboard stop` does not close the browser).
   - Run `pylon box-publish unpublish PORT --scope localhost` only if this task
     created that `localhost` forward (i.e., it was absent in step 1). Note
     that `pylon box-publish publish` prints only the URL and does not indicate
     whether another session raced to create the same `localhost` forward; if
     ownership is uncertain, leave the forward in place and tell the human.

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
