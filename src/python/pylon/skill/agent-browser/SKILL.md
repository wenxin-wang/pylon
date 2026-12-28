---
name: agent-browser
description: Browse websites inside a pylon box using browser-profile task profiles forked from host-published login snapshots, and hand over a browser session to the human via dashboard and localhost box-publish.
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

Each task copies the last login snapshot the human published on the host when
this box was started with `[browser] login_snapshots = true` in `agent-policy`.
Without authorization, without a box restart after granting it, or without a
published snapshot, `create` returns `"logins": false` and starts with an empty
profile; public sites need no login.

State inside the box lives in `~/.local/state/agent-browser`: `tasks/` holds
independent per-task profiles, `daemons/` holds browser sockets, and `runtime/`
holds logs. Task profiles stay in this box's HOME until `finish`, which closes
the browser and deletes that task directory; save screenshots and outputs
outside `~/.local/state/agent-browser` first. Browser processes exit after 30
minutes idle; reuse the task ID to resume. Nothing changed inside a task writes
back to the host or reaches other boxes. Never copy profiles or cookies out of
`~/.local/state/agent-browser` or `/run/box-browser`, and never print cookies,
credentials, signed login URLs, or private page contents as a readiness check.

## Logins

Do not run `browser-profile login`, `identity`, or `publish` inside a box; the
box environment refuses them by default and never mounts the host's `identity/`.
Only when the requested site actually requires a missing login:

1. Check whether `/run/box-browser` is mounted in this running box (box policy
   files `boxes/*.toml` are not mounted inside the box, so agents cannot inspect
   them directly):
   - If `/run/box-browser` is absent, this running box does not have host login
     snapshots mounted. Do **not** ask the human to log in on the host yet; ask
     the human to check or grant `[browser] login_snapshots = true` for this
     box in `agent-policy`, sync policy, and restart or rebuild the box.
   - If `/run/box-browser` is mounted and `browser-profile create` returned
     `"logins": false` (or the needed site is not logged in), ask the human to
     sign in on the host and publish a snapshot:

```sh
browser-profile login https://example.com
browser-profile dashboard start --port PORT
# Sign in through the host dashboard (over SSH tunnel on a remote host), then:
browser-profile publish
```

   The host browser always runs in a private Cage display, so host login uses
   the host dashboard even on desktop machines. Only publish accounts that all
   boxes authorized with `[browser] login_snapshots = true` may access; every
   authorized box can read the published directory, including older retained
   snapshots under `published/snapshots/`.
2. Create a new task afterwards (`browser-profile create`); already-running
   tasks keep their earlier copy. Login state can expire or rotate on the site.

## Human control (dashboard takeover)

When the human asks to take over a browser session in this box:

1. Check existing port forwards before choosing or reusing a dashboard port:

```sh
pylon box-publish list
```

   **Never start or reuse a dashboard on a port that already has a `lan`
   forward** (even if the previous service on that port has exited, the stale
   `lan` forward remains active and publishing `localhost` does not remove it).
   Reuse this box's existing dashboard only if its port has no `lan` forward,
   or pick a free loopback port (4848 is a default, not a requirement) with no
   `lan` forward and start it inside the box without stopping another
   dashboard:

```sh
browser-profile dashboard start --port PORT
```

   Record whether this task started the dashboard so cleanup does not stop a
   dashboard owned by another session.
2. Verify readiness inside the box before handing over:
   - Poll `http://127.0.0.1:PORT/api/sessions` with `Origin: http://127.0.0.1:PORT`
     and confirm `task-TASK_ID` is listed. A startup message alone does not
     prove readiness.
   - Synchronize the viewport: run
     `browser-profile run TASK_ID eval '[innerWidth, innerHeight]'`, then
     `browser-profile run TASK_ID set viewport WIDTH HEIGHT` (keep any
     intentional device emulation).
   - Confirm an actual `frame` message arrives on
     `ws://127.0.0.1:PORT/api/session/STREAM_PORT/stream` using the session's
     `port` from `/api/sessions`. Do not test clicks on the human's page.
3. Publish the dashboard port to the host loopback ONLY, then verify no `lan`
   forward exists for that port:

```sh
pylon box-publish publish PORT --scope localhost
pylon box-publish list
```

   **Never use `--scope lan` for the browser dashboard**: it has no
   authentication. Record from the pre-publish `pylon box-publish list` whether
   a `localhost` forward on `PORT` already existed so you know whether this
   task created it. If the post-publish `pylon box-publish list` cannot be
   checked or shows any `lan` forward on `PORT`, abort the handoff instead of
   giving out the port: immediately stop the dashboard if this task started it
   (`browser-profile dashboard stop`) and unpublish any `localhost` forward
   this task created (`pylon box-publish unpublish PORT --scope localhost`); if
   the dashboard belongs to another session, do not stop it silently — alert
   the human immediately that the port is exposed on LAN.
4. Give the human the published host loopback port (from `pylon box-publish`,
   not the session's stream port) and the session name `task-TASK_ID`:
   - On the same host: open `http://127.0.0.1:HOST_PORT`.
   - On a remote host: run `ssh -N -L 4848:127.0.0.1:HOST_PORT USER@HOST`
     locally and open `http://127.0.0.1:4848`.
5. Pause all browser automation and polling during handoff; keep the task,
   dashboard, and published port alive until the human says to continue. When
   done, clean up only the resources this task created:

```sh
# Only if this task started the dashboard:
browser-profile dashboard stop
# Only if this task published the localhost forward:
pylon box-publish unpublish PORT --scope localhost
```

Human actions inside a box task still do not publish persistent logins to the
host.

## Rendering evidence

Chromium runs headed in a private Cage/Wayland display inside the box. Read
`WEBGL_debug_renderer_info` on a page to verify GPU use; the presence of
`/dev/dri/renderD*` alone does not prove it. When no `/dev/dri/renderD*` node
is detected, the launcher enables SwiftShader; if a render node is present but
unusable, hardware rendering can fail instead of falling back automatically.
Nested command sandboxes inside an agent harness (such as Codex `read-only` or
`workspace-write`) may hide `/dev/dri` or block networking; a browser startup
failure inside that nested sandbox is not evidence about the box itself. When
needed, request approval for the specific browser command outside that nested
sandbox rather than disabling Codex permissions for the whole session.
