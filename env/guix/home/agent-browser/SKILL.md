---
name: agent-browser
description: Browse websites using independent task profiles and let the human operate existing browser sessions through a dashboard.
---

# Browser tasks on a standalone Home

Read `agent-browser skills get core` for browser commands. Use `browser-profile`
for browser operations; do not choose raw sessions or profiles, use `--restore`,
or download a browser with `agent-browser install`.

```sh
browser-profile create
# Save the returned task ID for every operation of this task.
browser-profile run TASK_ID open https://example.com
browser-profile run TASK_ID snapshot -i
browser-profile run TASK_ID screenshot /tmp/result.png
browser-profile finish TASK_ID
```

Each task copies the last login snapshot the human published for this Unix user.
Without a snapshot, `create` returns `"logins": false` and starts empty; public
sites need no login. Tasks remain on disk until `finish`, which closes their
browser and deletes their profile. Save outputs outside the state directory
first. Browsers exit after 30 minutes idle; reuse the task ID to resume.

State is in `~/.local/state/agent-browser`: `identity/` is the human's persistent
login profile, `published/` holds login snapshots, `tasks/` holds independent
copies, and `daemons/` holds browser sockets. Task changes never publish logins.
This is an ordinary user environment: these directories are not isolated from
other processes running as this user. Never copy profiles or cookies out, or
print cookies, credentials, signed login URLs or private page contents as a
readiness check.

## Logins

Only when the requested site actually requires a missing login, ask the human
to run in this user's terminal:

```sh
browser-profile login https://example.com
browser-profile dashboard start --port PORT
# Sign in through the dashboard, then:
browser-profile publish
```

Do not log in, inspect the identity profile, or publish on the human's behalf.
The browser runs on a private display, so a remote user uses the loopback
dashboard with an SSH tunnel. Publishing closes the identity browser. Create a
new task afterwards; running tasks retain their copies. Only publish accounts
this user's agents may access. Login state can expire or rotate.

## Human control

When asked to hand over a task, reuse this user's dashboard or select a free
loopback port and run `browser-profile dashboard start --port PORT`. Do not
stop another dashboard to take its port. Dashboard launch defaults are cleared
by the wrapper so viewing sessions preserves their existing profiles.

Poll `http://127.0.0.1:PORT/api/sessions` briefly with
`Origin: http://127.0.0.1:PORT` and confirm `task-TASK_ID` is listed (or
`role-identity` for a human login). Synchronize the viewport using
`browser-profile run TASK_ID eval '[innerWidth, innerHeight]'` followed by
`browser-profile run TASK_ID set viewport WIDTH HEIGHT`; retain intentional
device emulation. For a login session, the human uses `browser-profile identity`
in place of `browser-profile run TASK_ID`.

Confirm an actual `frame` message on
`ws://127.0.0.1:PORT/api/session/STREAM_PORT/stream`, using the session's port
from the API. HTTP success or `screencasting: true` alone is insufficient.
Do not test clicks on the human's page. Diagnose task sessions only through
`browser-profile run TASK_ID`; report failure if readiness cannot be verified.

Report the dashboard port and session name. On the same host open
`http://127.0.0.1:PORT`. For a remote host give the actual SSH target and:

```sh
ssh -N -L 4848:127.0.0.1:PORT USER@HOST
```

Then open `http://127.0.0.1:4848` locally. The dashboard port differs from a
session's stream port. Pause all browser automation and polling during handoff;
keep the task and dashboard alive until told to continue. `browser-profile
dashboard stop` stops only the dashboard. Finishing a task removes its temporary
login changes; persistent logins use the human's login/publish flow above.

## Rendering evidence

Chromium runs headed in a private Cage/Wayland display. Read
`WEBGL_debug_renderer_info` on a page to establish GPU use; device presence alone
does not prove it. Without a usable render node the launcher permits SwiftShader.
Missing snapshots or a site's risk page do not establish the cause of a failure.
Codex command sandboxes may hide GPU devices or deny network access; a startup
failure there is not evidence about the host. If needed, request approval for
the specific browser command outside that sandbox rather than disabling Codex
permissions for the whole session.
