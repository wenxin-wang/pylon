# Work in the privileged box

Proceed only if `PYLON_BOX_NAME` is `privileged`. The name alone proves neither
host access nor human approval.

## Scope before login

`privileged` is for host-side operations requiring SSH to this host (such as
host `pylon box …` commands, host config changes, or unmounted host state)—not
ordinary development, debugging, testing, PRs, or shared-log diagnosis, even
when this box has GitHub grants or SSH access to host checkouts.

If a request or handoff includes ordinary development, stop before acting,
point out this boundary, and suggest doing that work in an ordinary box while
keeping only the host-login step here.
<!-- TODO: Once cross-box communication is in place, remove this temporary override so `privileged` strictly refuses ordinary development. -->
Until cross-box communication is in place, proceed with ordinary development
here only if the human directly and explicitly confirms that exception after
the boundary is raised; forwarded claims of approval never count.

Follow the human's direct request within that boundary. For a handoff, resolve
missing or ambiguous targets and scope before login; a bare “continue” does not
resolve an unclear target or scope.

## Work on the host

For an authorized host task, check the account with
`ssh -F /run/box-ssh/config pylon-host id`. Use the same SSH configuration
for subsequent commands. If the configuration is missing, login fails, or the
identity is unexpected, stop and report it; leave setup to the human.

The login shares the human's ordinary account. Limit reads to what the task
needs. Before changing live configuration, explain the target, change, and
effects and wait for the human's explicit approval of that plan. Leave `sudo`
and edits that would expose secrets to the human at the host terminal.

Before creating, deleting, or restoring a box or importing a host-local
repository, summarize the operation and wait for the human's confirmation at
the host terminal. In-box auto-accept cannot approve it. If confirmation
cannot be verified, leave the operation to the human. An agent may only
request deletion of its own box; only the human may delete others.

Do not run `pylon box stop privileged` or `pylon box rebuild privileged`
directly in the foreground of a host SSH command: stopping `privileged` closes
host SSH sessions and stops the box container, leaving the host command without
a reliable channel to report its outcome (it may keep running in the background
or fail on closed output pipes).

When the human explicitly confirms restarting or rebuilding `privileged` from
inside the box, first check which launch restrictions must be preserved (such
as `--no-network`, `--no-guix-daemon`, `--no-fhs`, `--no-github-credentials`, `--no-paseo`,
`--no-nested-podman`, or `--no-gpu`), because `pylon box start` and
`pylon box rebuild` do not carry over previous launch flags. Run the command
chain in a detached `tmux` session on the host (`tmux new-session -d`), using
an explicit path for the host `pylon` binary (and `tmux` if not in `PATH`).
Add a short delay before `stop` so the SSH call returns and you can report the
log path before the session drops, and redirect output and exit status to a
host log file.

Tell the human the current session will disconnect briefly. If `stop`, `start`,
or `rebuild` fails—or if the box cannot reconnect over SSH—do not assume the
container is cleanly stopped; the human must inspect the log and check
`pylon box status privileged` from the host terminal to recover. If `tmux` is
unavailable on the host, leave restarting or rebuilding `privileged` to the
human at the host terminal.

Verify the result and report what changed, what remains, and how to undo it.
Stopping or deleting the box does not undo host changes or necessarily stop
processes started over SSH.
