---
name: box-software
description: Install or upgrade persistent software inside a pylon box using the per-box Guix profile ($PYLON_BOX_GUIX_PROFILE), ~/.local/bin with FHS /lib64, or nested Podman wrappers. Use for box-local overrides of shared skills and hooks, including upgrading lark-cli and its seven skills together.
---

# Install software in this box

Check `PYLON_BOX_NAME` first. If unset, stop this box workflow. Changes in
the box HOME and its Guix profile survive stops and rebuilds. Keep installed
files out of `/tmp`, `/run` and the disposable root filesystem.

Run `type -a TOOL` before and after a change. For ordinary commands, `PATH`
prefers `~/.local/bin`, then `$PYLON_BOX_GUIX_PROFILE/bin`, then the host's
read-only hot profiles, then `box-guest`. Nested Podman helpers come just
after `~/.local/bin`. The OpenCode wrapper comes just before the hot profiles,
so a local `opencode` bypasses it. Run `hash -r` in Bash and check the version.

## Use the per-box Guix profile

Check `command -v guix`, `test -n "$PYLON_BOX_GUIX_PROFILE"` and
`test -S /var/guix/daemon-socket/socket` before installing. The profile is
empty at first. Guix creates the `user` link on first install. You can edit
this profile freely. Always pass `-p "$PYLON_BOX_GUIX_PROFILE"` to
`guix package`. Never use the default `~/.guix-profile`. The host daemon needs
the same absolute path on disk to keep each generation's GC root valid.

Run the command for the operation you want. Rollback switches the whole profile.

```sh
guix package -p "$PYLON_BOX_GUIX_PROFILE" -i jq
guix package -p "$PYLON_BOX_GUIX_PROFILE" --upgrade='^jq$'
guix package -p "$PYLON_BOX_GUIX_PROFILE" -r jq
guix package -p "$PYLON_BOX_GUIX_PROFILE" --roll-back
```

With `--no-network` or `--no-guix-daemon`, the socket is absent. Already
installed tools still work. When connected, downloads by the host daemon
use the host network and shared store disk. Keep private data out of builds.

## Install a binary or wrapper in ~/.local/bin

For a trusted Linux release, verify its checksum, then run
`install -Dm755 ./tool "$HOME/.local/bin/tool"`. If `curl` or `tar` is missing,
use Python 3's `urllib.request.urlopen` and `tarfile.open`. Extract just the
required file in a temporary directory with `filter="data"`.

By default the FHS links `/lib` and `/lib64` and the cache `/etc/ld.so.cache`
provide the loader and common libraries. Check a trusted binary with
`/lib64/ld-linux-x86-64.so.2 --list ./tool`. Leave `LD_LIBRARY_PATH` unset.
The cache does not index `$PYLON_BOX_GUIX_PROFILE/lib`. If a binary needs
extra libraries, install the tool itself as a Guix package so its own
`RUNPATH` points to its dependencies.

With `--no-fhs`, an older guest, or missing libraries, use a static binary,
`uv tool install --python /usr/bin/python3 TOOL`, or the per-box Guix profile.
If nested Podman is available, another option is an executable shell wrapper
in `~/.local/bin` that runs `exec podman run --rm -i IMAGE TOOL "$@"`.
Pin the image and mount only the files the tool needs.

## Override shared skills and hooks

For example, to upgrade `lark-cli` in this box, use a trusted pylon checkout
whose package definition pins the desired release. From its root run

```sh
guix package -p "$PYLON_BOX_GUIX_PROFILE" -L src/guix -e '(@ (pylon packages lark) lark-cli)'
hash -r
type -a lark-cli
lark-cli --version
```

Use the matching full skill directories under
`$PYLON_BOX_GUIX_PROFILE/share/lark-cli/skills/`. Check for `SKILL.md` in
`lark-base`, `lark-doc`, `lark-event`, `lark-im`, `lark-shared`, `lark-sheets`
and `lark-wiki`. For each name, inspect the existing entries with `readlink`.
Remove only confirmed host-managed links, such as those pointing into
`/run/box-profiles/lark-cli/share/lark-cli/skills/`. Preserve existing local work.
Put a local directory or a symlink to the matching profile directory at
**all three** paths so the harnesses use the same version.

- `~/.agents/skills/<name>`
- `~/.claude/skills/<name>`
- `~/.qoder/skills/<name>`

Keep parent directories real. Never replace the global `AGENTS.md` or
`CLAUDE.md` preference links. Registered hooks can execute code from
`~/.agents/skills/<name>`, so review the scripts too. For a hook-only
override, the OpenCode plugin at `~/.config/opencode/plugins/pylon-<name>.js`
and Antigravity's `~/.gemini/config/hooks.json` also accept local replacements.

Host `sync-policy` preserves local overrides automatically. To return to the
host version, move aside the local entries in all three roots and any separate
hook override. The next sync or box start restores links the host still
provides. Remove any local command override too. Start a fresh session to
check which skills and hooks load.
