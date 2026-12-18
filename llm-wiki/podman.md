---
description: Podman exec semantics and rootless file cleanup with podman unshare
category: agents
sources:
  - https://docs.podman.io/en/latest/markdown/podman-exec.1.html
  - https://docs.podman.io/en/latest/markdown/podman-unshare.1.html
  - https://github.com/containers/podman/blob/v6.1.4/cmd/podman/root.go
  - https://github.com/containers/podman/blob/v6.1.4/vendor/go.podman.io/storage/store.go
  - https://github.com/containers/podman/blob/v6.1.4/vendor/go.podman.io/storage/pkg/lockfile/lockfile.go
checked: 2026-12-18
---

# Podman

## exec

Checked against the official exec manual; not run in a live container.

- `podman exec` starts a command in a running container. It needs the container
  running, not any particular application daemon inside it.
- `--user` selects the exec process's user and optional group. Without it the
  container's configured user applies, generally root if not overridden. An entry
  point intended for an ordinary developer should select that user explicitly.
- `--workdir` selects a path inside the container. It does not require a matching
  host checkout. The container's configured working directory applies otherwise.
- Use `-it` for an interactive terminal. For piped input use `-i`: `-t` combines
  stdout/stderr and can disrupt pipes. The process's exit status is returned, with
  reserved errors for Podman, an uninvokable command and a missing command.

## Cleaning up rootless files

- `podman unshare COMMAND` runs with the invoking user's subordinate UID/GID ranges
  mapped. The official manual recommends it for clearing container-related data;
  ordinary host processes may be unable to remove files owned by those mapped IDs.
- `unshare` returns the command's exit status; 127 means the executable could not
  be found. With a deliberately reduced PATH, pass the cleanup executable by its
  absolute path and check the exit status.
- This is a local Podman command, unavailable with the remote client. It does not
  grant host root permissions.
- In 6.1.4, the engine shuts down after the unshare child returns. Storage shutdown
  takes graph/layer locks, and opening a lock may recreate a deleted parent
  directory. Removing a live engine's storage from its child is therefore not a
  guarantee that it stays absent when the command exits. Wait for engine exit,
  then remove remaining caller-owned control files and check the final result.

## Live observations on rootless boxes (2026-12-15)

- After a host reboot cleared a tmpfs `runroot`, Podman's persistent database could
  still report a container as `running`; `podman container inspect --format
  '{{.State.Status}}'` alone is not proof. Check the container PID, `conmon` and
  `rootfs` existence before treating it as running.
- On Guix System, rootless Podman must resolve `newuidmap` to the privileged helper:
  put `/run/privileged/bin` before `/run/current-system/profile/bin` in `PATH`.
  Otherwise a system-profile `shadow/bin/newuidmap` shadows it.
