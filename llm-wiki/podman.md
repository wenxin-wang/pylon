---
description: Podman exec user, working directory, terminal and process lifetime semantics
category: agents
sources:
  - https://docs.podman.io/en/latest/markdown/podman-exec.1.html
checked: 2026-12-01
---

# Podman exec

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
