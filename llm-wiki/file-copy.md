---
description: GNU cp reflink fallback and archive-copy semantics for independent directory copies
category: agents
sources:
  - https://www.gnu.org/software/coreutils/manual/coreutils.html#cp-invocation
checked: 2026-12-01
---

# GNU cp and reflink copies

Checked against the official GNU Coreutils manual; no new filesystem experiment.

- `cp --reflink=auto` attempts a copy-on-write copy when supported and falls back
  to a standard copy when that operation is unsupported. A wrapper does not need
  to probe the filesystem first or implement its own fallback. Other copy errors
  still need to be reported.
- `cp -a` recursively preserves directory structure, symbolic links and file
  attributes as far as possible. Source and destination are independent files;
  this differs from creating hard links to source files with `--link`.
- Reflink shares data blocks until modification; its benefit depends on filesystem
  support. It does not provide an independent backup against underlying block errors.
