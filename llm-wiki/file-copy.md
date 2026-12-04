---
description: GNU cp reflinks and Git local clone hardlinks, independence and copied state
category: filesystems
sources:
  - https://www.gnu.org/software/coreutils/manual/coreutils.html#cp-invocation
  - https://git-scm.com/docs/git-clone
  - https://github.com/git/git/blob/v2.55.0/copy.c
  - https://github.com/git/git/blob/v2.55.0/builtin/clone.c
checked: 2026-12-01
---

# GNU cp and reflink copies

Checked against the official GNU Coreutils manual and a disposable Linux experiment
with GNU cp 9.1 on btrfs and tmpfs (2026-12-01).

- `cp --reflink=auto` attempts a copy-on-write copy when supported and falls back
  to a standard copy when that operation is unsupported. A wrapper does not need
  to probe the filesystem first or implement its own fallback. Other copy errors
  still need to be reported.
- `cp -a` recursively preserves directory structure, symbolic links and file
  attributes as far as possible. Source and destination are independent files;
  this differs from creating hard links to source files with `--link`.
- Reflink shares data blocks until modification; its benefit depends on filesystem
  support. It does not provide an independent backup against underlying block errors.
- Observed: strict reflink succeeded on btrfs and failed with "Operation not
  supported" on tmpfs. Automatic copying succeeded on both; edits to destination
  bytes left source bytes unchanged. These observations do not measure performance
  or establish consistency when source files are being changed during the copy.

## Git local clone (2.55.0)

The clone manual documents hardlinking object files for local-path sources and
`--no-hardlinks` to copy them instead. In the v2.55.0 source, clone's fallback calls
`copy_file_with_time`, whose data path uses read/write loops, not reflink ioctls.
There is no native `git clone --reflink` option in this version. This was checked
against the installed Linux Git 2.55.0; it is not a claim about every platform.

Observed with disposable repositories: ordinary local clone shared object-file
inodes with the source. Although objects initially had read-only mode, their owner
could chmod and overwrite them in place, changing source bytes too. Hardlinking
is therefore unsuitable as a boundary against a process allowed to edit its copy.

`git clone --no-hardlinks --dissociate <local-linked-worktree> <destination>` made
an independent `.git` directory in the experiment, without `commondir` or
alternates. The current unpushed commit was preserved, but dirty and untracked files
were absent. After removing both source and source worktree, destination
`git fsck --full` passed. No source/destination performance comparison was made.

The manual distinguishes `--shared`/`--reference`, which borrow objects through
alternates, from `--dissociate`, which breaks that borrowing. Local clones also
initially name the local source as origin; selecting a forge origin is a separate
step if the source will not remain reachable.
