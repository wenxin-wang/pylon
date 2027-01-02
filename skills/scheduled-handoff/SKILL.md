---
name: scheduled-handoff
description: Hand off long waits (>= 10 min) or multi-hour polling from a long Paseo session to a fresh scheduled session via Paseo MCP create_schedule instead of waking the old session with heartbeats, timers, or sleep loops. Covers trigger boundaries, handoff state placement, create_schedule parameters, project ownership, sidebar title prefixes, Paseo worktree archive safety, timezone/UTC pitfalls, and chained polling with intermediate workspace cleanup.
---

# Scheduled Handoff

Use Paseo MCP `create_schedule` to pass long waits or multi-hour polling to a
fresh session instead of keeping an old long session alive and waking it after
its prompt cache has expired.

## When to use

- **Hand off to a fresh scheduled session** (`create_schedule`): waits of
  roughly **10 minutes or longer** (when prompt caches have likely expired or
  continuing a long session becomes costly) or multi-hour polling (for example,
  waiting on long builds, CI, training, batch runs, or timed follow-ups).
- **Stay in the current session**: short waits (under ~10 minutes) where live
  context and a warm prompt cache still help; use normal async notifications,
  harness timers, or `create_heartbeat` as appropriate.
- Never use shell `sleep` loops as a timer.
- If Paseo MCP `create_schedule` is unavailable in the current harness, report
  that and ask the human how to schedule the follow-up rather than inventing
  background polling loops.

## Prepare handoff state

The scheduled session starts with **no prior chat history** and a **fresh, empty
`session-notes` `todo.md`**. Include everything it needs to act without guessing:

- **Short state** (about 10–15 lines or fewer): write it directly into `prompt`
  (goal, current state, check command/signal, next action on completion or
  failure, and stop condition).
- **Longer state**: update the repository's existing `TODO.md` or project
  handoff file when one already tracks the task. Otherwise write a handoff note
  outside the repo at
  `~/.local/state/agents/handoffs/<slug>-<yyyymmdd-hhmmss>.md` (`0700`
  directory, `0600` file) and include its exact path in `prompt`.
- Never pollute a git working tree with ad hoc handoff files, never commit
  temporary handoff notes, and never write secrets, tokens, or credentials into
  prompts or handoff files.

## Create the schedule (`create_schedule`)

Pass these fields and avoid the pitfalls below:

- **Explicit continuation flags**:
  - `isolation: "local"` so the new session continues in the current checkout
    or Paseo worktree rather than creating a second worktree.
  - `archiveOnFinish: false` for interactive continuations. The default is
    `true`, which immediately archives and hides the new workspace when the
    turn finishes.
  - `maxRuns: 1` for one-shot waits and chained polling. Use a 5-field cron
    with exact minute, hour, day-of-month, and month (`<min> <hour> <dom> <mon> *`),
    and optionally `expiresIn` (measured from creation time, so choose a
    duration comfortably past `nextRunAt` with buffer for scheduling delay—never
    shorter than the wait) so a missed one-shot does not linger until the
    following year.
  - Omit `provider` and `cwd` when continuing with the same harness, model,
    thinking settings, and directory—Paseo inherits them from the caller.
- **Project ownership (avoid stray duplicate projects)**:
  - Paseo schedules do not store `projectId`. When `isolation: "local"` fires,
    Paseo inherits the parent repository's project (`inheritWorktreeProject`)
    only for Paseo-managed worktrees (by default under `~/.paseo/worktrees/`,
    or plugin-managed worktrees recognized by Paseo metadata, with a resolvable
    base ref). For any other path (outside Paseo's projectless managed
    directory), Paseo looks up an active project by exact normalized `rootPath`
    (without symlink expansion or parent-directory matching) and registers a
    brand-new project if none matches.
  - Omit `cwd` when continuing in the current project root or Paseo worktree.
    If the current session is in a subdirectory of a **Paseo worktree**, omit
    `cwd` or use that **worktree root**—do not switch `cwd` to the parent
    repository root, because the new workspace would no longer hold a live
    reference to the worktree directory.
  - Do not schedule with a subdirectory of a regular (non-worktree) project, a
    manually created git worktree outside Paseo-managed worktrees, or a
    symlink-mismatched path as `cwd`. If the current session is in a regular
    project subdirectory or manual worktree, pass the registered project root
    as `cwd` and state the actual target path in `prompt` (or warn the human
    that a separate project will be created).
- **Put a prefixed task title on line 1 of `prompt`**: Paseo derives the new
  workspace's initial sidebar title from the first non-empty line of `prompt`
  (first 60 characters), not from `schedule.name` (auto-naming may later refine
  it asynchronously). Start line 1 with a short, consistent prefix matching the
  prompt language—such as `[续跑] <task title>` (or `[scheduled] <task title>`)—
  instead of template boilerplate so scheduled workspaces stand out from
  human-opened workspaces in the same project.
- **Avoid silent overwrites on `name`**: MCP `create_schedule` uses
  `createOrReplace` keyed by `(name, target)` (ignoring `archiveOnFinish`
  differences), so reusing a name on the same target overwrites an existing
  unfinished schedule. Either omit `name` or add a unique suffix such as
  `<task>-<mmdd-hhmm>`.
- **Handle timezones safely and verify `nextRunAt`**:
  - Minimal environments (such as containers or Guix boxes without
    `/usr/share/zoneinfo` or `TZDIR`) silently fall back to UTC in shell `TZ=...
    date` and fail in Python `ZoneInfo(...)`, while the Paseo daemon's ICU
    supports IANA zones.
  - For **relative delays** ("in 2 hours", "30 minutes from now"), compute the
    target time in **UTC** and pass `timezone: "UTC"`.
  - Pass a local IANA zone (for example, `timezone: "Asia/Shanghai"`) only when
    the human gives an explicit wall-clock time ("tonight at 20:00").
  - Always check `nextRunAt` (and `expiresAt` if `expiresIn` was set, ensuring
    `expiresAt` is comfortably after `nextRunAt`) in the tool response to
    confirm the trigger time matches what was intended.

## Multi-round polling

- **Default (chained one-shot, `archiveOnFinish: false`, with intermediate check cleanup)**:
  schedule a single run (`maxRuns: 1`, `archiveOnFinish: false`,
  `isolation: "local"`). When that session wakes up, if the waited-on work is
  still running, it schedules the next one-shot run with updated status and
  exits; once the work finishes (or fails), it handles the next step and stops
  without scheduling another run. This keeps every started failure and final
  result visible without needing a background helper (startup failures before
  agent creation still archive the empty workspace and are recorded in
  `schedule_logs`). To keep multi-round polling from cluttering the sidebar:
  - **Never archive the originating session**: when handing off from the
    human's originating session, do **not** pass its `workspaceId` for cleanup.
    The originating session stays open until the human archives it.
  - **Hand off only check-only scheduled rounds for cleanup**: when a scheduled
    polling round finds the work still running with no errors or findings that
    the human needs to inspect, call `inspect_workspace` with no `workspaceId`
    argument to read its own `workspaceId` and `cwd`, and include a clear line
    in the next round's `prompt` identifying that check-only `workspaceId`
    (and, if known, the schedule ID that spawned it) to archive after startup.
  - **Archive the previous check round safely on startup**: once the next
    scheduled round has started, verify all of the following before calling
    `archive_workspace(workspaceId: "<prev-id>")` **without `force`** (never
    pass `force: true`):
    1. Call `inspect_workspace` twice—once with no `workspaceId` (current
       workspace) and once with `workspaceId: "<prev-id>"` (target)—and confirm
       the IDs differ and both live workspaces share the exact same `cwd`
       (so a distinct active sibling workspace holds a reference to that
       directory/worktree).
    2. If the previous round's schedule ID was provided, check `schedule_logs`
       to confirm the run matching `<prev-id>` ended `succeeded` (do not
       archive a round that errored after scheduling the next one).
    3. For a Paseo worktree, confirm the project does not configure
       `worktree.teardown` commands that could disrupt the shared worktree or
       running task: Paseo runs `worktree.teardown` hooks during workspace
       archive **before** checking remaining sibling references, even when the
       worktree directory itself is kept (`removedDirectory: false`). If
       teardown commands are configured—or cannot be confirmed absent—skip
       auto-archiving.
    If any check fails, or if `archive_workspace` returns `blocked` or an
    error, leave the previous workspace untouched and continue.
  - **Keep errors and final rounds visible**: if a round errors, produces
    noteworthy findings, or finishes polling, do not schedule another run and
    do not pass its `workspaceId` for cleanup.
- **Exception (silent background checks, `archiveOnFinish: true`)**: use only
  when explicitly requested for high-frequency or long-horizon checks where
  empty runs should stay hidden. Paseo snapshots `archiveOnFinish` when a run
  starts, so even the run that finds a result or errors will be archived on
  exit—always pair it with an explicit notification or recovery path (such as
  `pylon schedule-guard` in boxes that provide it, or an explicit notification
  or handoff session), and do not combine `archiveOnFinish: true` with an
  otherwise-unreferenced Paseo worktree.

## Close the old session safely

- **Paseo worktree archive safety**: archiving a Paseo worktree workspace
  deletes its directory on disk if no other active workspace references that
  path, and archive checks do **not** account for pending schedules. Deleting
  the directory causes the scheduled run to fail permanently
  (`Working directory no longer exists`).
- When handing off from a Paseo worktree, **explicitly tell the human not to
  archive the current workspace until the scheduled session has started** (once
  another active workspace references that same worktree—not merely the parent
  repository root—archiving the old one will not delete the worktree directory,
  though configured `worktree.teardown` commands still run on archive).
- Include in the closing summary: schedule ID, verified trigger time
  (`nextRunAt` converted to the human's timezone), target `cwd`, handoff file
  path (if used), and the worktree-archive reminder when applicable.
