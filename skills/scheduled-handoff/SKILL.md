---
name: scheduled-handoff
description: Hand off long waits (>= 10 min) or multi-hour polling from a long Paseo session to a fresh scheduled session via Paseo MCP create_schedule instead of waking the old session with heartbeats, timers, or sleep loops. Covers trigger boundaries, handoff state placement, create_schedule parameters, Paseo worktree archive safety, timezone/UTC pitfalls, and multi-round polling defaults.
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
- **Worktree project ownership**:
  - For Paseo-managed worktrees under `~/.paseo/worktrees/`, `isolation: "local"`
    inherits the parent repository's project (`inheritWorktreeProject`) without
    creating a duplicate project.
  - A manually created git worktree outside `~/.paseo/worktrees/` is not
    treated as a Paseo worktree and registers a separate project; prefer a Paseo
    worktree or the main repository checkout when possible.
- **Put the task title on line 1 of `prompt`**: Paseo derives the new
  workspace's initial sidebar title from the first non-empty line of `prompt`
  (first 60 characters), not from `schedule.name` (auto-naming may later refine
  it asynchronously). Start `prompt` with a short, scannable title rather than
  template boilerplate.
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

- **Default (chained one-shot, `archiveOnFinish: false`)**: schedule a single
  run (`maxRuns: 1`, `archiveOnFinish: false`). When that session wakes up, if
  the waited-on work is still running, it schedules the next one-shot run with
  updated status and exits; once the work finishes (or fails), it handles the
  next step and stops without scheduling another run. This leaves short check
  workspaces visible in Paseo, keeps every started run (including run-time
  failures and final results) visible without needing a background helper
  (startup failures before agent creation still archive the empty workspace and
  are recorded in `schedule_logs`).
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
  the new workspace is active, archiving the old one is safe).
- Include in the closing summary: schedule ID, verified trigger time
  (`nextRunAt` converted to the human's timezone), target `cwd`, handoff file
  path (if used), and the worktree-archive reminder when applicable.
