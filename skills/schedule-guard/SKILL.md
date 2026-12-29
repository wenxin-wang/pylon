---
name: schedule-guard
description: Use in a pylon box only when a Paseo scheduled task prompt or the human asks to keep unfinished or failed runs visible in Paseo (“定时任务失败保留”、“未完成自动取消归档”); the agent registers the current run on startup and updates its status to done or failed before exiting.
---

# Schedule Guard

Scheduled Paseo tasks with `archiveOnFinish` archive their workspace when a run
ends, even if the task failed or missed its goal. When a scheduled task asks for
failure retention, register the run at the start and mark it done only after the
required deliverable succeeds. The in-box `pylon schedule-guard serve` service
periodically checks unfinished runs and unarchives their workspaces once they
stop running.

## When to use

- Only use this skill when the schedule prompt or the human explicitly asks to
  keep unfinished/failed runs visible (for example, a daily briefing that should
  stay in Paseo if Weixin delivery fails). Do not register ordinary schedules
  that did not request it.

## Register at the start of a run

Call once near the beginning of the scheduled turn, before work that might fail:

```sh
pylon schedule-guard register
```

Optionally pass a short single-line note (up to 80 characters, without secrets,
credentials, or private links):

```sh
pylon schedule-guard register --note '每日调研'
```

Always check the command's exit status. If `pylon schedule-guard` is missing
(for example, an older box guest profile not yet rebuilt) or returns non-zero,
explicitly report in your Paseo response that automatic reopen protection is not
active for this run; continue the main task unless the prompt requires aborting.

## Mark done on success

Call `done` only after the task's required deliverable has succeeded (for
example, after `pylon agent-connect send` exits 0 for a Weixin briefing):

```sh
pylon schedule-guard done
```

## Mark explicit failure (optional)

If a required step fails and cannot recover (for example, Weixin delivery is
rejected), record a short reason before finishing:

```sh
pylon schedule-guard fail --note '微信通知发送失败'
```

Leaving a registered run open without calling `done` also causes the in-box
service to unarchive it after the run finishes.

## Rules

- Run these commands inside the scheduled Paseo session itself. They read
  `PASEO_AGENT_ID` and `PASEO_WORKSPACE_ID`; never substitute another session's
  environment.
- Supported only for `new-agent` schedules using a local directory workspace
  with `archiveOnFinish` enabled.
- Inspect tracked runs with `pylon schedule-guard status`.
- Keep notes free of secrets, tokens, credentials, or private URLs.
