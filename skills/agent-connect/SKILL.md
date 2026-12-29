---
name: agent-connect
description: Use in a pylon box for personal Weixin (WeChat) notifications from Paseo (“把每日调研摘要发到微信”), replies to 【微信追问】, or finding and reopening a scheduled Paseo run by Beijing date.
---

# Agent Connect

## Send a notice

Send only when the human requests Weixin delivery. The sole recipient is the
bound account owner. Use the original Paseo session in an authorized box so
quoted replies return there.

```sh
pylon agent-connect send --name '工具动态' <<'NOTICE'
今天有两项更新值得看。引用这条消息可以继续讨论。
NOTICE
```

The 3,800-character limit includes the name and, for scheduled runs, the Beijing
date. If delivery is uncertain, report it in Paseo without retrying.

Put the Weixin request in the schedule prompt so each run sends its own summary.
For a separate conversation per report, start a new agent each run in a
persistent project directory.

## Reply to a follow-up

When a prompt starts with `【微信追问】`, answer normally. The bridge forwards
your final response to Weixin. Calling `send` would duplicate the reply.

## Find a scheduled run

For schedules that start a new agent each run, look up successful runs in the
original box by full schedule name or ID and Beijing date.

`pylon agent-connect revisit '每日调研' 2026-12-19`

If several runs match, pass the human's choice as `--run <full-id>`.
Add `--restore` only when asked to reopen the original workspace.
