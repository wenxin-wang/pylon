---
name: agent-connect
description: Use in a pylon box for personal Weixin (WeChat) or Feishu notifications from Paseo (“把每日调研摘要发到飞书/微信”), replies to 【飞书追问】 or 【微信追问】, or finding and reopening a scheduled Paseo run by Beijing date.
---

# Agent Connect

## Send a notice

Send only when the human requests Weixin or Feishu delivery. The active channel
(Weixin or Feishu) is configured on the host, so the box always uses the same
command without choosing a channel per message. The sole recipient is the bound
account owner (or configured private Feishu topic group). Use the original Paseo
session in an authorized box so follow-up replies return there.

```sh
pylon agent-connect send --name '工具动态' <<'NOTICE'
今天有两项更新值得看。在飞书原话题下回复（或微信引用这条消息）可以继续讨论。
NOTICE
```

Size limits (including the name and, for scheduled runs, the Beijing date):
3,800 characters for Weixin; 28,000 UTF-8 bytes of serialized card payload for
Feishu (about 9,000 Chinese characters, within Feishu's 30 KB card limit). If
delivery is uncertain, report it in Paseo without retrying.

Put the notification request in the schedule prompt so each run sends its own
summary. For a separate conversation per report, start a new agent each run in a
persistent project directory.

## Reply to a follow-up

When a prompt starts with `【飞书追问】` or `【微信追问】`, answer normally. The
bridge forwards your final response back to the channel. Calling `send` would
duplicate the reply.

## Find a scheduled run

For schedules that start a new agent each run, look up successful runs in the
original box by full schedule name or ID and Beijing date.

`pylon agent-connect revisit '每日调研' 2026-12-19`

If several runs match, pass the human's choice as `--run <full-id>`.
Add `--restore` only when asked to reopen the original workspace.
