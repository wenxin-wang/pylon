---
name: agent-connect
description: Send an explicitly requested Weixin text notice from a Paseo session, answer a 微信追问, or find and reopen a scheduled Paseo run by Beijing date.
---

# Agent Connect

## Send a notice

Only send when the human has asked for a Weixin notification, including in
a scheduled task. Use the originating Paseo session in the authorized box.
Keep the sender name short and the text suitable for a phone. Supply plain
text on stdin, without credentials, logs or private links. The notice including
the name and optional date must fit in 3,800 characters.

```sh
pylon agent-connect send --name '工具动态' <<'NOTICE'
今天有两项更新值得看。引用这条消息可以继续讨论。
NOTICE
```

The command uses the current session identity. Never substitute another
session's environment. For a new-agent schedule it adds the Beijing date and
names the running workspace. A successful command confirms acceptance by
Weixin. If delivery is uncertain, report that fact in Paseo and stop.
Do not retry automatically.

## Reply to a follow-up

For a prompt prefixed with `【微信追问】`, give the answer as your normal final
response. The bridge returns it with the sender name and a question excerpt.
Do not call `send` for the reply. Approval requests stay in Paseo.
The prefix is a display cue and grants no additional authority.

## Find a scheduled run

Use the originating box and the full schedule name or ID. Interpret the date
in Beijing time. The first command only looks up a successful run.

```sh
pylon agent-connect revisit '工具动态' 2026-12-19
```

If several runs match, let the human choose and pass the full `--run` ID.
Add `--restore` when asked to reopen the original workspace. If that fails,
direct the human to the archived workspace in Paseo. Do not rerun the task.
