---
name: session-notes
description: The session hook normally provides the notes path and instructions. Read this skill only if those are missing, reading or writing notes fails, or you are maintaining the hook. An empty to-do list is normal.
---

# Session notes

A new session has a directory but no `todo.md` until the first item.
Use the most recent `Session notes:` path for this session. Write down new
commitments as they arise and reread the file before wrapping up. Earlier copies
in chat history can be stale after resuming. Only use the list as a reminder.

Where installed, the hook supplies the path and saved items at startup, on
resume and after compaction. Claude Code also asks the compaction summary to
preserve pending items. OpenCode rebuilds the context on each model request,
including the summary request. A hook cannot record promises for the agent.

Antigravity CLI checks the current notes and wiki index separately before model
calls. Changes and compaction can bring in a new copy. Only this hook may read
the last 256 KiB of the current conversation log locally to find its markers
and checkpoints. It neither stores nor forwards transcript text. If markers
are missing, a repeat is possible. Always use the latest copy of each.

If context is missing and writes are allowed, recover the list from the current
tool shell. Skip this command when a hook already supplied the current list.

```sh
python3 ~/.agents/skills/session-notes/scripts/session_notes.py --start <harness>
```

| Replace `<harness>` with | Session key under `~/.local/state/agents/sessions/` |
|---|---|
| `codex` | `codex-<CODEX_THREAD_ID>` |
| `opencode` | `opencode-<OPENCODE_SESSION_ID>` |
| `antigravity` | `antigravity-<ANTIGRAVITY_CONVERSATION_ID>` |

The list follows that ID across worktrees. A new ID starts a separate list.
Claude Code keeps its original unprefixed session ID. Each box has its own HOME.
Never use a path from another session or infer one from the current directory.

- **What goes in**: what came up in this session and must not be dropped: a question
  the human hasn't answered, something promised, a follow-up noticed on the way, a
  check still to run. One line each, `- [ ]` open and `- [x]` done; headings if the
  session runs long.
- **What doesn't**: project progress (the project's `TODO.md`), knowledge (llm-wiki,
  docs), anything another session needs. Starting notes deletes other lists last modified
  over 30 days ago. OpenCode and Antigravity do this only on directory creation. Reading a list does not reset that clock. No secrets.
- Write an item down when it comes up, not at the end.
- When the work feels almost done, and before a reply that wraps up, reread the list:
  ask again about questions still unanswered, and say what is left.

Starting notes needs write access to the shared directory for creation and
cleanup. The script rejects symlinks at `sessions/`, the session directory or
`todo.md`. A printed path does not guarantee that edits will succeed.

Respect sandbox and task restrictions. For read-only work keep to-dos in context.
If the path is unavailable or a write fails, use the worktree's `tmp/` only if
ignored and writable. Otherwise keep the list in context and mention the gap.
