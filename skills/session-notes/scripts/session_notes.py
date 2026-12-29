#!/usr/bin/env python3
"""Session notes: one to-do list per session, outside every repo.

With --start HARNESS, read the session ID from the tool environment and run
SessionStart. With no arguments, read the native hook event on stdin:

- SessionStart: deletes note directories untouched for 30 days, creates this
  session's directory, and prints the path of its `todo.md`, plus the list itself
  when there is one (after compaction, or when the session is resumed).
- PreCompact: asks the compaction summary to keep to-dos not yet in the file.

Pylon installs SessionStart for Codex in boxes. Claude Code also supports
PreCompact instructions. Preserve Claude Code's existing directory names.

Hook mode always exits 0: Claude Code drops the whole stdout of a
SessionStart hook that fails, so problems are printed as `! ...` lines instead.
"""

import argparse
import json
import os
import re
import shutil
import sys
import time
from pathlib import Path

BASE = Path.home() / ".local/state/agents/sessions"
KEEP_SECONDS = 30 * 24 * 3600
# Claude Code cuts SessionStart context at about 10,000 characters; a long list
# is cut short with a pointer to the file.
MAX_CHARS = 8000
# Use only the requested harness's ID. A nested CLI can inherit its parent's IDs.
HARNESSES = {
    "codex": "CODEX_THREAD_ID",
    "opencode": "OPENCODE_SESSION_ID",
    "antigravity": "ANTIGRAVITY_CONVERSATION_ID",
}
SESSION_ID = re.compile(r"[A-Za-z0-9_-]+")


def last_touched(directory):
    """The newest mtime of the directory and the files directly in it."""
    return max([directory.stat().st_mtime] + [f.stat().st_mtime for f in directory.iterdir()])


def clean(base, keep, now):
    """Delete note directories untouched for KEEP_SECONDS, except keep. Returns problems."""
    problems = []
    for directory in base.iterdir():
        if directory.name == keep or directory.is_symlink() or not directory.is_dir():
            continue
        try:
            if now - last_touched(directory) > KEEP_SECONDS:
                shutil.rmtree(directory)
        except OSError as e:
            problems.append(f"! session-notes: cannot clean {directory}: {e.strerror}")
    return problems


def start(base, session_id, now, *, per_request=False):
    notes = base / session_id
    todo = notes / "todo.md"
    if base.is_symlink() or notes.is_symlink() or todo.is_symlink():
        raise OSError("refusing a symlink in the session notes path")
    # Per-request adapters can run hundreds of times in a single session.
    # Only sweep other sessions when creating a directory in that mode.
    sweep = not per_request or not notes.is_dir()
    notes.mkdir(parents=True, exist_ok=True)
    problems = clean(base, session_id, now) if sweep else []
    text = ""
    if todo.exists():
        if not todo.is_file():
            raise OSError("expected a regular todo.md file")
        with todo.open(encoding="utf-8", errors="replace") as f:
            text = f.read(MAX_CHARS + 1)
    lines = [f"Session notes: {todo}",
             "Use only this session's latest list as a reminder. Write promises, open questions, "
             "follow-ups and checks in this file as they arise (- [ ] open, - [x] done). "
             "In read-only tasks keep them in context. No secrets or shared project records. "
             "Before wrapping up, "
             "reread the list if present, revisit open questions and report what remains. "
             "Read the session-notes skill only if access fails."]
    if len(text) > MAX_CHARS:
        text = text[:MAX_CHARS] + f"\n... cut short; read the rest in {todo}"
    if text.strip():
        lines += ["", "The to-dos so far:", "", text.rstrip()]
    return "\n".join(problems + lines)


def precompact(base, session_id):
    return (f"Keep in the summary any to-dos from this session not yet written to "
            f"{base / session_id / 'todo.md'}, so they can be written there after compaction.")


def report_error(message):
    print(f"! session-notes: {message}. Read the session-notes skill for recovery.")


def print_start(base, session_id, *, per_request=False):
    try:
        print(start(base, session_id, time.time(), per_request=per_request))
    except OSError as e:
        report_error(f"cannot use {base / session_id}: {e.strerror or e}")
        return 1
    return 0


def main(base=BASE):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--start", choices=HARNESSES)
    harness = parser.parse_args().start
    if harness:
        variable = HARNESSES[harness]
        value = os.environ.get(variable, "")
        if not SESSION_ID.fullmatch(value):
            report_error(f"no usable {variable}")
            return 1
        return print_start(base, f"{harness}-{value}", per_request=harness != "codex")

    try:
        hook = json.load(sys.stdin)
    except ValueError as e:
        report_error(f"hook input is not JSON: {e}")
        return 0
    if not isinstance(hook, dict):
        hook = {}
    session_id = hook.get("session_id")
    event = hook.get("hook_event_name")
    if not isinstance(session_id, str) or not SESSION_ID.fullmatch(session_id):
        report_error("no usable session_id in the hook input")
    elif event == "SessionStart":
        # A hook can run before the tool shell exists. Use the event's own ID.
        if os.environ.get("PYLON_HOOK_HARNESS") == "codex":
            session_id = f"codex-{session_id}"
        print_start(base, session_id)
    elif event == "PreCompact":
        print(precompact(base, session_id))
    else:
        report_error(f"not a SessionStart or PreCompact hook: {event!r}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
