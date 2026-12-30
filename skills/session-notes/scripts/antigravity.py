"""Supply current notes and wiki to Antigravity CLI without replaying chat text."""

import hashlib
import json
import os
from pathlib import Path
import re
import stat
import subprocess
import sys

SKILLS = Path(__file__).resolve().parents[2]
TAIL_BYTES = 256 * 1024
MARKER = re.compile(r"^\[pylon-(notes|wiki) ([0-9a-f]{32})\]$", re.MULTILINE)


def previous(path, cid):
    """Only trust SDK injections after the latest checkpoint in this conversation."""
    logs = Path.home() / ".gemini/antigravity-cli/brain" / cid / ".system_generated/logs"
    # The CLI uses transcript_full.jsonl in 1.5.30. The docs use transcript.jsonl.
    if path not in (logs / "transcript_full.jsonl", logs / "transcript.jsonl"):
        return {}
    try:
        if path.resolve(strict=True) != path:
            return {}
        with os.fdopen(os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK), "rb") as stream:
            info = os.fstat(stream.fileno())
            if not stat.S_ISREG(info.st_mode):
                return {}
            offset = max(0, info.st_size - TAIL_BYTES)
            stream.seek(offset)
            lines = stream.read(TAIL_BYTES).splitlines()
    except (OSError, RuntimeError):
        return {}

    seen = {}
    for line in reversed(lines[1:] if offset else lines):
        try:
            step = json.loads(line)
        except (ValueError, RecursionError):
            break
        if not isinstance(step, dict) or step.get("type") == "CHECKPOINT":
            break
        if step.get("type") != "SYSTEM_MESSAGE" or step.get("source") != "SYSTEM_SDK":
            continue
        content = step.get("content")
        match = MARKER.search(content) if isinstance(content, str) else None
        if match:
            seen.setdefault(match[1], match[2])
            if len(seen) == 2:
                break
    return seen


def render(script, *args, **options):
    try:
        path = Path.home() / ".agents/skills" / script
        if not path.is_file():
            path = SKILLS / script
        result = subprocess.run([sys.executable, "-I", path, *args],
                                stdin=subprocess.DEVNULL, capture_output=True, text=True,
                                timeout=5, **options)
    except (OSError, subprocess.TimeoutExpired, UnicodeError):
        return f"! Cannot load {script}"
    if result.returncode and not result.stdout:
        return f"! Cannot load {script}"
    return result.stdout.strip()


def hook(event):
    if not isinstance(event, dict) or event.get("hookEventName") != "PreInvocation":
        return {}
    cid = event.get("conversationId")
    if not isinstance(cid, str) or not re.fullmatch(r"[A-Za-z0-9_-]+", cid):
        return {}
    path = event.get("transcriptPath")
    seen = previous(Path(path), cid) if isinstance(path, str) else {}
    notes = render("session-notes/scripts/session_notes.py", "--start", "antigravity",
                   env=dict(os.environ, ANTIGRAVITY_CONVERSATION_ID=cid))
    cwd = event.get("cwd")
    wiki = ""
    if isinstance(cwd, str) and os.path.isabs(cwd) and "\x00" not in cwd:
        wiki = render("workshop/scripts/llm_wiki_index.py", cwd=cwd)

    steps = []
    for name, text in (("notes", notes), ("wiki", wiki)):
        digest = hashlib.sha256(text.encode()).hexdigest()[:32]
        if text and seen.get(name) != digest:
            message = f"[pylon-{name} {digest}]\n{text}"
            steps.append({"systemMessage": {"systemMessage": message}})
    return {"injectSteps": steps} if steps else {}


if __name__ == "__main__":
    try:
        data = json.load(sys.stdin)
    except ValueError:
        data = None
    print(json.dumps(hook(data)))
