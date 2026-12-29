#!/usr/bin/env python3
"""Boxed Codex SessionStart and OpenCode context for opted-in workshops."""

import hashlib
import json
import os
from pathlib import Path
import re
import stat
import sys

# Pylon uses Python -I. Import only from the same approved snapshot.
SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(SCRIPTS))
import llm_wiki_index as wiki

ENTRY = SCRIPTS.parent / "SKILL.md"
DECLARATION = "is a workshop. Follow the global `workshop` skill."
MAX_ENTRY = 16 * 1024
REREAD = ("Ignore earlier workshop copies. Read ~/.agents/skills/workshop/SKILL.md "
          "in full before continuing. If unavailable, stop and ask the human.")


def declaration_prefix(root):
    # Only an explicit instruction in the root file opts in. Some workshops
    # deliberately defer loading until the task calls for it.
    try:
        fd = os.open(root / "AGENTS.md", os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as rules:
            if not stat.S_ISREG(os.fstat(fd).st_mode):
                return None
            prefix = rules.read(32 * 1024)
    except OSError:
        return None
    # An example in a code block or comment is not a declaration.
    intro = re.split(rb"(?m)^ {0,3}(?:```|~~~)|<!--", prefix, maxsplit=1)[0]
    match = re.search(rb"(?m)^[\w.-]+ " + re.escape(DECLARATION.encode()) + rb"(?=\s|$)", intro)
    if match:
        # Match the native file up to this sentence, including its position
        # outside code fences. Never insert repository text into the prompt.
        return intro[:match.end()].decode("utf-8", "replace")


def context(source, limit):
    try:
        with ENTRY.open("rb") as entry:
            data = entry.read(limit + 1)
        if len(data) > limit:
            return REREAD
        text = data.decode("utf-8")
    except (OSError, UnicodeError):
        return "The global workshop skill is unavailable. Stop and ask the human."
    if not text.strip():
        return "The global workshop skill is empty. Stop and ask the human."
    if source in ("resume", "fork"):
        return REREAD
    version = hashlib.sha256(data).hexdigest()
    return f"BEGIN_WORKSHOP {version}\n{text}\nEND_WORKSHOP"


def main():
    root = wiki.repo_root(Path.cwd())
    prefix = root and declaration_prefix(root)
    if sys.argv[1:] == ["--opencode"]:
        if prefix:
            print(json.dumps(dict(root=str(root), prefix=prefix, context=context("context", MAX_ENTRY))))
        return

    budget = wiki.MAX_BYTES
    # Even an empty root override takes precedence in Codex.
    if prefix and not (root / "AGENTS.override.md").is_file():
        try:
            event = json.load(sys.stdin)
        except ValueError:
            event = {}
        # Pylon sets this alongside additionalContextLimit at box startup.
        # A policy sync alone cannot raise a running box's per-hook limit.
        raised = os.environ.get("PYLON_CODEX_CONTEXT_LIMIT") == "5000"
        source = event.get("source") if isinstance(event, dict) else None
        block = context(source, MAX_ENTRY if raised else 8192)
        print(block)
        budget = min(wiki.MAX_BYTES, (18000 if raised else 9000) - wiki.size(block))
    wiki.main([], max_bytes=budget)


if __name__ == "__main__":
    main()
