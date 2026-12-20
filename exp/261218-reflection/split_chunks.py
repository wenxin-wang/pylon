#!/usr/bin/env python3
"""Split each batch into line-aligned chunks small enough for Codex tool output."""
import argparse
from pathlib import Path

ap = argparse.ArgumentParser()
ap.add_argument("batch_dir", type=Path)
ap.add_argument("out_dir", type=Path)
ap.add_argument("--size", type=int, default=10000)
args = ap.parse_args()
if args.size <= 0:
    raise SystemExit("--size must be positive")
args.out_dir.mkdir(parents=True, exist_ok=True)
for p in sorted(args.batch_dir.glob("batch-*.md")):
    text = p.read_text()
    parts = []
    cur = []
    cur_len = 0
    for line in text.splitlines(keepends=True):
        while len(line) > args.size:
            # hard split only if a single line is huge
            head, line = line[:args.size], line[args.size:]
            if cur:
                parts.append("".join(cur)); cur = []; cur_len = 0
            parts.append(head)
        if cur_len + len(line) > args.size and cur:
            parts.append("".join(cur)); cur = []; cur_len = 0
        cur.append(line); cur_len += len(line)
    if cur:
        parts.append("".join(cur))
    stem = p.stem
    for i, part in enumerate(parts):
        (args.out_dir / f"{stem}-part-{i:02d}.md").write_text(part)
    print(stem, len(parts))
