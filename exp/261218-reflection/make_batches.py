#!/usr/bin/env python3
"""Group filtered session files into chronological batches for model review."""
import argparse
import csv
import os
import re
from pathlib import Path

TARGET = 245000


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("sessions_dir", type=Path)
    ap.add_argument("out_dir", type=Path)
    ap.add_argument("--target", type=int, default=TARGET)
    args = ap.parse_args()
    args.out_dir.mkdir(parents=True, exist_ok=True)
    rows = list(csv.DictReader(open(args.sessions_dir / "sessions.tsv"), delimiter="\t"))
    sessions = []
    for r in rows:
        if os.path.abspath(r.get("cwd") or "").startswith("/tmp/"):
            continue
        p = args.sessions_dir / r["tool"] / (r["session"] + ".md")
        txt = p.read_text()
        m = re.search(r"^range: (\d\d-\d\d \d\d:\d\d) - ", txt, re.M)
        sessions.append((m.group(1) if m else "99-99 99:99", r, txt))
    sessions.sort(key=lambda x: x[0])
    batches = []
    cur, size, meta = [], 0, []
    for key, r, txt in sessions:
        if cur and size + len(txt) > args.target:
            batches.append((cur, meta))
            cur, size, meta = [], 0, []
        cur.append(txt)
        size += len(txt)
        meta.append(r)
    if cur:
        batches.append((cur, meta))
    for i, (chunks, mrows) in enumerate(batches, 1):
        name = f"batch-{i:02d}.md"
        header = (f"# 反思批次 {i:02d}（共 {len(batches)} 批）\n"
                  f"本批 {len(chunks)} 个 session，{sum(len(c) for c in chunks)} 字符；"
                  f"范围 {mrows[0]['tool']} {mrows[0]['session'][:8]} 开始。\n\n")
        (args.out_dir / name).write_text(header + "\n".join(chunks))
        print(name, len(chunks), sum(len(c) for c in chunks),
              sorted({r["project"] for r in mrows}))
    print("total batches", len(batches))


if __name__ == "__main__":
    main()
