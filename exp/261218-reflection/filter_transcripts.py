#!/usr/bin/env python3
"""Filter host sessions from Claude Code, Codex, OpenCode and Antigravity.

For the manual second reflection run (docs/projects/261122-reflection/).
Reads messages at or after the cutoff, keeps only what the human and the
agent said, drops tool calls/output, thinking, internal Codex approval review
messages, and injected summaries, and writes one markdown file per session:

    # [codex] <session-id>
    ...
    [人 1 12-01 10:22] the human's message, numbered within the session
    [agent] the agent's reply text

Paseo-delegated subagent sessions are skipped (their "user" messages are task
briefs from the main agent, not the human). Also writes sessions.tsv with one
line per included session. Host-specific project labels are supplied with an
optional --project-map JSON file rather than stored in this public script.
"""

import argparse
import collections
import datetime
import json
import os
import re
import sqlite3
import sys
from pathlib import Path

# Optional local mapping from root prefix to display project name (not committed).
PROJECT_MAP = {}

# First round read through 2026-11-24 00:32 Asia/Shanghai.
CUTOFF = datetime.datetime(2026, 11, 24, 0, 32, tzinfo=datetime.timezone(datetime.timedelta(hours=8))).timestamp()
BEIJING = datetime.timezone(datetime.timedelta(hours=8))
MAX_HUMAN = 3000
MAX_AGENT = 4000

INJECTED = re.compile(
    r"<(system-reminder|chat-history-summary|task-notification|command-name|"
    r"command-message|command-args|local-command-stdout|local-command-stderr|"
    r"local-command-caveat|user-prompt-submit-hook|environment_context|"
    r"user_instructions|turn_aborted)\b[^>]*>(?:(?!<\1\b).)*?</\1>",
    re.DOTALL)
PASEO_MSG = re.compile(
    r"<paseo-message\b[^>]*/>|<paseo-message\b[^>]*>.*?</paseo-message>", re.S)
PASTED = re.compile(r"<pasted_content[^>]*>(.*?)</pasted_content[^>]*>", re.DOTALL)
AGENT_NOTIFY = re.compile(
    r"^Agent [0-9a-f-]{8,} .* (finished|needs permission)\.", re.M)
GUARDIAN_USER = "The following is the Codex agent history"


def ts_iso(s):
    if not s:
        return None
    try:
        return datetime.datetime.fromisoformat(s.replace("Z", "+00:00")).timestamp()
    except (AttributeError, ValueError):
        return None


def local_time(stamp):
    return datetime.datetime.fromtimestamp(stamp, BEIJING).strftime("%m-%d %H:%M")


def text_of(content):
    if isinstance(content, str):
        return content
    return "\n".join(b.get("text", "") for b in content
                     if isinstance(b, dict) and b.get("type") == "text")


def cap(t, limit):
    t = t.strip()
    if len(t) <= limit:
        return t
    return t[:limit] + f" [... {len(t) - limit} more chars]"


def strip_injected(text):
    while True:
        s = INJECTED.sub("", text)
        s = PASEO_MSG.sub("", s)
        if s == text:
            break
        text = s
    text = PASTED.sub(lambda m: f"[pasted {len(m.group(1))} chars]", text)
    return text.strip()


def is_agent_notification(text):
    return bool(AGENT_NOTIFY.match(text)) or text.startswith("Server:") or text.startswith("<agent-response>")


# ---------- Paseo metadata ----------

def load_paseo():
    agents = {}
    root = os.path.expanduser("~/.paseo/agents")
    if os.path.isdir(root):
        for ws in os.listdir(root):
            d = os.path.join(root, ws)
            if not os.path.isdir(d):
                continue
            for fn in os.listdir(d):
                if not fn.endswith(".json"):
                    continue
                try:
                    x = json.load(open(os.path.join(d, fn)))
                except Exception:
                    continue
                prov = x.get("provider") or ""
                fam = prov.split("-")[0]
                p = x.get("persistence") or {}
                if isinstance(p, str):
                    try:
                        p = json.loads(p)
                    except Exception:
                        p = {}
                sid = p.get("sessionId")
                if isinstance(sid, str) and sid.startswith("plugin:"):
                    try:
                        sid = json.loads(sid[7:])["data"]["conversationId"]
                    except Exception:
                        pass
                if not sid:
                    continue
                labels = x.get("labels") or {}
                if isinstance(labels, str):
                    try:
                        labels = json.loads(labels)
                    except Exception:
                        labels = {}
                agents[(fam, sid)] = {
                    "agentId": x.get("id"),
                    "provider": prov,
                    "cwd": x.get("cwd"),
                    "title": x.get("title"),
                    "labels": labels,
                    "delegated": bool(labels.get("paseo.parent-agent-id")) or bool(labels.get("kind")),
                }
    return agents


def load_workspaces():
    roots = {}
    try:
        ws = json.load(open(os.path.expanduser("~/.paseo/projects/workspaces.json")))
        for x in ws:
            c = x.get("cwd")
            mr = x.get("mainRepoRoot")
            if c and mr:
                roots[c] = mr
            elif c and c not in roots:
                roots[c] = c
    except Exception:
        pass
    return roots


def resolve_cwd(cwd, roots):
    if not cwd:
        return ""
    if cwd in roots and roots[cwd]:
        return roots[cwd]
    home = os.path.expanduser("~")
    m = re.match(r"^(" + re.escape(home) + r"/\.local/share/paseo/worktrees/[^/]+)/", cwd)
    if m:
        pref = m.group(1)
        cands = collections.Counter()
        for k, v in roots.items():
            if k.startswith(pref + "/") and v and not k.endswith("/"):
                cands[v] += 1
        if cands:
            return cands.most_common(1)[0][0]
    return cwd


def classify(root):
    if not root:
        return "unknown"
    r = root.rstrip("/")
    for pref in sorted(PROJECT_MAP, key=len, reverse=True):
        p = pref.rstrip("/")
        if r == p or r.startswith(p + "/"):
            return PROJECT_MAP[pref]
    return "other"

# ---------- Sources ----------

def claude_human(entry):
    if entry.get("type") == "attachment":
        att = entry.get("attachment", {})
        if att.get("type") != "queued_command":
            return None
        text = text_of(att.get("prompt", ""))
    elif entry.get("type") == "user" and not (
            entry.get("isMeta") or entry.get("isCompactSummary")
            or entry.get("isVisibleInTranscriptOnly")):
        content = entry.get("message", {}).get("content", "")
        if isinstance(content, list) and any(
                isinstance(b, dict) and b.get("type") == "tool_result"
                for b in content):
            return None
        text = text_of(content)
    else:
        return None
    return strip_injected(text) or None


def claude_agent(entry):
    if entry.get("type") != "assistant":
        return None
    return text_of(entry.get("message", {}).get("content", [])).strip() or None


def scan_claude(paseo, roots):
    base = os.path.expanduser("~/.claude/projects")
    sessions = []
    seen = set()
    if not os.path.isdir(base):
        return sessions
    for proj in sorted(os.listdir(base)):
        dd = os.path.join(base, proj)
        if not os.path.isdir(dd):
            continue
        for fn in sorted(os.listdir(dd)):
            if not fn.endswith(".jsonl"):
                continue
            p = os.path.join(dd, fn)
            if os.path.getmtime(p) < CUTOFF:
                continue
            sid = fn[:-6]
            cwd = None
            entries = []
            repeating = False
            try:
                with open(p, errors="replace") as f:
                    for line in f:
                        try:
                            e = json.loads(line)
                        except json.JSONDecodeError:
                            continue
                        cwd = cwd or e.get("cwd")
                        t = ts_iso(e.get("timestamp"))
                        if t is None or t < CUTOFF:
                            continue
                        h = claude_human(e)
                        if h:
                            if is_agent_notification(h):
                                continue
                            key = (e.get("timestamp"), h)
                            if key in seen:
                                repeating = True
                                continue
                            repeating = False
                            seen.add(key)
                            entries.append((t, "human", h))
                            continue
                        a = claude_agent(e)
                        if a and not is_agent_notification(a) and not repeating:
                            entries.append((t, "agent", a))
            except Exception:
                continue
            if not any(k == "human" for _, k, _ in entries):
                continue
            pm = paseo.get(("claude", sid))
            if pm and pm["delegated"]:
                continue
            sessions.append(dict(tool="claude", sid=sid, source=p, cwd=cwd,
                                 root=resolve_cwd(cwd, roots), entries=entries,
                                 paseo=pm))
    return sessions


def codex_clean(txt):
    txt = strip_injected(txt)
    return txt.strip()


def scan_codex(paseo, roots):
    base = os.path.expanduser("~/.codex")
    files = []
    for root in [os.path.join(base, "sessions"), os.path.join(base, "archived_sessions")]:
        if not os.path.exists(root):
            continue
        for dp, dns, fns in os.walk(root):
            for f in fns:
                if f.endswith(".jsonl"):
                    p = os.path.join(dp, f)
                    if os.path.getmtime(p) >= CUTOFF:
                        files.append(p)
    sessions = []
    seen = set()
    for p in sorted(files):
        cwd = None
        sid = None
        entries = []
        seen_msgids = set()
        repeating = False
        internal = False
        try:
            with open(p, errors="replace") as f:
                for line in f:
                    try:
                        d = json.loads(line)
                    except json.JSONDecodeError:
                        continue
                    typ = d.get("type")
                    pl = d.get("payload") or {}
                    if typ == "session_meta":
                        cwd = cwd or pl.get("cwd")
                        sid = sid or pl.get("id")
                        src = pl.get("source")
                        if (isinstance(src, dict) and "subagent" in src) or pl.get("thread_source") in ("guardian_review", "subagent"):
                            internal = True
                    if internal:
                        continue
                    if typ != "response_item" or pl.get("type") != "message":
                        continue
                    role = pl.get("role")
                    if role not in ("user", "assistant"):
                        continue
                    t = ts_iso(d.get("timestamp"))
                    if t is None or t < CUTOFF:
                        continue
                    mid = pl.get("id")
                    if mid and mid in seen_msgids:
                        continue
                    if mid:
                        seen_msgids.add(mid)
                    content = pl.get("content", [])
                    if role == "assistant":
                        txt = "\n".join(c.get("text", "") for c in content
                                        if isinstance(c, dict) and c.get("type") == "output_text").strip()
                        if not txt or txt.startswith('{"risk_level"') or repeating:
                            continue
                        entries.append((t, "agent", txt))
                    else:
                        txt = "\n".join(c.get("text", "") for c in content
                                        if isinstance(c, dict) and c.get("type") in ("input_text", "text")).strip()
                        if not txt:
                            continue
                        if txt.startswith("# AGENTS.md instructions") or txt.startswith("<INSTRUCTIONS>") \
                                or txt.startswith("<permissions instructions>") \
                                or txt.startswith(GUARDIAN_USER):
                            continue
                        txt = codex_clean(txt)
                        if not txt or txt.startswith("<") or is_agent_notification(txt):
                            continue
                        key = (d.get("timestamp"), txt)
                        if key in seen:
                            repeating = True
                            continue
                        repeating = False
                        seen.add(key)
                        entries.append((t, "human", txt))
        except Exception:
            continue
        if not any(k == "human" for _, k, _ in entries):
            continue
        pm = paseo.get(("codex", sid))
        if pm and pm["delegated"]:
            continue
        sessions.append(dict(tool="codex", sid=sid or os.path.basename(p)[:-6], source=p,
                             cwd=cwd, root=resolve_cwd(cwd, roots), entries=entries,
                             paseo=pm))
    return sessions


def scan_opencode(paseo, roots):
    db = os.path.expanduser("~/.local/share/opencode/opencode.db")
    if not os.path.exists(db):
        return []
    con = sqlite3.connect(f"file:{db}?mode=ro", uri=True)
    sessions = {}
    for sid, directory, title, tc, tu, model, parent in con.execute(
            "select id,directory,title,time_created,time_updated,model,parent_id from session_v2"):
        sessions[sid] = dict(tool="opencode", sid=sid, source="opencode.db", cwd=directory,
                             title=title, entries=[], old_schema=False)
    for sid, directory, title, tc, tu, model, parent in con.execute(
            "select id,directory,title,time_created,time_updated,model,parent_id from session "
            "where id not in (select id from session_v2)"):
        sessions[sid] = dict(tool="opencode", sid=sid, source="opencode.db", cwd=directory,
                             title=title, entries=[], old_schema=True)
    seen = set()
    for sid, typ, tc, data in con.execute(
            "select session_id,type,time_created,data from session_message "
            "where type in ('user','assistant') and time_created>=? order by time_created",
            (int(CUTOFF * 1000),)):
        s = sessions.get(sid)
        if not s:
            continue
        try:
            d = json.loads(data)
        except json.JSONDecodeError:
            continue
        if typ == "user":
            txt = strip_injected(d.get("text", ""))
            if not txt or txt.startswith("<") or is_agent_notification(txt):
                continue
            key = (tc, txt)
            if key in seen:
                continue
            seen.add(key)
            s["entries"].append((tc / 1000, "human", txt))
        else:
            content = d.get("content") or []
            texts = [c.get("text", "") for c in content
                     if isinstance(c, dict) and c.get("type") == "text"]
            txt = "\n".join(texts).strip()
            if txt:
                s["entries"].append((tc / 1000, "agent", txt))
    parts = collections.defaultdict(list)
    try:
        for mid, sid, tc, data in con.execute(
                "select message_id,session_id,time_created,data from session_part order by time_created"):
            try:
                d = json.loads(data)
            except json.JSONDecodeError:
                continue
            if d.get("type") == "text":
                parts[(sid, mid)].append((tc, d.get("text", "")))
    except sqlite3.Error:
        pass
    for sid, mid, tc, data in con.execute(
            "select session_id,id,time_created,data from session_message "
            "where type='assistant' and time_created>=? order by time_created",
            (int(CUTOFF * 1000),)):
        s = sessions.get(sid)
        if not s or (sid, mid) not in parts:
            continue
        try:
            d = json.loads(data)
        except json.JSONDecodeError:
            d = {}
        content = d.get("content") or []
        if any(isinstance(c, dict) and c.get("type") == "text" for c in content):
            continue
        txt = "\n".join(x[1] for x in parts[(sid, mid)]).strip()
        if txt:
            s["entries"].append((tc / 1000, "agent", txt))
    for sid in [k for k, v in sessions.items() if v["old_schema"]]:
        s = sessions[sid]
        rows = con.execute(
            "select m.time_created,m.data,p.data from message m join part p "
            "on p.message_id=m.id and p.session_id=m.session_id "
            "where m.session_id=? order by p.time_created", (sid,)).fetchall()
        for mtc, md, pd in rows:
            if mtc < CUTOFF * 1000:
                continue
            try:
                md = json.loads(md)
                pd = json.loads(pd)
            except json.JSONDecodeError:
                continue
            if pd.get("type") != "text":
                continue
            role = md.get("role")
            txt = (pd.get("text") or "").strip()
            if not txt:
                continue
            if role == "user":
                txt = strip_injected(txt)
                if not txt or txt.startswith("<") or is_agent_notification(txt):
                    continue
                key = (mtc, txt)
                if key in seen:
                    continue
                seen.add(key)
                s["entries"].append((mtc / 1000, "human", txt))
            elif role == "assistant":
                s["entries"].append((mtc / 1000, "agent", txt))
    out = []
    for s in sessions.values():
        s["entries"].sort(key=lambda x: x[0])
        if not any(k == "human" for _, k, _ in s["entries"]):
            continue
        pm = paseo.get(("opencode", s["sid"]))
        if pm and pm["delegated"]:
            continue
        s["root"] = resolve_cwd(s["cwd"], roots)
        s["paseo"] = pm
        out.append(s)
    return out


def scan_antigravity(paseo, roots):
    root = os.path.expanduser("~/.gemini/antigravity-cli/brain")
    if not os.path.isdir(root):
        return []
    wsdir = {}
    try:
        cs = os.path.expanduser("~/.gemini/antigravity-cli/conversation_summaries.db")
        con = sqlite3.connect(f"file:{cs}?mode=ro", uri=True)
        for cid, uris in con.execute("select conversation_id,workspace_uris from conversation_summaries"):
            try:
                arr = json.loads(uris or "[]")
                if arr:
                    u = arr[0]
                    if u.startswith("file://"):
                        u = u[7:]
                    wsdir[cid] = u
            except Exception:
                pass
    except Exception:
        pass
    out = []
    for cid in sorted(os.listdir(root)):
        tp = os.path.join(root, cid, ".system_generated", "logs", "transcript.jsonl")
        if not os.path.exists(tp):
            continue
        entries = []
        try:
            with open(tp, errors="replace") as f:
                for line in f:
                    try:
                        x = json.loads(line)
                    except json.JSONDecodeError:
                        continue
                    t = ts_iso(x.get("created_at"))
                    if t is None or t < CUTOFF:
                        continue
                    typ = x.get("type")
                    if typ == "USER_INPUT":
                        txt = x.get("content", "") or ""
                        m = re.search(r"<USER_REQUEST>(.*?)</USER_REQUEST>", txt, re.S)
                        if m:
                            txt = m.group(1)
                        else:
                            txt = re.sub(r"<ADDITIONAL_METADATA>.*?</ADDITIONAL_METADATA>", "", txt, flags=re.S)
                        txt = strip_injected(txt)
                        if not txt or txt.startswith("<") or is_agent_notification(txt):
                            continue
                        entries.append((t, "human", txt))
                    elif typ == "PLANNER_RESPONSE":
                        txt = (x.get("content", "") or "").strip()
                        if txt and not is_agent_notification(txt):
                            entries.append((t, "agent", txt))
        except Exception:
            continue
        if not any(k == "human" for _, k, _ in entries):
            continue
        pm = paseo.get(("antigravity", cid))
        if pm and pm["delegated"]:
            continue
        cwd = wsdir.get(cid)
        if not cwd and pm:
            cwd = pm.get("cwd")
        out.append(dict(tool="antigravity", sid=cid, source=tp, cwd=cwd,
                        root=resolve_cwd(cwd, roots), entries=entries, paseo=pm))
    return out


def render(s):
    lines = []
    pmeta = s.get("paseo")
    lines.append(f"# [{s['tool']}] {s['sid']}\n")
    lines.append(f"project: {classify(s['root'])}\n")
    lines.append(f"cwd: {s['cwd'] or '?'}\n")
    lines.append(f"source: {'paseo' if pmeta else 'direct'}\n")
    title = (pmeta or {}).get("title") or s.get("title")
    if title:
        lines.append(f"title: {title}\n")
    first = local_time(s["entries"][0][0])
    last = local_time(s["entries"][-1][0])
    lines.append(f"range: {first} - {last}\n\n")
    n = 0
    for t, kind, txt in s["entries"]:
        if kind == "human":
            n += 1
            txt = cap(txt, MAX_HUMAN)
            lines.append(f"[人 {n} {local_time(t)}] {txt}\n")
        else:
            txt = cap(txt, MAX_AGENT)
            lines.append(f"[agent] {txt}\n")
    return "".join(lines)


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("--project-map", type=Path, default=None,
                        help="optional JSON file mapping path prefixes to project labels")
    args = parser.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    if args.project_map:
        global PROJECT_MAP
        PROJECT_MAP = json.loads(args.project_map.read_text())
    paseo = load_paseo()
    roots = load_workspaces()
    all_sessions = []
    for name, fn in [("claude", scan_claude), ("codex", scan_codex),
                     ("opencode", scan_opencode), ("antigravity", scan_antigravity)]:
        ss = fn(paseo, roots)
        print(f"{name}: {len(ss)} sessions", file=sys.stderr)
        all_sessions += ss
    rows = []
    totals = collections.Counter()
    for s in all_sessions:
        body = render(s)
        d = args.out / s["tool"]
        d.mkdir(exist_ok=True)
        (d / f"{s['sid']}.md").write_text(body)
        nh = sum(1 for _, k, _ in s["entries"] if k == "human")
        na = sum(1 for _, k, _ in s["entries"] if k == "agent")
        hb = sum(len(cap(t, MAX_HUMAN).encode()) for _, k, t in s["entries"] if k == "human")
        ab = sum(len(cap(t, MAX_AGENT).encode()) for _, k, t in s["entries"] if k == "agent")
        rows.append((s["tool"], s["sid"], classify(s["root"]), s["cwd"] or "",
                     "paseo" if s.get("paseo") else "direct", nh, na, hb, ab))
        totals[(s["tool"], "sessions")] += 1
        totals[(s["tool"], "humans")] += nh
        totals[(s["tool"], "hbytes")] += hb
        totals[(s["tool"], "abytes")] += ab
    with open(args.out / "sessions.tsv", "w") as f:
        f.write("tool\tsession\tproject\tcwd\tsource\thumans\tagents\thuman_bytes\tagent_bytes\n")
        for r in rows:
            f.write("\t".join(map(str, r)) + "\n")
    for tool in ["claude", "codex", "opencode", "antigravity"]:
        print(f"{tool}: sessions={totals[(tool,'sessions')]} humans={totals[(tool,'humans')]} "
              f"human={totals[(tool,'hbytes')]/1e6:.2f}MB agent={totals[(tool,'abytes')]/1e6:.2f}MB",
              file=sys.stderr)


if __name__ == "__main__":
    main()
