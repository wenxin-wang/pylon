"""The box connects out to its own host socket. No Paseo endpoint crosses it."""

from contextlib import closing
from dataclasses import asdict
import json
import os
import re
import socket
import sqlite3
import stat
import sys
import time
import uuid

from .paseo import Target, Unavailable, connect
from .weixin import MAX_TEXT


FRAME_LIMIT = 65536


def private_directory(path):
    path.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
        raise Unavailable("请使用仅当前用户可访问的专用目录。")


def routes(root):
    private_directory(root)
    db = sqlite3.connect(root / "routes.sqlite3")
    db.execute("CREATE TABLE IF NOT EXISTS routes (id TEXT PRIMARY KEY, target TEXT NOT NULL)")
    with db:
        db.execute("CREATE TABLE IF NOT EXISTS box (id INTEGER PRIMARY KEY CHECK(id=1), identity TEXT)")
        db.execute("INSERT OR IGNORE INTO box VALUES (1, ?)", (uuid.uuid4().hex,))
    return closing(db)


def identity(db):
    return db.execute("SELECT identity FROM box").fetchone()[0]


def frame(data):
    raw = json.dumps(data, ensure_ascii=False).encode() + b"\n"
    if len(raw) > FRAME_LIMIT:
        raise Unavailable("文字过长，无法投递。")
    return raw


def decode(raw):
    if not raw.endswith(b"\n") or len(raw) > FRAME_LIMIT:
        raise Unavailable("接入程序没有返回完整消息。")
    data = json.loads(raw)
    if not isinstance(data, dict):
        raise Unavailable("接入程序返回了无效消息。")
    return data


def read(stream):
    return decode(stream.readline(FRAME_LIMIT + 1))


def notice(name, text, *, limit=MAX_TEXT):
    if (not isinstance(name, str) or not 1 <= len(name.strip()) <= 64
            or not name.isprintable() or "【" in name or "】" in name
            or not isinstance(text, str) or not text.strip()):
        raise Unavailable("需要简短的单行自称和非空消息。")
    body = f"【{name.strip()}】\n{text.strip()}"
    if limit is not None and len(body) > limit:
        raise Unavailable(f"微信通知含自称最多 {limit} 字，请缩短内容。")
    return body


def send(args, text):
    notice(args.name, text, limit=None)
    with connect(args.paseo) as client:
        target = client.origin()
        name = client.notice_name(target, args.name.strip())
        notice(name, text, limit=None)
    # Only the box can resolve this opaque handle. Save before sending so an
    # immediate quote is routable even if the acknowledgement is lost.
    route = uuid.uuid4().hex
    with routes(args.state) as db, db:
        box = identity(db)
        db.execute("INSERT INTO routes VALUES (?, ?)", (route, json.dumps(asdict(target))))
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
        conn.settimeout(30)
        conn.connect(str(args.socket))
        conn.sendall(frame(dict(op="send", box_id=box, route=route, name=name, text=text.strip())))
        with conn.makefile("rb") as stream:
            response = read(stream)
            if response.get("rejected") is True:
                reason = response.get("reason")
                if isinstance(reason, str) and reason.strip():
                    raise Unavailable(reason.strip())
                raise Unavailable("通知通道拒绝发送，请检查配置或绑定。")
            if response.get("ok") is not True:
                raise Unavailable("无法确认通知已发出，请勿自动重发。")
            channel = response.get("channel")
            return channel if channel in ("weixin", "feishu") else None


def answer(args, question):
    route = question.get("route")
    text = question.get("text")
    channel = question.get("channel", "weixin")
    if (not isinstance(route, str) or not re.fullmatch("[0-9a-f]{32}", route)
            or not isinstance(text, str) or not text.strip()
            or channel not in ("weixin", "feishu")):
        raise Unavailable("无效的追问。")
    with routes(args.state) as db:
        row = db.execute("SELECT target FROM routes WHERE id=?", (route,)).fetchone()
    if not row:
        raise Unavailable("找不到原会话，请到 Paseo 查看。")
    target = Target(**json.loads(row[0]))
    with connect(args.paseo) as client:
        return client.ask(target, text, channel=channel)


def listen(args):
    # One question per connection. Disconnection after dispatch never retries
    # the prompt. The next connection waits for a new job.
    with routes(args.state) as db:
        box = identity(db)
    while True:
        try:
            with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
                conn.settimeout(45)
                conn.connect(str(args.socket))
                conn.sendall(frame({"op": "listen", "box_id": box}))
                with conn.makefile("rb") as stream:
                    question = read(stream)
                if not question:  # idle keepalive
                    continue
                try:
                    response = frame({"answer": answer(args, question)})
                except Unavailable as error:
                    response = frame({"error": str(error)})
                conn.sendall(response)
        except (OSError, ValueError, Unavailable, sqlite3.Error):
            print("盒内接入中断，稍后重新连接。", file=sys.stderr, flush=True)
            time.sleep(2)
