"""Single host receiver (Weixin or Feishu) and durable delivery records."""

import asyncio
from contextlib import closing, ExitStack
import fcntl
import os
import re
import socket
import sqlite3
import stat
import sys
import tomllib

from pylon.box.config import BoxError, Layout
from pylon.box.shared_paths import load_box_policy
from pylon.policy.box_policy import valid_box_name
from .bridge import FRAME_LIMIT, decode, frame, notice, private_directory
from .feishu import (
    Feishu,
    FeishuError,
    FeishuRejected,
    MAX_PAYLOAD_BYTES,
    build_notice_payload,
    build_reply_payload,
    payload_bytes,
)
from .paseo import ANSWER_TIMEOUT, Unavailable
from .weixin import MAX_TEXT, Rejected, Weixin, WeixinError, message_id, quoted_text


_TRANSPORT_ERRORS = (WeixinError, FeishuError)
_TRANSPORT_REJECTED = (Rejected, FeishuRejected)


def report(message):
    print(message, file=sys.stderr, flush=True)


def format_answer(name, question, answer, *, max_text=MAX_TEXT, include_name=True,
                  max_payload_bytes=MAX_PAYLOAD_BYTES):
    excerpt = " ".join(question.split())
    if len(excerpt) > 40:
        excerpt = excerpt[:40] + "…"
    if include_name:
        body = f"↪ 你问「{excerpt}」\n{answer}"
        if len(body) + len(name) + 3 > max_text:
            body = f"↪ 你问「{excerpt}」\n回答较长，请到 Paseo 查看全文。"
        return notice(name, body, limit=max_text)
    body = f"> 追问：{excerpt}\n\n{answer}"
    probe = build_reply_payload(name, body, note="继续在此话题下回复即可追问", request_uuid="0" * 36)
    if payload_bytes(probe) > max_payload_bytes:
        body = f"> 追问：{excerpt}\n\n回答较长，请到 Paseo 查看全文。"
    return body


def allowed(layout, box, channel="weixin"):
    try:
        policy, _ = load_box_policy(layout, box)
        return policy.feishu if channel == "feishu" else policy.weixin
    except (OSError, BoxError):
        label = "飞书" if channel == "feishu" else "微信"
        report(f"无法核对 {box} 的{label}授权。")
        return False


def load_client(path):
    try:
        fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as stream:
            info = os.fstat(fd)
            if (not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid()
                    or info.st_mode & 0o077):
                raise Unavailable("配置文件必须是仅当前用户可访问的普通文件。")
            raw = stream.read(65537)
            if len(raw) > 65536:
                raise Unavailable("配置文件过大。")
        doc = tomllib.loads(raw.decode("utf-8"))
    except Unavailable:
        raise
    except (OSError, UnicodeDecodeError, ValueError, RecursionError):
        raise Unavailable("无法读取配置文件。") from None
    if not isinstance(doc, dict):
        raise Unavailable("配置文件格式无效。")
    has_feishu = "feishu" in doc
    has_weixin = "projects" in doc
    if has_feishu and not has_weixin:
        return Feishu.from_config(path), "feishu.sqlite3"
    if has_weixin and not has_feishu:
        return Weixin.from_config(path), "weixin.sqlite3"
    raise Unavailable("配置文件必须仅包含微信（projects）或飞书（[feishu]）其中一种配置。")


class Gateway:
    def __init__(self, client, db, boxes, authorized):
        self.authorized = authorized
        self.client = client
        raw_channel = getattr(client, "channel", None)
        self.channel = raw_channel if raw_channel in ("weixin", "feishu") else "weixin"
        raw_label = getattr(client, "channel_label", None)
        self.channel_label = raw_label if isinstance(raw_label, str) else ("飞书" if self.channel == "feishu" else "微信")
        raw_max = getattr(client, "max_text", None)
        self.max_text = raw_max if type(raw_max) is int and raw_max > 0 else MAX_TEXT
        raw_bytes = getattr(client, "max_payload_bytes", None)
        self.max_payload_bytes = (
            raw_bytes if type(raw_bytes) is int and raw_bytes > 0 else MAX_PAYLOAD_BYTES
        )
        self.db = db
        self.outbound = asyncio.Lock()
        self.waiters = {}
        self.ready = {box: asyncio.Event() for box in boxes}
        self.updated = {box: asyncio.Event() for box in (*boxes, None)}
        db.row_factory = sqlite3.Row
        db.executescript("""
            CREATE TABLE IF NOT EXISTS account (
                id INTEGER PRIMARY KEY CHECK(id=1), binding TEXT, cursor TEXT, context TEXT);
            CREATE TABLE IF NOT EXISTS sent (
                mid TEXT PRIMARY KEY, box TEXT, box_id TEXT, route TEXT, name TEXT);
            CREATE TABLE IF NOT EXISTS inbox (
                mid TEXT PRIMARY KEY, ref TEXT, question TEXT, context TEXT, status TEXT);
            CREATE INDEX IF NOT EXISTS pending ON inbox(status) WHERE status='pending';
        """)
        with db:
            db.execute("INSERT OR IGNORE INTO account VALUES (1, ?, '', '')", (client.binding,))
            if self.account()["binding"] != client.binding:
                raise Unavailable("登录账号或绑定者已变化，请使用独立的配置和状态目录。")
            # Old jobs for revoked boxes must never run if the box returns.
            for (box,) in db.execute("SELECT DISTINCT box FROM sent"):
                if box not in self.ready:
                    db.execute("UPDATE inbox SET ref=NULL, question=NULL WHERE status='pending' "
                               "AND ref IN (SELECT mid FROM sent WHERE box=?)", (box,))
            # We cannot tell whether Paseo or the chat service accepted an interrupted
            # request. Surface it once, but never repeat an external action.
            stopped = db.execute("UPDATE inbox SET status='uncertain', question=NULL, context=NULL "
                                 "WHERE status='working'").rowcount
            if stopped:
                report(f"有 {stopped} 条追问在处理中断，请去 Paseo 核对，未自动重发。")
        for event in self.updated.values():
            event.set()

    def account(self):
        return self.db.execute("SELECT * FROM account").fetchone()

    def ingest(self, cursor, messages):
        # The cursor and every newly accepted question commit together.
        with self.db:
            for msg in messages:
                if (msg.get("from_user_id") != self.client.owner or msg.get("group_id")
                        or type(msg.get("message_type")) is not int or msg["message_type"] != 1):
                    continue
                context = msg.get("context_token")
                if not isinstance(context, str) or not context:
                    continue
                try:
                    mid = message_id(msg.get("message_id"))
                except WeixinError:
                    continue
                if self.db.execute("SELECT 1 FROM inbox WHERE mid=?", (mid,)).fetchone():
                    continue
                self.db.execute("UPDATE account SET context=?", (context,))
                items = msg.get("item_list")
                match items:
                    case [{"type": 1, "text_item": {"text": str(ack)}}] if ack.strip() == "收到":
                        self.db.execute("INSERT INTO inbox(mid,status) VALUES (?, 'done')", (mid,))
                        continue
                try:
                    ref, text = quoted_text(msg.get("item_list"))
                    # A missing mapping is never resolved retroactively.
                    sent = self.db.execute("SELECT box FROM sent WHERE mid=?", (ref,)).fetchone()
                    if not sent or sent["box"] not in self.ready:
                        ref, text = None, None
                except WeixinError:
                    ref, text = None, None
                self.db.execute("INSERT INTO inbox VALUES (?, ?, ?, ?, 'pending')",
                                (mid, ref, text, context))
            self.db.execute("UPDATE account SET cursor=?", (cursor,))
        for event in self.updated.values():
            event.set()

    def ingest_feishu(self, payload):
        msg = self.client.parse_event(payload)
        if msg is None:
            return False
        with self.db:
            if self.db.execute("SELECT 1 FROM inbox WHERE mid=?", (msg.mid,)).fetchone():
                return True
            ref = None
            fallback = None
            for candidate in msg.candidate_refs:
                sent = self.db.execute(
                    "SELECT box, route FROM sent WHERE mid=?", (candidate,)
                ).fetchone()
                if sent and sent["box"] in self.ready:
                    if sent["route"]:
                        ref = candidate
                        break
                    if fallback is None:
                        fallback = candidate
            if ref is None:
                ref = fallback
            question = msg.text if (ref is not None and msg.text) else None
            self.db.execute(
                "INSERT INTO inbox VALUES (?, ?, ?, ?, 'pending')",
                (msg.mid, ref, question, msg.reply_target),
            )
        for event in self.updated.values():
            event.set()
        return True

    async def publish(self, text, context, box=None, box_id=None, route=None, name=None, *,
                      reply_to=None, hint=False):
        async with self.outbound:
            if box and not await asyncio.to_thread(self.authorized, box):
                raise Unavailable(f"该盒子没有{self.channel_label}授权。")
            if self.channel == "feishu":
                if reply_to:
                    mid = await asyncio.to_thread(
                        self.client.reply_card,
                        reply_to,
                        name or "提示",
                        text,
                        template="grey" if hint else "blue",
                        note=None if hint else "继续在此话题下回复即可追问",
                    )
                else:
                    mid = await asyncio.to_thread(self.client.send_notice, name, text)
            else:
                mid = await asyncio.to_thread(self.client.send, text, context)
            with self.db:
                inserted = self.db.execute("INSERT OR IGNORE INTO sent VALUES (?,?,?,?,?)",
                                           (mid, box, box_id, route if box else None, name))
                if not inserted.rowcount:
                    self.db.execute("UPDATE sent SET route=NULL WHERE mid=?", (mid,))
            if not inserted.rowcount:
                raise Unavailable(f"{self.channel_label}返回了重复的消息 ID，引用已停用。")

    async def handle(self, box, reader, writer):
        """The listener path, never a box-supplied field, selects the box."""
        try:
            data = decode(await asyncio.wait_for(reader.readline(), 10))
            box_id = data.get("box_id")
            if not isinstance(box_id, str) or not re.fullmatch("[0-9a-f]{32}", box_id):
                raise Unavailable("无效的盒子身份。")
            if data.get("op") == "send":
                name, route = data.get("name"), data.get("route")
                if not isinstance(route, str) or not re.fullmatch("[0-9a-f]{32}", route):
                    raise Unavailable("无效的发件请求。")
                raw_text = data.get("text")
                formatted = notice(name, raw_text, limit=None)
                clean_name = name.strip()
                clean_text = raw_text.strip()
                try:
                    if self.channel == "feishu":
                        probe = build_notice_payload(
                            self.client.chat_id or "oc_placeholder",
                            clean_name,
                            clean_text,
                            request_uuid="0" * 36,
                        )
                        if payload_bytes(probe) > self.max_payload_bytes:
                            raise FeishuRejected(
                                f"飞书通知卡片超过体积上限（{self.max_payload_bytes} 字节），请缩短内容。"
                            )
                        await self.publish(clean_text, "", box, box_id, route, clean_name)
                    else:
                        if len(formatted) > self.max_text:
                            raise Rejected(f"微信通知含自称最多 {self.max_text} 字，请缩短内容。")
                        await self.publish(formatted, self.account()["context"], box, box_id, route, clean_name)
                    writer.write(frame({"ok": True, "channel": self.channel}))
                except _TRANSPORT_REJECTED as error:
                    report(str(error))
                    writer.write(frame({"rejected": True, "reason": str(error)}))
                await writer.drain()
            elif data.get("op") == "listen":
                job = asyncio.get_running_loop().create_future()
                if box in self.waiters:
                    return
                self.waiters[box] = box_id, job
                self.ready[box].set()
                disconnected = asyncio.create_task(reader.read(1))
                try:
                    await asyncio.wait((job, disconnected), timeout=25,
                                       return_when=asyncio.FIRST_COMPLETED)
                finally:
                    self.waiters.pop(box, None)
                    self.ready[box].clear()
                    if not job.done():
                        job.cancel()
                if not disconnected.done():
                    disconnected.cancel()
                await asyncio.gather(disconnected, return_exceptions=True)
                if job.cancelled():
                    if disconnected.cancelled():
                        writer.write(frame({}))
                        await writer.drain()
                    return
                question, result = job.result()
                try:
                    writer.write(frame(question))
                    await writer.drain()
                    reply = decode(await asyncio.wait_for(reader.readline(), ANSWER_TIMEOUT + 180))
                    if not result.done():
                        result.set_result(reply)
                finally:
                    if not result.done():
                        result.set_result({})
        except (ValueError, OSError, RecursionError, Unavailable, *_TRANSPORT_ERRORS, sqlite3.Error):
            report(f"{box} 的消息收发未确认，请核对{self.channel_label}和 Paseo。")
        finally:
            writer.close()

    async def ask(self, row):
        box = row["box"]
        if not row["route"] or box not in self.ready:
            hint = ("请在已有通知的话题下用文字回复追问。"
                    if self.channel == "feishu" else "请引用一条仍可用的通知或回答，用文字追问。")
            return hint, None
        if not row["question"]:
            return "只支持文字追问。", None
        # A guest holds an outbound connection while waiting. Never dial an
        # address supplied by the guest or give it another box's messages.
        try:
            await asyncio.wait_for(self.ready[box].wait(), 4)
            box_id, waiter = self.waiters[box]
        except (TimeoutError, KeyError):
            return "原盒子暂时离线，请稍后重试。", None
        if not await asyncio.to_thread(self.authorized, box):
            raise Unavailable(f"{self.channel_label}授权已撤销。")
        if row["box_id"] != box_id or waiter.done():
            return "原盒子不可用，请到 Paseo 查看。", None
        result = asyncio.get_running_loop().create_future()
        payload = dict(route=row["route"], text=row["question"])
        if self.channel != "weixin":
            payload["channel"] = self.channel
        waiter.set_result((payload, result))
        reply = await result
        answer = reply.get("answer")
        if isinstance(answer, str) and answer.strip():
            return answer, row["route"]
        error = reply.get("error")
        if not isinstance(error, str) or not error.strip():
            error = "无法确认回答，请到 Paseo 查看。"
        return error, None

    async def process(self, row):
        with self.db:
            self.db.execute("UPDATE inbox SET status='working' WHERE mid=?", (row["mid"],))
        try:
            answer, route = await self.ask(row)
            # Only fixed host hints bypass box authorization. A missing
            # route prevents further quoting but does not exempt box errors.
            if self.channel == "feishu":
                if row["name"] and row["question"]:
                    body = format_answer(row["name"], row["question"], answer,
                                         max_payload_bytes=self.max_payload_bytes, include_name=False)
                    await self.publish(body, row["context"], row["box"], row["box_id"], route,
                                       row["name"], reply_to=row["context"], hint=False)
                else:
                    await self.publish(answer, row["context"], row["box"], row["box_id"], route,
                                       row["name"], reply_to=row["context"], hint=True)
            else:
                if row["name"] and row["question"]:
                    answer = format_answer(row["name"], row["question"], answer, max_text=self.max_text)
                await self.publish(answer, row["context"], row["box"], row["box_id"], route, row["name"])
            status = "done"
        except _TRANSPORT_REJECTED as error:
            status = "rejected"
            suffix = " 请检查飞书群配置和应用权限。" if self.channel == "feishu" else " 请检查绑定或先在微信发“收到”。"
            report(f"{error}{suffix}")
        except (*_TRANSPORT_ERRORS, Unavailable):
            status = "uncertain"
            report(f"{self.channel_label}回复未确认，请去 Paseo 核对，未自动重发。")
        with self.db:
            self.db.execute("UPDATE inbox SET status=?, question=NULL, context=NULL WHERE mid=?",
                            (status, row["mid"]))

    async def deliver(self, box):
        updated = self.updated[box]
        while True:
            await updated.wait()
            updated.clear()
            while True:
                row = self.db.execute("""
                    SELECT inbox.*, sent.box, sent.box_id, sent.route, sent.name FROM inbox
                    LEFT JOIN sent ON sent.mid=inbox.ref
                    WHERE status='pending' AND sent.box IS ?
                    ORDER BY inbox.rowid LIMIT 1
                """, (box,)).fetchone()
                if not row:
                    break
                await self.process(row)

    async def poll(self):
        while True:
            try:
                batch = await asyncio.to_thread(self.client.poll, self.account()["cursor"])
                # A quote can arrive while a send receipt is still in flight.
                async with self.outbound:
                    self.ingest(*batch)
                if not batch[1]:
                    await asyncio.sleep(.5)
            except WeixinError:
                report("微信收件失败，将从已保存的进度重试。")
                await asyncio.sleep(5)

    async def receive(self):
        if self.channel == "feishu":
            async def on_event(payload):
                async with self.outbound:
                    return self.ingest_feishu(payload)
            await self.client.listen(on_event, report=report)
        else:
            await self.poll()


def bind_socket(directory):
    # The box name alone may take up 63 of Linux's 107 pathname bytes.
    # Bind through a short alias. The guest uses its own fixed mount path.
    fd = os.open(directory, os.O_DIRECTORY | os.O_NOFOLLOW)
    listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        listener.bind(f"/proc/self/fd/{fd}/connect.sock")
        return listener
    except BaseException:
        listener.close()
        raise
    finally:
        os.close(fd)


async def serve(args):
    boxes = args.box
    if not all(map(valid_box_name, boxes)) or len(set(boxes)) != len(boxes):
        raise Unavailable("需要互不重复的有效盒名。")
    layout = Layout.default()
    sockets = layout.agent_connect_dir
    root = args.config.parent
    private_directory(root)
    with ExitStack() as stack:
        lock = stack.enter_context((root / "receiver.lock").open("a"))
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        client, db_name = load_client(args.config)
        db = stack.enter_context(closing(sqlite3.connect(root / db_name)))
        gateway = Gateway(client, db, boxes, lambda box: allowed(layout, box, client.channel))
        private_directory(sockets)
        socket_lock = stack.enter_context((sockets / "service.lock").open("a"))
        fcntl.flock(socket_lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        for box in boxes:
            if not allowed(layout, box, client.channel):
                report(f"{box} 尚未授权{client.channel_label}，收发将被拒绝。")
            directory = sockets / box
            private_directory(directory)
            path = directory / "connect.sock"
            if path.is_socket() and stat.S_ISSOCK(path.lstat().st_mode):
                path.unlink()
            listener = stack.enter_context(bind_socket(directory))
            stack.callback(path.unlink, missing_ok=True)
            server = await asyncio.start_unix_server(
                lambda r, w, name=box: gateway.handle(name, r, w), sock=listener, limit=FRAME_LIMIT)
            stack.callback(server.close)
        await asyncio.gather(gateway.receive(), *(gateway.deliver(box) for box in gateway.updated))
