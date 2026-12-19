"""Single iLink reader and durable delivery records, owned by the host."""

import asyncio
from contextlib import closing, ExitStack
import fcntl
import re
import sqlite3
import stat
import sys

from pylon.box.config import BoxError, Layout
from pylon.box.shared_paths import load_box_policy
from pylon.policy.box_policy import valid_box_name
from .bridge import FRAME_LIMIT, decode, frame, notice, private_directory
from .paseo import ANSWER_TIMEOUT, Unavailable
from .weixin import Weixin, WeixinError, message_id, quoted_text


def report(message):
    print(message, file=sys.stderr, flush=True)


def format_answer(name, question, answer):
    excerpt = " ".join(question.split())
    if len(excerpt) > 40:
        excerpt = excerpt[:40] + "…"
    return notice(name, f"↪ 你问「{excerpt}」\n{answer}")


def allowed(layout, box):
    try:
        policy, _ = load_box_policy(layout, box)
        return policy.weixin
    except (OSError, BoxError):
        report(f"无法核对 {box} 的微信授权。")
        return False


class Gateway:
    def __init__(self, client, db, boxes, authorized):
        self.authorized = authorized
        self.client = client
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
            # We cannot tell whether Paseo or Weixin accepted an interrupted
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

    async def publish(self, text, context, box=None, box_id=None, route=None, name=None):
        async with self.outbound:
            if box and not await asyncio.to_thread(self.authorized, box):
                raise Unavailable("该盒子没有微信授权。")
            mid = await asyncio.to_thread(self.client.send, text, context)
            with self.db:
                inserted = self.db.execute("INSERT OR IGNORE INTO sent VALUES (?,?,?,?,?)",
                                           (mid, box, box_id, route if box else None, name))
                if not inserted.rowcount:
                    self.db.execute("UPDATE sent SET route=NULL WHERE mid=?", (mid,))
            if not inserted.rowcount:
                raise Unavailable("微信返回了重复的消息 ID，引用已停用。")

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
                text = notice(name, data.get("text"))
                await self.publish(text, self.account()["context"], box, box_id, route, name.strip())
                writer.write(frame({"ok": True}))
                await writer.drain()
            elif data.get("op") == "listen":
                job = asyncio.get_running_loop().create_future()
                if box in self.waiters:
                    return
                self.waiters[box] = box_id, job
                self.ready[box].set()
                try:
                    question, result = await asyncio.wait_for(job, 25)
                except TimeoutError:
                    writer.write(frame({}))
                    await writer.drain()
                    return
                finally:
                    self.waiters.pop(box, None)
                    self.ready[box].clear()
                try:
                    writer.write(frame(question))
                    await writer.drain()
                    reply = decode(await asyncio.wait_for(reader.readline(), ANSWER_TIMEOUT + 180))
                    if not result.done():
                        result.set_result(reply)
                finally:
                    if not result.done():
                        result.set_result({})
        except (ValueError, OSError, RecursionError, Unavailable, WeixinError, sqlite3.Error):
            report(f"{box} 的消息收发未确认，请核对微信和 Paseo。")
        finally:
            writer.close()

    async def ask(self, row):
        box = row["box"]
        if not row["route"] or box not in self.ready:
            return "请引用一条仍可用的通知或回答，用文字追问。", False
        # A guest holds an outbound connection while waiting. Never dial an
        # address supplied by the guest or give it another box's messages.
        try:
            await asyncio.wait_for(self.ready[box].wait(), 4)
            box_id, waiter = self.waiters[box]
        except (TimeoutError, KeyError):
            return "原盒子暂时离线，请稍后重试。", False
        if not await asyncio.to_thread(self.authorized, box):
            return "该盒子未获授权，请到 Paseo 查看。", False
        if row["box_id"] != box_id or waiter.done():
            return "原盒子不可用，请到 Paseo 查看。", False
        result = asyncio.get_running_loop().create_future()
        waiter.set_result((dict(route=row["route"], text=row["question"]), result))
        reply = await result
        answer = reply.get("answer")
        if isinstance(answer, str) and answer.strip():
            return answer, True
        error = reply.get("error")
        if not isinstance(error, str) or not error.strip():
            error = "无法确认回答，请到 Paseo 查看。"
        return error, False

    async def process(self, row):
        with self.db:
            self.db.execute("UPDATE inbox SET status='working' WHERE mid=?", (row["mid"],))
        try:
            answer, ok = await self.ask(row)
            if row["name"]:
                answer = format_answer(row["name"], row["question"], answer)
            await self.publish(answer, row["context"], row["box"] if ok else None,
                               row["box_id"], row["route"], row["name"])
            status = "done"
        except (WeixinError, Unavailable):
            status = "uncertain"
            report("微信回复未确认，请去 Paseo 核对，未自动重发。")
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
        client = Weixin.from_config(args.config)
        db = stack.enter_context(closing(sqlite3.connect(root / "weixin.sqlite3")))
        gateway = Gateway(client, db, boxes, lambda box: allowed(layout, box))
        private_directory(sockets)
        socket_lock = stack.enter_context((sockets / "service.lock").open("a"))
        fcntl.flock(socket_lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        for box in boxes:
            if not allowed(layout, box):
                report(f"{box} 尚未授权，收发将被拒绝。")
            directory = sockets / box
            private_directory(directory)
            path = directory / "connect.sock"
            if path.is_socket() and stat.S_ISSOCK(path.lstat().st_mode):
                path.unlink()
            server = await asyncio.start_unix_server(
                lambda r, w, name=box: gateway.handle(name, r, w), path, limit=FRAME_LIMIT)
            stack.callback(path.unlink, missing_ok=True)
            stack.callback(server.close)
        await asyncio.gather(gateway.poll(), *(gateway.deliver(box) for box in gateway.updated))
