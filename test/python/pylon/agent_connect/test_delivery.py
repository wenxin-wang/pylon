"""Durable routing and failure cases with a synthetic binding."""

import asyncio
from contextlib import closing, redirect_stdout
from datetime import date
import fcntl
import io
import json
from pathlib import Path
import socket
import sqlite3
import struct
import tempfile
import threading
import unittest
from unittest.mock import Mock, patch

from pylon.agent_connect import bridge, cli, feishu, host, paseo
from pylon.agent_connect.paseo import Turn, Unavailable
from pylon.box.paseo import _ws_recv_frame


def message(mid=100, ref=1, text="多少篇？", **extra):
    item = {"type": 1, "text_item": {"text": text}}
    if ref:
        item["ref_msg"] = {"svr_id": ref}
    return dict(message_id=mid, message_type=1, from_user_id="owner", item_list=[item],
                context_token="new", **extra)


class DeliveryTests(unittest.IsolatedAsyncioTestCase):
    async def asyncSetUp(self):
        self.client = Mock(binding="binding", owner="owner")
        self.client.send.side_effect = map(str, range(1, 20))
        self.db = self.enterContext(closing(sqlite3.connect(":memory:")))
        self.allowed = Mock(return_value=True)
        self.gateway = self.start()
        await self.gateway.publish("摘要", "", "green", "identity", "route", "简报")

    def start(self, boxes=("green", "blue")):
        return host.Gateway(self.client, self.db, boxes, self.allowed)

    def job(self):
        return self.db.execute("SELECT * FROM inbox").fetchone()

    async def run_job(self, box):
        async with asyncio.timeout(2):
            worker = asyncio.create_task(self.gateway.deliver(box))
            try:
                while self.job()["status"] not in ("done", "uncertain"):
                    await asyncio.sleep(.01)
            finally:
                worker.cancel()
                await asyncio.gather(worker, return_exceptions=True)

    def ready(self, box, identity="identity"):
        job = asyncio.get_running_loop().create_future()
        self.gateway.waiters[box] = identity, job
        self.gateway.ready[box].set()
        return job

    async def test_unbound_group_and_missing_context_ignored(self):
        self.gateway.ingest("next", [dict(message(), from_user_id="other"),
                                    message(group_id="x"), dict(message(), context_token=None)])
        self.assertIsNone(self.job())
        self.assertEqual(self.gateway.account()["context"], "")
        self.assertEqual(self.gateway.account()["cursor"], "next")

    async def test_ack_only_refreshes_context(self):
        self.gateway.ingest("next", [message(text="收到")])
        self.assertEqual(self.gateway.account()["context"], "new")
        self.assertEqual(self.job()["status"], "done")
        self.client.send.assert_called_once()

    async def test_unknown_or_missing_ref_never_reaches_box(self):
        self.gateway.ingest("next", [message(ref=None), message(101, 999)])
        self.assertEqual(self.db.execute("SELECT count(*) FROM inbox WHERE ref IS NULL").fetchone()[0], 2)
        await self.run_job(None)
        self.assertIn("请引用", self.client.send.call_args.args[0])

    async def test_incomplete_batch_rolls_back_cursor_and_messages(self):
        self.db.execute("CREATE TRIGGER reject BEFORE INSERT ON inbox WHEN NEW.mid='101' "
                        "BEGIN SELECT RAISE(ABORT, 'stop'); END")
        with self.assertRaises(sqlite3.Error):
            self.gateway.ingest("next", [message(), message(101)])
        self.assertIsNone(self.job())
        self.assertEqual(self.gateway.account()["cursor"], "")

    async def test_resume_and_no_second_dispatch(self):
        self.gateway.ingest("next", [message(), message()])
        self.gateway = self.start()
        self.assertEqual(self.gateway.account()["cursor"], "next")
        waiter = self.ready("green")
        other = self.ready("blue")
        task = asyncio.create_task(self.run_job("green"))
        question, result = await asyncio.wait_for(waiter, 1)
        self.assertEqual(question, {"route": "route", "text": "多少篇？"})
        self.assertFalse(other.done())
        result.set_result({"answer": "七篇"})
        await task
        self.client.send.assert_called_with("【简报】\n↪ 你问「多少篇？」\n七篇", "new")
        self.assertIsNone(self.job()["question"])
        self.assertIsNone(self.job()["context"])
        self.start().ingest("later", [message()])
        self.assertEqual(self.job()["status"], "done")
        self.assertEqual(self.db.execute("SELECT route FROM sent WHERE mid='2'").fetchone()[0], "route")

    async def test_interruption_after_claim_is_not_replayed(self):
        self.gateway.ingest("next", [message()])
        self.db.execute("UPDATE inbox SET status='working'")
        self.start().ingest("later", [message()])
        self.assertEqual(self.job()["status"], "uncertain")

    async def test_box_replaced(self):
        self.gateway.ingest("next", [message()])
        waiter = self.ready("green", "new-box")
        await self.run_job("green")
        self.assertFalse(waiter.done())
        self.assertIn("不可用", self.client.send.call_args.args[0])

    async def test_removed_box_drops_pending_text(self):
        self.gateway.ingest("next", [message()])
        self.start(("blue",))
        self.assertIsNone(self.job()["ref"])
        self.assertIsNone(self.job()["question"])

    async def test_revoked_before_dispatch(self):
        self.gateway.ingest("next", [message()])
        waiter = self.ready("green")
        self.allowed.return_value = False
        await self.run_job("green")
        self.assertFalse(waiter.done())
        self.client.send.assert_called_once()
        with self.assertRaises(Unavailable):
            await self.gateway.publish("摘要", "", "green", "identity", "route", "简报")

    async def test_revoked_before_reply(self):
        self.gateway.ingest("next", [message()])
        waiter = self.ready("green")
        task = asyncio.create_task(self.run_job("green"))
        _, result = await asyncio.wait_for(waiter, 1)
        self.allowed.return_value = False
        result.set_result({"answer": "七篇"})
        await task
        self.client.send.assert_called_once()
        self.assertEqual(self.job()["status"], "uncertain")

    async def test_revoked_before_guest_error(self):
        self.gateway.ingest("next", [message()])
        waiter = self.ready("green")
        task = asyncio.create_task(self.run_job("green"))
        _, result = await asyncio.wait_for(waiter, 1)
        self.allowed.return_value = False
        result.set_result({"error": "盒内信息"})
        await task
        self.client.send.assert_called_once()
        self.assertEqual(self.job()["status"], "uncertain")

    async def test_long_path_and_idle_disconnect(self):
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp) / ("x"*63) / ("y"*63)
            directory.mkdir(parents=True)
            alias = Path(tmp) / "mount"
            alias.symlink_to(directory)
            server = await asyncio.start_unix_server(
                lambda r, w: self.gateway.handle("green", r, w), sock=host.bind_socket(directory))
            async with server, asyncio.timeout(3):
                for _ in range(2):
                    _, writer = await asyncio.open_unix_connection(str(alias / "connect.sock"))
                    writer.write(bridge.frame(dict(op="listen", box_id="b"*32)))
                    await self.gateway.ready["green"].wait()
                    writer.close()
                    await writer.wait_closed()
                    while self.gateway.ready["green"].is_set():
                        await asyncio.sleep(.01)

    async def test_mismatched_binding(self):
        self.client.binding = "replacement"
        with self.assertRaises(Unavailable):
            self.start()

    async def test_collision_disables_old_mapping(self):
        self.client.send.side_effect = ["1"]
        with self.assertRaises(Unavailable):
            await self.gateway.publish("同文", "", "blue", "another", "new", "简报")
        self.assertIsNone(self.db.execute("SELECT route FROM sent WHERE mid='1'").fetchone()[0])


class PaseoTests(unittest.TestCase):
    def setUp(self):
        self.turn = Turn("mid", "追问")
        self.question = dict(type="timeline", turnId="one",
                             item=dict(type="user_message", messageId="mid", text="追问"))
        self.turn.observe(self.question)

    def test_interleaving(self):
        for tid, text in (("one", "进度"), ("one", "答案"), ("two", "桌面")):
            self.turn.observe(dict(type="timeline", turnId=tid,
                                   item=dict(type="assistant_message", messageId=text, text=text)))
        self.turn.observe(dict(type="turn_completed", turnId="two"))
        self.assertFalse(self.turn.finished)
        self.turn.observe(dict(type="turn_completed", turnId="one"))
        self.assertTrue(self.turn.finished)
        self.assertEqual(self.turn.answer, "答案")

    def test_steering_and_interruption_refused(self):
        with self.assertRaises(Unavailable):
            self.turn.observe(dict(self.question, item=dict(type="user_message", text="桌面")))
        for kind in ("turn_completed", "turn_canceled", "turn_failed"):
            with self.assertRaises(Unavailable):
                self.turn.observe(dict(type=kind, turnId="one"))

    def test_other_prompt_arrives_first_in_same_turn(self):
        turn = Turn("mid", "追问")
        turn.observe(dict(self.question, item=dict(type="user_message", text="桌面")))
        with self.assertRaises(Unavailable):
            turn.observe(self.question)

    def test_progress_before_tool_is_not_a_final_answer(self):
        self.turn.observe(dict(type="timeline", turnId="one", item=dict(type="assistant_message", text="进度")))
        self.turn.observe(dict(type="timeline", turnId="one", item=dict(type="tool_call")))
        with self.assertRaises(Unavailable):
            self.turn.observe(dict(type="turn_completed", turnId="one"))

    def test_deltas_preserve_negation_and_whitespace(self):
        for part in ("  不", "建议 ", "上线。 "):
            self.turn.observe(dict(type="timeline", turnId="one",
                                   item=dict(type="assistant_message", messageId="m", text=part)))
        self.turn.observe(dict(type="turn_completed", turnId="one"))
        self.assertEqual(self.turn.answer, "不建议 上线。")

    def test_async_tool_updates_do_not_split_one_message(self):
        for item in (dict(type="tool_call", callId="job", status="running"),
                     dict(type="assistant_message", messageId="a", text="不"),
                     dict(type="tool_call", callId="job", status="completed"),
                     dict(type="assistant_message", messageId="a", text="建议"),
                     dict(type="reasoning", text="…"),
                     dict(type="assistant_message", messageId="b", text="进度"),
                     dict(type="assistant_message", messageId="a", text="上线。")):
            self.turn.observe(dict(self.question, item=item))
        self.turn.observe(dict(type="turn_completed", turnId="one"))
        self.assertEqual(self.turn.answer, "不建议上线。")

    def test_projected_prompts_in_either_order_refused_only_in_same_turn(self):
        for fields in (dict(agentMessage={"event": "message"}),
                       dict(callId="paseo-agent-message:notification"),
                       dict(callId="paseo-system:heartbeat"),
                       dict(callId="paseo-change-request:update")):
            with self.subTest(fields=fields):
                other = dict(self.question, item=dict(type="tool_call", **fields))
                for sequence in ((self.question, other), (other, self.question)):
                    turn = Turn("mid", "追问")
                    with self.assertRaises(Unavailable):
                        for event in sequence:
                            turn.observe(event)
                self.turn.observe(dict(other, turnId="two"))

    def test_completed_turn_with_failed_history_is_not_forwarded(self):
        # The daemon may still send turn_completed after a history write
        # fails. Here the missing middle delta was "不".
        client = Mock()
        target = Mock(agent="a", workspace="w")
        client.call.return_value = {"agentIds": ["a"]}
        client.request.return_value = "req"
        client.identify.return_value = (target, {"status": "error"}, {})

        def stream(item):
            return "agent_stream", dict(agentId="a", event=dict(self.question, item=item))

        client.receive.side_effect = [
            ("send_agent_message_response", dict(requestId="req", agentId="a", messageId="mid",
                                                 accepted=True, activeTurnBehavior="queue")),
            stream(dict(self.question["item"], text="【微信追问】追问")),
            stream(dict(type="assistant_message", messageId="m", text="我")),
            stream(dict(type="assistant_message", messageId="m", text="建议上线。")),
            ("agent_stream", dict(agentId="a", event=dict(type="turn_completed", turnId="one"))),
        ]
        with patch.object(paseo.uuid, "uuid4", return_value="mid"), self.assertRaises(Unavailable):
            paseo.Paseo.ask(client, target, "追问")

    def test_notice_tail_is_never_silently_dropped(self):
        raw = "建议发布。" + " " * bridge.FRAME_LIMIT + "更正，暂缓发布。"
        with (patch.object(cli.os, "umask"), patch.object(cli.sys, "stdin", io.StringIO(raw)),
              patch.object(cli.sys, "stderr", io.StringIO()), redirect_stdout(io.StringIO()),
              patch.object(bridge, "send") as send):
            self.assertEqual(cli.run(Mock(action="send")), 1)
            send.assert_not_called()

    def test_long_notices_refused_and_answer_redirected(self):
        with self.assertRaisesRegex(Unavailable, "3800"):
            bridge.notice("简报", "文"*3800)
        self.assertIn("查看全文", host.format_answer("简报", "提问", "答"*3900))

    def test_only_exact_prompt_and_turn(self):
        for question in (dict(self.question, turnId=None),
                         dict(self.question, item=dict(self.question["item"], text="不匹配"))):
            with self.assertRaises(Unavailable):
                Turn("mid", "追问").observe(question)

    def test_beijing_day_and_multiple_runs(self):
        day = date(2026, 12, 19)
        a = dict(status="succeeded", id="a", agentId="agent", workspaceId="workspace",
                 startedAt="2026-12-18T16:01:00Z")
        b = dict(a, id="b")
        with self.assertRaisesRegex(Unavailable, "00:01:00"):
            paseo.find([a, b], day)
        self.assertEqual(paseo.find([a, b], day, "b"), b)
        with self.assertRaises(Unavailable):
            paseo.find([a], date(2026, 12, 18))

    def test_unknown_local_route_never_connects(self):
        with tempfile.TemporaryDirectory() as tmp, patch.object(bridge, "connect") as call:
            with self.assertRaises(Unavailable):
                bridge.answer(Mock(state=Path(tmp)), {"route": "a"*32, "text": "问题"})
            call.assert_not_called()

    def test_qr_redaction_and_excerpt(self):
        with redirect_stdout(io.StringIO()) as output:
            cli.display([b"URL: synthetic\n", b"    \n", "██  \n".encode(), b"private\n"])
        self.assertNotIn("synthetic", output.getvalue())
        self.assertNotIn("private", output.getvalue())
        self.assertIn("▄ ", output.getvalue())
        self.assertEqual(host.format_answer("简报", "甲\n乙  " + "丁"*41, "答"),
                         "【简报】\n↪ 你问「甲 乙 " + "丁"*36 + "…」\n答")

    def test_hello_declares_all_providers_capability(self):
        seen_hello = []
        errors = []

        def send_frame(conn, obj):
            data = json.dumps(obj).encode("utf-8")
            header = bytearray([0x81])
            if len(data) < 126:
                header.append(len(data))
            elif len(data) < 65536:
                header.append(126)
                header.extend(struct.pack("!H", len(data)))
            else:
                header.append(127)
                header.extend(struct.pack("!Q", len(data)))
            conn.sendall(bytes(header) + data)

        with tempfile.TemporaryDirectory() as tmp:
            sock_path = Path(tmp) / "paseo.sock"
            with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as server:
                server.bind(str(sock_path))
                server.listen(1)
                server.settimeout(5)

                def serve():
                    try:
                        conn, _ = server.accept()
                        with conn:
                            conn.settimeout(5)
                            buf = bytearray()
                            while b"\r\n\r\n" not in buf:
                                chunk = conn.recv(4096)
                                if not chunk:
                                    return
                                buf.extend(chunk)
                            del buf[:buf.index(b"\r\n\r\n") + 4]
                            conn.sendall(
                                b"HTTP/1.1 101 Switching Protocols\r\n"
                                b"Upgrade: websocket\r\n"
                                b"Connection: Upgrade\r\n\r\n"
                            )
                            opcode, payload = _ws_recv_frame(conn, buf)
                            self.assertEqual(opcode, 1)
                            hello = json.loads(payload.decode("utf-8"))
                            seen_hello.append(hello)
                            caps = hello.get("capabilities")
                            all_providers = isinstance(caps, dict) and caps.get("all_providers") is True
                            send_frame(conn, {
                                "type": "session",
                                "message": {
                                    "type": "status",
                                    "payload": {"status": "server_info", "serverId": "srv_test"},
                                },
                            })
                            opcode, payload = _ws_recv_frame(conn, buf)
                            self.assertEqual(opcode, 1)
                            req = json.loads(payload.decode("utf-8"))["message"]
                            self.assertEqual(req["type"], "fetch_agent_request")
                            agent = {
                                "id": req["agentId"],
                                "workspaceId": "wks_1",
                                "cwd": tmp,
                                "provider": "antigravity",
                                "labels": {},
                            } if all_providers else None
                            send_frame(conn, {
                                "type": "session",
                                "message": {
                                    "type": "fetch_agent_response",
                                    "payload": {"requestId": req["requestId"], "agent": agent},
                                },
                            })
                    except Exception as exc:
                        errors.append(exc)

                thread = threading.Thread(target=serve, daemon=True)
                thread.start()
                with paseo.connect(sock_path) as client:
                    target, row, _ = client.identify("agt_agy", "wks_1")
                thread.join(timeout=5)
                self.assertFalse(thread.is_alive())
                self.assertEqual(errors, [])
                self.assertEqual(len(seen_hello), 1)
                self.assertEqual(seen_hello[0].get("type"), "hello")
                self.assertIsInstance(seen_hello[0].get("capabilities"), dict)
                self.assertIs(seen_hello[0]["capabilities"].get("all_providers"), True)
                self.assertEqual(target.agent, "agt_agy")
                self.assertEqual(target.workspace, "wks_1")
                self.assertEqual(row["provider"], "antigravity")


def feishu_event(mid="om_in_1", root_id="om_root_1", parent_id="om_root_1", text="多少篇？",
                 msg_type="text", open_id="ou_owner", chat_id="oc_chat"):
    content = json.dumps({"text": text}) if msg_type == "text" else json.dumps({"image_key": "img_1"})
    return {
        "schema": "2.0",
        "header": {"event_type": "im.message.receive_v1"},
        "event": {
            "sender": {"sender_type": "user", "sender_id": {"open_id": open_id}},
            "message": {
                "message_id": mid,
                "root_id": root_id,
                "parent_id": parent_id,
                "thread_id": "omt_1",
                "chat_id": chat_id,
                "message_type": msg_type,
                "content": content,
            },
        },
    }


class FeishuDeliveryTests(unittest.IsolatedAsyncioTestCase):
    async def asyncSetUp(self):
        self.client = feishu.Feishu("cli_synthetic123", "synthetic-secret-value", "oc_chat", "ou_owner")
        self.sent_notices = []
        self.sent_replies = []
        self._counter = 0

        def fake_notice(title, body):
            self._counter += 1
            mid = f"om_root_{self._counter}"
            self.sent_notices.append((mid, title, body))
            return mid

        def fake_reply(target, title, body, *, template="blue", note=None):
            self._counter += 1
            mid = f"om_reply_{self._counter}"
            self.sent_replies.append((mid, target, title, body, template))
            return mid

        self.enterContext(patch.object(self.client, "send_notice", side_effect=fake_notice))
        self.enterContext(patch.object(self.client, "reply_card", side_effect=fake_reply))
        self.db = self.enterContext(closing(sqlite3.connect(":memory:")))
        self.allowed = Mock(return_value=True)
        self.gateway = host.Gateway(self.client, self.db, ("green", "blue"), self.allowed)
        await self.gateway.publish("今日摘要", "", "green", "identity", "route", "简报")

    def ready(self, box, identity="identity"):
        job = asyncio.get_running_loop().create_future()
        self.gateway.waiters[box] = identity, job
        self.gateway.ready[box].set()
        return job

    async def run_job(self, box, mid):
        async with asyncio.timeout(2):
            worker = asyncio.create_task(self.gateway.deliver(box))
            try:
                while True:
                    row = self.db.execute("SELECT status FROM inbox WHERE mid=?", (mid,)).fetchone()
                    if row and row["status"] in ("done", "uncertain", "rejected"):
                        break
                    await asyncio.sleep(.01)
            finally:
                worker.cancel()
                await asyncio.gather(worker, return_exceptions=True)

    async def test_topic_followup_and_dedup(self):
        self.assertTrue(self.gateway.ingest_feishu(feishu_event()))
        self.assertTrue(self.gateway.ingest_feishu(feishu_event()))
        self.assertEqual(self.db.execute("SELECT count(*) FROM inbox").fetchone()[0], 1)
        waiter = self.ready("green")
        task = asyncio.create_task(self.run_job("green", "om_in_1"))
        question, result = await asyncio.wait_for(waiter, 1)
        self.assertEqual(question, {"route": "route", "text": "多少篇？", "channel": "feishu"})
        result.set_result({"answer": "七篇"})
        await task
        self.assertEqual(len(self.sent_replies), 1)
        mid, target, title, body, template = self.sent_replies[0]
        self.assertEqual(target, "om_root_1")
        self.assertEqual(title, "简报")
        self.assertEqual(template, "blue")
        self.assertIn("> 追问：多少篇？", body)
        self.assertIn("七篇", body)
        self.assertEqual(self.db.execute("SELECT route FROM sent WHERE mid=?", (mid,)).fetchone()[0], "route")

    async def test_fallback_to_root_after_transient_offline_reply(self):
        # First question while box is offline produces an error reply with route=None
        self.gateway.ingest_feishu(feishu_event(mid="om_in_off"))

        async def fail_wait(coro, *args, **kwargs):
            coro.close()
            raise TimeoutError

        with patch.object(asyncio, "wait_for", side_effect=fail_wait):
            await self.run_job("green", "om_in_off")
        err_mid = self.sent_replies[0][0]
        self.assertIsNone(self.db.execute("SELECT route FROM sent WHERE mid=?", (err_mid,)).fetchone()[0])
        # Second question quoting the error reply falls back to root_id which still holds route
        self.gateway.ingest_feishu(feishu_event(mid="om_in_retry", root_id="om_root_1", parent_id=err_mid))
        waiter = self.ready("green")
        task = asyncio.create_task(self.run_job("green", "om_in_retry"))
        question, result = await asyncio.wait_for(waiter, 1)
        self.assertEqual(question["route"], "route")
        result.set_result({"answer": "恢复回答"})
        await task
        self.assertIn("恢复回答", self.sent_replies[1][3])

    async def test_unmatched_and_non_text_never_reach_box(self):
        self.gateway.ingest_feishu(feishu_event(mid="om_top", root_id="", parent_id="", text="新消息"))
        await self.run_job(None, "om_top")
        self.assertEqual(self.sent_replies[0][1], "om_top")
        self.assertEqual(self.sent_replies[0][4], "grey")
        self.assertIn("已有通知的话题", self.sent_replies[0][3])

        self.gateway.ingest_feishu(feishu_event(mid="om_img", msg_type="image"))
        await self.run_job("green", "om_img")
        self.assertEqual(self.sent_replies[1][1], "om_root_1")
        self.assertEqual(self.sent_replies[1][4], "grey")
        self.assertIn("只支持文字追问", self.sent_replies[1][3])

        # Mixed text + image post must never reach the box
        mixed = feishu_event(mid="om_mixed", msg_type="post")
        mixed["event"]["message"]["content"] = json.dumps({
            "title": "",
            "content": [
                [{"tag": "text", "text": "只修改图中的那项"}],
                [{"tag": "img", "image_key": "img_1"}],
            ],
        })
        waiter = self.ready("green")
        self.gateway.ingest_feishu(mixed)
        await self.run_job("green", "om_mixed")
        self.assertFalse(waiter.done())
        self.assertEqual(self.sent_replies[2][4], "grey")
        self.assertIn("只支持文字追问", self.sent_replies[2][3])

    async def test_post_preserves_mentions_distinct_href_and_strikethrough_in_delivery(self):
        cases = [
            (
                "om_post_at",
                {
                    "title": "",
                    "content": [[
                        {"tag": "text", "text": "只统计 "},
                        {"tag": "at", "user_id": "ou_li", "user_name": "小李"},
                        {"tag": "text", "text": " 今天的提交。"},
                    ]],
                },
                "只统计 @小李 今天的提交。",
            ),
            (
                "om_post_href",
                {
                    "title": "",
                    "content": [[
                        {"tag": "a", "text": "https://example.org/releases/10", "href": "https://example.org/releases/1"},
                    ]],
                },
                "https://example.org/releases/10 (https://example.org/releases/1)",
            ),
            (
                "om_post_strike",
                {
                    "title": "",
                    "content": [[
                        {"tag": "text", "text": "请检查 "},
                        {"tag": "text", "text": "A 和", "style": ["lineThrough"]},
                        {"tag": "text", "text": " B 的改动。"},
                    ]],
                },
                "请检查 ~~A 和~~ B 的改动。",
            ),
        ]
        for mid, post_body, expected in cases:
            event = feishu_event(mid=mid, msg_type="post")
            event["event"]["message"]["content"] = json.dumps(post_body)
            self.gateway.ingest_feishu(event)
            waiter = self.ready("green")
            task = asyncio.create_task(self.run_job("green", mid))
            question, result = await asyncio.wait_for(waiter, 1)
            self.assertEqual(question["text"], expected)
            result.set_result({"answer": "好的"})
            await task

    async def test_two_digit_text_mentions_preserve_exact_targets_and_reject_missing(self):
        mentions_asc = [
            {"key": "@_user_1", "id": {"open_id": "ou_wang"}, "name": "小王"},
            {"key": "@_user_10", "id": {"open_id": "ou_li"}, "name": "小李"},
        ]
        for mid, mentions in (("om_m_asc", mentions_asc), ("om_m_desc", list(reversed(mentions_asc)))):
            ev = feishu_event(mid=mid, text="只统计 @_user_10 的提交。")
            ev["event"]["message"]["mentions"] = mentions
            self.gateway.ingest_feishu(ev)
            waiter = self.ready("green")
            task = asyncio.create_task(self.run_job("green", mid))
            question, result = await asyncio.wait_for(waiter, 1)
            self.assertEqual(question["text"], "只统计 @小李 的提交。")
            result.set_result({"answer": "好的"})
            await task

        # Missing @_user_10 metadata must be rejected even when @_user_1 exists
        ev_missing = feishu_event(mid="om_m_missing", text="只看 @_user_10 的提交。")
        ev_missing["event"]["message"]["mentions"] = [mentions_asc[0]]
        waiter = self.ready("green")
        self.gateway.ingest_feishu(ev_missing)
        await self.run_job("green", "om_m_missing")
        self.assertFalse(waiter.done())
        self.assertEqual(self.sent_replies[-1][4], "grey")
        self.assertIn("只支持文字追问", self.sent_replies[-1][3])

    async def test_oversized_chinese_answer_falls_back_before_30kb_limit(self):
        self.gateway.ingest_feishu(feishu_event(mid="om_big_ans"))
        waiter = self.ready("green")
        task = asyncio.create_task(self.run_job("green", "om_big_ans"))
        _, result = await asyncio.wait_for(waiter, 1)
        result.set_result({"answer": "答" * 11000})
        await task
        self.assertEqual(self.db.execute("SELECT status FROM inbox WHERE mid='om_big_ans'").fetchone()[0], "done")
        self.assertIn("到 Paseo 查看全文", self.sent_replies[0][3])

    async def test_oversized_chinese_notice_rejected_over_socket(self):
        with tempfile.TemporaryDirectory() as tmp:
            sock_dir = Path(tmp)
            server = await asyncio.start_unix_server(
                lambda r, w: self.gateway.handle("green", r, w), sock=host.bind_socket(sock_dir))
            async with server, asyncio.timeout(3):
                reader, writer = await asyncio.open_unix_connection(str(sock_dir / "connect.sock"))
                writer.write(bridge.frame(dict(
                    op="send", box_id="a" * 32, route="b" * 32, name="长调研", text="摘" * 11000,
                )))
                await writer.drain()
                resp = bridge.decode(await reader.readline())
                writer.close()
                await writer.wait_closed()
        self.assertTrue(resp.get("rejected"))
        self.assertIn("字节", resp.get("reason", ""))

    async def test_probe_feishu_refuses_when_receiver_lock_is_held(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            root.chmod(0o700)
            cfg = root / "config.toml"
            cfg.write_text('[feishu]\napp_id = "cli_synthetic123"\napp_secret = "synthetic-secret-value"\n')
            cfg.chmod(0o600)
            with (root / "receiver.lock").open("a") as held:
                fcntl.flock(held, fcntl.LOCK_EX | fcntl.LOCK_NB)
                with self.assertRaisesRegex(Unavailable, "请先停止"):
                    await cli.probe_feishu(cfg)

    async def test_feishu_allows_longer_notice_over_socket_than_weixin(self):
        with tempfile.TemporaryDirectory() as tmp:
            sock_dir = Path(tmp)
            server = await asyncio.start_unix_server(
                lambda r, w: self.gateway.handle("green", r, w), sock=host.bind_socket(sock_dir))
            async with server, asyncio.timeout(3):
                reader, writer = await asyncio.open_unix_connection(str(sock_dir / "connect.sock"))
                long_text = "摘" * 5000
                writer.write(bridge.frame(dict(
                    op="send", box_id="a" * 32, route="b" * 32, name="长调研", text=long_text,
                )))
                await writer.drain()
                resp = bridge.decode(await reader.readline())
                writer.close()
                await writer.wait_closed()
        self.assertEqual(resp, {"ok": True, "channel": "feishu"})
        self.assertEqual(self.sent_notices[-1][1], "长调研")
        self.assertEqual(len(self.sent_notices[-1][2]), 5000)

    def test_load_client_detects_channel_and_rejects_ambiguous(self):
        with tempfile.TemporaryDirectory() as tmp:
            cfg = Path(tmp) / "config.toml"
            cfg.touch(mode=0o600)
            cfg.write_text(
                '[feishu]\napp_id = "cli_synthetic123"\napp_secret = "synthetic-secret-value"\n'
                'chat_id = "oc_chat"\nowner_open_id = "ou_owner"\n',
                encoding="utf-8",
            )
            client, db_name = host.load_client(cfg)
            self.assertIsInstance(client, feishu.Feishu)
            self.assertEqual(db_name, "feishu.sqlite3")

            cfg.write_text(
                '[[projects]]\nname = "demo"\n[[projects.platforms]]\ntype = "weixin"\n'
                '[projects.platforms.options]\naccount_id = "bot"\nallow_from = "owner"\ntoken = "tok"\n',
                encoding="utf-8",
            )
            client, db_name = host.load_client(cfg)
            self.assertEqual(client.channel, "weixin")
            self.assertEqual(db_name, "weixin.sqlite3")

            cfg.write_text(cfg.read_text(encoding="utf-8") + '\n[feishu]\napp_id = "cli_x"\n', encoding="utf-8")
            with self.assertRaises(Unavailable):
                host.load_client(cfg)

    def test_paseo_ask_prefixes_feishu_channel(self):
        client = Mock()
        target = Mock(agent="a", workspace="w")
        client.call.return_value = {"agentIds": ["a"]}
        client.request.return_value = "req"
        client.identify.return_value = (target, {"status": "idle"}, {})
        client.receive.side_effect = [
            ("send_agent_message_response", dict(requestId="req", agentId="a", messageId="mid",
                                                 accepted=True, activeTurnBehavior="queue")),
            ("agent_stream", dict(agentId="a", event=dict(
                type="timeline", turnId="one",
                item=dict(type="user_message", messageId="mid", text="【飞书追问】追问"),
            ))),
            ("agent_stream", dict(agentId="a", event=dict(
                type="timeline", turnId="one",
                item=dict(type="assistant_message", messageId="m", text="答复"),
            ))),
            ("agent_stream", dict(agentId="a", event=dict(type="turn_completed", turnId="one"))),
        ]
        with patch.object(paseo.uuid, "uuid4", return_value="mid"):
            self.assertEqual(paseo.Paseo.ask(client, target, "追问", channel="feishu"), "答复")
        self.assertEqual(client.request.call_args.kwargs["text"], "【飞书追问】追问")

