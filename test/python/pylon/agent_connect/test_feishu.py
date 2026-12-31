"""Synthetic Feishu configs, OpenAPI responses and WebSocket frames only."""

import asyncio
import base64
import hashlib
import http.client
import io
import json
import os
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

from pylon.agent_connect.feishu import (
    Feishu,
    FeishuError,
    FeishuRejected,
    ProtoFrame,
    _ChunkAssembler,
    _WS_GUID,
    decode_frame,
    encode_frame,
    extract_text,
)

CONFIG = """
[feishu]
app_id = "cli_synthetic123"
app_secret = "synthetic-secret-value"
chat_id = "oc_synthetic_chat"
owner_open_id = "ou_synthetic_owner"
"""


class FeishuTestCase(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.path = self.root / "config.toml"
        self.path.touch(mode=0o600)

    def load(self, content=CONFIG, *, require_target=True):
        self.path.write_text(content, encoding="utf-8")
        return Feishu.from_config(self.path, require_target=require_target)


class ConfigTest(FeishuTestCase):
    def test_binding_follows_identity_across_secret_rotation(self):
        client = self.load()
        self.assertEqual(client.owner, "ou_synthetic_owner")
        self.assertEqual(client.chat_id, "oc_synthetic_chat")
        self.assertNotIn("synthetic-secret-value", repr(client))
        binding = client.binding
        self.assertRegex(binding, r"^[0-9a-f]{64}$")
        self.assertEqual(
            binding,
            self.load(CONFIG.replace("synthetic-secret-value", "rotated-secret-value")).binding,
        )
        for part in ("cli_synthetic123", "oc_synthetic_chat", "ou_synthetic_owner"):
            self.assertNotEqual(binding, self.load(CONFIG.replace(part, part + "_other")).binding)

    def test_secret_file_support_and_validation(self):
        secret_file = self.root / "secret.txt"
        secret_file.write_text("file-secret-value\n", encoding="utf-8")
        secret_file.chmod(0o600)
        cfg = (
            "[feishu]\n"
            'app_id = "cli_synthetic123"\n'
            f'app_secret_file = "{secret_file}"\n'
            'chat_id = "oc_synthetic_chat"\n'
            'owner_open_id = "ou_synthetic_owner"\n'
        )
        client = self.load(cfg)
        self.assertNotIn("file-secret-value", repr(client))

        # Both inline and file rejected
        with self.assertRaises(FeishuError):
            self.load(cfg + 'app_secret = "inline-secret-value"\n')

        # Loose permissions rejected
        secret_file.chmod(0o640)
        with self.assertRaises(FeishuError):
            self.load(cfg)
        secret_file.chmod(0o600)

        # Symlink rejected
        link = self.root / "secret-link"
        link.symlink_to(secret_file)
        with self.assertRaises(FeishuError):
            self.load(cfg.replace(str(secret_file), str(link)))

        # Relative path rejected
        with self.assertRaises(FeishuError):
            self.load(cfg.replace(str(secret_file), "relative-secret.txt"))

        # Multi-line secret file rejected
        secret_file.write_text("line-one-secret\nline-two-secret\n", encoding="utf-8")
        with self.assertRaises(FeishuError):
            self.load(cfg)

    def test_probe_config_allows_missing_target(self):
        partial = '[feishu]\napp_id = "cli_synthetic123"\napp_secret = "synthetic-secret-value"\n'
        with self.assertRaises(FeishuError):
            self.load(partial, require_target=True)
        client = self.load(partial, require_target=False)
        self.assertIsNone(client.chat_id)
        self.assertIsNone(client.owner)

    def test_private_regular_file_and_strict_fields(self):
        with patch("os.getuid", return_value=os.getuid() + 1), self.assertRaises(FeishuError):
            self.load()
        link = self.root / "link.toml"
        link.symlink_to(self.path)
        self.path.write_text(CONFIG, encoding="utf-8")
        with self.assertRaises(FeishuError):
            Feishu.from_config(link)
        for mode in (0o640, 0o602):
            self.path.chmod(mode)
            with self.assertRaises(FeishuError):
                Feishu.from_config(self.path)
        self.path.chmod(0o600)

        for bad in (
            CONFIG + 'extra = "x"\n',
            CONFIG + "[other]\na = 1\n",
            CONFIG.replace("oc_synthetic_chat", "bad_chat"),
            CONFIG.replace("ou_synthetic_owner", "bad_owner"),
            CONFIG + 'base_url = "http://open.feishu.cn"\n',
            CONFIG + 'base_url = "https://open.feishu.cn.example.com"\n',
            CONFIG + 'base_url = "https://open.feishu.cn/extra"\n',
        ):
            with self.subTest(bad=bad), self.assertRaises(FeishuError) as ctx:
                self.load(bad)
            self.assertNotIn("synthetic-secret-value", str(ctx.exception))


class TransportTest(FeishuTestCase):
    def setUp(self):
        super().setUp()
        self.https = self.enterContext(patch("http.client.HTTPSConnection"))
        self.conn = self.https.return_value
        self.response = self.conn.getresponse.return_value
        self.response.status = 200
        self.response.length = 0
        self.client = self.load()

    def test_send_notice_caches_token_and_posts_card(self):
        self.response.read.side_effect = [
            json.dumps({"code": 0, "tenant_access_token": "tok_1", "expire": 7200}).encode(),
            json.dumps({"code": 0, "data": {"message_id": "om_notice_1"}}).encode(),
            json.dumps({"code": 0, "data": {"message_id": "om_reply_1"}}).encode(),
        ]
        mid = self.client.send_notice("工具动态", "今日摘要内容")
        self.assertEqual(mid, "om_notice_1")
        reply_mid = self.client.reply_card("om_notice_1", "工具动态", "> 追问：详情\n\n回答")
        self.assertEqual(reply_mid, "om_reply_1")
        # Token fetched once, then send + reply
        self.assertEqual(self.conn.request.call_count, 3)
        _, send_path, send_body, send_headers = self.conn.request.call_args_list[1].args
        self.assertEqual(send_path, "/open-apis/im/v1/messages?receive_id_type=chat_id")
        self.assertEqual(send_headers["Authorization"], "Bearer tok_1")
        body = json.loads(send_body)
        self.assertEqual(body["receive_id"], "oc_synthetic_chat")
        self.assertEqual(body["msg_type"], "interactive")
        card = json.loads(body["content"])
        self.assertEqual(card["header"]["title"]["content"], "工具动态")

        _, reply_path, reply_body, _ = self.conn.request.call_args_list[2].args
        self.assertEqual(reply_path, "/open-apis/im/v1/messages/om_notice_1/reply")
        self.assertIs(json.loads(reply_body)["reply_in_thread"], True)

    def test_expired_token_refreshes_once_on_explicit_error_code(self):
        # HTTP 200 carrying expired code
        self.response.read.side_effect = [
            json.dumps({"code": 0, "tenant_access_token": "tok_old", "expire": 7200}).encode(),
            json.dumps({"code": 99991663, "msg": "token expired"}).encode(),
            json.dumps({"code": 0, "tenant_access_token": "tok_new", "expire": 7200}).encode(),
            json.dumps({"code": 0, "data": {"message_id": "om_notice_2"}}).encode(),
        ]
        self.assertEqual(self.client.send_notice("简报", "正文"), "om_notice_2")
        self.assertEqual(self.conn.request.call_count, 4)

    def test_expired_token_refreshes_once_on_http_400_and_reuses_uuid(self):
        self.client._token = "tok_stale"
        self.client._token_expires = 1e18
        statuses = iter([400, 200, 200])

        def next_resp():
            self.response.status = next(statuses)
            return self.response

        self.conn.getresponse.side_effect = next_resp
        self.response.read.side_effect = [
            json.dumps({"code": 99991663, "msg": "invalid access token"}).encode(),
            json.dumps({"code": 0, "tenant_access_token": "tok_fresh", "expire": 7200}).encode(),
            json.dumps({"code": 0, "data": {"message_id": "om_notice_400"}}).encode(),
        ]
        self.assertEqual(self.client.send_notice("简报", "正文"), "om_notice_400")
        first_body = json.loads(self.conn.request.call_args_list[0].args[2])
        retry_body = json.loads(self.conn.request.call_args_list[2].args[2])
        self.assertEqual(first_body["uuid"], retry_body["uuid"])

    def test_oversized_chinese_card_is_rejected_by_utf8_bytes(self):
        with self.assertRaisesRegex(FeishuRejected, "字节"):
            self.client.send_notice("简报", "摘" * 11000)
        self.conn.request.assert_not_called()

    def test_explicit_rejection_vs_uncertain_delivery(self):
        self.response.read.side_effect = [
            json.dumps({"code": 0, "tenant_access_token": "tok_1", "expire": 7200}).encode(),
            json.dumps({"code": 230002, "msg": "synthetic-secret-body"}).encode(),
        ]
        with self.assertRaisesRegex(FeishuRejected, "code=230002") as ctx:
            self.client.send_notice("简报", "正文")
        self.assertNotIn("synthetic-secret-body", str(ctx.exception))

        # Ambiguous network error after token fetch must NOT retry send
        self.conn.request.reset_mock()
        self.response.read.side_effect = [TimeoutError("synthetic")]
        with self.assertRaisesRegex(FeishuError, "无法确认"):
            self.client.send_notice("简报", "正文")
        self.conn.request.assert_called_once()

    def test_truncated_response_is_rejected(self):
        self.client._token = "tok_1"
        self.client._token_expires = 1e18
        self.conn.makefile.return_value = io.BytesIO(
            b'HTTP/1.1 200 OK\r\nContent-Length: 40\r\n\r\n{"code":0,"data":{"message_id":"om_1"}}'
        )
        resp = http.client.HTTPResponse(self.conn)
        resp.begin()
        self.conn.getresponse.return_value = resp
        with self.assertRaises(FeishuError):
            self.client.send_notice("简报", "正文")

    def test_ws_endpoint_host_validation(self):
        self.response.read.return_value = json.dumps({
            "code": 0,
            "data": {"URL": "wss://msg-frontier.feishu.cn/ws/v2?service_id=42", "ClientConfig": {"PingInterval": 90}},
        }).encode()
        url, sid, cfg = self.client.fetch_ws_endpoint()
        self.assertTrue(url.startswith("wss://"))
        self.assertEqual(sid, 42)
        self.assertEqual(cfg["PingInterval"], 90)

        for bad_url in (
            "ws://msg-frontier.feishu.cn/ws/v2?service_id=42",
            "wss://evil.example.com/ws/v2?service_id=42",
            "wss://msg-frontier.feishu.cn/ws/v2",
        ):
            self.response.read.return_value = json.dumps({"code": 0, "data": {"URL": bad_url}}).encode()
            with self.subTest(bad_url=bad_url), self.assertRaises(FeishuError):
                self.client.fetch_ws_endpoint()

    def test_transient_ws_endpoint_codes_raise_retryable_error(self):
        for code in (1, 1000040343):
            self.response.read.return_value = json.dumps({"code": code, "msg": "busy"}).encode()
            with self.subTest(code=code), self.assertRaises(FeishuError) as ctx:
                self.client.fetch_ws_endpoint()
            self.assertNotIsInstance(ctx.exception, FeishuRejected)
        self.response.read.return_value = json.dumps({"code": 514, "msg": "auth failed"}).encode()
        with self.assertRaises(FeishuRejected):
            self.client.fetch_ws_endpoint()


class ProtobufAndEventTest(FeishuTestCase):
    def test_frame_roundtrip_and_unknown_field_skip(self):
        orig = ProtoFrame(
            seq_id=123456789,
            log_id=987654321,
            service=33554678,
            method=1,
            headers=[("type", "event"), ("sum", "1"), ("seq", "0")],
            payload_encoding="utf-8",
            payload_type="json",
            payload=b'{"code":200}',
            log_id_new="log-1",
        )
        encoded = encode_frame(orig)
        # Append an unknown varint field (field 15, wire type 0, value 7)
        decoded = decode_frame(encoded + b"\x78\x07")
        self.assertEqual(decoded, orig)
        with self.assertRaises(FeishuError):
            decode_frame(encoded[:-3])

    def test_chunk_assembler_reorders_and_validates(self):
        asm = _ChunkAssembler()
        self.assertIsNone(asm.add("m1", 3, 2, b"ccc"))
        self.assertIsNone(asm.add("m1", 3, 0, b"aaa"))
        self.assertEqual(asm.add("m1", 3, 1, b"bbb"), b"aaabbbccc")
        with self.assertRaises(FeishuError):
            asm.add("m2", 2, 5, b"x")

    def test_extract_text_and_parse_event(self):
        # Text message with resolved mentions preserves non-bot @name and strips confirmed bot mention
        self.assertEqual(
            extract_text(
                "text",
                json.dumps({"text": "@_user_1  只统计 @_user_2 今天的提交"}),
                mentions=[
                    {"key": "@_user_1", "id": {"open_id": "ou_bot"}, "name": "demo-bot"},
                    {"key": "@_user_2", "id": {"open_id": "ou_li"}, "name": "小李"},
                ],
                bot_open_id="ou_bot",
            ),
            "只统计 @小李 今天的提交",
        )
        # Unresolved @_user_N placeholder without mentions metadata is rejected
        self.assertIsNone(extract_text("text", json.dumps({"text": "@_user_1 你好"})))

        # Post message preserves link href even when href is a prefix/substring of display text
        post_with_link = {
            "zh_cn": {
                "title": "标题",
                "content": [[
                    {"tag": "text", "text": "按"},
                    {"tag": "a", "text": "https://example.org/releases/10", "href": "https://example.org/releases/1"},
                    {"tag": "text", "text": "和"},
                    {"tag": "a", "text": "https://example.org/same", "href": "https://example.org/same"},
                    {"tag": "text", "text": "做"},
                ]],
            }
        }
        self.assertEqual(
            extract_text("post", json.dumps(post_with_link)),
            "标题\n按https://example.org/releases/10 (https://example.org/releases/1)和https://example.org/same做",
        )
        # Post preserves non-bot @mention and strikethrough style
        post_at_and_strike = {
            "title": "",
            "content": [[
                {"tag": "text", "text": "只统计 "},
                {"tag": "at", "user_id": "ou_li", "user_name": "小李"},
                {"tag": "text", "text": " 和 "},
                {"tag": "text", "text": "A 项", "style": ["lineThrough"]},
                {"tag": "text", "text": " B 项"},
            ]],
        }
        self.assertEqual(
            extract_text("post", json.dumps(post_at_and_strike)),
            "只统计 @小李 和 ~~A 项~~ B 项",
        )
        # Post with unresolvable @mention (missing user_name) or explicit null style is rejected
        self.assertIsNone(extract_text("post", json.dumps({
            "title": "",
            "content": [[{"tag": "at", "user_id": "ou_unknown"}]],
        })))
        self.assertIsNone(extract_text("post", json.dumps({
            "title": "",
            "content": [[{"tag": "text", "text": "x", "style": None}]],
        })))
        # Mixed text + image post must be rejected completely so agent never sees truncated prompt
        mixed_post = {
            "title": "",
            "content": [
                [{"tag": "text", "text": "只修改图中的那项"}],
                [{"tag": "img", "image_key": "img_demo"}],
            ],
        }
        self.assertIsNone(extract_text("post", json.dumps(mixed_post)))
        self.assertIsNone(extract_text("image", json.dumps({"image_key": "img_1"})))

        client = self.load()
        event = {
            "schema": "2.0",
            "header": {"event_type": "im.message.receive_v1"},
            "event": {
                "sender": {"sender_type": "user", "sender_id": {"open_id": "ou_synthetic_owner"}},
                "message": {
                    "message_id": "om_in_1",
                    "root_id": "om_root_1",
                    "parent_id": "om_parent_1",
                    "thread_id": "omt_thread_1",
                    "chat_id": "oc_synthetic_chat",
                    "message_type": "text",
                    "content": json.dumps({"text": "多少篇？"}),
                },
            },
        }
        parsed = client.parse_event(event)
        self.assertEqual(parsed.mid, "om_in_1")
        self.assertEqual(parsed.text, "多少篇？")
        self.assertEqual(parsed.candidate_refs, ("om_parent_1", "om_root_1"))
        self.assertEqual(parsed.reply_target, "om_root_1")

        # Non-owner, wrong chat, and bot messages are ignored
        other = json.loads(json.dumps(event))
        other["event"]["sender"]["sender_id"]["open_id"] = "ou_stranger"
        self.assertIsNone(client.parse_event(other))
        wrong_chat = json.loads(json.dumps(event))
        wrong_chat["event"]["message"]["chat_id"] = "oc_other_chat"
        self.assertIsNone(client.parse_event(wrong_chat))
        bot = json.loads(json.dumps(event))
        bot["event"]["sender"]["sender_type"] = "app"
        self.assertIsNone(client.parse_event(bot))


class WebSocketLoopTest(unittest.IsolatedAsyncioTestCase):
    async def test_listen_once_handshake_chunked_event_and_ack(self):
        received_acks = []
        event_payload = json.dumps({
            "schema": "2.0",
            "header": {"event_type": "im.message.receive_v1"},
            "event": {
                "sender": {"sender_type": "user", "sender_id": {"open_id": "ou_synthetic_owner"}},
                "message": {
                    "message_id": "om_ws_1",
                    "chat_id": "oc_synthetic_chat",
                    "message_type": "text",
                    "content": json.dumps({"text": "测试"}),
                },
            },
        }).encode("utf-8")
        half = len(event_payload) // 2

        def server_ws_frame(opcode: int, payload: bytes) -> bytes:
            header = bytearray([0x80 | opcode])
            if len(payload) < 126:
                header.append(len(payload))
            elif len(payload) < 65536:
                header.append(126)
                header.extend(struct.pack("!H", len(payload)))
            else:
                header.append(127)
                header.extend(struct.pack("!Q", len(payload)))
            return bytes(header) + payload

        async def read_client_frame(reader: asyncio.StreamReader) -> tuple[int, bytes]:
            head = await reader.readexactly(2)
            opcode = head[0] & 0x0F
            length = head[1] & 0x7F
            if length == 126:
                length = struct.unpack("!H", await reader.readexactly(2))[0]
            elif length == 127:
                length = struct.unpack("!Q", await reader.readexactly(8))[0]
            mask = await reader.readexactly(4)
            data = await reader.readexactly(length)
            return opcode, bytes(b ^ mask[i & 3] for i, b in enumerate(data))

        async def fake_server(reader: asyncio.StreamReader, writer: asyncio.StreamWriter):
            head = await reader.readuntil(b"\r\n\r\n")
            key = ""
            for line in head.decode().split("\r\n"):
                if line.lower().startswith("sec-websocket-key:"):
                    key = line.split(":", 1)[1].strip()
            accept = base64.b64encode(hashlib.sha1((key + _WS_GUID).encode()).digest()).decode()
            writer.write(
                f"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                f"Sec-WebSocket-Accept: {accept}\r\n\r\n".encode()
            )
            await writer.drain()
            # Send a control pong updating PingInterval
            pong_frame = ProtoFrame(
                service=7, method=0, headers=[("type", "pong")],
                payload=json.dumps({"PingInterval": 45}).encode(),
            )
            writer.write(server_ws_frame(2, encode_frame(pong_frame)))
            # Send WS-level ping
            writer.write(server_ws_frame(9, b"hi"))
            # Send chunked event in 2 parts
            for seq, chunk in enumerate((event_payload[:half], event_payload[half:])):
                df = ProtoFrame(
                    seq_id=10 + seq,
                    log_id=99,
                    service=7,
                    method=1,
                    headers=[
                        ("type", "event"),
                        ("message_id", "msg_chunk_1"),
                        ("sum", "2"),
                        ("seq", str(seq)),
                    ],
                    payload=chunk,
                )
                writer.write(server_ws_frame(2, encode_frame(df)))
            await writer.drain()
            # Read WS pong + protobuf ACK
            op1, p1 = await asyncio.wait_for(read_client_frame(reader), 3)
            self.assertEqual((op1, p1), (10, b"hi"))
            op2, p2 = await asyncio.wait_for(read_client_frame(reader), 3)
            self.assertEqual(op2, 2)
            received_acks.append(decode_frame(p2))
            writer.write(server_ws_frame(8, b""))
            await writer.drain()
            writer.close()

        server = await asyncio.start_server(fake_server, "127.0.0.1", 0)
        port = server.sockets[0].getsockname()[1]
        client = Feishu("cli_synthetic123", "synthetic-secret-value", "oc_synthetic_chat", "ou_synthetic_owner")
        seen = []

        real_open = asyncio.open_connection

        async def plain_open(host, _port, **kwargs):
            return await real_open("127.0.0.1", port)

        async with server:
            with (
                patch.object(client, "fetch_ws_endpoint", return_value=("wss://msg.feishu.cn/ws?service_id=7", 7, {})),
                patch("asyncio.open_connection", side_effect=plain_open),
            ):
                await client.listen_once(lambda payload: seen.append(payload) or True, stop_after_event=True)

        self.assertEqual(len(seen), 1)
        self.assertEqual(seen[0]["event"]["message"]["message_id"], "om_ws_1")
        self.assertEqual(len(received_acks), 1)
        self.assertEqual(json.loads(received_acks[0].payload.decode()), {"code": 200})
        self.assertIsNotNone(received_acks[0].header("biz_rt"))

    async def test_listen_retries_on_transient_endpoint_error_and_recovers(self):
        client = Feishu("cli_synthetic123", "synthetic-secret-value", "oc_synthetic_chat", "ou_synthetic_owner")
        attempts = 0

        async def fake_once(on_event, **kwargs):
            nonlocal attempts
            attempts += 1
            if attempts == 1:
                raise FeishuError("飞书长连接服务暂时繁忙（code=1）。")
            raise asyncio.CancelledError

        async def no_sleep(_delay):
            return None

        reports = []
        with (
            patch.object(client, "listen_once", side_effect=fake_once),
            patch("asyncio.sleep", side_effect=no_sleep),
            self.assertRaises(asyncio.CancelledError),
        ):
            await client.listen(lambda e: True, report=reports.append)
        self.assertEqual(attempts, 2)
        self.assertEqual(len(reports), 1)
