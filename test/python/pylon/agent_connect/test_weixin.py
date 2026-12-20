"""Synthetic cc-connect files and iLink responses only."""

import base64
import http.client
import io
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from pylon.agent_connect.weixin import Rejected, Weixin, WeixinError, message_id, quoted_text


CONFIG = """
[[projects]]
name = "demo"
[[projects.platforms]]
type = "weixin"
[projects.platforms.options]
account_id = "test-bot@im.bot"
allow_from = "test-owner@im.wechat"
token = "synthetic"
"""
MID = 9007199254740993


class WeixinTestCase(unittest.TestCase):
    def setUp(self):
        root = self.enterContext(tempfile.TemporaryDirectory())
        self.path = Path(root) / "config.toml"
        self.path.touch(mode=0o600)

    def load(self, content=CONFIG):
        self.path.write_text(content)
        return Weixin.from_config(self.path)


class ConfigTest(WeixinTestCase):
    def test_binding_follows_account_and_owner_across_token_changes(self):
        client = self.load()
        self.assertEqual(client.owner, "test-owner@im.wechat")
        binding = client.binding
        self.assertNotIn("synthetic", repr(client))
        self.assertRegex(binding, r"^[0-9a-f]{64}$")
        self.assertEqual(binding, self.load(CONFIG.replace("synthetic", "changed")).binding)
        for part in ("test-bot", "test-owner"):
            self.assertNotEqual(binding, self.load(CONFIG.replace(part, "other")).binding)

    def test_private_regular_file(self):
        self.load()
        with patch("os.getuid", return_value=os.getuid() + 1), self.assertRaises(WeixinError):
            Weixin.from_config(self.path)
        link = self.path.with_name("link")
        link.symlink_to(self.path)
        with self.assertRaises(WeixinError):
            Weixin.from_config(link)
        for mode in (0o640, 0o602):
            self.path.chmod(mode)
            with self.assertRaises(WeixinError):
                Weixin.from_config(self.path)

    def test_requires_one_project_platform_account_and_sender(self):
        for content in (
            CONFIG * 2, CONFIG + "[[projects.platforms]]", CONFIG.replace("weixin", "other"),
            CONFIG.replace("account_id", "other"), CONFIG.replace("allow_from", "other"),
            CONFIG.replace("synthetic", ""), CONFIG + "synthetic = [",
            CONFIG.replace('"synthetic"', '42'), CONFIG.replace('"test-owner@im.wechat"', '[]'),
            *(CONFIG.replace("test-owner@im.wechat", v)
              for v in ("", "*", "one,two", "one two", "one;two", "one*")),
        ):
            with self.subTest(), self.assertRaises(WeixinError) as error:
                self.load(content)
            self.assertNotIn("synthetic", str(error.exception))

    def test_only_weixin_https(self):
        for base in ("http://api.weixin.qq.com", "https://notweixin.qq.com",
                     "https://api.weixin.qq.com.example.org", "https://api.weixin.qq.com:8080",
                     "https://user@api.weixin.qq.com", "https://api.weixin.qq.com/?q=1",
                     "https://api.weixin.qq.com/#fragment"):
            with self.subTest(base=base), self.assertRaises(WeixinError):
                self.load(CONFIG + f'base_url = "{base}"')


class TransportTest(WeixinTestCase):
    def setUp(self):
        super().setUp()
        self.https = self.enterContext(patch("http.client.HTTPSConnection"))
        self.conn = self.https.return_value
        self.response = self.conn.getresponse.return_value
        self.response.status = 200
        self.response.length = 0
        self.client = self.load()

    def test_poll_preserves_raw_messages_and_progress(self):
        messages = [{"from_user_id": "other", "message_id": MID}, {"group_id": "group"}]
        self.response.read.return_value = json.dumps({
            "ret": 0, "msgs": messages, "get_updates_buf": "next",
        }).encode()
        self.assertEqual(self.client.poll("old"), ("next", messages))
        self.https.assert_called_once_with("ilinkai.weixin.qq.com", timeout=45)
        method, path, body, headers = self.conn.request.call_args.args
        self.assertEqual((method, path), ("POST", "/ilink/bot/getupdates"))
        self.assertEqual(json.loads(body)["get_updates_buf"], "old")
        self.assertIn("channel_version", json.loads(body)["base_info"])
        self.assertEqual(headers["AuthorizationType"], "ilink_bot_token")
        self.assertEqual(headers["Authorization"], "Bearer synthetic")
        self.assertIn(int(base64.b64decode(headers["X-WECHAT-UIN"])), range(2**32))
        self.conn.close.assert_called_once()
        for empty in (b'{"ret":0}', b'{"get_updates_buf":"","msgs":[]}'):
            self.response.read.return_value = empty
            self.assertEqual(self.client.poll("next"), ("next", []))

    def test_bad_poll_does_not_return_cursor(self):
        for raw in (b'{"get_updates_buf":1}', b'{"msgs":{}}', b'{"msgs":[1]}',
                    b'{"ret":-14}', b'{"errcode":-1}', b'[]', b'{}' + b' ' * (4 << 20)):
            self.response.read.return_value = raw
            with self.assertRaises(WeixinError):
                self.client.poll("")
        self.conn.getresponse.side_effect = TimeoutError("synthetic")
        with self.assertRaises(WeixinError) as error:
            self.client.poll("")
        self.assertNotIn("synthetic", str(error.exception))

    def test_text_sent_to_owner_with_unique_client_id(self):
        client = self.load(CONFIG + 'base_url = "https://api.weixin.qq.com:443/root/"')
        self.response.read.return_value = json.dumps({"message_id": MID}).encode()
        self.assertEqual(client.send("你好", "ctx"), str(MID))
        self.https.assert_called_once_with("api.weixin.qq.com", timeout=12)
        method, path, body, _ = self.conn.request.call_args.args
        self.assertEqual((method, path), ("POST", "/root/ilink/bot/sendmessage"))
        msg = json.loads(body)["msg"]
        first = msg.pop("client_id")
        self.assertEqual(msg, {
            "from_user_id": "", "to_user_id": client.owner, "context_token": "ctx",
            "message_type": 2, "message_state": 2,
            "item_list": [{"type": 1, "text_item": {"text": "你好"}}],
        })
        self.response.read.return_value = b'{"message_id":"2"}'
        self.assertEqual(client.send("通知", ""), "2")
        second = json.loads(self.conn.request.call_args.args[2])["msg"]
        self.assertNotEqual(first, second["client_id"])
        self.assertNotIn("context_token", second)

    def test_explicit_refusal_is_distinct_from_unknown_delivery(self):
        self.response.read.return_value = b'{"ret":-2,"errmsg":"synthetic"}'
        with self.assertRaisesRegex(Rejected, "ret=-2") as caught:
            self.client.send("通知", "ctx")
        self.assertNotIn("synthetic", str(caught.exception))
        self.conn.request.assert_called_once()

    def test_no_redirect_retry_or_error_details(self):
        for status, raw in (
            (307, b'{"message_id":"1"}'), (500, b'synthetic'), (200, b'synthetic'),
            (200, b'{"ret":0,"client_id":"1"}'), (200, b'{"message_id":1.0}'),
            (200, b'{"message_id":1,"message_id":2}'), (200, b'{"ret":1,"ret":0,"message_id":1}'),
            (200, b'{"errcode":1,"errmsg":"synthetic","message_id":2}'),
            (200, TimeoutError("synthetic")), (200, http.client.BadStatusLine("synthetic")),
        ):
            self.https.reset_mock()
            self.response.status = status
            self.response.read.side_effect = [raw]
            with self.subTest(), self.assertRaisesRegex(WeixinError, "无法确认") as error:
                self.client.send("synthetic", "synthetic")
            self.assertNotIn("synthetic", str(error.exception))
            self.https.assert_called_once()
            self.conn.request.assert_called_once()
            self.conn.close.assert_called_once()

    def test_truncated_response_even_if_json_looks_complete(self):
        self.conn.makefile.return_value = io.BytesIO(
            b'HTTP/1.1 200 OK\r\nContent-Length: 22\r\n\r\n{"message_id":5}')
        response = http.client.HTTPResponse(self.conn)
        response.begin()
        self.conn.getresponse.return_value = response
        with self.assertRaises(WeixinError):
            self.client.send("通知", "ctx")
        self.conn.request.assert_called_once()


class QuoteTest(unittest.TestCase):
    def test_exact_decimal(self):
        for value in (MID, str(MID)):
            self.assertEqual(message_id(value), str(MID))
        for value in (None, 0, -1, 1.0, True, False, "", "01", "0", "+1", " 1", "1\n", "１"):
            with self.subTest(value=value), self.assertRaises(WeixinError):
                message_id(value)

    def test_one_unambiguous_quote(self):
        item = {"type": 1, "text_item": {"text": "  问题\n"}}
        inner = {"message_item": {"msg_id": str(MID)}}
        outer = {"svr_id": MID}
        for ref in (inner, outer, inner | outer):
            self.assertEqual(quoted_text([dict(item, ref_msg=ref)]), (str(MID), "问题"))
        valid = dict(item, ref_msg=inner)
        for items in (
            None, [], [None], [item], [valid, valid], [dict(valid, type=2)],
            [dict(valid, type=True)], [dict(valid, text_item={"text": " "})],
            [dict(valid, text_item={"text": 1})], [dict(valid, ref_msg=[])],
            [dict(item, ref_msg=inner | {"svr_id": 3})],
            [dict(item, ref_msg=inner | {"svr_id": 1.0})],
        ):
            with self.subTest(items=items), self.assertRaises(WeixinError):
                quoted_text(items)
