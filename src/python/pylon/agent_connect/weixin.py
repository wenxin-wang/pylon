"""Text-only iLink transport for one cc-connect Weixin binding."""

import base64
from contextlib import closing
import hashlib
import http.client
import json
import os
from pathlib import Path
import re
import secrets
import stat
import tomllib


class WeixinError(Exception):
    """Safe to display without exposing request, response or configuration data."""


class Rejected(WeixinError):
    """The request was explicitly refused, with no successful receipt."""


# Conservative text budget used by cc-connect 1.5.5, not an iLink guarantee.
MAX_TEXT = 3800


def message_id(value) -> str:
    # iLink IDs can exceed the range of exact floating-point integers.
    if type(value) is int and value > 0:
        try:
            return str(value)
        except ValueError:
            raise WeixinError("微信消息 ID 过长。") from None
    if isinstance(value, str) and re.fullmatch(r"[1-9][0-9]*", value):
        return value
    raise WeixinError("无效的微信消息 ID。")


def quoted_text(items) -> tuple[str, str]:
    match items:
        case [{"type": kind, "text_item": {"text": str(text)}, "ref_msg": dict(ref)}]:
            inner = ref.get("message_item")
        case _:
            raise WeixinError("请引用一条调研通知或回答，用文字追问。")
    if type(kind) is not int or kind != 1 or not text.strip():
        raise WeixinError("只支持文字追问。")
    if inner is not None and not isinstance(inner, dict):
        raise WeixinError("微信引用格式无效。")
    ids = {message_id(v) for v in ((inner or {}).get("msg_id"), ref.get("svr_id"))
           if v is not None}
    if len(ids) != 1:
        raise WeixinError("无法确定引用的是哪一条消息。")
    return ids.pop(), text.strip()


def _unique_fields(pairs):
    # Never let a second message_id or ret silently replace the first.
    fields = dict(pairs)
    if len(fields) != len(pairs):
        raise WeixinError("微信响应含重复字段。")
    return fields


class Weixin:
    channel = "weixin"
    channel_label = "微信"
    max_text = MAX_TEXT

    def __init__(self, account: str, owner: str, token: str, base: str):
        for identity in (account, owner):
            if not re.fullmatch(r"[A-Za-z0-9_.@+-]+", identity):
                raise WeixinError("微信配置需要唯一的账号和绑定者。")
        if not re.fullmatch(r"[!-~]+", token):
            raise WeixinError("微信登录凭据无效。")
        url = re.fullmatch(r"https://((?:[a-z0-9-]+\.)+weixin\.qq\.com)(?::443)?"
                           r"(/[A-Za-z0-9_./-]*)?", base)
        if not url:
            raise WeixinError("微信服务地址无效。")
        self._host = url[1]
        self._path = (url[2] or "").rstrip("/") + "/ilink/bot/"
        self._token = token
        self.owner = owner
        self.binding = hashlib.sha256(f"{account}\0{owner}".encode()).hexdigest()

    @classmethod
    def from_config(cls, path: Path) -> "Weixin":
        try:
            fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
            with os.fdopen(fd, "rb") as stream:
                info = os.fstat(fd)
                if (not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid()
                        or info.st_mode & 0o077):
                    raise WeixinError("微信配置必须是仅当前用户可访问的普通文件。")
                project, = tomllib.load(stream)["projects"]
            platform, = project["platforms"]
            if platform["type"] != "weixin":
                raise WeixinError("需要单个微信平台。")
            opts = platform["options"]
            return cls(opts["account_id"], opts["allow_from"], opts["token"],
                       opts.get("base_url", "https://ilinkai.weixin.qq.com"))
        except (OSError, ValueError, TypeError, KeyError, RecursionError):
            raise WeixinError("无法读取单项目、单微信平台的 cc-connect 配置。") from None

    def _call(self, method, **fields):
        headers = {
            "AuthorizationType": "ilink_bot_token",
            "Authorization": "Bearer " + self._token,
            "X-WECHAT-UIN": base64.b64encode(str(secrets.randbits(32)).encode()).decode(),
            "Content-Type": "application/json",
        }
        fields["base_info"] = {"channel_version": "cc-connect-weixin/1.0"}
        timeout = 45 if method == "getupdates" else 12
        try:
            body = json.dumps(fields, ensure_ascii=False).encode()
            with closing(http.client.HTTPSConnection(self._host, timeout=timeout)) as conn:
                conn.request("POST", self._path + method, body, headers)
                response = conn.getresponse()
                if response.status != 200:
                    raise WeixinError("微信请求未成功。")
                limit = 4 << 20
                raw = response.read(limit + 1)
                if len(raw) > limit:
                    raise WeixinError("微信响应过大。")
                # A bounded read can return early without raising IncompleteRead.
                if response.length:
                    raise WeixinError("微信响应不完整。")
            data = json.loads(raw, object_pairs_hook=_unique_fields)
        except (OSError, http.client.HTTPException, ValueError, RecursionError):
            raise WeixinError("无法确认微信请求结果。") from None
        if not isinstance(data, dict):
            raise WeixinError("微信响应格式无效。")
        for key in ("ret", "errcode"):
            code = data.get(key, 0)
            if (type(code) in (int, str) and re.fullmatch(r"-?[0-9]{1,9}", str(code))
                    and int(code) != 0 and not data.get("message_id")):
                raise Rejected(f"微信接口拒绝请求（{key}={code}）。")
            if type(code) not in (int, str) or code not in (0, "0"):
                raise WeixinError("微信接口返回错误。")
        return data

    def poll(self, cursor: str) -> tuple[str, list[dict]]:
        data = self._call("getupdates", get_updates_buf=cursor)
        updated = data.get("get_updates_buf", "")
        messages = data.get("msgs", [])
        if (not isinstance(updated, str) or not isinstance(messages, list)
                or not all(isinstance(m, dict) for m in messages)):
            raise WeixinError("微信收件响应无效。")
        return updated or cursor, messages

    def send(self, text: str, context: str) -> str:
        """Send once. An error may mean delivery without a usable receipt."""
        if not isinstance(text, str) or not text.strip() or not isinstance(context, str):
            raise WeixinError("微信文字或上下文无效。")
        if len(text) > MAX_TEXT:
            raise Rejected("微信通知超过 3800 字，请缩短内容。")
        msg = {
            "from_user_id": "", "to_user_id": self.owner,
            "client_id": "pylon-" + secrets.token_hex(12),
            "message_type": 2, "message_state": 2,
            "item_list": [{"type": 1, "text_item": {"text": text}}],
        }
        if context:
            msg["context_token"] = context
        try:
            data = self._call("sendmessage", msg=msg)
            return message_id(data.get("message_id"))
        except Rejected:
            raise
        except WeixinError:
            raise WeixinError("无法确认微信发送结果，请勿自动重发。") from None
