"""Pure-stdlib Feishu OpenAPI and WebSocket long-connection transport."""

import asyncio
import base64
from contextlib import closing
from dataclasses import dataclass, field
import hashlib
import http.client
import json
import os
from pathlib import Path
import random
import re
import secrets
import ssl
import stat
import struct
import threading
import time
import tomllib
from urllib.parse import parse_qs, urlparse
import uuid


class FeishuError(Exception):
    """Safe to display without exposing credentials, tokens or server bodies."""


class FeishuRejected(FeishuError):
    """The Feishu API explicitly refused the request without delivering it."""

    def __init__(self, message: str, *, code: int | None = None) -> None:
        super().__init__(message)
        self.code = code


MAX_PAYLOAD_BYTES = 28000
_RESPONSE_LIMIT = 4 << 20
_WS_GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
_FRAME_CONTROL = 0
_FRAME_DATA = 1
_TOKEN_EXPIRED_CODES = frozenset((99991661, 99991663))
_TRANSIENT_WS_CODES = frozenset((1, 1000040343))

_ALLOWED_API_HOSTS = frozenset(("open.feishu.cn", "open.larksuite.com"))
_WS_HOST_RE = re.compile(r"(?:[a-z0-9-]+\.)+(?:feishu\.cn|larksuite\.com)")
_APP_ID_RE = re.compile(r"[A-Za-z0-9_-]{4,64}")
_SECRET_RE = re.compile(r"[!-~]{8,256}")
_CHAT_ID_RE = re.compile(r"oc_[A-Za-z0-9_-]{1,128}")
_OPEN_ID_RE = re.compile(r"ou_[A-Za-z0-9_-]{1,128}")
_MESSAGE_ID_RE = re.compile(r"om_[A-Za-z0-9_-]{1,128}")
_THREAD_ID_RE = re.compile(r"omt_[A-Za-z0-9_-]{1,128}")
_MENTION_TOKEN_RE = re.compile(r"@_user_\d+")


def _unique_fields(pairs):
    fields = dict(pairs)
    if len(fields) != len(pairs):
        raise FeishuError("飞书响应含重复字段。")
    return fields


def _read_private_file(path: Path, *, limit: int = 65536) -> bytes:
    try:
        fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as stream:
            info = os.fstat(fd)
            if (not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid()
                    or info.st_mode & 0o077):
                raise FeishuError("飞书配置文件必须是仅当前用户可访问的普通文件。")
            raw = stream.read(limit + 1)
            if len(raw) > limit:
                raise FeishuError("飞书配置文件过大。")
            return raw
    except FeishuError:
        raise
    except OSError:
        raise FeishuError("无法读取飞书私有配置文件。") from None


def _read_secret_file(path_text: str) -> str:
    if not isinstance(path_text, str) or not path_text.startswith("/"):
        raise FeishuError("app_secret_file 必须是绝对路径。")
    raw = _read_private_file(Path(path_text), limit=4096)
    try:
        lines = [line.strip() for line in raw.decode("utf-8").splitlines() if line.strip()]
    except UnicodeDecodeError:
        raise FeishuError("飞书密钥文件编码无效。") from None
    if len(lines) != 1 or not _SECRET_RE.fullmatch(lines[0]):
        raise FeishuError("飞书密钥文件必须只包含一行有效密钥。")
    return lines[0]


def message_id(value) -> str:
    if isinstance(value, str) and _MESSAGE_ID_RE.fullmatch(value):
        return value
    raise FeishuError("无效的飞书消息 ID。")


def _format_styled(text: str, elem: dict) -> str | None:
    if "style" not in elem:
        return text
    style = elem["style"]
    if not isinstance(style, list) or not all(isinstance(s, str) for s in style):
        return None
    if "lineThrough" in style:
        return f"~~{text}~~"
    return text


def extract_text(
    msg_type: str,
    raw_content: str,
    *,
    mentions: list | None = None,
    bot_open_id: str | None = None,
) -> str | None:
    """Extract complete user text from Feishu text or text-only post content.

    Rejects posts containing non-text elements (such as images or media) or
    unresolvable mentions so the agent never acts on a silently altered prompt.
    Preserves non-bot @mentions, link hrefs, and strikethrough formatting.
    """
    if not isinstance(msg_type, str) or not isinstance(raw_content, str):
        return None
    try:
        data = json.loads(raw_content)
    except (ValueError, RecursionError):
        return None
    if not isinstance(data, dict):
        return None
    if msg_type == "text":
        raw = data.get("text")
        if not isinstance(raw, str):
            return None
        mention_map: dict[str, str] = {}
        if mentions is not None:
            if not isinstance(mentions, list):
                return None
            for entry in mentions:
                if not isinstance(entry, dict):
                    return None
                key = entry.get("key")
                if not isinstance(key, str) or not _MENTION_TOKEN_RE.fullmatch(key):
                    return None
                if key in mention_map:
                    return None
                entry_id = entry.get("id")
                open_id = entry_id.get("open_id") if isinstance(entry_id, dict) else None
                name = entry.get("name")
                if bot_open_id and open_id == bot_open_id:
                    mention_map[key] = ""
                elif isinstance(name, str) and name.strip():
                    mention_map[key] = f"@{name.strip()}"
                else:
                    return None
        unresolved = False

        def replace_mention(match: re.Match[str]) -> str:
            nonlocal unresolved
            token = match.group(0)
            if token not in mention_map:
                unresolved = True
                return token
            return mention_map[token]

        text = _MENTION_TOKEN_RE.sub(replace_mention, raw)
        if unresolved:
            return None
        text = text.strip()
    elif msg_type == "post":
        body = data
        if "content" not in body:
            locales = [k for k in ("zh_cn", "en_us", "ja_jp") if isinstance(body.get(k), dict)]
            if len(locales) != 1:
                return None
            body = body[locales[0]]
        parts = []
        title = body.get("title")
        if isinstance(title, str) and title.strip():
            parts.append(title.strip())
        content = body.get("content")
        if not isinstance(content, list):
            return None
        for paragraph in content:
            if not isinstance(paragraph, list):
                return None
            line_parts = []
            for elem in paragraph:
                if not isinstance(elem, dict):
                    return None
                tag = elem.get("tag")
                if tag in ("text", "code_block"):
                    piece = elem.get("text")
                    if not isinstance(piece, str):
                        return None
                    styled = _format_styled(piece, elem) if tag == "text" else piece
                    if styled is None:
                        return None
                    line_parts.append(styled)
                elif tag == "a":
                    piece = elem.get("text")
                    href = elem.get("href")
                    if piece is not None and not isinstance(piece, str):
                        return None
                    if href is not None and not isinstance(href, str):
                        return None
                    label = (piece or "").strip()
                    url = (href or "").strip()
                    if label and url and label != url:
                        rendered = f"{label} ({url})"
                    elif label or url:
                        rendered = label or url
                    else:
                        continue
                    styled = _format_styled(rendered, elem)
                    if styled is None:
                        return None
                    line_parts.append(styled)
                elif tag == "at":
                    uid = elem.get("user_id")
                    uname = elem.get("user_name")
                    if bot_open_id and uid == bot_open_id:
                        continue
                    if isinstance(uname, str) and uname.strip():
                        line_parts.append(f"@{uname.strip()}")
                    elif uid == "all":
                        line_parts.append("@所有人")
                    else:
                        return None
                else:
                    # Reject images, media, stickers, or unknown rich elements.
                    return None
            line = "".join(line_parts).strip()
            if line:
                parts.append(line)
        text = "\n".join(parts).strip()
    else:
        return None
    return text or None


def make_card(title: str, body: str, *, template: str = "blue", note: str | None = None) -> dict:
    elements = [{"tag": "markdown", "content": body}]
    if note:
        elements.append({"tag": "note", "elements": [{"tag": "plain_text", "content": note}]})
    return {
        "config": {"wide_screen_mode": True},
        "header": {
            "template": template,
            "title": {"tag": "plain_text", "content": title},
        },
        "elements": elements,
    }


def build_notice_payload(chat_id: str, title: str, body: str, *, request_uuid: str = "") -> dict:
    card = make_card(title.strip(), body.strip(), template="blue", note="在此话题下回复即可追问原 Paseo 会话")
    return {
        "receive_id": chat_id,
        "msg_type": "interactive",
        "content": json.dumps(card, ensure_ascii=False),
        "uuid": request_uuid or str(uuid.uuid4()),
    }


def build_reply_payload(
    title: str,
    body: str,
    *,
    template: str = "blue",
    note: str | None = None,
    request_uuid: str = "",
) -> dict:
    card = make_card(title.strip(), body.strip(), template=template, note=note)
    return {
        "msg_type": "interactive",
        "content": json.dumps(card, ensure_ascii=False),
        "reply_in_thread": True,
        "uuid": request_uuid or str(uuid.uuid4()),
    }


def payload_bytes(payload: dict) -> int:
    return len(json.dumps(payload, ensure_ascii=False).encode("utf-8"))


# --- Minimal protobuf codec for pbbp2.Frame / pbbp2.Header ---

@dataclass
class ProtoFrame:
    seq_id: int = 0
    log_id: int = 0
    service: int = 0
    method: int = 0
    headers: list[tuple[str, str]] = field(default_factory=list)
    payload_encoding: str = ""
    payload_type: str = ""
    payload: bytes = b""
    log_id_new: str = ""

    def header(self, key: str) -> str | None:
        for k, v in self.headers:
            if k == key:
                return v
        return None


def _encode_varint(value: int) -> bytes:
    if value < 0:
        value &= (1 << 64) - 1
    out = bytearray()
    while True:
        byte = value & 0x7F
        value >>= 7
        if value:
            out.append(byte | 0x80)
        else:
            out.append(byte)
            return bytes(out)


def _decode_varint(buf: bytes, pos: int) -> tuple[int, int]:
    result = 0
    shift = 0
    while pos < len(buf) and shift < 70:
        byte = buf[pos]
        pos += 1
        result |= (byte & 0x7F) << shift
        if not (byte & 0x80):
            return result, pos
        shift += 7
    raise FeishuError("飞书长连接帧格式无效。")


def _to_int32(value: int) -> int:
    value &= 0xFFFFFFFF
    return value - 0x100000000 if value & 0x80000000 else value


def _encode_tag(field_num: int, wire_type: int) -> bytes:
    return _encode_varint((field_num << 3) | wire_type)


def _encode_bytes(field_num: int, data: bytes) -> bytes:
    return _encode_tag(field_num, 2) + _encode_varint(len(data)) + data


def _skip_field(buf: bytes, pos: int, wire_type: int) -> int:
    if wire_type == 0:
        _, pos = _decode_varint(buf, pos)
        return pos
    if wire_type == 1:
        end = pos + 8
    elif wire_type == 2:
        length, pos = _decode_varint(buf, pos)
        end = pos + length
    elif wire_type == 5:
        end = pos + 4
    else:
        raise FeishuError("飞书长连接帧包含未知字段类型。")
    if end > len(buf):
        raise FeishuError("飞书长连接帧截断。")
    return end


def encode_frame(frame: ProtoFrame) -> bytes:
    out = bytearray()
    out.extend(_encode_tag(1, 0) + _encode_varint(frame.seq_id))
    out.extend(_encode_tag(2, 0) + _encode_varint(frame.log_id))
    out.extend(_encode_tag(3, 0) + _encode_varint(frame.service))
    out.extend(_encode_tag(4, 0) + _encode_varint(frame.method))
    for key, val in frame.headers:
        hb = _encode_bytes(1, key.encode("utf-8")) + _encode_bytes(2, val.encode("utf-8"))
        out.extend(_encode_bytes(5, hb))
    if frame.payload_encoding:
        out.extend(_encode_bytes(6, frame.payload_encoding.encode("utf-8")))
    if frame.payload_type:
        out.extend(_encode_bytes(7, frame.payload_type.encode("utf-8")))
    if frame.payload:
        out.extend(_encode_bytes(8, frame.payload))
    if frame.log_id_new:
        out.extend(_encode_bytes(9, frame.log_id_new.encode("utf-8")))
    return bytes(out)


def _decode_header(buf: bytes) -> tuple[str, str]:
    pos = 0
    key = value = ""
    while pos < len(buf):
        tag, pos = _decode_varint(buf, pos)
        field_num, wire_type = tag >> 3, tag & 7
        if field_num in (1, 2) and wire_type == 2:
            length, pos = _decode_varint(buf, pos)
            if pos + length > len(buf):
                raise FeishuError("飞书长连接帧头截断。")
            text = buf[pos : pos + length].decode("utf-8", "replace")
            pos += length
            if field_num == 1:
                key = text
            else:
                value = text
        else:
            pos = _skip_field(buf, pos, wire_type)
    return key, value


def decode_frame(buf: bytes) -> ProtoFrame:
    pos = 0
    frame = ProtoFrame()
    while pos < len(buf):
        tag, pos = _decode_varint(buf, pos)
        field_num, wire_type = tag >> 3, tag & 7
        if field_num == 1 and wire_type == 0:
            frame.seq_id, pos = _decode_varint(buf, pos)
        elif field_num == 2 and wire_type == 0:
            frame.log_id, pos = _decode_varint(buf, pos)
        elif field_num == 3 and wire_type == 0:
            raw, pos = _decode_varint(buf, pos)
            frame.service = _to_int32(raw)
        elif field_num == 4 and wire_type == 0:
            raw, pos = _decode_varint(buf, pos)
            frame.method = _to_int32(raw)
        elif field_num in (5, 6, 7, 8, 9) and wire_type == 2:
            length, pos = _decode_varint(buf, pos)
            if pos + length > len(buf):
                raise FeishuError("飞书长连接帧数据截断。")
            chunk = buf[pos : pos + length]
            pos += length
            if field_num == 5:
                frame.headers.append(_decode_header(chunk))
            elif field_num == 6:
                frame.payload_encoding = chunk.decode("utf-8", "replace")
            elif field_num == 7:
                frame.payload_type = chunk.decode("utf-8", "replace")
            elif field_num == 8:
                frame.payload = chunk
            elif field_num == 9:
                frame.log_id_new = chunk.decode("utf-8", "replace")
        else:
            pos = _skip_field(buf, pos, wire_type)
    return frame


# --- Minimal RFC 6455 client framing over asyncio streams ---

def _ws_mask_frame(opcode: int, payload: bytes) -> bytes:
    mask = os.urandom(4)
    header = bytearray([0x80 | (opcode & 0x0F)])
    length = len(payload)
    if length < 126:
        header.append(0x80 | length)
    elif length < 65536:
        header.append(0x80 | 126)
        header.extend(struct.pack("!H", length))
    else:
        header.append(0x80 | 127)
        header.extend(struct.pack("!Q", length))
    header.extend(mask)
    masked = bytes(b ^ mask[i & 3] for i, b in enumerate(payload))
    return bytes(header) + masked


async def _ws_read_frame(reader: asyncio.StreamReader, timeout: float) -> tuple[bool, int, bytes]:
    head = await asyncio.wait_for(reader.readexactly(2), timeout)
    fin = bool(head[0] & 0x80)
    opcode = head[0] & 0x0F
    masked = bool(head[1] & 0x80)
    length = head[1] & 0x7F
    if length == 126:
        length = struct.unpack("!H", await asyncio.wait_for(reader.readexactly(2), timeout))[0]
    elif length == 127:
        length = struct.unpack("!Q", await asyncio.wait_for(reader.readexactly(8), timeout))[0]
    if length > _RESPONSE_LIMIT:
        raise FeishuError("飞书长连接消息过大。")
    mask = await asyncio.wait_for(reader.readexactly(4), timeout) if masked else None
    payload = await asyncio.wait_for(reader.readexactly(length), timeout) if length else b""
    if mask is not None:
        payload = bytes(b ^ mask[i & 3] for i, b in enumerate(payload))
    return fin, opcode, payload


async def _ws_read_message(
    reader: asyncio.StreamReader, writer: asyncio.StreamWriter, timeout: float
) -> tuple[int, bytes]:
    """Read one complete data message, transparently replying to control pings."""
    opcode_main = None
    chunks = bytearray()
    while True:
        fin, opcode, payload = await _ws_read_frame(reader, timeout)
        if opcode == 8:  # close
            return 8, payload
        if opcode == 9:  # ping -> pong
            writer.write(_ws_mask_frame(10, payload[:125]))
            await writer.drain()
            continue
        if opcode == 10:  # pong
            continue
        if opcode in (1, 2):
            if opcode_main is not None:
                raise FeishuError("飞书长连接分片顺序无效。")
            opcode_main = opcode
        elif opcode == 0:
            if opcode_main is None:
                raise FeishuError("飞书长连接收到孤立分片。")
        else:
            raise FeishuError("飞书长连接收到不支持的帧类型。")
        if len(chunks) + len(payload) > _RESPONSE_LIMIT:
            raise FeishuError("飞书长连接重组消息过大。")
        chunks.extend(payload)
        if fin:
            return opcode_main, bytes(chunks)


class _ChunkAssembler:
    """Reassemble multi-frame Feishu data payloads with bounded memory and TTL."""

    def __init__(self, *, ttl: float = 60.0, max_inflight: int = 64) -> None:
        self._ttl = ttl
        self._max_inflight = max_inflight
        self._entries: dict[str, tuple[float, int, dict[int, bytes]]] = {}

    def add(self, msg_id: str, total: int, seq: int, payload: bytes) -> bytes | None:
        if total <= 1:
            return payload
        if total > 64 or not 0 <= seq < total:
            raise FeishuError("飞书长连接分片元数据无效。")
        now = time.monotonic()
        expired = [k for k, (ts, _, _) in self._entries.items() if now - ts > self._ttl]
        for k in expired:
            del self._entries[k]
        entry = self._entries.get(msg_id)
        if entry is None:
            if len(self._entries) >= self._max_inflight:
                oldest = min(self._entries, key=lambda k: self._entries[k][0])
                del self._entries[oldest]
            entry = (now, total, {})
            self._entries[msg_id] = entry
        _, expected_total, parts = entry
        if expected_total != total:
            del self._entries[msg_id]
            raise FeishuError("飞书长连接分片总数不一致。")
        parts[seq] = payload
        if len(parts) < total:
            return None
        del self._entries[msg_id]
        combined = b"".join(parts[i] for i in range(total))
        if len(combined) > _RESPONSE_LIMIT:
            raise FeishuError("飞书长连接合并消息过大。")
        return combined


@dataclass(frozen=True)
class IncomingMessage:
    mid: str
    chat_id: str
    owner_open_id: str
    root_id: str | None
    parent_id: str | None
    thread_id: str | None
    text: str | None
    unsupported: bool = False

    @property
    def reply_target(self) -> str:
        return self.root_id or self.mid

    @property
    def candidate_refs(self) -> tuple[str, ...]:
        refs = []
        for candidate in (self.parent_id, self.root_id):
            if candidate and candidate not in refs:
                refs.append(candidate)
        return tuple(refs)


class Feishu:
    channel = "feishu"
    channel_label = "飞书"
    max_payload_bytes = MAX_PAYLOAD_BYTES

    def __init__(
        self,
        app_id: str,
        app_secret: str,
        chat_id: str | None,
        owner_open_id: str | None,
        base_url: str = "https://open.feishu.cn",
        *,
        require_target: bool = True,
    ) -> None:
        if not isinstance(app_id, str) or not _APP_ID_RE.fullmatch(app_id):
            raise FeishuError("飞书 app_id 格式无效。")
        if not isinstance(app_secret, str) or not _SECRET_RE.fullmatch(app_secret):
            raise FeishuError("飞书 app_secret 格式无效。")
        if require_target:
            if not isinstance(chat_id, str) or not _CHAT_ID_RE.fullmatch(chat_id):
                raise FeishuError("飞书 chat_id 格式无效（应为 oc_ 开头）。")
            if not isinstance(owner_open_id, str) or not _OPEN_ID_RE.fullmatch(owner_open_id):
                raise FeishuError("飞书 owner_open_id 格式无效（应为 ou_ 开头）。")
        else:
            if chat_id is not None and (not isinstance(chat_id, str) or not _CHAT_ID_RE.fullmatch(chat_id)):
                raise FeishuError("飞书 chat_id 格式无效（应为 oc_ 开头）。")
            if owner_open_id is not None and (
                not isinstance(owner_open_id, str) or not _OPEN_ID_RE.fullmatch(owner_open_id)
            ):
                raise FeishuError("飞书 owner_open_id 格式无效（应为 ou_ 开头）。")
        if not isinstance(base_url, str):
            raise FeishuError("飞书服务地址无效。")
        parsed = urlparse(base_url)
        if (parsed.scheme != "https" or parsed.hostname not in _ALLOWED_API_HOSTS
                or parsed.port not in (None, 443) or parsed.username or parsed.password
                or parsed.query or parsed.fragment or parsed.path not in ("", "/")):
            raise FeishuError("飞书服务地址仅支持 https://open.feishu.cn 或 https://open.larksuite.com。")

        self._app_id = app_id
        self._app_secret = app_secret
        self._host = parsed.hostname
        self.chat_id = chat_id
        self.owner = owner_open_id
        self.binding = hashlib.sha256(
            f"feishu\0{app_id}\0{chat_id or ''}\0{owner_open_id or ''}".encode()
        ).hexdigest()
        self._token_lock = threading.Lock()
        self._token: str | None = None
        self._token_expires: float = 0.0

    def __repr__(self) -> str:
        return f"Feishu(host={self._host!r}, chat_id={self.chat_id!r}, owner={self.owner!r})"

    @classmethod
    def from_config(cls, path: Path, *, require_target: bool = True) -> "Feishu":
        raw = _read_private_file(path)
        try:
            doc = tomllib.loads(raw.decode("utf-8"))
        except (UnicodeDecodeError, ValueError, RecursionError):
            raise FeishuError("无法解析飞书 TOML 配置文件。") from None
        if not isinstance(doc, dict) or set(doc.keys()) != {"feishu"}:
            raise FeishuError("飞书配置文件必须仅包含 [feishu] 表。")
        opts = doc["feishu"]
        if not isinstance(opts, dict):
            raise FeishuError("[feishu] 必须是一个表。")
        allowed_keys = {"app_id", "app_secret", "app_secret_file", "chat_id", "owner_open_id", "base_url"}
        if opts.keys() - allowed_keys:
            raise FeishuError("[feishu] 包含未知配置项。")
        has_inline = "app_secret" in opts
        has_file = "app_secret_file" in opts
        if has_inline == has_file:
            raise FeishuError("[feishu] 必须且只能提供 app_secret 或 app_secret_file 之一。")
        secret = _read_secret_file(opts["app_secret_file"]) if has_file else opts["app_secret"]
        return cls(
            opts.get("app_id"),
            secret,
            opts.get("chat_id"),
            opts.get("owner_open_id"),
            opts.get("base_url", "https://open.feishu.cn"),
            require_target=require_target,
        )

    def _http_json(self, method: str, path: str, payload: dict, *, headers: dict | None = None, timeout: int = 15) -> dict:
        req_headers = {"Content-Type": "application/json; charset=utf-8"}
        if headers:
            req_headers.update(headers)
        try:
            body = json.dumps(payload, ensure_ascii=False).encode("utf-8")
            with closing(http.client.HTTPSConnection(self._host, timeout=timeout)) as conn:
                conn.request(method, path, body, req_headers)
                response = conn.getresponse()
                raw = response.read(_RESPONSE_LIMIT + 1)
                if len(raw) > _RESPONSE_LIMIT:
                    raise FeishuError("飞书响应过大。")
                if response.length:
                    raise FeishuError("飞书响应不完整。")
                status = response.status
        except FeishuError:
            raise
        except (OSError, http.client.HTTPException, ValueError, RecursionError):
            raise FeishuError("无法确认飞书请求结果。") from None

        try:
            data = json.loads(raw, object_pairs_hook=_unique_fields)
        except (ValueError, RecursionError):
            data = None
        if status != 200:
            if isinstance(data, dict) and type(data.get("code")) is int and data["code"] != 0:
                if status in (400, 401, 403, 404):
                    raise FeishuRejected(f"飞书接口拒绝请求（code={data['code']}）。", code=data["code"])
            raise FeishuError(f"飞书请求未成功（HTTP {status}）。")
        if not isinstance(data, dict):
            raise FeishuError("飞书响应格式无效。")
        return data

    def _get_token(self, *, force_refresh: bool = False) -> str:
        with self._token_lock:
            now = time.monotonic()
            if not force_refresh and self._token and now < self._token_expires:
                return self._token
            data = self._http_json(
                "POST",
                "/open-apis/auth/v3/tenant_access_token/internal",
                {"app_id": self._app_id, "app_secret": self._app_secret},
                timeout=12,
            )
            code = data.get("code")
            if code != 0:
                if type(code) is int:
                    raise FeishuRejected(f"飞书应用鉴权失败（code={code}）。", code=code)
                raise FeishuError("飞书应用鉴权返回异常。")
            token = data.get("tenant_access_token")
            expire = data.get("expire")
            if not isinstance(token, str) or not token or type(expire) is not int or expire <= 0:
                raise FeishuError("飞书返回的访问令牌无效。")
            self._token = token
            self._token_expires = now + max(60, expire - 300)
            return token

    def _send_api(self, path: str, payload: dict) -> str:
        for attempt in range(2):
            token = self._get_token(force_refresh=attempt > 0)
            try:
                data = self._http_json(
                    "POST",
                    path,
                    payload,
                    headers={"Authorization": "Bearer " + token},
                    timeout=15,
                )
            except FeishuRejected as error:
                if error.code in _TOKEN_EXPIRED_CODES and attempt == 0:
                    continue
                raise
            except FeishuError:
                raise FeishuError("无法确认飞书发送结果，请勿自动重发。") from None

            code = data.get("code")
            inner = data.get("data")
            returned_mid = inner.get("message_id") if isinstance(inner, dict) else None
            if code == 0:
                try:
                    return message_id(returned_mid)
                except FeishuError:
                    raise FeishuError("无法确认飞书发送结果，请勿自动重发。") from None
            if type(code) is int and code in _TOKEN_EXPIRED_CODES and not returned_mid and attempt == 0:
                continue
            if type(code) is int and not returned_mid:
                raise FeishuRejected(f"飞书接口拒绝发送（code={code}）。", code=code)
            raise FeishuError("无法确认飞书发送结果，请勿自动重发。")
        raise FeishuError("无法确认飞书发送结果，请勿自动重发。")

    def send_notice(self, title: str, body: str) -> str:
        """Send a top-level topic card to the configured chat_id."""
        if not self.chat_id:
            raise FeishuError("未配置飞书目标群 chat_id。")
        if not isinstance(title, str) or not title.strip() or not isinstance(body, str) or not body.strip():
            raise FeishuError("飞书通知标题或正文无效。")
        payload = build_notice_payload(self.chat_id, title, body)
        if payload_bytes(payload) > self.max_payload_bytes:
            raise FeishuRejected(f"飞书通知卡片超过体积上限（{self.max_payload_bytes} 字节），请缩短内容。")
        return self._send_api("/open-apis/im/v1/messages?receive_id_type=chat_id", payload)

    def reply_card(self, target_mid: str, title: str, body: str, *, template: str = "blue", note: str | None = None) -> str:
        """Reply inside the topic thread of target_mid with an interactive card."""
        target = message_id(target_mid)
        if not isinstance(title, str) or not title.strip() or not isinstance(body, str) or not body.strip():
            raise FeishuError("飞书回复标题或正文无效。")
        payload = build_reply_payload(title, body, template=template, note=note)
        if payload_bytes(payload) > self.max_payload_bytes:
            raise FeishuRejected(f"飞书回复卡片超过体积上限（{self.max_payload_bytes} 字节），请缩短内容。")
        return self._send_api(f"/open-apis/im/v1/messages/{target}/reply", payload)

    def fetch_ws_endpoint(self) -> tuple[str, int, dict]:
        """Request a WebSocket endpoint URL and ClientConfig from Feishu."""
        try:
            data = self._http_json(
                "POST",
                "/callback/ws/endpoint",
                {"AppID": self._app_id, "AppSecret": self._app_secret},
                headers={"locale": "zh"},
                timeout=15,
            )
        except FeishuRejected as error:
            if error.code in _TRANSIENT_WS_CODES:
                raise FeishuError(f"飞书长连接服务暂时繁忙（code={error.code}）。") from None
            raise
        code = data.get("code")
        if code != 0:
            if type(code) is int and code in _TRANSIENT_WS_CODES:
                raise FeishuError(f"飞书长连接服务暂时繁忙（code={code}）。")
            if type(code) is int:
                raise FeishuRejected(f"获取飞书长连接地址被拒绝（code={code}）。", code=code)
            raise FeishuError("获取飞书长连接地址失败。")
        info = data.get("data")
        if not isinstance(info, dict):
            raise FeishuError("飞书长连接响应缺少数据。")
        url = info.get("URL")
        if not isinstance(url, str) or not url:
            raise FeishuError("飞书长连接响应缺少 URL。")
        parsed = urlparse(url)
        if (parsed.scheme != "wss" or not parsed.hostname
                or not _WS_HOST_RE.fullmatch(parsed.hostname)):
            raise FeishuError("飞书返回的长连接地址不受信任。")
        qs = parse_qs(parsed.query)
        try:
            service_id = int(qs["service_id"][0])
        except (KeyError, IndexError, ValueError):
            raise FeishuError("飞书长连接地址缺少有效 service_id。") from None
        cfg = info.get("ClientConfig")
        return url, service_id, cfg if isinstance(cfg, dict) else {}

    def parse_event(self, payload: dict, *, filter_target: bool = True) -> IncomingMessage | None:
        """Parse an im.message.receive_v1 event dict. Returns None when ignored."""
        if not isinstance(payload, dict):
            return None
        header = payload.get("header")
        if not isinstance(header, dict) or header.get("event_type") != "im.message.receive_v1":
            return None
        event = payload.get("event")
        if not isinstance(event, dict):
            return None
        sender = event.get("sender")
        message = event.get("message")
        if not isinstance(sender, dict) or not isinstance(message, dict):
            return None
        if sender.get("sender_type") != "user":
            return None
        sender_id = sender.get("sender_id")
        if not isinstance(sender_id, dict):
            return None
        open_id = sender_id.get("open_id")
        chat_id = message.get("chat_id")
        mid = message.get("message_id")
        if (not isinstance(open_id, str) or not _OPEN_ID_RE.fullmatch(open_id)
                or not isinstance(chat_id, str) or not _CHAT_ID_RE.fullmatch(chat_id)
                or not isinstance(mid, str) or not _MESSAGE_ID_RE.fullmatch(mid)):
            return None
        if filter_target and (open_id != self.owner or chat_id != self.chat_id):
            return None

        root_id = message.get("root_id")
        if not (isinstance(root_id, str) and _MESSAGE_ID_RE.fullmatch(root_id)):
            root_id = None
        parent_id = message.get("parent_id")
        if not (isinstance(parent_id, str) and _MESSAGE_ID_RE.fullmatch(parent_id)):
            parent_id = None
        thread_id = message.get("thread_id")
        if not (isinstance(thread_id, str) and _THREAD_ID_RE.fullmatch(thread_id)):
            thread_id = None

        msg_type = message.get("message_type")
        content = message.get("content")
        mentions = message.get("mentions")
        text = extract_text(msg_type, content, mentions=mentions)
        unsupported = text is None and msg_type not in ("text", "post")
        return IncomingMessage(
            mid=mid,
            chat_id=chat_id,
            owner_open_id=open_id,
            root_id=root_id,
            parent_id=parent_id,
            thread_id=thread_id,
            text=text,
            unsupported=unsupported,
        )

    async def _open_ws(self, url: str) -> tuple[asyncio.StreamReader, asyncio.StreamWriter]:
        parsed = urlparse(url)
        host = parsed.hostname
        port = parsed.port or 443
        target = parsed.path or "/"
        if parsed.query:
            target += "?" + parsed.query
        ssl_ctx = ssl.create_default_context()
        reader, writer = await asyncio.wait_for(
            asyncio.open_connection(host, port, ssl=ssl_ctx, server_hostname=host),
            timeout=15,
        )
        try:
            key = base64.b64encode(secrets.token_bytes(16)).decode("ascii")
            host_header = host if port == 443 else f"{host}:{port}"
            req = (
                f"GET {target} HTTP/1.1\r\n"
                f"Host: {host_header}\r\n"
                "Upgrade: websocket\r\n"
                "Connection: Upgrade\r\n"
                f"Sec-WebSocket-Key: {key}\r\n"
                "Sec-WebSocket-Version: 13\r\n\r\n"
            )
            writer.write(req.encode("ascii"))
            await asyncio.wait_for(writer.drain(), timeout=10)
            head = await asyncio.wait_for(reader.readuntil(b"\r\n\r\n"), timeout=15)
            lines = head.decode("iso-8859-1").split("\r\n")
            if not lines or " 101 " not in lines[0]:
                raise FeishuError("飞书长连接握手被拒绝。")
            resp_headers = {}
            for line in lines[1:]:
                if ":" in line:
                    k, v = line.split(":", 1)
                    resp_headers[k.strip().lower()] = v.strip()
            expected = base64.b64encode(
                hashlib.sha1((key + _WS_GUID).encode("ascii")).digest()
            ).decode("ascii")
            if resp_headers.get("sec-websocket-accept") != expected:
                raise FeishuError("飞书长连接握手校验失败。")
            return reader, writer
        except BaseException:
            writer.close()
            try:
                await writer.wait_closed()
            except OSError:
                pass
            raise

    async def listen_once(self, on_event, *, stop_after_event: bool = False, on_connected=None) -> None:
        """Connect once to Feishu WS and dispatch events until closed or stopped."""
        url, service_id, cfg = await asyncio.to_thread(self.fetch_ws_endpoint)
        ping_interval = max(15, min(300, int(cfg.get("PingInterval", 90))))
        reader, writer = await self._open_ws(url)
        if on_connected is not None:
            on_connected()
        assembler = _ChunkAssembler()
        write_lock = asyncio.Lock()

        async def send_proto(frame: ProtoFrame) -> None:
            raw = encode_frame(frame)
            async with write_lock:
                writer.write(_ws_mask_frame(2, raw))
                await writer.drain()

        async def ping_loop() -> None:
            while True:
                await asyncio.sleep(ping_interval)
                ping = ProtoFrame(
                    seq_id=0, log_id=0, service=service_id, method=_FRAME_CONTROL,
                    headers=[("type", "ping")],
                )
                await send_proto(ping)

        ping_task = asyncio.create_task(ping_loop())
        try:
            while True:
                opcode, raw = await _ws_read_message(reader, writer, timeout=ping_interval * 2 + 30)
                if opcode == 8:
                    return
                if opcode != 2:
                    continue
                frame = decode_frame(raw)
                if frame.method == _FRAME_CONTROL:
                    if frame.header("type") == "pong" and frame.payload:
                        try:
                            new_cfg = json.loads(frame.payload.decode("utf-8"))
                            if isinstance(new_cfg, dict) and isinstance(new_cfg.get("PingInterval"), int):
                                ping_interval = max(15, min(300, new_cfg["PingInterval"]))
                        except (ValueError, UnicodeDecodeError):
                            pass
                    continue
                if frame.method != _FRAME_DATA:
                    continue
                kind = frame.header("type")
                if kind != "event":
                    continue
                msg_key = frame.header("message_id") or str(frame.seq_id)
                try:
                    total = int(frame.header("sum") or "1")
                    seq = int(frame.header("seq") or "0")
                except ValueError:
                    continue
                combined = assembler.add(msg_key, total, seq, frame.payload)
                if combined is None:
                    continue

                started = time.monotonic()
                ack_code = 200
                handled = False
                try:
                    payload = json.loads(combined.decode("utf-8"))
                    result = on_event(payload)
                    if asyncio.iscoroutine(result):
                        result = await result
                    handled = bool(result)
                except Exception:
                    ack_code = 500
                elapsed_ms = int((time.monotonic() - started) * 1000)
                ack = ProtoFrame(
                    seq_id=frame.seq_id,
                    log_id=frame.log_id,
                    service=frame.service,
                    method=frame.method,
                    headers=[*frame.headers, ("biz_rt", str(elapsed_ms))],
                    payload_encoding=frame.payload_encoding,
                    payload_type=frame.payload_type,
                    payload=json.dumps({"code": ack_code}).encode("utf-8"),
                    log_id_new=frame.log_id_new,
                )
                await send_proto(ack)
                if stop_after_event and handled:
                    return
        finally:
            ping_task.cancel()
            await asyncio.gather(ping_task, return_exceptions=True)
            writer.close()
            try:
                await writer.wait_closed()
            except OSError:
                pass

    async def listen(self, on_event, *, report=None) -> None:
        """Maintain a persistent Feishu WebSocket connection with backoff reconnect."""
        delay = 5.0
        while True:
            started = time.monotonic()
            try:
                await self.listen_once(on_event)
            except FeishuRejected as error:
                if report:
                    report(str(error))
                raise
            except (FeishuError, OSError, TimeoutError, asyncio.IncompleteReadError):
                if report:
                    report("飞书长连接中断，稍后重连。")
            if time.monotonic() - started > 60:
                delay = 5.0
            jitter = random.uniform(0, min(5.0, delay))
            await asyncio.sleep(delay + jitter)
            delay = min(60.0, delay * 2)
