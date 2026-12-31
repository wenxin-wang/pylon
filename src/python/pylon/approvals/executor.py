"""Execute an approved cross-box handoff on the target box's Paseo daemon."""

import base64
import json
import os
import socket
import stat
import struct
import time
import uuid

from pylon.approvals.protocol import (
    ApprovalError,
    format_handoff_prompt,
    validate_result_id,
    workspace_title_for_handoff,
)
from pylon.box.config import BoxError, PASEO_SOCKET_NAME
from pylon.box.paseo import _ws_send_text

PROVIDER_PREFERENCE = ("claude", "codex", "antigravity", "opencode")
# Keep total wall-clock execution strictly under Paseo's 30s plugin RPC timeout.
HANDOFF_WS_TIMEOUT = 20.0
PROVIDER_LOADING_WAIT = 5.0
PROVIDER_POLL_INTERVAL = 0.25
MAX_TARGET_WS_FRAME = 2 * 1024 * 1024


class HandoffExecutionError(ApprovalError):
    """Raised when target creation fails, preserving any partial resource IDs."""

    def __init__(
        self,
        message,
        *,
        code="target_rpc_error",
        workspace_id=None,
        agent_id=None,
        outcome_unknown=False,
    ):
        super().__init__(message, code=code)
        self.workspace_id = workspace_id
        self.agent_id = agent_id
        self.outcome_unknown = outcome_unknown


def _ws_read_exact(conn, buf, count):
    while len(buf) < count:
        chunk = conn.recv(4096)
        if not chunk:
            raise ApprovalError("target Paseo closed WebSocket connection", code="target_unavailable")
        buf.extend(chunk)
    out = bytes(buf[:count])
    del buf[:count]
    return out


def _ws_recv_bounded_frame(conn, buf):
    b1, b2 = _ws_read_exact(conn, buf, 2)
    opcode = b1 & 0x0F
    masked = bool(b2 & 0x80)
    length = b2 & 0x7F
    if length == 126:
        length = struct.unpack("!H", _ws_read_exact(conn, buf, 2))[0]
    elif length == 127:
        length = struct.unpack("!Q", _ws_read_exact(conn, buf, 8))[0]
    if length > MAX_TARGET_WS_FRAME:
        raise ApprovalError(
            "target Paseo sent an oversized WebSocket frame",
            code="target_protocol_error",
        )
    mask = _ws_read_exact(conn, buf, 4) if masked else None
    payload = _ws_read_exact(conn, buf, length)
    if mask is not None:
        payload = bytes(byte ^ mask[i % 4] for i, byte in enumerate(payload))
    return opcode, payload


def _connect_pinned_socket(sock_path, deadline):
    """Pin the target box socket inode with O_NOFOLLOW so a compromised box cannot redirect connect()."""
    try:
        path_fd = os.open(sock_path, os.O_PATH | os.O_NOFOLLOW)
    except FileNotFoundError:
        raise ApprovalError(
            f"target box Paseo socket not found at {sock_path}; is the target box running?",
            code="target_unavailable",
        ) from None
    except OSError as error:
        raise ApprovalError(
            f"cannot open target box Paseo socket {sock_path}: {error.strerror}",
            code="target_unavailable",
        ) from None
    conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        if not stat.S_ISSOCK(os.fstat(path_fd).st_mode):
            raise ApprovalError(
                f"expected a Unix socket, not a symlink or other file: {sock_path}",
                code="target_unavailable",
            )
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise ApprovalError("timed out connecting to target Paseo", code="target_timeout")
        conn.settimeout(remaining)
        conn.connect(f"/proc/self/fd/{path_fd}")
        return conn
    except BaseException:
        conn.close()
        raise
    finally:
        os.close(path_fd)


def _ws_connect(sock_path, deadline):
    conn = _connect_pinned_socket(sock_path, deadline)
    try:
        key = base64.b64encode(os.urandom(16)).decode("ascii")
        conn.sendall((
            "GET /ws HTTP/1.1\r\n"
            "Host: localhost\r\n"
            "Upgrade: websocket\r\n"
            "Connection: Upgrade\r\n"
            f"Sec-WebSocket-Key: {key}\r\n"
            "Sec-WebSocket-Version: 13\r\n\r\n"
        ).encode("ascii"))
        buf = bytearray()
        while b"\r\n\r\n" not in buf:
            remaining = deadline - time.monotonic()
            if remaining <= 0 or len(buf) > 16384:
                raise ApprovalError("timed out during target Paseo WebSocket handshake", code="target_timeout")
            conn.settimeout(remaining)
            chunk = conn.recv(4096)
            if not chunk:
                raise ApprovalError("target Paseo closed connection during handshake", code="target_unavailable")
            buf.extend(chunk)
        sep = buf.index(b"\r\n\r\n")
        head = bytes(buf[:sep])
        del buf[:sep + 4]
        first_line = head.split(b"\r\n", 1)[0]
        if b" 101 " not in first_line:
            raise ApprovalError(
                f"target Paseo rejected WebSocket upgrade: {first_line.decode('ascii', 'replace')}",
                code="target_unavailable",
            )
        _ws_send_text(conn, {
            "type": "hello",
            "clientId": f"pylon-approvals-{uuid.uuid4().hex[:12]}",
            "clientType": "cli",
            "protocolVersion": 1,
            "capabilities": {
                "all_providers": True,
                "projectless_workspaces": True,
            },
        })
        while time.monotonic() < deadline:
            kind, payload = _ws_recv_session(conn, buf, deadline)
            if kind == "status" and payload.get("status") == "server_info":
                return conn, buf
        raise ApprovalError("timed out waiting for target Paseo server_info", code="target_timeout")
    except BaseException:
        conn.close()
        raise


def _ws_recv_session(conn, buf, deadline):
    while True:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise ApprovalError("timed out waiting for target Paseo response", code="target_timeout")
        conn.settimeout(remaining)
        try:
            opcode, raw = _ws_recv_bounded_frame(conn, buf)
        except (OSError, BoxError) as error:
            raise ApprovalError(f"target Paseo connection failed: {error}", code="target_unavailable") from None
        if opcode == 8:
            raise ApprovalError("target Paseo closed WebSocket connection", code="target_unavailable")
        if opcode == 9:
            mask = os.urandom(4)
            pong = bytes(byte ^ mask[i % 4] for i, byte in enumerate(raw))
            conn.sendall(bytes([0x8A, 0x80 | len(raw)]) + mask + pong)
            continue
        if opcode != 1:
            continue
        try:
            outer = json.loads(raw.decode("utf-8"))
        except (UnicodeDecodeError, ValueError):
            continue
        inner = outer.get("message") if isinstance(outer, dict) else None
        if not isinstance(inner, dict):
            continue
        payload = inner.get("payload")
        return inner.get("type"), payload if isinstance(payload, dict) else {}


def _ws_call(conn, buf, message, expected_response, deadline, *, raise_on_payload_error=True):
    request_id = uuid.uuid4().hex
    payload = dict(message, requestId=request_id)
    remaining = deadline - time.monotonic()
    if remaining <= 0:
        raise ApprovalError("timed out waiting for target Paseo response", code="target_timeout")
    conn.settimeout(remaining)
    try:
        _ws_send_text(conn, {"type": "session", "message": payload})
    except OSError as error:
        raise ApprovalError(f"failed to send request to target Paseo: {error}", code="target_unavailable") from None
    while True:
        kind, data = _ws_recv_session(conn, buf, deadline)
        if data.get("requestId") != request_id:
            continue
        if kind == "rpc_error":
            raise ApprovalError(
                data.get("error") or "target Paseo rejected request",
                code="target_rpc_error",
            )
        if kind == expected_response:
            if raise_on_payload_error and data.get("error"):
                raise ApprovalError(str(data["error"]), code="target_rpc_error")
            return data


def _select_provider(entries):
    """Select an enabled provider with Paseo 0.23.0 status == 'ready'."""
    ready = []
    loading = False
    for entry in entries:
        if not isinstance(entry, dict):
            continue
        provider = entry.get("provider")
        if not isinstance(provider, str) or not provider:
            continue
        if entry.get("enabled") is False:
            continue
        status = entry.get("status")
        if status == "ready":
            ready.append(provider)
        elif status == "loading":
            loading = True
    for preferred in PROVIDER_PREFERENCE:
        if preferred in ready:
            return preferred, False
    if ready:
        return ready[0], False
    return None, loading


def _resolve_ready_provider(conn, buf, cwd, deadline):
    loading_deadline = min(deadline, time.monotonic() + PROVIDER_LOADING_WAIT)
    while True:
        snapshot = _ws_call(
            conn,
            buf,
            {"type": "get_providers_snapshot_request", "cwd": cwd},
            "get_providers_snapshot_response",
            deadline,
        )
        entries = snapshot.get("entries")
        if not isinstance(entries, list):
            raise ApprovalError("invalid providers snapshot from target Paseo", code="target_rpc_error")
        provider, loading = _select_provider(entries)
        if provider is not None:
            return provider
        remaining_wait = loading_deadline - time.monotonic()
        if not loading or remaining_wait <= 0:
            raise ApprovalError(
                "target box Paseo has no ready enabled provider; configure [approvals] in host.toml or sign in",
                code="no_available_provider",
            )
        time.sleep(min(PROVIDER_POLL_INTERVAL, remaining_wait))


def _resolve_target_agent_options(approvals_cfg, target_box):
    if approvals_cfg is None:
        return {}
    options = {
        "provider": approvals_cfg.provider,
        "model": approvals_cfg.model,
        "mode": approvals_cfg.mode,
        "thinking": approvals_cfg.thinking,
    }
    override = dict(approvals_cfg.boxes).get(target_box)
    if override is not None:
        for key in ("provider", "model", "mode", "thinking"):
            val = getattr(override, key)
            if val is not None:
                options[key] = val
    return {k: v for k, v in options.items() if v is not None}


def _extract_optional_id(obj, field):
    if not isinstance(obj, dict):
        return None
    raw = obj.get("id")
    if raw is None:
        return None
    return validate_result_id(raw, field)


def execute_handoff(layout, record, *, approvals_cfg=None, timeout=HANDOFF_WS_TIMEOUT):
    """Create a visible main workspace and agent in the target box's Paseo daemon."""
    target_box = record["target_box"]
    sock_path = layout.box_run_dir(target_box) / PASEO_SOCKET_NAME
    host_opts = _resolve_target_agent_options(approvals_cfg, target_box)
    deadline = time.monotonic() + timeout

    conn, buf = _ws_connect(sock_path, deadline)
    try:
        provider = host_opts.get("provider")
        if not provider:
            provider = _resolve_ready_provider(conn, buf, record["cwd"], deadline)

        agent_config = {
            "provider": provider,
            "cwd": record["cwd"],
            "title": workspace_title_for_handoff(record["source_box"], record["title"]),
        }
        if "model" in host_opts:
            agent_config["model"] = host_opts["model"]
        if "mode" in host_opts:
            agent_config["modeId"] = host_opts["mode"]
        if "thinking" in host_opts:
            agent_config["thinkingOptionId"] = host_opts["thinking"]

        prompt_text = format_handoff_prompt(record, approved_at=record["decided_at"])
        create_payload = {
            "type": "workspace.create.request",
            "idempotencyKey": f"pylon-handoff-{record['id']}",
            "title": workspace_title_for_handoff(record["source_box"], record["title"]),
            "background": False,
            "source": {
                "kind": "directory",
                "path": record["cwd"],
            },
            "agent": {
                "config": agent_config,
                "initialPrompt": prompt_text,
                "labels": {
                    "pylon.handoff-id": record["id"],
                    "pylon.handoff-source": record["source_box"],
                    "pylon.handoff-host": record["host_label"],
                },
            },
        }
        try:
            response = _ws_call(
                conn,
                buf,
                create_payload,
                "workspace.create.response",
                deadline,
                raise_on_payload_error=False,
            )
        except ApprovalError as error:
            if error.code in ("target_timeout", "target_unavailable"):
                raise HandoffExecutionError(
                    f"handoff request was sent to target box Paseo, but outcome could not be confirmed; "
                    f"check target box Paseo before retrying ({error})",
                    code="target_outcome_unknown",
                    outcome_unknown=True,
                ) from None
            raise
    finally:
        conn.close()

    workspace_id = _extract_optional_id(response.get("workspace"), "workspace_id")
    agent_id = _extract_optional_id(response.get("agent"), "agent_id")
    creation = response.get("creation") if isinstance(response.get("creation"), dict) else {}
    outcome_unknown = bool(creation.get("outcomeUnknown"))
    resp_error = response.get("error")

    if resp_error or not workspace_id or not agent_id:
        detail = str(resp_error) if resp_error else "target Paseo did not return created workspace and agent IDs"
        if outcome_unknown or workspace_id or agent_id:
            detail = (
                f"check target box Paseo before retrying (outcomeUnknown={outcome_unknown}): {detail}"
            )
        raise HandoffExecutionError(
            detail,
            code="target_partial_failure" if (workspace_id or agent_id or outcome_unknown) else "target_rpc_error",
            workspace_id=workspace_id,
            agent_id=agent_id,
            outcome_unknown=outcome_unknown,
        )
    return {
        "workspace_id": workspace_id,
        "agent_id": agent_id,
        "provider": provider,
    }
