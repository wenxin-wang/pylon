"""Execute an approved cross-box handoff on the target box's Paseo daemon."""

import base64
import json
import os
import socket
import time
import uuid

from pylon.approvals.protocol import (
    ApprovalError,
    format_handoff_prompt,
    workspace_title_for_handoff,
)
from pylon.box.config import BoxError, PASEO_SOCKET_NAME
from pylon.box.paseo import _ws_recv_frame, _ws_send_text

PROVIDER_PREFERENCE = ("claude", "codex", "antigravity", "opencode")
HANDOFF_WS_TIMEOUT = 30.0


def _ws_connect(sock_path, *, timeout=HANDOFF_WS_TIMEOUT):
    if not sock_path.exists():
        raise ApprovalError(
            f"target box Paseo socket not found at {sock_path}; is the target box running?",
            code="target_unavailable",
        )
    conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        conn.settimeout(timeout)
        conn.connect(str(sock_path))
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
        deadline = time.monotonic() + timeout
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
            "capabilities": {"all_providers": True},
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
            opcode, raw = _ws_recv_frame(conn, buf)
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


def _ws_call(conn, buf, message, expected_response, *, timeout=HANDOFF_WS_TIMEOUT):
    request_id = uuid.uuid4().hex
    payload = dict(message, requestId=request_id)
    deadline = time.monotonic() + timeout
    conn.settimeout(timeout)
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
            if data.get("error"):
                raise ApprovalError(str(data["error"]), code="target_rpc_error")
            return data


def _select_provider(entries):
    available = []
    for entry in entries:
        if not isinstance(entry, dict):
            continue
        provider = entry.get("provider")
        if not isinstance(provider, str) or not provider:
            continue
        if entry.get("enabled") is False:
            continue
        if entry.get("status") != "available":
            continue
        available.append(provider)
    for preferred in PROVIDER_PREFERENCE:
        if preferred in available:
            return preferred
    if available:
        return available[0]
    raise ApprovalError(
        "target box Paseo has no available enabled provider; configure [approvals] in host.toml or sign in",
        code="no_available_provider",
    )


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


def execute_handoff(layout, record, *, approvals_cfg=None, timeout=HANDOFF_WS_TIMEOUT):
    """Create a visible main workspace and agent in the target box's Paseo daemon."""
    target_box = record["target_box"]
    sock_path = layout.box_run_dir(target_box) / PASEO_SOCKET_NAME
    host_opts = _resolve_target_agent_options(approvals_cfg, target_box)

    conn, buf = _ws_connect(sock_path, timeout=timeout)
    try:
        provider = host_opts.get("provider")
        if not provider:
            snapshot = _ws_call(
                conn,
                buf,
                {"type": "get_providers_snapshot_request", "cwd": record["cwd"]},
                "get_providers_snapshot_response",
                timeout=timeout,
            )
            entries = snapshot.get("entries")
            if not isinstance(entries, list):
                raise ApprovalError("invalid providers snapshot from target Paseo", code="target_rpc_error")
            provider = _select_provider(entries)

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
        response = _ws_call(
            conn,
            buf,
            {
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
            },
            "workspace.create.response",
            timeout=timeout,
        )
    finally:
        conn.close()

    workspace = response.get("workspace")
    agent = response.get("agent")
    workspace_id = workspace.get("id") if isinstance(workspace, dict) else None
    agent_id = agent.get("id") if isinstance(agent, dict) else None
    if not workspace_id or not agent_id:
        raise ApprovalError(
            "target Paseo did not return created workspace and agent IDs",
            code="target_rpc_error",
        )
    return {
        "workspace_id": workspace_id,
        "agent_id": agent_id,
        "provider": provider,
    }
