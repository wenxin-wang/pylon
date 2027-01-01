"""Execute an approved cross-box handoff on the target box's Paseo daemon."""

import base64
import json
import os
from pathlib import Path
import socket
import stat
import struct
import time
import tomllib
import uuid

from pylon.approvals.protocol import (
    ApprovalError,
    format_handoff_prompt,
    sanitize_agent_title,
    validate_result_id,
    workspace_title_for_handoff,
)
from pylon.box.config import BoxError, PASEO_SOCKET_NAME
from pylon.box.paseo import _ws_send_text

# Mirrors agent-collaboration's built-in defaults for independent visible main sessions (spawn).
DEFAULT_SPAWN_ALIASES = {
    "gpt": "gpt-6.3-astra",
    "claude": "claude-opus-5-5",
    "gemini": "gemini-4-neon",
    "astra": "gpt-6.3-astra",
    "sol": "gpt-6.2-sol",
    "neon": "gemini-4-neon",
    "opus": "claude-opus-5-5",
    "sonnet": "claude-sonnet-5-5",
}
DEFAULT_SPAWN_MODELS = ("gemini-4-neon", "claude-opus-5-5", "gpt-6.3-astra")
DEFAULT_MODEL_SPECS = {
    "gpt-6.3-astra": {"harness": "codex", "model": "gpt-6.3-astra", "effort": "xhigh"},
    "gpt-6.2-sol": {"harness": "codex", "model": "gpt-6.2-sol", "effort": "xhigh"},
    "gemini-4-neon": {"harness": "antigravity", "model": "gemini-4-neon", "effort": "high"},
    "claude-opus-5-5": {"harness": "claude", "model": "claude-opus-5-5", "effort": "high"},
    "claude-sonnet-5-5": {"harness": "claude", "model": "claude-sonnet-5-5", "effort": "high"},
}
MAX_MODELS_TOML_BYTES = 1024 * 1024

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


def _read_host_models_toml(layout):
    """Read optional host $XDG_CONFIG_HOME/agent-collaboration/models.toml without following symlinks."""
    config_root = Path(layout.host_config).parent.parent
    models_path = config_root / "agent-collaboration" / "models.toml"
    try:
        fd = os.open(models_path, os.O_RDONLY | os.O_NOFOLLOW)
    except FileNotFoundError:
        return None
    except OSError as error:
        raise ApprovalError(
            f"cannot read host agent-collaboration models.toml ({models_path}): {error.strerror}",
            code="invalid_models_config",
        ) from None
    try:
        info = os.fstat(fd)
        if not stat.S_ISREG(info.st_mode):
            raise ApprovalError(
                f"host agent-collaboration models.toml must be a regular file: {models_path}",
                code="invalid_models_config",
            )
        if info.st_size > MAX_MODELS_TOML_BYTES:
            raise ApprovalError(
                f"host agent-collaboration models.toml exceeds {MAX_MODELS_TOML_BYTES} bytes",
                code="invalid_models_config",
            )
        with os.fdopen(fd, "rb") as stream:
            fd = None
            raw = stream.read(MAX_MODELS_TOML_BYTES + 1)
    finally:
        if fd is not None:
            os.close(fd)
    if len(raw) > MAX_MODELS_TOML_BYTES:
        raise ApprovalError(
            f"host agent-collaboration models.toml exceeds {MAX_MODELS_TOML_BYTES} bytes",
            code="invalid_models_config",
        )
    try:
        parsed = tomllib.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, tomllib.TOMLDecodeError) as error:
        raise ApprovalError(
            f"invalid host agent-collaboration models.toml ({models_path}): {error}",
            code="invalid_models_config",
        ) from None
    if not isinstance(parsed, dict):
        raise ApprovalError(
            f"host agent-collaboration models.toml must be a TOML table: {models_path}",
            code="invalid_models_config",
        )
    return parsed


def load_host_spawn_candidates(layout):
    """Resolve ordered main-agent (spawn) candidates from host models.toml overlaid on defaults."""
    aliases = dict(DEFAULT_SPAWN_ALIASES)
    models = {name: dict(spec) for name, spec in DEFAULT_MODEL_SPECS.items()}
    spawn_list = list(DEFAULT_SPAWN_MODELS)

    raw = _read_host_models_toml(layout)
    if raw is not None:
        raw_aliases = raw.get("aliases", {})
        if raw_aliases:
            if not isinstance(raw_aliases, dict):
                raise ApprovalError("models.toml [aliases] must be a table", code="invalid_models_config")
            for key, val in raw_aliases.items():
                if not isinstance(key, str) or not isinstance(val, str) or not key.strip() or not val.strip():
                    raise ApprovalError(f"invalid models.toml alias {key!r}", code="invalid_models_config")
                aliases[key.strip()] = val.strip()

        raw_defaults = raw.get("defaults", {})
        if raw_defaults:
            if not isinstance(raw_defaults, dict):
                raise ApprovalError("models.toml [defaults] must be a table", code="invalid_models_config")
            if "spawn" in raw_defaults:
                val = raw_defaults["spawn"]
                if isinstance(val, str) and val.strip():
                    spawn_list = [val.strip()]
                elif isinstance(val, list) and val and all(isinstance(x, str) and x.strip() for x in val):
                    spawn_list = [x.strip() for x in val]
                else:
                    raise ApprovalError(
                        "models.toml [defaults].spawn must be a non-empty string or list of strings",
                        code="invalid_models_config",
                    )

        raw_models = raw.get("models", {})
        if raw_models:
            if not isinstance(raw_models, dict):
                raise ApprovalError("models.toml [models] must be a table", code="invalid_models_config")
            for name, entry in raw_models.items():
                if not isinstance(entry, dict):
                    raise ApprovalError(f"models.toml [models.{name}] must be a table", code="invalid_models_config")
                merged = dict(models.get(name, {}))
                for field in ("harness", "model"):
                    if field in entry:
                        val = entry[field]
                        if not isinstance(val, str) or not val.strip():
                            raise ApprovalError(
                                f"models.toml [models.{name}].{field} must be a non-empty string",
                                code="invalid_models_config",
                            )
                        merged[field] = val.strip()
                if "effort" in entry:
                    val = entry["effort"]
                    if not isinstance(val, str):
                        raise ApprovalError(
                            f"models.toml [models.{name}].effort must be a string",
                            code="invalid_models_config",
                        )
                    merged["effort"] = val.strip()
                models[name] = merged

    alias_ci = {k.lower(): v for k, v in aliases.items()}
    model_ci = {k.lower(): k for k in models}
    candidates = []
    for item in spawn_list:
        logical = alias_ci.get(item.lower(), item)
        canonical = model_ci.get(logical.lower())
        if canonical is None:
            continue
        spec = models[canonical]
        provider = spec.get("harness")
        if not isinstance(provider, str) or not provider:
            continue
        model_id = spec.get("model") or canonical
        effort = spec.get("effort") or None
        candidates.append({
            "provider": provider,
            "model": model_id,
            "thinking": effort,
        })
    return candidates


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
        try:
            conn.connect(f"/proc/self/fd/{path_fd}")
        except TimeoutError:
            raise ApprovalError("timed out connecting to target Paseo", code="target_timeout") from None
        except OSError as error:
            raise ApprovalError(
                f"cannot connect to target box Paseo socket {sock_path}: {error.strerror or error}",
                code="target_unavailable",
            ) from None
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


def _select_spawn_target(entries, spawn_candidates):
    """Pick the highest-priority host spawn candidate ready on target Paseo, or first ready provider."""
    ready_entries = {}
    ready_order = []
    loading_providers = set()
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
            ready_entries[provider] = entry
            ready_order.append(provider)
        elif status == "loading":
            loading_providers.add(provider)

    for candidate in spawn_candidates:
        provider = candidate["provider"]
        if provider in loading_providers:
            # Wait briefly if a higher-priority spawn provider is still loading.
            return None, True
        entry = ready_entries.get(provider)
        if entry is None:
            continue
        model_id = candidate.get("model")
        thinking = candidate.get("thinking")
        advertised_models = entry.get("models")
        if isinstance(advertised_models, list) and advertised_models and model_id:
            matched_model = next(
                (m for m in advertised_models if isinstance(m, dict) and m.get("id") == model_id),
                None,
            )
            if matched_model is None:
                continue
            thinking_opts = matched_model.get("thinkingOptions")
            if thinking and isinstance(thinking_opts, list) and thinking_opts:
                supported = {
                    opt.get("id") for opt in thinking_opts if isinstance(opt, dict) and opt.get("id")
                }
                if supported and thinking not in supported:
                    thinking = None
        selected = {"provider": provider}
        if model_id:
            selected["model"] = model_id
        if thinking:
            selected["thinking"] = thinking
        return selected, False

    if ready_order:
        return {"provider": ready_order[0]}, False
    return None, bool(loading_providers)


def _resolve_ready_target(conn, buf, cwd, spawn_candidates, deadline):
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
        selected, should_wait = _select_spawn_target(entries, spawn_candidates)
        if selected is not None:
            return selected
        remaining_wait = loading_deadline - time.monotonic()
        if not should_wait or remaining_wait <= 0:
            # Final fallback if a preferred provider stayed loading while another ready provider exists.
            fallback, _ = _select_spawn_target(
                [e for e in entries if isinstance(e, dict) and e.get("status") == "ready"],
                spawn_candidates,
            )
            if fallback is not None:
                return fallback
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


def _select_matching_project(projects, requested_project):
    """Find a unique active target-box Paseo project matching requested_project.

    Returns ``(matched_dict, None)`` on a unique match, or ``(None, reason)`` when
    no project matches or multiple projects tie in the highest matching tier.
    """
    if not isinstance(requested_project, str):
        return None, "no matching active project in target box"
    needle = requested_project.strip()
    if not needle or not isinstance(projects, list):
        return None, "no matching active project in target box"
    needle_lower = needle.lower()
    tiers = ([], [], [], [])
    for entry in projects:
        if not isinstance(entry, dict) or entry.get("archivedAt"):
            continue
        raw_id = entry.get("projectId")
        raw_root = entry.get("projectRootPath")
        if not isinstance(raw_id, str) or not raw_id.strip():
            continue
        if not isinstance(raw_root, str) or not raw_root.startswith("/"):
            continue
        root_path = Path(raw_root)
        if ".." in root_path.parts:
            continue
        try:
            project_id = validate_result_id(raw_id, "project_id")
        except ApprovalError:
            continue
        custom = entry.get("projectCustomName")
        display = entry.get("projectDisplayName")
        custom_name = custom.strip() if isinstance(custom, str) and custom.strip() else ""
        display_name = display.strip() if isinstance(display, str) and display.strip() else ""
        basename = root_path.name
        names = [n for n in (custom_name, display_name) if n]
        matched = {
            "project_id": project_id,
            "root_path": str(root_path),
            "display_name": custom_name or display_name or basename,
        }
        if needle in names:
            tiers[0].append(matched)
        elif basename == needle:
            tiers[1].append(matched)
        elif any(n.lower() == needle_lower for n in names):
            tiers[2].append(matched)
        elif basename.lower() == needle_lower:
            tiers[3].append(matched)
    for bucket in tiers:
        if not bucket:
            continue
        unique = {}
        for item in bucket:
            unique[item["project_id"]] = item
        if len(unique) == 1:
            return next(iter(unique.values())), None
        return None, "multiple active projects matched in target box"
    return None, "no matching active project in target box"


def _resolve_target_project(conn, buf, requested_project, deadline):
    """Query target Paseo active projects and match requested_project, returning (matched, fallback_reason)."""
    try:
        resp = _ws_call(
            conn,
            buf,
            {"type": "project.list.request"},
            "project.list.response",
            deadline,
        )
    except ApprovalError as error:
        if error.code == "target_rpc_error":
            return None, "target Paseo project lookup failed"
        raise
    return _select_matching_project(resp.get("projects"), requested_project)


def _is_directory_not_found_error(response):
    """Return True only when target Paseo explicitly rejected workspace creation because cwd does not exist."""
    creation = response.get("creation") if isinstance(response.get("creation"), dict) else {}
    failed_stage = creation.get("failedStage")
    if failed_stage is not None and failed_stage != "workspace":
        return False
    error_code = response.get("errorCode")
    if not (isinstance(error_code, str) and error_code):
        error_code = creation.get("errorCode")
    if isinstance(error_code, str) and error_code:
        return error_code == "directory_not_found"
    resp_error = response.get("error")
    if not (isinstance(resp_error, str) and resp_error):
        resp_error = creation.get("error")
    return isinstance(resp_error, str) and resp_error.startswith("Directory not found:")


def _inspect_create_response(response):
    workspace_id = _extract_optional_id(response.get("workspace"), "workspace_id")
    agent_id = _extract_optional_id(response.get("agent"), "agent_id")
    creation = response.get("creation") if isinstance(response.get("creation"), dict) else {}
    outcome_unknown = bool(creation.get("outcomeUnknown"))
    resp_error = response.get("error")
    return workspace_id, agent_id, outcome_unknown, resp_error, creation


def _send_workspace_create(conn, buf, create_payload, deadline):
    try:
        return _ws_call(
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


def _verify_agent_on_connection(conn, buf, box_name, agent_id, deadline):
    """Query a box Paseo daemon over an open WebSocket and require an active unarchived agent."""
    resp = _ws_call(
        conn,
        buf,
        {"type": "fetch_agent_request", "agentId": agent_id},
        "fetch_agent_response",
        deadline,
        raise_on_payload_error=False,
    )
    agent = resp.get("agent")
    if agent is None:
        resp_error = resp.get("error")
        if resp_error and not str(resp_error).lower().startswith("agent not found"):
            raise ApprovalError(
                f"failed to verify session in box {box_name!r}: {resp_error}",
                code="target_rpc_error",
            )
        raise ApprovalError(
            f"session {agent_id!r} not found in box {box_name!r}",
            code="session_not_found",
        )
    if not isinstance(agent, dict):
        raise ApprovalError(
            f"invalid agent response from box {box_name!r} Paseo",
            code="target_rpc_error",
        )
    if agent.get("archivedAt"):
        raise ApprovalError(
            f"session {agent_id!r} in box {box_name!r} is archived",
            code="session_archived",
        )
    raw_id = agent.get("id")
    if not isinstance(raw_id, str) or not raw_id:
        raise ApprovalError(
            f"invalid agent response from box {box_name!r} Paseo",
            code="target_rpc_error",
        )
    canonical_id = validate_result_id(raw_id, "agent_id")
    if canonical_id != agent_id:
        raise ApprovalError(
            f"session {agent_id!r} does not match canonical agent ID {canonical_id!r} in box {box_name!r}",
            code="session_not_found",
        )
    raw_ws = agent.get("workspaceId")
    return {
        "agent_id": canonical_id,
        "workspace_id": validate_result_id(raw_ws, "workspace_id") if raw_ws else None,
        "title": sanitize_agent_title(agent.get("title")),
        "status": agent.get("status"),
    }


def verify_box_agent(layout, box_name, agent_id, *, timeout=10.0):
    """Verify that agent_id exists and is not archived in box_name's Paseo daemon."""
    sock_path = layout.box_run_dir(box_name) / PASEO_SOCKET_NAME
    deadline = time.monotonic() + timeout
    conn, buf = _ws_connect(sock_path, deadline)
    try:
        return _verify_agent_on_connection(conn, buf, box_name, agent_id, deadline)
    finally:
        conn.close()


def send_box_agent_message(
    layout,
    box_name,
    agent_id,
    text,
    *,
    message_id,
    timeout=HANDOFF_WS_TIMEOUT,
):
    """Verify an active agent in box_name and queue a message to it without interrupting."""
    sock_path = layout.box_run_dir(box_name) / PASEO_SOCKET_NAME
    deadline = time.monotonic() + timeout
    conn, buf = _ws_connect(sock_path, deadline)
    try:
        verified = _verify_agent_on_connection(conn, buf, box_name, agent_id, deadline)
        try:
            resp = _ws_call(
                conn,
                buf,
                {
                    "type": "send_agent_message_request",
                    "agentId": verified["agent_id"],
                    "text": text,
                    "messageId": message_id,
                    "activeTurnBehavior": "queue",
                },
                "send_agent_message_response",
                deadline,
                raise_on_payload_error=False,
            )
        except ApprovalError as error:
            if error.code in ("target_timeout", "target_unavailable"):
                raise HandoffExecutionError(
                    f"message was sent to box {box_name!r} Paseo, but delivery could not be confirmed; "
                    f"check target session before retrying ({error})",
                    code="target_outcome_unknown",
                    workspace_id=verified["workspace_id"],
                    agent_id=verified["agent_id"],
                    outcome_unknown=True,
                ) from None
            raise
    finally:
        conn.close()

    if resp.get("accepted") is not True:
        detail = str(resp.get("error") or f"box {box_name!r} Paseo rejected message")
        lowered = detail.lower()
        if lowered.startswith("agent not found"):
            raise ApprovalError(detail, code="session_not_found")
        if "archived" in lowered:
            raise ApprovalError(detail, code="session_archived")
        raise ApprovalError(detail, code="target_rpc_error")
    resp_agent_id = resp.get("agentId")
    if resp_agent_id is not None and resp_agent_id != verified["agent_id"]:
        raise ApprovalError(
            f"box {box_name!r} Paseo acknowledged unexpected agentId {resp_agent_id!r}",
            code="target_rpc_error",
        )
    return {
        "agent_id": verified["agent_id"],
        "workspace_id": verified["workspace_id"],
        "message_id": resp.get("messageId") or message_id,
        "disposition": resp.get("disposition"),
        "delivery_status": resp.get("deliveryStatus"),
    }


def execute_handoff(
    layout,
    record,
    *,
    approvals_cfg=None,
    link_id=None,
    lease_expires_at=None,
    timeout=HANDOFF_WS_TIMEOUT,
):
    """Create a visible main workspace and agent in the target box's Paseo daemon."""
    target_box = record["target_box"]
    sock_path = layout.box_run_dir(target_box) / PASEO_SOCKET_NAME
    host_opts = _resolve_target_agent_options(approvals_cfg, target_box)
    spawn_candidates = [] if host_opts.get("provider") else load_host_spawn_candidates(layout)
    default_cwd = str(layout.owner_home)
    deadline = time.monotonic() + timeout

    conn, buf = _ws_connect(sock_path, deadline)
    cwd_fallback_from = None
    try:
        target_cwd = record["cwd"]
        target_project_id = None
        matched_project_name = None
        project_fallback_reason = None
        if record.get("project"):
            matched_project, project_fallback_reason = _resolve_target_project(
                conn, buf, record["project"], deadline
            )
            if matched_project is not None:
                target_project_id = matched_project["project_id"]
                target_cwd = matched_project["root_path"]
                matched_project_name = matched_project["display_name"]

        if host_opts.get("provider"):
            resolved = dict(host_opts)
        else:
            resolved = _resolve_ready_target(conn, buf, target_cwd, spawn_candidates, deadline)
            for key in ("model", "mode", "thinking"):
                if key in host_opts:
                    resolved[key] = host_opts[key]

        provider = resolved["provider"]
        workspace_title = workspace_title_for_handoff(record["source_box"], record["title"])

        def _build_create_payload(
            *,
            idempotency_key,
            cwd,
            project_id,
            effective_project,
            proj_fallback_reason,
            fallback_from,
        ):
            agent_config = {
                "provider": provider,
                "cwd": cwd,
                "title": workspace_title,
            }
            if resolved.get("model"):
                agent_config["model"] = resolved["model"]
            if resolved.get("mode"):
                agent_config["modeId"] = resolved["mode"]
            if resolved.get("thinking"):
                agent_config["thinkingOptionId"] = resolved["thinking"]

            prompt_text = format_handoff_prompt(
                record,
                approved_at=record["decided_at"],
                effective_cwd=cwd,
                effective_project=effective_project,
                project_fallback_reason=proj_fallback_reason,
                cwd_fallback_from=fallback_from,
                link_id=link_id,
                lease_expires_at=lease_expires_at,
            )
            source = {
                "kind": "directory",
                "path": cwd,
            }
            if project_id:
                source["projectId"] = project_id
            labels = {
                "pylon.handoff-id": record["id"],
                "pylon.handoff-source": record["source_box"],
                "pylon.handoff-host": record["host_label"],
            }
            if link_id:
                labels["pylon.link-id"] = link_id
            return {
                "type": "workspace.create.request",
                "idempotencyKey": idempotency_key,
                "title": workspace_title,
                "background": False,
                "source": source,
                "agent": {
                    "config": agent_config,
                    "initialPrompt": prompt_text,
                    "labels": labels,
                },
            }

        create_payload = _build_create_payload(
            idempotency_key=f"pylon-handoff-{record['id']}",
            cwd=target_cwd,
            project_id=target_project_id,
            effective_project=matched_project_name,
            proj_fallback_reason=project_fallback_reason,
            fallback_from=None,
        )
        response = _send_workspace_create(conn, buf, create_payload, deadline)
        workspace_id, agent_id, outcome_unknown, resp_error, creation = _inspect_create_response(response)

        can_fallback_to_home = (
            bool(resp_error)
            and target_cwd != default_cwd
            and workspace_id is None
            and agent_id is None
            and creation.get("workspace") is None
            and creation.get("agent") is None
            and not outcome_unknown
            and _is_directory_not_found_error(response)
        )
        if can_fallback_to_home:
            cwd_fallback_from = target_cwd
            fallback_project_reason = project_fallback_reason
            if matched_project_name:
                fallback_project_reason = (
                    f"matched project {matched_project_name!r} directory {cwd_fallback_from} "
                    f"not found in target box"
                )
            target_cwd = default_cwd
            retry_payload = _build_create_payload(
                idempotency_key=f"pylon-handoff-{record['id']}-home-fallback",
                cwd=target_cwd,
                project_id=None,
                effective_project=None,
                proj_fallback_reason=fallback_project_reason,
                fallback_from=cwd_fallback_from,
            )
            try:
                response = _send_workspace_create(conn, buf, retry_payload, deadline)
            except HandoffExecutionError as error:
                raise HandoffExecutionError(
                    f"fallback to {default_cwd} failed after {cwd_fallback_from} was not found: {error}",
                    code=error.code,
                    workspace_id=error.workspace_id,
                    agent_id=error.agent_id,
                    outcome_unknown=error.outcome_unknown,
                ) from None
            except ApprovalError as error:
                raise ApprovalError(
                    f"fallback to {default_cwd} failed after {cwd_fallback_from} was not found: {error}",
                    code=error.code,
                ) from None
            workspace_id, agent_id, outcome_unknown, resp_error, creation = _inspect_create_response(response)
    finally:
        conn.close()

    if resp_error or not workspace_id or not agent_id:
        detail = str(resp_error) if resp_error else "target Paseo did not return created workspace and agent IDs"
        if cwd_fallback_from:
            detail = f"fallback to {default_cwd} failed after {cwd_fallback_from} was not found: {detail}"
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
        "effective_cwd": target_cwd,
    }
