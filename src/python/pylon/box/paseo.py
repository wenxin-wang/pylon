"""In-box Paseo configuration, readiness checks, schedules and connected-hosts registration."""

import base64
from functools import partial
import json
import math
import os
from pathlib import Path
import socket
import stat
import struct
import subprocess
import time

from pylon.box.config import (
    BoxError,
    PASEO_LISTEN_URI,
    atomic_write_json,
    container_name,
    container_state,
    podman_base_cmd,
    podman_env,
    resolve_tool,
)

REFLECTION_PROMPT = "Use the reflection skill to run this box's scheduled reflection."


def reflection_prompt(cfg):
    if not cfg.readers:
        return REFLECTION_PROMPT
    readers = [
        {"provider": reader.provider, "model": reader.model,
         "mode": reader.mode, "thinking": reader.thinking}
        for reader in cfg.readers
    ]
    return (f"{REFLECTION_PROMPT}\n"
            f"Reader agents JSON: {json.dumps(readers, separators=(',', ':'), ensure_ascii=False)}")


def ensure_paseo_config(home):
    """Create or update minimal per-box Paseo config without clobbering user settings."""
    paseo_dir = home / ".paseo"
    paseo_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    cfg_path = paseo_dir / "config.json"
    data = {}
    if cfg_path.is_file():
        try:
            loaded = json.loads(cfg_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                data = loaded
        except (OSError, ValueError) as error:
            raise BoxError(f"invalid Paseo config {cfg_path}: {error}") from None

    daemon = data.setdefault("daemon", {})
    if not isinstance(daemon, dict):
        daemon = {}
        data["daemon"] = daemon
    daemon["listen"] = PASEO_LISTEN_URI
    relay = daemon.setdefault("relay", {})
    if not isinstance(relay, dict):
        relay = {}
        daemon["relay"] = relay
    relay["enabled"] = False
    daemon.setdefault("enableTerminalAgentHooks", False)

    features = data.setdefault("features", {})
    if not isinstance(features, dict):
        features = {}
        data["features"] = features
    dictation = features.setdefault("dictation", {})
    if not isinstance(dictation, dict):
        dictation = {}
        features["dictation"] = dictation
    dictation.setdefault("enabled", False)
    voice = features.setdefault("voiceMode", {})
    if not isinstance(voice, dict):
        voice = {}
        features["voiceMode"] = voice
    voice.setdefault("enabled", False)

    atomic_write_json(cfg_path, data)
    cfg_path.chmod(0o600)


def paseo_socket_ready(sock_path):
    """Return True when the Paseo worker accepts WebSocket upgrades on /ws."""
    if not sock_path.exists():
        return False
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(1.0)
            conn.connect(str(sock_path))
            conn.sendall(
                b"GET /ws HTTP/1.1\r\n"
                b"Host: localhost\r\n"
                b"Upgrade: websocket\r\n"
                b"Connection: Upgrade\r\n"
                b"Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n"
                b"Sec-WebSocket-Version: 13\r\n\r\n"
            )
            head = conn.recv(64)
    except OSError:
        return False
    if not head:
        return False
    first_line = head.split(b"\r\n", 1)[0]
    parts = first_line.split(b" ", 2)
    return len(parts) >= 2 and parts[0].startswith(b"HTTP/") and parts[1] == b"101"


def wait_for_paseo_socket(layout, name, sock_path, *, timeout=20.0, podman_bin=None, host_profile=None):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if paseo_socket_ready(sock_path):
            return
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        if state != "running":
            cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            logs = subprocess.run(
                [*cmd, "logs", "--tail", "15", container_name(name)],
                env=podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )
            detail = (logs.stderr or logs.stdout).strip() or f"container state={state}"
            raise BoxError(f"in-box Paseo daemon exited before creating {sock_path}: {detail}")
        time.sleep(0.1)
    raise BoxError(f"timed out waiting for in-box Paseo socket at {sock_path}")


def _paseo_host_base_args(paseo_cfg):
    args = []
    if paseo_cfg.host:
        args += ["--host", paseo_cfg.host]
    if paseo_cfg.home:
        args += ["--home", str(paseo_cfg.home)]
    return args


def _parse_paseo_list(raw, keys):
    try:
        data = json.loads(raw)
    except ValueError:
        raise BoxError("invalid Paseo JSON response") from None
    if isinstance(data, dict):
        data = next((data[key] for key in keys if isinstance(data.get(key), list)), None)
    if not isinstance(data, list) or not all(isinstance(item, dict) for item in data):
        raise BoxError(f"invalid Paseo {keys[0]} list")
    return data


def _host_paseo_binary(layout, paseo_bin, host_profile):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    return Path(paseo_bin) if paseo_bin else resolve_tool("paseo", profile, allow_path=profile is None)


def wait_for_host_paseo(layout, paseo_cfg, *, timeout=20.0, paseo_bin=None, host_profile=None):
    """Wait for the host daemon to accept the same CLI request registration needs."""
    if not math.isfinite(timeout) or timeout < 0:
        raise BoxError("Paseo timeout must be finite and non-negative")
    binary = _host_paseo_binary(layout, paseo_bin, host_profile)
    argv = [str(binary), "host", "ls", "--json", *_paseo_host_base_args(paseo_cfg)]
    env = podman_env(layout, host_profile=host_profile)
    deadline = time.monotonic() + timeout
    while (remaining := deadline - time.monotonic()) > 0:
        try:
            result = subprocess.run(argv, env=env, capture_output=True, timeout=remaining)
        except subprocess.TimeoutExpired:
            break
        if result.returncode == 0:
            return
        time.sleep(min(0.25, max(0, deadline - time.monotonic())))
    raise BoxError(f"timed out waiting for host Paseo after {timeout:g}s")


def _box_registrations(layout, name, paseo_cfg, *, paseo_bin, host_profile):
    binary = _host_paseo_binary(layout, paseo_bin, host_profile)
    base_args = _paseo_host_base_args(paseo_cfg)
    env = podman_env(layout, host_profile=host_profile)

    try:
        listed = subprocess.run(
            [str(binary), "host", "ls", "--json", *base_args],
            env=env, capture_output=True, text=True, timeout=30,
        )
    except subprocess.TimeoutExpired:
        raise BoxError("timed out listing host Paseo connected hosts") from None
    if listed.returncode != 0:
        raise BoxError(f"failed to list host Paseo connected hosts (exit code {listed.returncode})")

    matches = []
    for item in _parse_paseo_list(listed.stdout, ("hosts", "items", "registrations")):
        meta = item.get("meta") or item.get("metadata") or {}
        if isinstance(meta, dict) and meta.get("sourceKey") == name:
            matches.append(item)
    return binary, base_args, env, matches


def unregister_paseo_host(layout, name, paseo_cfg, *, paseo_bin=None, host_profile=None):
    """Remove all host registrations for this box, including stale duplicates."""
    binary, base_args, env, matches = _box_registrations(
        layout, name, paseo_cfg, paseo_bin=paseo_bin, host_profile=host_profile
    )
    if not matches:
        return "absent"
    ids = [item.get("registrationId") or item.get("id") for item in matches]
    if not all(ids):
        raise BoxError(f"missing Paseo registration ID for box {name!r}")
    for reg_id in ids:
        try:
            result = subprocess.run(
                [str(binary), "host", "rm", str(reg_id), "--json", *base_args],
                env=env, capture_output=True, text=True, timeout=30,
            )
        except subprocess.TimeoutExpired:
            raise BoxError(f"timed out unregistering box {name!r} from host Paseo") from None
        if result.returncode != 0:
            raise BoxError(f"failed to unregister box {name!r} from host Paseo (exit code {result.returncode})")
    return "removed"


def register_paseo_host(layout, name, paseo_cfg, sock_path, *, paseo_bin=None, host_profile=None):
    """Idempotently register the box's unix socket on the host Paseo daemon via connected hosts."""
    binary, base_args, env, matches = _box_registrations(
        layout, name, paseo_cfg, paseo_bin=paseo_bin, host_profile=host_profile
    )
    target = f"unix://{sock_path}"
    label = name + (paseo_cfg.label_suffix or "")
    existing = matches[0] if matches else None
    if existing is None:
        result = subprocess.run(
            [
                str(binary), "host", "add", target,
                "--label", label,
                "--meta", f"sourceKey={name}",
                "--json",
                *base_args,
            ],
            env=env, capture_output=True, text=True,
        )
        if result.returncode != 0:
            detail = (result.stderr or result.stdout).strip() or f"exit code {result.returncode}"
            raise BoxError(f"failed to register box {name!r} with host Paseo: {detail}")
        return "added"

    reg_id = existing.get("registrationId") or existing.get("id")
    current_conn = (
        existing.get("targetDescription")
        or existing.get("connection")
        or existing.get("target")
    )
    rename = paseo_cfg.label_suffix is not None and existing.get("label") != label
    if current_conn != target or rename:
        if not reg_id:
            raise BoxError(f"missing Paseo registration ID for box {name!r}")
        # Sending --connection restarts the link even when the target is unchanged.
        changes = []
        if current_conn != target:
            changes = ["--connection", target, "--meta", f"sourceKey={name}"]
        result = subprocess.run(
            [
                str(binary), "host", "update", str(reg_id),
                *changes,
                "--label", label,
                "--json",
                *base_args,
            ],
            env=env, capture_output=True, text=True,
        )
        if result.returncode != 0:
            detail = (result.stderr or result.stdout).strip() or f"exit code {result.returncode}"
            raise BoxError(f"failed to update box {name!r} on host Paseo: {detail}")
        return "updated"
    return "unchanged"


def _box_paseo_binary(layout, paseo_bin, host_profile, guest_profile, *, allow_path=True):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    return Path(paseo_bin) if paseo_bin else resolve_tool("paseo", guest_profile, profile, allow_path=allow_path)


def _schedule_id(schedule):
    value = schedule.get("id")
    if (not isinstance(value, str) or not value or not value.isprintable()
            or value != value.strip() or value.startswith("-")):
        raise BoxError("invalid Paseo reflection schedule ID")
    return value


def _schedule_error_detail(result):
    # Only relay the CLI's JSON message, never raw output, stack traces or details.
    for output in (result.stderr, result.stdout):
        try:
            data = json.loads(output or "")
        except ValueError:
            continue
        if not isinstance(data, dict):
            continue
        error = data.get("error")
        if isinstance(error, dict):
            error = error.get("message")
        for message in (error, data.get("message")):
            if isinstance(message, str):
                clean = "".join(c if c.isprintable() else " " for c in message).strip()
                if clean:
                    return ": " + clean[:240]
    return ""


def _run_schedule(binary, env, fd, action, *args):
    target = f"unix:///proc/self/fd/{fd}"
    argv = [str(binary), "schedule", action, *args, "--json", "--host", target]
    try:
        result = subprocess.run(
            argv, env=env, pass_fds=(fd,), capture_output=True, text=True, timeout=30,
        )
    except subprocess.TimeoutExpired:
        raise BoxError(f"timed out running Paseo schedule {action}") from None
    except OSError as error:
        raise BoxError(f"cannot run Paseo schedule {action}: {error.strerror}") from None
    except UnicodeError:
        raise BoxError(f"invalid Paseo schedule {action} output") from None
    if result.returncode:
        detail = _schedule_error_detail(result)
        raise BoxError(f"Paseo schedule {action} failed (exit code {result.returncode}){detail}")
    if action == "ls":
        return _parse_paseo_list(result.stdout, ("schedules", "items"))
    try:
        data = json.loads(result.stdout)
    except ValueError:
        raise BoxError(f"invalid Paseo schedule {action} JSON response") from None
    if not isinstance(data, dict):
        raise BoxError(f"invalid Paseo schedule {action} response")
    returned_id = _schedule_id(data)
    if action != "create" and returned_id != args[0]:
        raise BoxError(f"unexpected Paseo schedule ID after {action}")
    return data


def _check_reflection_target(target):
    # Paseo lists targets as "new-agent:provider" but inspect returns an object.
    if isinstance(target, str):
        kind = target.partition(":")[0]
    elif isinstance(target, dict):
        kind = target.get("type")
    else:
        raise BoxError("invalid Paseo reflection schedule target")
    if kind != "new-agent":
        raise BoxError("Paseo schedule 'reflection' conflicts with a non-new-agent target; "
                       "rename or remove the conflicting schedule")


def _reflection_matches(schedule, cfg):
    if schedule.get("name") != "reflection":
        raise BoxError("Paseo reflection schedule changed during inspection")
    status = schedule.get("status")
    if status == "completed":
        raise BoxError("Paseo reflection schedule completed; inspect it, check cwd and delete it for recreation")
    if status not in ("active", "paused"):
        raise BoxError("invalid Paseo reflection schedule status; expected active or paused")
    if schedule.get("maxRuns") is not None or schedule.get("expiresAt") is not None:
        raise BoxError("Paseo reflection schedule has maxRuns or expiresAt; delete it for recreation")
    cadence = schedule.get("cadence")
    target = schedule.get("target")
    if not isinstance(cadence, dict) or not isinstance(target, dict) or not isinstance(schedule.get("prompt"), str):
        raise BoxError("invalid Paseo reflection schedule")
    _check_reflection_target(target)
    agent = target.get("config")
    if not isinstance(agent, dict):
        raise BoxError("invalid Paseo reflection target config")
    if agent.keys() - {"provider", "model", "thinkingOptionId", "modeId", "cwd", "archiveOnFinish"}:
        raise BoxError("Paseo reflection schedule has unmanaged target options; "
                       "remove the extra options or delete it for recreation")
    # Paseo 0.21.3's update CLI cannot change thinking or clear a pinned model.
    if agent.get("thinkingOptionId") != cfg.thinking:
        raise BoxError("Paseo reflection schedule thinkingOptionId differs from [reflection].thinking; "
                       "delete the schedule for recreation to change thinking")
    if cfg.model is None and agent.get("model") is not None:
        raise BoxError("Paseo reflection schedule has a model; set [reflection].model explicitly "
                       "or delete the schedule for recreation with automatic model selection by Paseo")
    return (
        schedule["prompt"] == reflection_prompt(cfg)
        and cadence.get("type") == "cron"
        and cadence.get("expression") == cfg.cron
        and cadence.get("timezone") == cfg.timezone
        and agent.get("provider") == cfg.provider
        and agent.get("model") == cfg.model
        and agent.get("modeId") == cfg.mode
        and agent.get("cwd") == str(cfg.cwd)
        and agent.get("archiveOnFinish") is True
    )


def ensure_reflection_schedule(layout, sock_path, cfg, *, paseo_bin=None, host_profile=None, guest_profile=None):
    """Reconcile the named schedule on the box daemon without triggering a run."""
    binary = _box_paseo_binary(layout, paseo_bin, host_profile, guest_profile, allow_path=host_profile is None)
    env = podman_env(layout, host_profile=host_profile)
    env.pop("PASEO_PASSWORD", None)

    # The box can replace its socket path between CLI calls. Pin the same inode throughout.
    try:
        fd = os.open(sock_path, os.O_PATH | os.O_NOFOLLOW)
    except OSError as error:
        raise BoxError(f"cannot open Paseo schedule socket {sock_path}: {error.strerror}") from None
    try:
        if not stat.S_ISSOCK(os.fstat(fd).st_mode):
            raise BoxError(f"expected a Unix socket, not a symlink or other file: {sock_path}")
        schedule = partial(_run_schedule, binary, env, fd)
        rows = schedule("ls", "--all")
        if any("name" not in row or (row["name"] is not None and not isinstance(row["name"], str)) for row in rows):
            raise BoxError("invalid Paseo schedule name")
        matches = [row for row in rows if row["name"] == "reflection"]
        if len(matches) > 1:
            raise BoxError("multiple Paseo schedules named 'reflection'")

        timing = ["--name=reflection", f"--cron={cfg.cron}", f"--timezone={cfg.timezone}"]
        agent = [f"--mode={cfg.mode}", f"--cwd={cfg.cwd}", "--archive-on-finish"]
        prompt = reflection_prompt(cfg)
        if not matches:
            # Create accepts a model only after the first slash in --provider.
            provider = cfg.provider if cfg.model is None else f"{cfg.provider}/{cfg.model}"
            if cfg.thinking is not None:
                agent.append(f"--thinking={cfg.thinking}")
            schedule("create", prompt, *timing, f"--provider={provider}", *agent)
            return "added"

        schedule_id = _schedule_id(matches[0])
        if "target" in matches[0]:
            _check_reflection_target(matches[0]["target"])
        current = schedule("inspect", schedule_id)
        if _reflection_matches(current, cfg):
            return "unchanged"
        # Paseo recomputes nextRunAt whenever cadence is resubmitted. Only send
        # changed fields, and leave cron/timezone out for model-only updates.
        changes = []
        cadence = current["cadence"]
        if (cadence.get("type") != "cron" or cadence.get("expression") != cfg.cron
                or cadence.get("timezone") != cfg.timezone):
            changes.extend([f"--cron={cfg.cron}", f"--timezone={cfg.timezone}"])
        if current.get("prompt") != prompt:
            changes.append(f"--prompt={prompt}")
        current_agent = current["target"]["config"]
        if current_agent.get("provider") != cfg.provider:
            changes.append(f"--provider={cfg.provider}")
        if cfg.model is not None and current_agent.get("model") != cfg.model:
            changes.append(f"--model={cfg.model}")
        if current_agent.get("modeId") != cfg.mode:
            changes.append(f"--mode={cfg.mode}")
        if current_agent.get("cwd") != str(cfg.cwd):
            changes.append(f"--cwd={cfg.cwd}")
        if current_agent.get("archiveOnFinish") is not True:
            changes.append("--archive-on-finish")
        schedule("update", schedule_id, *changes)
        return "updated"
    finally:
        os.close(fd)


def _parse_providers_json(raw):
    data = json.loads(raw) if raw.strip() else []
    if isinstance(data, list):
        return data
    if isinstance(data, dict):
        for key in ("providers", "items"):
            if isinstance(data.get(key), list):
                return data[key]
    return []


def list_paseo_providers(layout, sock_path, *, paseo_bin=None, host_profile=None, guest_profile=None):
    """Query provider availability snapshot from an in-box Paseo daemon."""
    binary = _box_paseo_binary(layout, paseo_bin, host_profile, guest_profile)
    target = f"unix://{sock_path.resolve()}"
    env = podman_env(layout, host_profile=host_profile)
    result = subprocess.run(
        [str(binary), "provider", "ls", "--host", target, "--json"],
        env=env, capture_output=True, text=True,
    )
    if result.returncode != 0:
        detail = (result.stderr or result.stdout).strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to list Paseo providers at {target}: {detail}")
    return _parse_providers_json(result.stdout)


def list_running_agents(layout, sock_path, *, paseo_bin=None, host_profile=None, guest_profile=None):
    """Return agents currently running or initializing on the in-box Paseo daemon."""
    binary = _box_paseo_binary(layout, paseo_bin, host_profile, guest_profile)
    target = f"unix://{sock_path.resolve()}"
    env = podman_env(layout, host_profile=host_profile)
    try:
        result = subprocess.run(
            [str(binary), "ls", "--global", "--all", "--host", target, "--json"],
            env=env, capture_output=True, text=True, timeout=30,
        )
    except subprocess.TimeoutExpired:
        raise BoxError(f"timed out listing Paseo agents at {target}") from None
    if result.returncode != 0:
        detail = (result.stderr or result.stdout).strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to list Paseo agents at {target}: {detail}")
    agents = _parse_paseo_list(result.stdout, ("agents", "items"))
    if any(not isinstance(item.get("status"), str) for item in agents):
        raise BoxError("missing Paseo agent status")
    return [item for item in agents if item["status"] in ("running", "initializing")]


def _ws_send_text(conn, obj):
    data = json.dumps(obj).encode("utf-8")
    mask = os.urandom(4)
    header = bytearray([0x81])
    length = len(data)
    if length < 126:
        header.append(0x80 | length)
    elif length < 65536:
        header.append(0x80 | 126)
        header.extend(struct.pack("!H", length))
    else:
        header.append(0x80 | 127)
        header.extend(struct.pack("!Q", length))
    header.extend(mask)
    masked = bytes(byte ^ mask[i % 4] for i, byte in enumerate(data))
    conn.sendall(bytes(header) + masked)


def _ws_read_exact(conn, buf, count):
    while len(buf) < count:
        chunk = conn.recv(4096)
        if not chunk:
            raise BoxError("Paseo WebSocket closed before acknowledging provider refresh")
        buf.extend(chunk)
    out = bytes(buf[:count])
    del buf[:count]
    return out


def _ws_recv_frame(conn, buf):
    b1, b2 = _ws_read_exact(conn, buf, 2)
    opcode = b1 & 0x0F
    masked = bool(b2 & 0x80)
    length = b2 & 0x7F
    if length == 126:
        length = struct.unpack("!H", _ws_read_exact(conn, buf, 2))[0]
    elif length == 127:
        length = struct.unpack("!Q", _ws_read_exact(conn, buf, 8))[0]
    mask = _ws_read_exact(conn, buf, 4) if masked else None
    payload = _ws_read_exact(conn, buf, length)
    if mask is not None:
        payload = bytes(byte ^ mask[i % 4] for i, byte in enumerate(payload))
    return opcode, payload


def soft_refresh_paseo(
    layout,
    sock_path,
    *,
    providers=None,
    timeout=30.0,
    paseo_bin=None,
    host_profile=None,
    guest_profile=None,
):
    """Trigger a non-disruptive provider snapshot refresh over Paseo's WS protocol."""
    request_id = f"pylon-refresh-{os.getpid()}-{int(time.monotonic() * 1000)}"
    key = base64.b64encode(os.urandom(16)).decode("ascii")
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(timeout)
            conn.connect(str(sock_path))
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
                chunk = conn.recv(4096)
                if not chunk:
                    raise BoxError(f"Paseo socket {sock_path} closed during WebSocket handshake")
                buf.extend(chunk)
            sep = buf.index(b"\r\n\r\n")
            head = bytes(buf[:sep])
            del buf[:sep + 4]
            first_line = head.split(b"\r\n", 1)[0]
            if b" 101 " not in first_line:
                raise BoxError(f"Paseo WebSocket upgrade rejected: {first_line.decode('ascii', 'replace')}")

            _ws_send_text(conn, {
                "type": "hello",
                "clientId": "pylon-refresh",
                "clientType": "cli",
                "protocolVersion": 1,
                "capabilities": {},
            })

            deadline = time.monotonic() + timeout
            # Wait for Paseo's post-hello status message before sending session requests.
            while time.monotonic() < deadline:
                conn.settimeout(max(0.1, deadline - time.monotonic()))
                opcode, payload = _ws_recv_frame(conn, buf)
                if opcode == 8:
                    raise BoxError("Paseo WebSocket closed during hello handshake")
                if opcode == 9:
                    mask = os.urandom(4)
                    masked = bytes(byte ^ mask[i % 4] for i, byte in enumerate(payload))
                    conn.sendall(bytes([0x8A, 0x80 | len(payload)]) + mask + masked)
                    continue
                if opcode == 1:
                    break
            else:
                raise BoxError(f"timed out waiting for Paseo hello response on {sock_path}")

            req_message = {
                "type": "refresh_providers_snapshot_request",
                "requestId": request_id,
            }
            if providers:
                req_message["providers"] = list(providers)
            _ws_send_text(conn, {"type": "session", "message": req_message})

            while time.monotonic() < deadline:
                conn.settimeout(max(0.1, deadline - time.monotonic()))
                opcode, payload = _ws_recv_frame(conn, buf)
                if opcode == 8:
                    raise BoxError("Paseo WebSocket closed before acknowledging provider refresh")
                if opcode == 9:
                    # Respond to Ping with masked Pong.
                    mask = os.urandom(4)
                    masked = bytes(byte ^ mask[i % 4] for i, byte in enumerate(payload))
                    conn.sendall(bytes([0x8A, 0x80 | len(payload)]) + mask + masked)
                    continue
                if opcode != 1:
                    continue
                try:
                    msg = json.loads(payload.decode("utf-8"))
                except ValueError:
                    continue
                inner = msg.get("message") if isinstance(msg, dict) else None
                if not isinstance(inner, dict):
                    inner = msg if isinstance(msg, dict) else {}
                msg_type = inner.get("type")
                msg_payload = inner.get("payload") if isinstance(inner.get("payload"), dict) else {}
                if msg_type == "refresh_providers_snapshot_response" and (
                    msg_payload.get("requestId") in (None, request_id)
                ):
                    break
                if msg_type == "rpc_error" and msg_payload.get("requestId") == request_id:
                    raise BoxError(msg_payload.get("error") or "Paseo provider refresh failed")
            else:
                raise BoxError(f"timed out waiting for Paseo provider refresh acknowledgement on {sock_path}")
    except OSError as error:
        raise BoxError(f"failed to refresh Paseo provider snapshot at {sock_path}: {error}") from None

    return list_paseo_providers(
        layout, sock_path,
        paseo_bin=paseo_bin, host_profile=host_profile, guest_profile=guest_profile,
    )


def refresh_paseo(
    layout,
    name,
    sock_path,
    *,
    restart=True,
    force=False,
    providers=None,
    timeout=30.0,
    paseo_bin=None,
    podman_bin=None,
    host_profile=None,
    guest_profile=None,
):
    """Refresh in-box Paseo provider snapshots, restarting only when safe or forced."""
    if not restart:
        return soft_refresh_paseo(
            layout,
            sock_path,
            providers=providers,
            timeout=timeout,
            paseo_bin=paseo_bin,
            host_profile=host_profile,
            guest_profile=guest_profile,
        )

    binary = _box_paseo_binary(layout, paseo_bin, host_profile, guest_profile)
    target = f"unix://{sock_path.resolve()}"
    env = podman_env(layout, host_profile=host_profile)

    if not force:
        running = list_running_agents(
            layout, sock_path,
            paseo_bin=binary, host_profile=host_profile, guest_profile=guest_profile,
        )
        if running:
            ids = ", ".join(str(a.get("shortId") or a.get("id") or "?") for a in running[:5])
            raise BoxError(
                f"refusing to restart Paseo for {name!r}: {len(running)} running agent(s) ({ids}); "
                "wait until idle, use --soft for a non-disruptive refresh, or pass --force"
            )

    result = subprocess.run(
        [str(binary), "restart", "--host", target, "--timeout", str(max(5, int(timeout))), "--json"],
        env=env, capture_output=True, text=True,
    )
    if result.returncode != 0:
        detail = (result.stderr or result.stdout).strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to restart in-box Paseo daemon for {name!r}: {detail}")

    wait_for_paseo_socket(
        layout, name, sock_path,
        timeout=timeout, podman_bin=podman_bin, host_profile=host_profile,
    )

    deadline = time.monotonic() + timeout
    provider_list = []
    while time.monotonic() < deadline:
        try:
            provider_list = list_paseo_providers(
                layout, sock_path,
                paseo_bin=binary, host_profile=host_profile, guest_profile=guest_profile,
            )
        except BoxError:
            time.sleep(0.2)
            continue
        if provider_list and not any(
            isinstance(item, dict) and item.get("status") == "loading"
            for item in provider_list
        ):
            return provider_list
        time.sleep(0.2)
    return provider_list
