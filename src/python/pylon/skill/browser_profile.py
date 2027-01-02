"""Manage role login snapshots and independent browser task profiles."""

# Adapted from public uraj 1e434fd433fb872225f2d20cca9df174ff278d77 (MIT).

import argparse
import base64
import fcntl
import hashlib
import json
import os
import re
import secrets
import shutil
import socket
import struct
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request
import uuid
from pathlib import Path

ROOT = Path(os.environ.get(
    "BROWSER_PROFILE_ROOT", str(Path.home() / ".local/state/agent-browser")
))
# Where `publish' writes snapshots and `create' reads them; defaults to ROOT.
# A sandbox that only forks tasks sees another identity's published snapshots
# here, read-only, and sets BROWSER_PROFILE_IDENTITY_HINT to refuse login.
PUBLISHED = os.environ.get("BROWSER_PROFILE_PUBLISHED")
IDENTITY_HINT = os.environ.get("BROWSER_PROFILE_IDENTITY_HINT")
VOLATILE = {
    "SingletonLock",
    "SingletonSocket",
    "SingletonCookie",
    "DevToolsActivePort",
}


def ensure_stopped(profile):
    """Refuse to copy or delete a profile while a local browser uses it."""
    target = str(profile.resolve())
    for proc in Path("/proc").glob("[0-9]*/cmdline"):
        try:
            args = proc.read_bytes().decode(errors="replace").split("\0")
        except FileNotFoundError:
            continue
        except PermissionError:
            raise RuntimeError(
                "Cannot inspect browser processes safely"
            ) from None
        for index, arg in enumerate(args):
            value = None
            if arg.startswith("--user-data-dir="):
                value = arg.split("=", 1)[1]
            elif arg == "--user-data-dir" and index + 1 < len(args):
                value = args[index + 1]
            if value and str(Path(value).resolve()) == target:
                raise RuntimeError(
                    f"Browser still uses {profile}; close it first"
                )


def clear_stale_lock(profile):
    """Drop the lock of a browser that ended with an earlier sandbox."""
    lock = profile / "SingletonLock"
    if not lock.is_symlink():
        return
    # Chromium checks a lock from its own host, but refuses another host's as
    # "in use".  Recreated sandboxes get a new hostname and a workspace has one
    # sandbox, so a lock naming another host cannot be a browser still running.
    if os.readlink(lock).rpartition("-")[0] == socket.gethostname():
        return
    ensure_stopped(profile)
    for name in VOLATILE:
        (profile / name).unlink(missing_ok=True)


def browser(profile, session, args):
    forbidden = (
        "--session",
        "--profile",
        "--cdp",
        "--auto-connect",
        "--args",
        "--config",
    )
    if any(arg.split("=", 1)[0] in forbidden for arg in args):
        raise RuntimeError(
            "Do not override the managed browser connection/profile"
        )
    env = os.environ.copy()
    for key in (
        "AGENT_BROWSER_PROFILE",
        "AGENT_BROWSER_SESSION",
        "AGENT_BROWSER_CDP",
    ):
        env.pop(key, None)
    clear_stale_lock(profile)
    subprocess.run(
        [
            "agent-browser",
            "--session",
            session,
            "--profile",
            str(profile),
            *args,
        ],
        env=env,
        check=True,
    )


def copy_profile(source, destination):
    shutil.copytree(
        source,
        destination,
        symlinks=True,
        ignore=lambda _directory, names: set(names) & VOLATILE,
    )


def published():
    return Path(PUBLISHED) if PUBLISHED else ROOT


def identity():
    path = ROOT / "identity"
    legacy = ROOT / "profile"
    if not path.exists() and legacy.exists():
        ensure_stopped(legacy)
        legacy.rename(path)
    path.mkdir(mode=0o700, exist_ok=True)
    return path


def task_path(name):
    if not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9_-]{0,63}", name):
        raise RuntimeError(
            "Task ID must be 1-64 letters, digits, underscores or hyphens"
        )
    path = ROOT / "tasks" / name
    if path.is_symlink():
        raise RuntimeError("Task directory must not be a symlink")
    return path


def _dashboard_env():
    env = os.environ.copy()
    for key in (
        "AGENT_BROWSER_HEADED",
        "AGENT_BROWSER_EXECUTABLE_PATH",
        "AGENT_BROWSER_ARGS",
    ):
        env.pop(key, None)
    return env


def _browser_env():
    env = os.environ.copy()
    for key in (
        "AGENT_BROWSER_PROFILE",
        "AGENT_BROWSER_SESSION",
        "AGENT_BROWSER_CDP",
    ):
        env.pop(key, None)
    return env


def _validate_port(port):
    if not isinstance(port, int) or isinstance(port, bool) or not (1 <= port <= 65535):
        raise RuntimeError(f"Invalid port {port!r}: expected integer 1-65535")
    return port


def _validate_handover_id(handover_id):
    if not isinstance(handover_id, str) or not re.fullmatch(
        r"[a-zA-Z0-9][a-zA-Z0-9_-]{0,63}", handover_id
    ):
        raise RuntimeError(
            "Handover ID must be 1-64 letters, digits, underscores or hyphens"
        )
    return handover_id


def _handovers_dir():
    path = ROOT / "runtime" / "handovers"
    path.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(path, 0o700)
    return path


def _save_json_atomic(path, payload):
    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    tmp_path = None
    try:
        with tempfile.NamedTemporaryFile(
            "w",
            encoding="utf-8",
            dir=path.parent,
            prefix=f".{path.name}.",
            suffix=".tmp",
            delete=False,
        ) as handle:
            tmp_path = Path(handle.name)
            os.chmod(tmp_path, 0o600)
            handle.write(json.dumps(payload, indent=2) + "\n")
        os.replace(tmp_path, path)
        tmp_path = None
    finally:
        if tmp_path is not None:
            tmp_path.unlink(missing_ok=True)


def _list_active_handovers(exclude_id=None):
    directory = ROOT / "runtime" / "handovers"
    if not directory.is_dir():
        return []
    records = []
    for entry in sorted(directory.glob("*.json")):
        if entry.is_symlink():
            continue
        hid = entry.stem
        if exclude_id and hid == exclude_id:
            continue
        try:
            data = json.loads(entry.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(data, dict) and data.get("handover_id") == hid:
            records.append((entry, data))
    return records


def _parse_box_publish_list(stdout):
    forwards = []
    lines = [line.strip() for line in stdout.splitlines() if line.strip()]
    if lines == ["no published ports"]:
        return forwards
    for line in lines:
        parts = line.split("\t")
        if len(parts) != 3:
            raise RuntimeError(
                f"Unexpected 'pylon box-publish list' output line: {line!r}"
            )
        port_str, scope, url = parts
        if not port_str.isdigit():
            raise RuntimeError(
                f"Invalid guest port in 'pylon box-publish list': {line!r}"
            )
        port = _validate_port(int(port_str))
        forwards.append((port, scope.strip(), url.strip()))
    return forwards


def _box_publish_list():
    try:
        proc = subprocess.run(
            ["pylon", "box-publish", "list"],
            text=True,
            capture_output=True,
            check=False,
        )
    except OSError as exc:
        raise RuntimeError(
            f"pylon box-publish list failed: {exc}"
        ) from None
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "").strip()
        raise RuntimeError(
            f"pylon box-publish list failed (exit {proc.returncode}): {detail}"
        )
    return _parse_box_publish_list(proc.stdout)


def _box_publish_localhost(port):
    port = _validate_port(port)
    try:
        proc = subprocess.run(
            ["pylon", "box-publish", "publish", str(port), "--scope", "localhost"],
            text=True,
            capture_output=True,
            check=False,
        )
    except OSError as exc:
        raise RuntimeError(
            f"pylon box-publish publish failed: {exc}"
        ) from None
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "").strip()
        raise RuntimeError(
            f"pylon box-publish publish failed (exit {proc.returncode}): {detail}"
        )
    lines = [line.strip() for line in proc.stdout.splitlines() if line.strip()]
    if not lines:
        raise RuntimeError("pylon box-publish publish returned empty output")
    url = lines[-1]
    parsed = urllib.parse.urlparse(url)
    if parsed.scheme != "http" or parsed.hostname != "127.0.0.1" or not parsed.port:
        raise RuntimeError(
            f"pylon box-publish publish returned non-localhost URL: {url!r}"
        )
    return url, parsed.port


def _box_unpublish_localhost(port):
    port = _validate_port(port)
    try:
        proc = subprocess.run(
            ["pylon", "box-publish", "unpublish", str(port), "--scope", "localhost"],
            text=True,
            capture_output=True,
            check=False,
        )
    except OSError as exc:
        raise RuntimeError(
            f"pylon box-publish unpublish failed: {exc}"
        ) from None
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "").strip()
        raise RuntimeError(
            f"pylon box-publish unpublish failed (exit {proc.returncode}): {detail}"
        )


def _dashboard_start(port):
    port = _validate_port(port)
    subprocess.run(
        ["agent-browser", "dashboard", "start", "--port", str(port)],
        env=_dashboard_env(),
        check=True,
    )


def _dashboard_stop():
    subprocess.run(
        ["agent-browser", "dashboard", "stop"],
        env=_dashboard_env(),
        check=True,
    )


def _probe_dashboard_sessions(port, timeout=2.0):
    origin = f"http://127.0.0.1:{port}"
    request = urllib.request.Request(
        origin + "/api/sessions",
        headers={"Origin": origin},
    )
    try:
        with urllib.request.urlopen(request, timeout=timeout) as response:
            if getattr(response, "status", 200) != 200:
                return None
            data = json.load(response)
            return data if isinstance(data, list) else None
    except (OSError, urllib.error.URLError, ValueError):
        return None


def _pick_free_loopback_port(forbidden_ports, default_port=4848):
    if default_port not in forbidden_ports:
        try:
            with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as probe:
                probe.bind(("127.0.0.1", default_port))
                return default_port
        except OSError:
            pass
    for _ in range(64):
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as probe:
            probe.bind(("127.0.0.1", 0))
            candidate = probe.getsockname()[1]
        if candidate not in forbidden_ports:
            return candidate
    raise RuntimeError("Could not find a free loopback port without a 'lan' forward")


def _poll_session_stream_port(port, session_name, timeout=10.0):
    deadline = time.monotonic() + timeout
    while True:
        sessions = _probe_dashboard_sessions(port, timeout=2.0)
        if sessions is not None:
            for entry in sessions:
                if isinstance(entry, dict) and entry.get("session") == session_name:
                    stream_port = entry.get("port")
                    if isinstance(stream_port, int) and not isinstance(stream_port, bool):
                        return _validate_port(stream_port)
        if time.monotonic() >= deadline:
            raise RuntimeError(
                f"Session {session_name!r} did not appear on dashboard port {port}"
            )
        time.sleep(0.2)


def _parse_viewport_output(stdout):
    text = (stdout or "").strip()
    if not text:
        raise RuntimeError("Empty output from browser viewport eval")
    data = json.loads(text)
    if isinstance(data, dict) and isinstance(data.get("data"), dict) and "result" in data["data"]:
        data = data["data"]["result"]
    if (
        isinstance(data, list)
        and len(data) == 2
        and all(isinstance(v, (int, float)) and not isinstance(v, bool) and v >= 1 for v in data)
    ):
        return int(round(data[0])), int(round(data[1]))
    raise RuntimeError(f"Unexpected viewport eval output: {text!r}")


def _sync_viewport(profile, session_name):
    clear_stale_lock(profile)
    env = _browser_env()
    proc = subprocess.run(
        [
            "agent-browser",
            "--session",
            session_name,
            "--profile",
            str(profile),
            "eval",
            "[innerWidth, innerHeight]",
        ],
        env=env,
        text=True,
        capture_output=True,
        check=True,
    )
    width, height = _parse_viewport_output(proc.stdout)
    subprocess.run(
        [
            "agent-browser",
            "--session",
            session_name,
            "--profile",
            str(profile),
            "set",
            "viewport",
            str(width),
            str(height),
        ],
        env=env,
        check=True,
    )
    return [width, height]


def _receive_ws_frame(port, stream_port, timeout=15.0):
    """Verify the dashboard streams an actual rendered frame over WebSocket."""
    origin = f"http://127.0.0.1:{port}"
    key = base64.b64encode(os.urandom(16)).decode()
    deadline = time.monotonic() + timeout

    def remaining():
        left = deadline - time.monotonic()
        if left <= 0:
            raise RuntimeError("Timed out waiting for dashboard WebSocket frame")
        return left

    with socket.create_connection(("127.0.0.1", port), timeout=remaining()) as conn:
        conn.settimeout(remaining())
        conn.sendall(
            (
                f"GET /api/session/{stream_port}/stream HTTP/1.1\r\n"
                f"Host: 127.0.0.1:{port}\r\n"
                f"Upgrade: websocket\r\n"
                f"Connection: Upgrade\r\n"
                f"Sec-WebSocket-Key: {key}\r\n"
                f"Sec-WebSocket-Version: 13\r\n"
                f"Origin: {origin}\r\n\r\n"
            ).encode("ascii")
        )
        buffered = b""
        while b"\r\n\r\n" not in buffered:
            conn.settimeout(remaining())
            chunk = conn.recv(4096)
            if not chunk:
                raise RuntimeError("Dashboard closed during WebSocket handshake")
            buffered += chunk
            if len(buffered) > 65536:
                raise RuntimeError("Oversized WebSocket handshake response")
        headers, buffered = buffered.split(b"\r\n\r\n", 1)
        expected_accept = base64.b64encode(
            hashlib.sha1(
                (key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode("ascii")
            ).digest()
        )
        if b" 101 " not in headers or expected_accept not in headers:
            raise RuntimeError("Dashboard rejected WebSocket stream handshake")

        def read_exact(size):
            nonlocal buffered
            while len(buffered) < size:
                conn.settimeout(remaining())
                chunk = conn.recv(max(4096, size - len(buffered)))
                if not chunk:
                    raise RuntimeError("Dashboard closed before a frame arrived")
                buffered += chunk
            out, buffered = buffered[:size], buffered[size:]
            return out

        while True:
            first, second = read_exact(2)
            opcode = first & 0x0F
            length = second & 0x7F
            if length == 126:
                length = struct.unpack("!H", read_exact(2))[0]
            elif length == 127:
                length = struct.unpack("!Q", read_exact(8))[0]
            if length >= 16 * 1024 * 1024:
                raise RuntimeError("Oversized WebSocket frame from dashboard")
            if second & 0x80:
                raise RuntimeError("Server WebSocket frame must be unmasked")
            payload = read_exact(length)
            if opcode == 8:
                raise RuntimeError("Dashboard closed the image stream")
            if opcode == 9:
                # Respond to ping with masked pong per RFC 6455.
                mask = os.urandom(4)
                masked = bytes(b ^ mask[i % 4] for i, b in enumerate(payload[:125]))
                conn.sendall(bytes([0x8A, 0x80 | len(masked)]) + mask + masked)
                continue
            if opcode == 1:
                try:
                    message = json.loads(payload)
                except ValueError:
                    continue
                if isinstance(message, dict) and message.get("type") == "frame":
                    raw_data = message.get("data")
                    if not isinstance(raw_data, str) or not raw_data:
                        raise RuntimeError("Dashboard sent empty frame payload")
                    image = base64.b64decode(raw_data, validate=True)
                    if len(image) <= 100:
                        raise RuntimeError("Dashboard sent an unexpectedly tiny frame")
                    return len(image)


def _rollback_handover(port, *, started_dashboard, created_localhost_forward):
    errors = []
    if started_dashboard:
        try:
            _dashboard_stop()
        except Exception as exc:
            errors.append(f"dashboard stop failed: {exc}")
    if created_localhost_forward:
        try:
            _box_unpublish_localhost(port)
        except Exception as exc:
            errors.append(f"unpublish localhost:{port} failed: {exc}")
    return errors


def _handover_start(target, requested_port=None):
    os.umask(0o077)
    if requested_port is not None:
        _validate_port(requested_port)
    ROOT.mkdir(parents=True, exist_ok=True)
    if target == "identity":
        if IDENTITY_HINT:
            raise RuntimeError(IDENTITY_HINT)
        profile = identity()
        session_name = "role-identity"
    else:
        path = task_path(target)
        profile = path / "profile"
        if not profile.is_dir():
            raise RuntimeError("Unknown task")
        session_name = "task-" + target

    # Step 1: Pre-check existing forwards; fail closed if box-publish list fails.
    pre_forwards = _box_publish_list()
    lan_ports = {p for p, scope, _ in pre_forwards if scope == "lan"}
    localhost_ports = {p: url for p, scope, url in pre_forwards if scope == "localhost"}

    # Step 2: Choose or validate dashboard port and start dashboard if not running.
    started_dashboard = False
    port = None
    if requested_port is not None:
        port = _validate_port(requested_port)
        if port in lan_ports:
            raise RuntimeError(
                f"Refusing to use port {port}: guest port {port} already has a 'lan' forward"
            )
        if _probe_dashboard_sessions(port) is None:
            _dashboard_start(port)
            started_dashboard = True
    else:
        # Check any recorded active handover ports first, then default 4848.
        candidate_ports = []
        for _, record in _list_active_handovers():
            rec_port = record.get("port")
            if isinstance(rec_port, int) and rec_port not in candidate_ports:
                candidate_ports.append(rec_port)
        if 4848 not in candidate_ports:
            candidate_ports.append(4848)
        for cand in candidate_ports:
            if _probe_dashboard_sessions(cand) is not None:
                if cand in lan_ports:
                    raise RuntimeError(
                        f"Existing dashboard on port {cand} has a 'lan' forward; "
                        f"refusing handover—alert the human immediately"
                    )
                port = cand
                break
        if port is None:
            port = _pick_free_loopback_port(lan_ports, default_port=4848)
            _dashboard_start(port)
            started_dashboard = True

    created_localhost_forward = False
    try:
        # Step 3: Verify dashboard readiness before publishing.
        stream_port = _poll_session_stream_port(port, session_name)
        viewport = _sync_viewport(profile, session_name)
        frame_bytes = _receive_ws_frame(port, stream_port)

        # Step 4: Publish to host loopback only.
        had_localhost_before = port in localhost_ports
        url, host_port = _box_publish_localhost(port)
        created_localhost_forward = not had_localhost_before
    except Exception as exc:
        rb_errors = _rollback_handover(
            port,
            started_dashboard=started_dashboard,
            created_localhost_forward=created_localhost_forward,
        )
        suffix = f" (rollback issues: {'; '.join(rb_errors)})" if rb_errors else ""
        raise RuntimeError(f"Handover failed before completion: {exc}{suffix}") from None

    # Step 5: Post-publish LAN check; abort immediately on LAN forward or list failure.
    try:
        post_forwards = _box_publish_list()
    except Exception as exc:
        rb_errors = _rollback_handover(
            port,
            started_dashboard=started_dashboard,
            created_localhost_forward=created_localhost_forward,
        )
        alert = (
            ""
            if started_dashboard
            else f" Dashboard on port {port} belongs to another session—alert the human immediately that exposure status on port {port} could not be verified."
        )
        suffix = f" (rollback issues: {'; '.join(rb_errors)})" if rb_errors else ""
        raise RuntimeError(
            f"Aborted handover: post-publish box-publish list failed: {exc}.{alert}{suffix}"
        ) from None

    post_lan_ports = {p for p, scope, _ in post_forwards if scope == "lan"}
    if port in post_lan_ports:
        rb_errors = _rollback_handover(
            port,
            started_dashboard=started_dashboard,
            created_localhost_forward=created_localhost_forward,
        )
        alert = (
            ""
            if started_dashboard
            else f" Dashboard on port {port} belongs to another session—alert the human immediately that port {port} is exposed on the LAN."
        )
        suffix = f" (rollback issues: {'; '.join(rb_errors)})" if rb_errors else ""
        raise RuntimeError(
            f"Aborted handover: guest port {port} has an active 'lan' forward.{alert}{suffix}"
        )

    handover_id = f"ho_{secrets.token_hex(6)}"
    record = {
        "handover_id": handover_id,
        "target": target,
        "session": session_name,
        "port": port,
        "stream_port": stream_port,
        "url": url,
        "host_port": host_port,
        "started_dashboard": started_dashboard,
        "created_localhost_forward": created_localhost_forward,
        "created_at": time.time(),
    }
    lock_path = ROOT / "runtime" / "handover.lock"
    lock_path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with lock_path.open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        _save_json_atomic(_handovers_dir() / f"{handover_id}.json", record)

    return {
        "handover_id": handover_id,
        "session": session_name,
        "port": port,
        "stream_port": stream_port,
        "url": url,
        "host_port": host_port,
        "viewport": viewport,
        "frame_bytes": frame_bytes,
        "started_dashboard": started_dashboard,
        "created_localhost_forward": created_localhost_forward,
        "ssh_forward_hint": f"ssh -N -L 4848:127.0.0.1:{host_port} USER@HOST",
        "stop_command": f"browser-profile handover stop {handover_id}",
    }


def _handover_stop(handover_id):
    handover_id = _validate_handover_id(handover_id)
    os.umask(0o077)
    lock_path = ROOT / "runtime" / "handover.lock"
    lock_path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with lock_path.open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        record_path = _handovers_dir() / f"{handover_id}.json"
        if record_path.is_symlink() or not record_path.exists():
            raise RuntimeError(f"Unknown handover ID: {handover_id}")
        try:
            record = json.loads(record_path.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise RuntimeError(f"Failed to read handover state {handover_id}: {exc}") from None
        if not isinstance(record, dict) or record.get("handover_id") != handover_id:
            raise RuntimeError(f"Invalid handover state for {handover_id}")

        port = _validate_port(record["port"])
        started_dashboard = bool(record.get("started_dashboard"))
        created_localhost_forward = bool(record.get("created_localhost_forward"))

        others = _list_active_handovers(exclude_id=handover_id)
        same_port_others = [(p, d) for p, d in others if d.get("port") == port]

        dashboard_stopped = False
        localhost_unpublished = False
        transferred_dashboard = False
        transferred_localhost = False

        if started_dashboard:
            if others:
                other_path, other_data = others[0]
                if not other_data.get("started_dashboard"):
                    other_data["started_dashboard"] = True
                    _save_json_atomic(other_path, other_data)
                transferred_dashboard = True
            else:
                _dashboard_stop()
                dashboard_stopped = True
            record["started_dashboard"] = False
            _save_json_atomic(record_path, record)

        if created_localhost_forward:
            if same_port_others:
                other_path, other_data = same_port_others[0]
                if not other_data.get("created_localhost_forward"):
                    other_data["created_localhost_forward"] = True
                    _save_json_atomic(other_path, other_data)
                transferred_localhost = True
            else:
                _box_unpublish_localhost(port)
                localhost_unpublished = True

        record_path.unlink(missing_ok=True)
        return {
            "handover_id": handover_id,
            "port": port,
            "dashboard_stopped": dashboard_stopped,
            "localhost_unpublished": localhost_unpublished,
            "transferred_dashboard": transferred_dashboard,
            "transferred_localhost": transferred_localhost,
            "state_cleaned": True,
        }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="action", required=True)
    login = sub.add_parser("login")
    login.add_argument("url")
    run_login = sub.add_parser("identity")
    run_login.add_argument("command", nargs=argparse.REMAINDER)
    sub.add_parser("publish")
    sub.add_parser("create")
    dashboard = sub.add_parser(
        "dashboard", help="view and control this environment's browser sessions"
    )
    dashboard.add_argument("command", nargs=argparse.REMAINDER)
    handover = sub.add_parser(
        "handover",
        help="safely start or stop a localhost-only dashboard handover for human control",
    )
    handover_sub = handover.add_subparsers(dest="handover_action", required=True)
    ho_start = handover_sub.add_parser("start", help="verify readiness and publish dashboard on localhost")
    ho_start.add_argument("target", help="task ID or 'identity'")
    ho_start.add_argument("--port", type=int, help="optional dashboard loopback port (default: reuse or pick free)")
    ho_stop = handover_sub.add_parser("stop", help="clean up resources started by a handover")
    ho_stop.add_argument("handover_id", help="handover ID returned by 'handover start'")
    for action in ("run", "finish"):
        task = sub.add_parser(action)
        task.add_argument("task")
        if action == "run":
            task.add_argument("command", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    # Older skill instructions may put dashboard after identity/run. It is
    # environment-wide even there, so use the same clean startup path.
    if args.action in ("identity", "run") and args.command[:1] == ["dashboard"]:
        args.action = "dashboard"
        args.command = args.command[1:]
    if args.action == "handover":
        if args.handover_action == "start":
            print(json.dumps(_handover_start(args.target, requested_port=args.port)))
        else:
            print(json.dumps(_handover_stop(args.handover_id)))
        return
    if args.action == "dashboard":
        # Keep the launcher's socket directory: host identities, contained
        # tasks and OpenClaw roles each discover their own running daemons.
        # This needs neither a profile nor the lifecycle lock.
        # Dashboard commands select only a session, without its --profile.
        # In 0.38.2 these inherited defaults force a launch command that drops
        # the existing profile. Running daemons already retain their settings.
        subprocess.run(
            ["agent-browser", "dashboard", *args.command],
            env=_dashboard_env(),
            check=True,
        )
        return
    os.umask(0o077)
    ROOT.mkdir(parents=True, exist_ok=True)
    # Serialize managed lifecycle operations; browser daemons outlive this lock.
    with (ROOT / "profile-manager.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if IDENTITY_HINT and args.action in ("login", "identity", "publish"):
            raise RuntimeError(IDENTITY_HINT)
        if args.action in ("login", "identity"):
            command = (
                ["open", args.url] if args.action == "login" else args.command
            )
            if not command:
                parser.error("a browser command is required")
            browser(identity(), "role-identity", command)
        elif args.action == "publish":
            source = identity()
            browser(source, "role-identity", ["close"])
            for attempt in range(50):
                try:
                    ensure_stopped(source)
                    break
                except RuntimeError:
                    if attempt == 49:
                        raise
                    time.sleep(0.1)
            snapshots = published() / "snapshots"
            snapshots.mkdir(parents=True, exist_ok=True)
            version = uuid.uuid4().hex
            destination = snapshots / version
            try:
                copy_profile(source, destination)
                pending = published() / "current.new"
                pending.unlink(missing_ok=True)
                pending.symlink_to(Path("snapshots") / version)
                pending.replace(published() / "current")
            except Exception:
                shutil.rmtree(destination, ignore_errors=True)
                raise
            print(json.dumps({"snapshot": version}))
        elif args.action == "create":
            # Pin one version: a host may publish without holding our lock.
            source = (published() / "current").resolve()
            # Public sites need no login snapshot.
            name = uuid.uuid4().hex
            destination = task_path(name)
            destination.parent.mkdir(exist_ok=True)
            result = {"task": name}
            try:
                if source.is_dir():
                    copy_profile(source, destination / "profile")
                else:
                    (destination / "profile").mkdir(parents=True)
                    result["logins"] = False
            except Exception:
                shutil.rmtree(destination, ignore_errors=True)
                raise
            print(json.dumps(result))
        else:
            path = task_path(args.task)
            profile = path / "profile"
            if not profile.is_dir():
                raise RuntimeError("Unknown task")
            if args.action == "run":
                if not args.command:
                    parser.error("a browser command is required")
                browser(profile, "task-" + args.task, args.command)
            else:
                browser(profile, "task-" + args.task, ["close"])
                ensure_stopped(profile)
                shutil.rmtree(path)


if __name__ == "__main__":
    try:
        main()
    except (RuntimeError, OSError, subprocess.CalledProcessError) as error:
        sys.exit(str(error))
