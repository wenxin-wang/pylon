"""In-box Paseo daemon configuration, readiness checks and host connected-hosts registration."""

import json
from pathlib import Path
import socket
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


def _parse_paseo_hosts_json(raw):
    data = json.loads(raw) if raw.strip() else []
    if isinstance(data, list):
        return data
    if isinstance(data, dict):
        for key in ("hosts", "items", "registrations"):
            if isinstance(data.get(key), list):
                return data[key]
    return []


def register_paseo_host(layout, name, paseo_cfg, sock_path, *, paseo_bin=None, host_profile=None):
    """Idempotently register the box's unix socket on the host Paseo daemon via connected hosts."""
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(paseo_bin) if paseo_bin else resolve_tool("paseo", profile, allow_path=True)
    target = f"unix://{sock_path.resolve()}"
    base_args = _paseo_host_base_args(paseo_cfg)
    env = podman_env(layout, host_profile=host_profile)

    listed = subprocess.run(
        [str(binary), "host", "ls", "--json", *base_args],
        env=env, capture_output=True, text=True,
    )
    if listed.returncode != 0:
        detail = (listed.stderr or listed.stdout).strip() or f"exit code {listed.returncode}"
        raise BoxError(f"failed to list host Paseo connected hosts: {detail}")

    existing = None
    for item in _parse_paseo_hosts_json(listed.stdout):
        if not isinstance(item, dict):
            continue
        meta = item.get("meta") or item.get("metadata") or {}
        if isinstance(meta, dict) and meta.get("sourceKey") == name:
            existing = item
            break

    if existing is None:
        result = subprocess.run(
            [
                str(binary), "host", "add", target,
                "--label", name,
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
    if reg_id and current_conn != target:
        result = subprocess.run(
            [
                str(binary), "host", "update", str(reg_id),
                "--connection", target,
                "--label", name,
                "--meta", f"sourceKey={name}",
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
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(paseo_bin) if paseo_bin else resolve_tool("paseo", guest_profile, profile, allow_path=True)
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


def refresh_paseo(
    layout,
    name,
    sock_path,
    *,
    timeout=30.0,
    paseo_bin=None,
    podman_bin=None,
    host_profile=None,
    guest_profile=None,
):
    """Restart the in-box Paseo daemon worker so provider/model snapshots (e.g. opencode serve) reload."""
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(paseo_bin) if paseo_bin else resolve_tool("paseo", guest_profile, profile, allow_path=True)
    target = f"unix://{sock_path.resolve()}"
    env = podman_env(layout, host_profile=host_profile)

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
    providers = []
    while time.monotonic() < deadline:
        try:
            providers = list_paseo_providers(
                layout, sock_path,
                paseo_bin=binary, host_profile=host_profile, guest_profile=guest_profile,
            )
        except BoxError:
            time.sleep(0.2)
            continue
        if providers and not any(
            isinstance(item, dict) and item.get("status") == "loading"
            for item in providers
        ):
            return providers
        time.sleep(0.2)
    return providers
