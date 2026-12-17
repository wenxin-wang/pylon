"""Unit tests for Claude Code, OpenCode and Antigravity auth, sync_auth and refresh_paseo."""

import json
import os
from pathlib import Path
import socket
import stat
import struct
import tempfile
import threading
import unittest

from pylon.box import BoxError, Layout, agent_auth, create_box, refresh_paseo, secret_service, sync_auth
from pylon.box.config import PASEO_SOCKET_NAME


def _write_file(path, text, mode=0o600):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    os.chmod(path, mode)


class AgentAuthTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="pylon-agent-auth-")
        self.root = Path(self.tmp.name)
        self.host_home = self.root / "host"
        self.box_home = self.root / "box"
        self.host_home.mkdir(mode=0o700)
        self.box_home.mkdir(mode=0o700)

    def tearDown(self):
        self.tmp.cleanup()

    def test_models_rejects_non_regular_files(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.host_home / rel
        target = self.box_home / rel
        source.parent.mkdir(parents=True)
        os.mkfifo(source)
        with self.assertRaisesRegex(ValueError, "regular file"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        self.assertFalse(target.parent.exists())
        source.unlink()
        source.write_text("# host")
        target.parent.mkdir(parents=True)
        os.mkfifo(target)
        with self.assertRaisesRegex(ValueError, "regular file"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home, force=True)
        self.assertTrue(target.is_fifo())

    def test_models_rejects_host_symlink_and_oversized_file(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.host_home / rel
        source.parent.mkdir(parents=True)
        other = self.host_home / "other"
        other.write_text("# other")
        source.symlink_to(other)
        with self.assertRaises(OSError):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        source.unlink()
        source.write_bytes(b"x" * (agent_auth.MAX_FILE_SIZE + 1))
        with self.assertRaisesRegex(ValueError, "too large"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        self.assertFalse((self.box_home / rel).exists())

    def test_models_never_follows_box_symlinks(self):
        rel = Path(".config/agent-collaboration/models.toml")
        _write_file(self.host_home / rel, "# host")
        outside = self.root / "outside"
        _write_file(outside / rel, "# unchanged", mode=0o644)
        for i in range(len(rel.parts) + 1):
            part = Path(*rel.parts[:i])
            home = self.box_home / f"box-{i}"
            link = home / part
            link.parent.mkdir(parents=True, exist_ok=True)
            link.symlink_to(outside / part)
            for force in (False, True):
                with self.subTest(part=part, force=force), self.assertRaises((OSError, ValueError)):
                    agent_auth.sync_models(home, host_home=self.host_home, force=force)
                self.assertTrue(link.is_symlink())
                self.assertEqual((outside / rel).read_text(), "# unchanged")
                self.assertEqual(stat.S_IMODE((outside / rel).stat().st_mode), 0o644)

    def test_claude_copies_settings_symlink_without_host_hooks(self):
        target = self.host_home / ".claude/settings.json.new-api"
        _write_file(
            target,
            json.dumps({
                "env": {
                    "ANTHROPIC_AUTH_TOKEN": "test-token",
                    "ANTHROPIC_BASE_URL": "https://api.example.invalid",
                },
                "model": "claude-opus-5-5",
                "skipDangerousModePermissionPrompt": True,
                "hooks": {"SessionStart": [{"command": "/host/only/hook.sh"}]},
            }),
            mode=0o644,
        )
        (self.host_home / ".claude/settings.json").symlink_to(target)

        # Pre-existing box hooks must be preserved when auth settings are merged.
        _write_file(
            self.box_home / ".claude/settings.json",
            json.dumps({"hooks": {"PreCompact": [{"command": "/run/box-agent-policy/hook"}]}}),
            mode=0o600,
        )

        result = agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home)
        self.assertEqual(result, "copied")

        box_settings = json.loads((self.box_home / ".claude/settings.json").read_text(encoding="utf-8"))
        self.assertEqual(box_settings["env"]["ANTHROPIC_AUTH_TOKEN"], "test-token")
        self.assertEqual(box_settings["model"], "claude-opus-5-5")
        self.assertTrue(box_settings["skipDangerousModePermissionPrompt"])
        self.assertEqual(box_settings["hooks"], {"PreCompact": [{"command": "/run/box-agent-policy/hook"}]})
        self.assertEqual(stat.S_IMODE((self.box_home / ".claude/settings.json").stat().st_mode), 0o600)

        claude_json = json.loads((self.box_home / ".claude.json").read_text(encoding="utf-8"))
        self.assertTrue(claude_json["hasCompletedOnboarding"])

        # Subsequent initialization without force retains existing credentials.
        self.assertEqual(
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )

    def test_claude_copies_oauth_credentials_and_rejects_world_readable(self):
        creds = self.host_home / ".claude/.credentials.json"
        _write_file(creds, json.dumps({"claudeAiOauth": {"accessToken": "tok"}}), mode=0o644)
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home)

        os.chmod(creds, 0o600)
        self.assertEqual(
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        copied = self.box_home / ".claude/.credentials.json"
        self.assertEqual(json.loads(copied.read_text(encoding="utf-8"))["claudeAiOauth"]["accessToken"], "tok")
        self.assertEqual(stat.S_IMODE(copied.stat().st_mode), 0o600)

    def test_claude_allow_missing_and_login_mode(self):
        self.assertEqual(
            agent_auth.initialize_claude(
                self.box_home, "copy-host", host_home=self.host_home, allow_missing=True
            ),
            "absent",
        )
        with self.assertRaisesRegex(ValueError, "no credentials"):
            agent_auth.initialize_claude(
                self.box_home, "copy-host", host_home=self.host_home, allow_missing=False
            )
        self.assertEqual(agent_auth.initialize_claude(self.box_home, "login"), "login")

    def test_opencode_copies_auth_and_config_and_force_updates(self):
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth", "access": "a1", "refresh": "r1", "expires": 0}}),
            mode=0o600,
        )
        _write_file(
            self.host_home / ".config/opencode/opencode.json",
            json.dumps({"model": "github-copilot/gemini-4-neon"}),
            mode=0o644,
        )

        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        box_auth = self.box_home / ".local/share/opencode/auth.json"
        box_cfg = self.box_home / ".config/opencode/opencode.json"
        self.assertEqual(stat.S_IMODE(box_auth.stat().st_mode), 0o600)
        self.assertEqual(stat.S_IMODE(box_cfg.stat().st_mode), 0o600)
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a1"
        )

        # Retained without force.
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth", "access": "a2", "refresh": "r2", "expires": 0}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a1"
        )

        # Force replaces with updated host credentials.
        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home, force=True),
            "copied",
        )
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a2"
        )

    def test_opencode_rejects_world_readable_auth_json(self):
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth"}}),
            mode=0o644,
        )
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home)

    def test_opencode_retains_or_replaces_config_link_without_following_it(self):
        rel = Path(".config/opencode/opencode.json")
        _write_file(self.host_home / rel, '{"model": "example"}')
        local = self.root / "local.json"
        local.write_text("{}")
        link = self.box_home / rel
        link.parent.mkdir(parents=True)
        link.symlink_to(local)
        for force, result in ((False, "retained"), (True, "copied")):
            self.assertEqual(agent_auth.initialize_opencode(
                self.box_home, "copy-host", host_home=self.host_home, force=force,
            ), result)
            self.assertEqual(link.is_symlink(), not force)
            self.assertEqual(local.read_text(), "{}")

    def test_antigravity_copies_unified_and_legacy_files_and_force_switches(self):
        unified_src = self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified"
        _write_file(
            unified_src,
            json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "u1"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        box_unified = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified"
        box_flag = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified-session"
        self.assertTrue(box_unified.is_file())
        self.assertTrue(box_flag.is_file())
        self.assertEqual(stat.S_IMODE(box_unified.stat().st_mode), 0o600)
        self.assertEqual(stat.S_IMODE(box_flag.stat().st_mode), 0o600)

        # Retained without force.
        _write_file(
            unified_src,
            json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "u2"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )
        self.assertEqual(
            json.loads(box_unified.read_text(encoding="utf-8"))["token"]["access_token"], "u1"
        )

        # Switch host to legacy token and force-sync: removes stale unified files.
        unified_src.unlink()
        legacy_src = self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token"
        _write_file(
            legacy_src,
            json.dumps({"auth_method": "oauth", "token": {"access_token": "l1"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(
                self.box_home, "copy-host", host_home=self.host_home, force=True
            ),
            "copied",
        )
        box_legacy = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token"
        self.assertTrue(box_legacy.is_file())
        self.assertFalse(box_unified.exists())
        self.assertFalse(box_flag.exists())
        self.assertEqual(
            json.loads(box_legacy.read_text(encoding="utf-8"))["token"]["access_token"], "l1"
        )

    def test_antigravity_rejects_world_readable_token_file(self):
        _write_file(
            self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified",
            json.dumps({"unified": True}),
            mode=0o644,
        )
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home)

    def test_antigravity_keyring_fallback_and_locked_handling(self):
        queries = []

        def fake_keyring(attrs):
            queries.append(dict(attrs))
            if attrs == {"service": "gemini", "username": "antigravity-unified"}:
                return json.dumps({"auth_method": "oauth", "unified": True}).encode("utf-8")
            return None

        self.assertEqual(
            agent_auth.initialize_antigravity(
                self.box_home,
                "copy-host",
                host_home=self.host_home,
                keyring_reader=fake_keyring,
            ),
            "copied",
        )
        self.assertEqual(queries, [{"service": "gemini", "username": "antigravity-unified"}])
        self.assertTrue(
            (self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified").is_file()
        )
        self.assertTrue(
            (self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified-session").is_file()
        )

        # Locked keyring fails explicitly when allow_missing=False, degrades to absent when True.
        def locked_keyring(_attrs):
            raise secret_service.SecretServiceLockedError("keyring is locked")

        box2 = self.root / "box-locked"
        box2.mkdir(mode=0o700)
        self.assertEqual(
            agent_auth.initialize_antigravity(
                box2,
                "copy-host",
                host_home=self.host_home,
                allow_missing=True,
                keyring_reader=locked_keyring,
            ),
            "absent",
        )
        with self.assertRaisesRegex(ValueError, "locked"):
            agent_auth.initialize_antigravity(
                box2,
                "copy-host",
                host_home=self.host_home,
                allow_missing=False,
                keyring_reader=locked_keyring,
            )

    def test_secret_service_dbus_wire_protocol_roundtrip(self):
        bus_path = self.root / "fake-dbus.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(str(bus_path))
        srv.listen(4)
        srv.settimeout(2.0)

        mode = {"locked": False, "closed": False}

        def send_reply(conn, reply_serial, body_sig, write_body):
            body = secret_service._DBusWriter()
            if write_body:
                write_body(body)
            hdr = secret_service._DBusWriter()
            hdr.u8(ord("l"))
            hdr.u8(2)  # METHOD_RETURN
            hdr.u8(0)
            hdr.u8(1)
            hdr.u32(len(body.buf))
            hdr.u32(reply_serial + 100)
            fields = [(5, "u", reply_serial)]
            if body_sig:
                fields.append((8, "g", body_sig))

            def write_fields(w):
                for code, fsig, val in fields:
                    w.align(8)
                    w.u8(code)
                    if fsig == "u":
                        w.variant("u", lambda x, v=val: x.u32(v))
                    else:
                        w.variant("g", lambda x, v=val: x.signature(v))

            hdr.array(8, write_fields)
            hdr.align(8)
            conn.sendall(bytes(hdr.buf) + bytes(body.buf))

        def read_exact(conn, count):
            buf = bytearray()
            while len(buf) < count:
                chunk = conn.recv(count - len(buf))
                if not chunk:
                    return None
                buf.extend(chunk)
            return bytes(buf)

        def serve_dbus():
            for _ in range(2):
                try:
                    conn, _ = srv.accept()
                except OSError:
                    break
                with conn:
                    conn.settimeout(2.0)
                    # Read "\0AUTH EXTERNAL ...\r\n"
                    line = bytearray()
                    while not line.endswith(b"\r\n"):
                        c = conn.recv(1)
                        if not c:
                            return
                        line.extend(c)
                    conn.sendall(b"OK 12345678\r\n")
                    line = bytearray()
                    while not line.endswith(b"\r\n"):
                        c = conn.recv(1)
                        if not c:
                            return
                        line.extend(c)
                    while True:
                        fixed = read_exact(conn, 16)
                        if fixed is None:
                            break
                        _, _, _, _, body_len, serial, fields_len = struct.unpack("<BBBBIII", fixed)
                        fpad = secret_service._pad(16 + fields_len, 8)
                        fbytes = read_exact(conn, fields_len + fpad)
                        _bbytes = read_exact(conn, body_len)
                        reader = secret_service._DBusReader(fbytes)
                        member = None
                        while reader.pos < fields_len:
                            reader.align(8)
                            code = reader.u8()
                            vsig = reader.signature()
                            val = reader.string() if vsig in ("s", "o") else (
                                reader.signature() if vsig == "g" else reader.u32()
                            )
                            if code == 3:
                                member = val
                        if member == "Hello":
                            send_reply(conn, serial, "s", lambda w: w.string(":1.99"))
                        elif member == "OpenSession":
                            send_reply(
                                conn, serial, "vo",
                                lambda w: (w.variant("s", lambda x: x.string("")), w.objpath("/s/1")),
                            )
                        elif member == "SearchItems":
                            if mode["locked"]:
                                send_reply(
                                    conn, serial, "aoao",
                                    lambda w: (
                                        w.array(4, lambda _a: None),
                                        w.array(4, lambda a: a.objpath("/item/locked")),
                                    ),
                                )
                            else:
                                send_reply(
                                    conn, serial, "aoao",
                                    lambda w: (
                                        w.array(4, lambda a: a.objpath("/item/1")),
                                        w.array(4, lambda _a: None),
                                    ),
                                )
                        elif member == "GetSecret":
                            payload = b'{"unified":true,"token":{"access_token":"tok-dbus"}}'
                            def write_secret(w):
                                w.align(8)
                                w.objpath("/s/1")
                                w.array(1, lambda _a: None)
                                w.array(1, lambda a: a.buf.extend(payload))
                                w.string("text/plain")
                            send_reply(conn, serial, "(oayays)", write_secret)
                        elif member == "Close":
                            mode["closed"] = True
                            send_reply(conn, serial, "", None)

        thread = threading.Thread(target=serve_dbus, daemon=True)
        thread.start()
        try:
            addr = f"unix:path={bus_path},guid=deadbeef"
            got = secret_service.lookup_secret(
                {"service": "gemini", "username": "antigravity-unified"}, address=addr
            )
            self.assertEqual(got, b'{"unified":true,"token":{"access_token":"tok-dbus"}}')
            self.assertTrue(mode["closed"])

            mode["locked"] = True
            with self.assertRaises(secret_service.SecretServiceLockedError):
                secret_service.lookup_secret(
                    {"service": "gemini", "username": "antigravity-unified"}, address=addr
                )
        finally:
            srv.close()
            thread.join(timeout=2)

    def test_sync_auth_and_refresh_paseo_with_fake_daemon(self):
        layout = Layout(
            state_root=self.root / "state",
            runtime_root=self.root / "runtime",
            host_config=self.root / "host.toml",
            sources_root=self.root / "sources",
            session_notes_dir=self.root / "notes",
            owner_home=self.host_home,
            owner_name="tester",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        guest_profile = self.root / "guest-profile"
        (guest_profile / "bin").mkdir(parents=True)

        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth", "access": "v1"}}),
            mode=0o600,
        )
        meta = create_box(
            layout,
            "dev-multi",
            codex_auth_mode="login",
            claude_auth_mode="login",
            opencode_auth_mode="copy-host",
            box_profile=guest_profile,
            host_home=self.host_home,
        )
        self.assertEqual(meta["opencode_auth_result"], "copied")
        self.assertEqual(meta["claude_auth_result"], "login")

        # Prepare a fake running podman + unix socket + fake paseo CLI.
        run_dir = layout.box_run_dir("dev-multi")
        run_dir.mkdir(parents=True)
        sock_path = run_dir / PASEO_SOCKET_NAME

        stop_event = threading.Event()
        ws_requests = []
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(str(sock_path))
        srv.listen(4)
        srv.settimeout(0.2)

        def _read_exact(conn, buf, n):
            while len(buf) < n:
                chunk = conn.recv(4096)
                if not chunk:
                    return None
                buf.extend(chunk)
            out = bytes(buf[:n])
            del buf[:n]
            return out

        def _send_ws_text(conn, obj):
            payload = json.dumps(obj).encode("utf-8")
            header = bytearray([0x81])
            if len(payload) < 126:
                header.append(len(payload))
            else:
                header.append(126)
                header.extend(len(payload).to_bytes(2, "big"))
            conn.sendall(bytes(header) + payload)

        def serve_ws():
            while not stop_event.is_set():
                try:
                    conn, _ = srv.accept()
                except socket.timeout:
                    continue
                except OSError:
                    break
                with conn:
                    conn.settimeout(1.0)
                    buf = bytearray()
                    while b"\r\n\r\n" not in buf:
                        try:
                            chunk = conn.recv(4096)
                        except OSError:
                            break
                        if not chunk:
                            break
                        buf.extend(chunk)
                    if b"\r\n\r\n" not in buf:
                        continue
                    del buf[:buf.index(b"\r\n\r\n") + 4]
                    conn.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\r\n")
                    while True:
                        try:
                            head = _read_exact(conn, buf, 2)
                            if head is None:
                                break
                            b1, b2 = head[0], head[1]
                            masked = bool(b2 & 0x80)
                            length = b2 & 0x7F
                            if length == 126:
                                ext = _read_exact(conn, buf, 2)
                                if ext is None:
                                    break
                                length = int.from_bytes(ext, "big")
                            mask = _read_exact(conn, buf, 4) if masked else None
                            payload = _read_exact(conn, buf, length)
                            if payload is None:
                                break
                            if mask is not None:
                                payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
                            if (b1 & 0x0F) == 1:
                                msg = json.loads(payload.decode("utf-8"))
                                ws_requests.append(msg)
                                if isinstance(msg, dict) and msg.get("type") == "hello":
                                    _send_ws_text(conn, {
                                        "type": "session",
                                        "message": {"type": "status", "payload": {"status": "server_info"}},
                                    })
                                    continue
                                inner = msg.get("message") if isinstance(msg, dict) else None
                                if isinstance(inner, dict) and inner.get("type") == "refresh_providers_snapshot_request":
                                    _send_ws_text(conn, {
                                        "type": "session",
                                        "message": {
                                            "type": "refresh_providers_snapshot_response",
                                            "payload": {
                                                "acknowledged": True,
                                                "requestId": inner.get("requestId"),
                                            },
                                        },
                                    })
                                    break
                        except OSError:
                            break

        thread = threading.Thread(target=serve_ws, daemon=True)
        thread.start()

        fake_podman = self.root / "fake-podman"
        _write_file(
            fake_podman,
            "#!/bin/sh\necho running\n",
            mode=0o755,
        )
        paseo_log = self.root / "paseo.log"
        agents_file = self.root / "agents.json"
        agents_file.write_text(json.dumps([]), encoding="utf-8")
        fake_paseo = self.root / "fake-paseo"
        _write_file(
            fake_paseo,
            f"""#!/usr/bin/env python3
import json, sys
from pathlib import Path
Path({str(paseo_log)!r}).open("a").write(" ".join(sys.argv[1:]) + "\\n")
if sys.argv[1] == "restart":
    print(json.dumps({{"restarted": True}}))
elif sys.argv[1] == "ls":
    print(Path({str(agents_file)!r}).read_text())
elif sys.argv[1] == "provider":
    print(json.dumps([{{"id": "claude", "status": "ready"}}, {{"id": "opencode", "status": "ready"}}]))
""",
            mode=0o755,
        )

        try:
            # 1) Updating opencode when idle automatically restarts Paseo.
            _write_file(
                self.host_home / ".local/share/opencode/auth.json",
                json.dumps({"github-copilot": {"type": "oauth", "access": "v2"}}),
                mode=0o600,
            )
            synced = sync_auth(
                layout,
                "dev-multi",
                agents=("opencode",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced["agents"], {"opencode": "copied"})
            self.assertTrue(synced["paseo_refreshed"])
            self.assertEqual(synced["paseo_refresh_mode"], "restart")
            self.assertEqual(len(synced["providers"]), 2)

            updated = json.loads(
                (layout.box_home("dev-multi") / ".local/share/opencode/auth.json").read_text(encoding="utf-8")
            )
            self.assertEqual(updated["github-copilot"]["access"], "v2")

            # 2) Updating claude only uses non-disruptive WS refresh without restart.
            _write_file(
                self.host_home / ".claude/.credentials.json",
                json.dumps({"claudeAiOauth": {"accessToken": "tok-1"}}),
                mode=0o600,
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_claude = sync_auth(
                layout,
                "dev-multi",
                agents=("claude",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_claude["paseo_refresh_mode"], "soft")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))
            self.assertTrue(any(
                isinstance(m.get("message"), dict)
                and m["message"].get("type") == "refresh_providers_snapshot_request"
                for m in ws_requests
            ))

            # 2b) Updating antigravity also uses non-disruptive WS refresh without restart.
            _write_file(
                self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified",
                json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "agy-1"}}),
                mode=0o600,
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_agy = sync_auth(
                layout,
                "dev-multi",
                agents=("antigravity",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_agy["agents"], {"antigravity": "copied"})
            self.assertEqual(synced_agy["paseo_refresh_mode"], "soft")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))
            self.assertTrue(any(
                isinstance(m.get("message"), dict)
                and m["message"].get("type") == "refresh_providers_snapshot_request"
                and m["message"].get("providers") == ["antigravity"]
                for m in ws_requests
            ))

            # 3) Updating opencode while an agent is running defers restart and soft-refreshes instead.
            agents_file.write_text(
                json.dumps([{"id": "agent-1", "shortId": "a1", "status": "running"}]),
                encoding="utf-8",
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_busy = sync_auth(
                layout,
                "dev-multi",
                agents=("opencode",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_busy["paseo_refresh_mode"], "soft_deferred")
            self.assertEqual(len(synced_busy["running_agents"]), 1)
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))

            # 4) refresh_paseo refuses restart when an agent is running unless --force or --soft.
            with self.assertRaisesRegex(BoxError, "running agent"):
                refresh_paseo(
                    layout,
                    "dev-multi",
                    podman_bin=fake_podman,
                    paseo_bin=fake_paseo,
                )

            soft_res = refresh_paseo(
                layout,
                "dev-multi",
                restart=False,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(soft_res["mode"], "soft")

            forced_res = refresh_paseo(
                layout,
                "dev-multi",
                force=True,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(forced_res["mode"], "restart")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertTrue(any(line.startswith("restart --host unix://") for line in calls))
            self.assertTrue(any(line.startswith("provider ls --host unix://") for line in calls))
        finally:
            stop_event.set()
            srv.close()
            thread.join(timeout=2)

    def test_refresh_paseo_fails_when_box_not_running(self):
        layout = Layout(
            state_root=self.root / "state",
            runtime_root=self.root / "runtime",
            host_config=self.root / "host.toml",
            sources_root=self.root / "sources",
            session_notes_dir=self.root / "notes",
            owner_home=self.host_home,
            owner_name="tester",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        guest_profile = self.root / "guest-profile"
        (guest_profile / "bin").mkdir(parents=True)
        create_box(
            layout,
            "stopped-box",
            codex_auth_mode="login",
            claude_auth_mode="login",
            opencode_auth_mode="login",
            box_profile=guest_profile,
            host_home=self.host_home,
        )
        fake_podman = self.root / "fake-podman-absent"
        _write_file(fake_podman, "#!/bin/sh\necho Error: no such container >&2\nexit 1\n", mode=0o755)
        with self.assertRaisesRegex(BoxError, "not running"):
            refresh_paseo(layout, "stopped-box", podman_bin=fake_podman)


if __name__ == "__main__":
    unittest.main()
