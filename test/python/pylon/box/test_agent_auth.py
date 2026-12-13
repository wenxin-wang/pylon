"""Unit tests for Claude Code / OpenCode auth initialization, sync_auth and refresh_paseo."""

import json
import os
from pathlib import Path
import socket
import stat
import tempfile
import threading
import unittest

from pylon.box import BoxError, Layout, agent_auth, create_box, refresh_paseo, sync_auth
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
        run_dir = layout.box_runtime("dev-multi") / "run"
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
        _write_file(fake_podman, "#!/bin/sh\nexit 1\n", mode=0o755)
        with self.assertRaisesRegex(BoxError, "not running"):
            refresh_paseo(layout, "stopped-box", podman_bin=fake_podman)


if __name__ == "__main__":
    unittest.main()
