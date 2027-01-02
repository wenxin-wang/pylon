"""Lifecycle tests without a real Chromium installation."""

# Adapted from public uraj 1e434fd433fb872225f2d20cca9df174ff278d77 (MIT).

import importlib.machinery
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SCRIPT = Path(__file__).resolve().parents[4] / "src/python/pylon/skill/browser_profile.py"
LOADER = importlib.machinery.SourceFileLoader("browser_profile", str(SCRIPT))
SPEC = importlib.util.spec_from_loader(LOADER.name, LOADER)
PROFILE = importlib.util.module_from_spec(SPEC)
LOADER.exec_module(PROFILE)


class ProfileTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        for name, value in (
            ("ROOT", self.root),
            ("PUBLISHED", None),
            ("IDENTITY_HINT", None),
        ):
            patch = mock.patch.object(PROFILE, name, value)
            patch.start()
            self.addCleanup(patch.stop)

    def invoke(self, *args):
        with mock.patch.object(sys, "argv", [str(SCRIPT), *args]):
            with mock.patch("builtins.print") as output:
                PROFILE.main()
        return json.loads(output.call_args.args[0]) if output.called else None

    def test_migrate_snapshot_and_independent_tasks(self):
        legacy = self.root / "profile"
        legacy.mkdir()
        (legacy / "Cookies").write_text("login-v1")
        (legacy / "SingletonLock").symlink_to("old-host-123")
        with mock.patch.object(PROFILE, "browser"):
            self.invoke("publish")
            first = self.invoke("create")["task"]
            second = self.invoke("create")["task"]
            one = self.root / "tasks" / first / "profile"
            two = self.root / "tasks" / second / "profile"
            self.assertFalse((one / "SingletonLock").is_symlink())
            (one / "Cookies").write_text("task-change")
            self.assertEqual((two / "Cookies").read_text(), "login-v1")
            (self.root / "identity/Cookies").write_text("login-v2")
            self.invoke("publish")
            self.assertEqual((two / "Cookies").read_text(), "login-v1")
            third = self.invoke("create")["task"]
            self.assertEqual(
                (self.root / "tasks" / third / "profile/Cookies").read_text(),
                "login-v2",
            )
            self.invoke("finish", first)
            self.assertFalse(one.exists())
            self.assertTrue(two.exists())

    def test_live_profile_refuses_migration(self):
        legacy = self.root / "profile"
        legacy.mkdir()
        process = subprocess.Popen(
            [
                sys.executable,
                "-c",
                "import time; time.sleep(30)",
                f"--user-data-dir={legacy}",
            ]
        )
        try:
            with self.assertRaisesRegex(RuntimeError, "still uses"):
                PROFILE.identity()
            self.assertTrue(legacy.exists())
        finally:
            process.terminate()
            process.wait()

    def test_fork_only_reads_published_snapshots(self):
        host = self.root / "host"
        snapshot = host / "snapshots/v1"
        snapshot.mkdir(parents=True)
        (snapshot / "Cookies").write_text("login-v1")
        (host / "current").symlink_to("snapshots/v1")
        sandbox = self.root / "sandbox"
        hint = "Log in on the host"
        with (
            mock.patch.object(PROFILE, "ROOT", sandbox),
            mock.patch.object(PROFILE, "PUBLISHED", str(host)),
            mock.patch.object(PROFILE, "IDENTITY_HINT", hint),
            mock.patch.object(PROFILE, "browser"),
        ):
            task = self.invoke("create")["task"]
            profile = sandbox / "tasks" / task / "profile"
            self.assertEqual((profile / "Cookies").read_text(), "login-v1")
            for action in (["login", "about:blank"], ["publish"]):
                with self.assertRaisesRegex(RuntimeError, hint):
                    self.invoke(*action)
            self.assertFalse((sandbox / "identity").exists())
            self.invoke("finish", task)
            self.assertFalse(profile.exists())
        self.assertEqual((snapshot / "Cookies").read_text(), "login-v1")

    def test_fork_only_without_snapshot_starts_empty(self):
        sandbox = self.root / "sandbox"
        (self.root / "empty").mkdir()
        with (
            mock.patch.object(PROFILE, "ROOT", sandbox),
            mock.patch.object(PROFILE, "PUBLISHED", str(self.root / "empty")),
            mock.patch.object(PROFILE, "IDENTITY_HINT", "Log in on the host"),
            mock.patch.object(PROFILE, "browser"),
        ):
            created = self.invoke("create")
            self.assertIs(created["logins"], False)
            profile = sandbox / "tasks" / created["task"] / "profile"
            self.assertEqual(list(profile.iterdir()), [])

    def test_without_snapshot_starts_empty(self):
        created = self.invoke("create")
        self.assertIs(created["logins"], False)
        profile = self.root / "tasks" / created["task"] / "profile"
        self.assertEqual(list(profile.iterdir()), [])

    def test_lock_from_earlier_sandbox_is_cleared(self):
        profile = self.root / "profile"
        profile.mkdir()
        (profile / "Cookies").write_text("login")
        (profile / "SingletonLock").symlink_to("earlier-sandbox-328")
        (profile / "SingletonSocket").symlink_to("/tmp/gone/SingletonSocket")
        (profile / "SingletonCookie").symlink_to("123")
        with mock.patch.object(PROFILE.subprocess, "run") as run:
            PROFILE.browser(profile, "session", ["open", "about:blank"])
        run.assert_called_once()
        self.assertEqual([path.name for path in profile.iterdir()], ["Cookies"])

    def test_lock_from_this_host_is_left_to_chromium(self):
        profile = self.root / "profile"
        profile.mkdir()
        lock = profile / "SingletonLock"
        lock.symlink_to(f"{PROFILE.socket.gethostname()}-328")
        with mock.patch.object(PROFILE.subprocess, "run") as run:
            PROFILE.browser(profile, "session", ["open", "about:blank"])
        run.assert_called_once()
        self.assertTrue(lock.is_symlink())

    def test_foreign_lock_of_live_browser_is_kept(self):
        profile = self.root / "profile"
        profile.mkdir()
        lock = profile / "SingletonLock"
        lock.symlink_to("renamed-host-328")
        process = subprocess.Popen(
            [
                sys.executable,
                "-c",
                "import time; time.sleep(30)",
                f"--user-data-dir={profile}",
            ]
        )
        try:
            with mock.patch.object(PROFILE.subprocess, "run") as run:
                with self.assertRaisesRegex(RuntimeError, "still uses"):
                    PROFILE.browser(profile, "session", ["open"])
            run.assert_not_called()
            self.assertTrue(lock.is_symlink())
        finally:
            process.terminate()
            process.wait()

    def test_invalid_task_and_profile_override(self):
        with self.assertRaises(RuntimeError):
            PROFILE.task_path("../identity")
        with self.assertRaises(RuntimeError):
            PROFILE.browser(self.root, "task", ["--profile=/tmp/other", "open"])

    def test_dashboard_in_fork_only_environment_without_profile(self):
        with (
            mock.patch.object(PROFILE, "ROOT", self.root / "absent"),
            mock.patch.object(PROFILE, "IDENTITY_HINT", "Log in on the host"),
            mock.patch.dict(
                PROFILE.os.environ,
                {
                    "AGENT_BROWSER_SOCKET_DIR": "/tmp/role-daemons",
                    "AGENT_BROWSER_HEADED": "1",
                    "AGENT_BROWSER_EXECUTABLE_PATH": "/bin/sandbox-chromium",
                    "AGENT_BROWSER_ARGS": "--enable-gpu",
                },
                clear=True,
            ),
            mock.patch.object(PROFILE.subprocess, "run") as run,
        ):
            for prefix in (
                ("dashboard",),
                ("identity", "dashboard"),
                ("run", "unused-task", "dashboard"),
            ):
                with self.subTest(prefix=prefix):
                    run.reset_mock()
                    self.invoke(*prefix, "start", "--port", "4850")
                    run.assert_called_once_with(
                        [
                            "agent-browser",
                            "dashboard",
                            "start",
                            "--port",
                            "4850",
                        ],
                        env={"AGENT_BROWSER_SOCKET_DIR": "/tmp/role-daemons"},
                        check=True,
                    )
                    self.assertFalse(PROFILE.ROOT.exists())


class HandoverTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        for name, value in (
            ("ROOT", self.root),
            ("PUBLISHED", None),
            ("IDENTITY_HINT", None),
        ):
            patch = mock.patch.object(PROFILE, name, value)
            patch.start()
            self.addCleanup(patch.stop)
        (self.root / "tasks" / "t1" / "profile").mkdir(parents=True)

    def invoke(self, *args):
        with mock.patch.object(sys, "argv", [str(SCRIPT), *args]):
            with mock.patch("builtins.print") as output:
                PROFILE.main()
        return json.loads(output.call_args.args[0]) if output.called else None

    def test_parse_box_publish_list_checks_guest_port_column(self):
        self.assertEqual(PROFILE._parse_box_publish_list("no published ports\n"), [])
        parsed = PROFILE._parse_box_publish_list(
            "4848\tlan\thttp://192.168.1.10:40123\n"
            "4850\tlocalhost\thttp://127.0.0.1:40456\n"
        )
        self.assertEqual(
            parsed,
            [
                (4848, "lan", "http://192.168.1.10:40123"),
                (4850, "localhost", "http://127.0.0.1:40456"),
            ],
        )
        for bad in ("", "   \n", "malformed line\n", "4848\tpublic\thttp://1.2.3.4:4848\n", "４８４８\tlocalhost\thttp://127.0.0.1:4848\n"):
            with self.subTest(bad=bad), self.assertRaises(RuntimeError):
                PROFILE._parse_box_publish_list(bad)

    def test_receive_ws_frame_real_loopback_handshake_ping_and_fragmented_frame(self):
        import base64
        import hashlib
        import socket
        import struct
        import threading

        png_bytes = b"\x89PNG\r\n\x1a\n" + b"x" * 200
        frame_msg = json.dumps({"type": "frame", "data": base64.b64encode(png_bytes).decode()}).encode()
        part1 = frame_msg[:20]
        part2 = frame_msg[20:60]
        part3 = frame_msg[60:]

        def ws_frame(opcode, payload, *, fin=True):
            header = bytearray([(0x80 if fin else 0x00) | opcode])
            n = len(payload)
            if n < 126:
                header.append(n)
            elif n < 65536:
                header.append(126)
                header.extend(struct.pack("!H", n))
            else:
                header.append(127)
                header.extend(struct.pack("!Q", n))
            return bytes(header) + payload

        srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        srv.bind(("127.0.0.1", 0))
        srv.listen(1)
        port = srv.getsockname()[1]
        seen_path = {}

        def serve():
            try:
                conn, _ = srv.accept()
                with conn:
                    req = b""
                    while b"\r\n\r\n" not in req:
                        req += conn.recv(4096)
                    req_text = req.decode()
                    seen_path["line"] = req_text.splitlines()[0]
                    key = next(
                        line.split(":", 1)[1].strip()
                        for line in req_text.splitlines()
                        if line.lower().startswith("sec-websocket-key:")
                    )
                    accept = base64.b64encode(
                        hashlib.sha1((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest()
                    ).decode()
                    conn.sendall(
                        f"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
                        f"Connection: Upgrade\r\nSec-WebSocket-Accept: {accept}\r\n\r\n".encode()
                    )
                    # Non-frame status, then fragmented frame with an interleaved ping.
                    conn.sendall(ws_frame(1, json.dumps({"type": "status", "screencasting": True}).encode()))
                    conn.sendall(ws_frame(1, part1, fin=False))
                    conn.sendall(ws_frame(9, b"hi"))
                    pong = conn.recv(64)
                    seen_path["pong_opcode"] = pong[0] & 0x0F if pong else None
                    conn.sendall(ws_frame(0, part2, fin=False))
                    conn.sendall(ws_frame(0, part3, fin=True))
                    conn.shutdown(socket.SHUT_WR)
                    conn.recv(64)
            finally:
                srv.close()

        t = threading.Thread(target=serve, daemon=True)
        t.start()
        size = PROFILE._receive_ws_frame(port, 9222, timeout=5.0)
        t.join(timeout=5.0)
        self.assertEqual(size, len(png_bytes))
        self.assertEqual(seen_path["line"], "GET /api/session/9222/stream HTTP/1.1")
        self.assertEqual(seen_path["pong_opcode"], 10)

    def test_handover_start_and_stop_full_lifecycle(self):
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}
        with (
            mock.patch.object(
                PROFILE,
                "_box_publish_list",
                side_effect=[
                    [],
                    [(4848, "localhost", "http://127.0.0.1:40100")],
                    [(4848, "localhost", "http://127.0.0.1:40100")],
                ],
            ),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta) as d_start,
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:40100", 40100)) as pub,
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            res = self.invoke("handover", "start", "t1")
            self.assertEqual(res["session"], "task-t1")
            self.assertEqual(res["port"], 4848)
            self.assertEqual(res["host_port"], 40100)
            self.assertEqual(res["viewport"], [1280, 720])
            self.assertEqual(res["frame_bytes"], 512)
            self.assertTrue(res["started_dashboard"])
            self.assertTrue(res["created_localhost_forward"])
            d_start.assert_called_once_with(4848)
            pub.assert_called_once_with(4848)
            state_file = self.root / "runtime" / "handovers" / f"{res['handover_id']}.json"
            self.assertTrue(state_file.exists())
            self.assertEqual(state_file.stat().st_mode & 0o777, 0o600)

            stopped = self.invoke("handover", "stop", res["handover_id"])
            self.assertTrue(stopped["dashboard_stopped"])
            self.assertTrue(stopped["localhost_unpublished"])
            self.assertTrue(stopped["state_cleaned"])
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)
            self.assertFalse(state_file.exists())

    def test_handover_refuses_lan_port_and_aborts_on_post_check_lan_or_error(self):
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}
        # 1. Pre-check list failure stops immediately without starting dashboard.
        with (
            mock.patch.object(PROFILE, "_box_publish_list", side_effect=RuntimeError("socket missing")),
            mock.patch.object(PROFILE, "_dashboard_start") as d_start,
        ):
            with self.assertRaisesRegex(RuntimeError, "socket missing"):
                self.invoke("handover", "start", "t1")
            d_start.assert_not_called()

        # 2. Explicit --port with existing LAN forward is refused before starting dashboard.
        with (
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[(4848, "lan", "http://192.168.1.5:40200")]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_dashboard_start") as d_start,
        ):
            with self.assertRaisesRegex(RuntimeError, "non-localhost forward"):
                self.invoke("handover", "start", "t1", "--port", "4848")
            d_start.assert_not_called()

        # 3. Post-publish LAN forward triggers rollback of started dashboard and localhost forward.
        with (
            mock.patch.object(
                PROFILE,
                "_box_publish_list",
                side_effect=[[], [(4848, "localhost", "http://127.0.0.1:4848"), (4848, "lan", "http://192.168.1.5:40201")]],
            ),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            with self.assertRaisesRegex(RuntimeError, "active non-localhost forward"):
                self.invoke("handover", "start", "t1")
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)

        # 4. Post-publish LAN forward with rollback failure ALWAYS alerts human even when started_dashboard=True.
        with (
            mock.patch.object(
                PROFILE,
                "_box_publish_list",
                side_effect=[[], [(4848, "localhost", "http://127.0.0.1:4848"), (4848, "lan", "http://192.168.1.5:40201")]],
            ),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop", side_effect=RuntimeError("stop failed")),
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost"),
        ):
            with self.assertRaisesRegex(RuntimeError, "alert the human immediately"):
                self.invoke("handover", "start", "t1")

        # 5. Reusing another session's dashboard: post-check failure does NOT stop their dashboard, alerts human.
        with (
            mock.patch.object(
                PROFILE,
                "_box_publish_list",
                side_effect=[[(4848, "localhost", "http://127.0.0.1:4848")], RuntimeError("daemon died")],
            ),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=[{"session": "task-t1", "port": 9333}]),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            with self.assertRaisesRegex(RuntimeError, "alert the human immediately"):
                self.invoke("handover", "start", "t1", "--port", "4848")
            d_stop.assert_not_called()
            unpub.assert_not_called()

    def test_handover_overlapping_ownership_transfer_and_stale_boot_pruning(self):
        (self.root / "tasks" / "t2" / "profile").mkdir(parents=True)
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}

        # Seed a stale handover record from an earlier box boot; it must be pruned and never receive ownership.
        stale_path = self.root / "runtime" / "handovers" / "ho_oldboot.json"
        stale_path.parent.mkdir(parents=True, exist_ok=True)
        stale_path.write_text(json.dumps({
            "handover_id": "ho_oldboot",
            "port": 4848,
            "boot_id": "old-boot-uuid",
            "started_dashboard": False,
            "created_localhost_forward": False,
        }))

        with (
            mock.patch.object(PROFILE, "_current_boot_id", return_value="new-boot-uuid"),
            mock.patch.object(
                PROFILE,
                "_box_publish_list",
                side_effect=[
                    [],
                    [(4848, "localhost", "http://127.0.0.1:4848")],
                    [(4848, "localhost", "http://127.0.0.1:4848")],
                    [(4848, "localhost", "http://127.0.0.1:4848")],
                    [(4848, "localhost", "http://127.0.0.1:4848")],
                ],
            ),
            mock.patch.object(
                PROFILE,
                "_probe_dashboard_sessions",
                side_effect=[None, [{"session": "task-t2", "port": 9444}]],
            ),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta) as d_start,
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", side_effect=[9333, 9444]),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            h1 = self.invoke("handover", "start", "t1")
            self.assertFalse(stale_path.exists())
            h2 = self.invoke("handover", "start", "t2")
            d_start.assert_called_once_with(4848)
            self.assertTrue(h1["started_dashboard"])
            self.assertFalse(h2["started_dashboard"])
            self.assertFalse(h2["created_localhost_forward"])

            # Stopping h1 while h2 is active transfers ownership without tearing down.
            s1 = self.invoke("handover", "stop", h1["handover_id"])
            self.assertFalse(s1["dashboard_stopped"])
            self.assertFalse(s1["localhost_unpublished"])
            self.assertTrue(s1["transferred_dashboard"])
            self.assertTrue(s1["transferred_localhost"])
            d_stop.assert_not_called()
            unpub.assert_not_called()

            # Stopping h2 then performs the actual teardown.
            s2 = self.invoke("handover", "stop", h2["handover_id"])
            self.assertTrue(s2["dashboard_stopped"])
            self.assertTrue(s2["localhost_unpublished"])
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)

    def test_handover_r1_regressions_already_running_state_fail_viewport_and_partial_stop(self):
        # 1. dashboard start --json returning already_running=true does NOT claim ownership.
        with (
            mock.patch.object(
                PROFILE.subprocess,
                "run",
                return_value=subprocess.CompletedProcess([], 0, json.dumps({"data": {"already_running": True, "pid": 999, "port": 4848}}), ""),
            ),
        ):
            info = PROFILE._dashboard_start(4848)
            self.assertFalse(info["started"])
            self.assertTrue(info["already_running"])

        with (
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_dashboard_start", return_value={"started": False, "already_running": True, "pid": 999, "port": 4848}),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", side_effect=RuntimeError("no session")),
        ):
            with self.assertRaisesRegex(RuntimeError, "no session"):
                self.invoke("handover", "start", "t1", "--port", "4848")
            d_stop.assert_not_called()

        # 2. Failure saving state file rolls back both dashboard and localhost forward.
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}
        with (
            mock.patch.object(PROFILE, "_box_publish_list", side_effect=[[], [(4848, "localhost", "http://127.0.0.1:4848")]]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
            mock.patch.object(PROFILE, "_save_json_atomic", side_effect=OSError("disk full")),
        ):
            with self.assertRaisesRegex(RuntimeError, "disk full"):
                self.invoke("handover", "start", "t1")
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)

        # 3. Mobile device emulation skips set viewport; desktop retina preserves scale.
        profile = self.root / "tasks" / "t1" / "profile"
        with mock.patch.object(
            PROFILE.subprocess,
            "run",
            return_value=subprocess.CompletedProcess(
                [], 0, json.dumps({"width": 390, "height": 844, "dpr": 3, "touch": True, "coarse": True}), ""
            ),
        ) as sub_run:
            vp = PROFILE._sync_viewport(profile, "task-t1")
            self.assertEqual(vp, [390, 844])
            self.assertEqual(sub_run.call_count, 1)

        with mock.patch.object(
            PROFILE.subprocess,
            "run",
            side_effect=[
                subprocess.CompletedProcess([], 0, json.dumps({"width": 1280, "height": 800, "dpr": 2, "touch": False, "coarse": False}), ""),
                subprocess.CompletedProcess([], 0, "✓ Done\n", ""),
            ],
        ) as sub_run:
            vp = PROFILE._sync_viewport(profile, "task-t1")
            self.assertEqual(vp, [1280, 800])
            self.assertEqual(sub_run.call_count, 2)
            self.assertEqual(sub_run.call_args_list[1].args[0][-4:], ["viewport", "1280", "800", "2"])

        # 4. Partial stop failure: dashboard stop fails, localhost STILL unpublishes, retry only stops dashboard.
        ho_path = self.root / "runtime" / "handovers" / "ho_partial.json"
        ho_path.parent.mkdir(parents=True, exist_ok=True)
        ho_path.write_text(json.dumps({
            "handover_id": "ho_partial",
            "port": 4848,
            "boot_id": PROFILE._current_boot_id(),
            "dashboard_pid": PROFILE.os.getpid(),
            "dashboard_starttime": PROFILE._proc_starttime(PROFILE.os.getpid()),
            "started_dashboard": True,
            "created_localhost_forward": True,
        }))
        with (
            mock.patch.object(PROFILE, "_dashboard_stop", side_effect=RuntimeError("dash err")),
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[(4848, "localhost", "http://127.0.0.1:4848")]),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            with self.assertRaisesRegex(RuntimeError, "alert the human immediately"):
                self.invoke("handover", "stop", "ho_partial")
            unpub.assert_called_once_with(4848)
            saved = json.loads(ho_path.read_text())
            self.assertTrue(saved["started_dashboard"])
            self.assertFalse(saved["created_localhost_forward"])

        with (
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            res_retry = self.invoke("handover", "stop", "ho_partial")
            self.assertTrue(res_retry["dashboard_stopped"])
            self.assertFalse(res_retry["localhost_unpublished"])
            d_stop.assert_called_once()
            unpub.assert_not_called()
            self.assertFalse(ho_path.exists())

    def test_handover_identity_respects_identity_hint_and_ws_failure_rolls_back(self):
        absent_root = self.root / "fork_absent"
        with (
            mock.patch.object(PROFILE, "ROOT", absent_root),
            mock.patch.object(PROFILE, "IDENTITY_HINT", "Log in on the host"),
        ):
            with self.assertRaisesRegex(RuntimeError, "Log in on the host"):
                self.invoke("handover", "start", "identity")
            self.assertFalse(absent_root.exists())

        # WebSocket frame failure stops started dashboard and never calls box-publish publish.
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}
        with (
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", side_effect=RuntimeError("no frame")),
            mock.patch.object(PROFILE, "_box_publish_localhost") as pub,
        ):
            with self.assertRaisesRegex(RuntimeError, "no frame"):
                self.invoke("handover", "start", "identity")
            d_stop.assert_called_once()
            pub.assert_not_called()

    def test_handover_r2_regressions_rollback_forward_retention_pid_identity_and_profile_lock(self):
        started_meta = {"started": True, "already_running": False, "pid": PROFILE.os.getpid(), "port": 4848}

        # 1. Interrupt right after _dashboard_start (inside _proc_starttime) still rolls back dashboard.
        with (
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_proc_starttime", side_effect=[KeyboardInterrupt(), "9999"]),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
        ):
            with self.assertRaises(KeyboardInterrupt):
                self.invoke("handover", "start", "t1")
            d_stop.assert_called_once()

        # 2. Uncertain publish failure when no prior localhost forward existed alerts human to verify list.
        with (
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", side_effect=RuntimeError("eof")),
        ):
            with self.assertRaisesRegex(RuntimeError, "alert the human immediately"):
                self.invoke("handover", "start", "t1")
            d_stop.assert_called_once()

        # 3. Post-check list failure when THIS handover started & rolled back dashboard does NOT falsely say "belongs to another session".
        with (
            mock.patch.object(PROFILE, "_box_publish_list", side_effect=[[], RuntimeError("list err")]),
            mock.patch.object(PROFILE, "_probe_dashboard_sessions", return_value=None),
            mock.patch.object(PROFILE, "_pick_free_loopback_port", return_value=4848),
            mock.patch.object(PROFILE, "_dashboard_start", return_value=started_meta),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_poll_session_stream_port", return_value=9333),
            mock.patch.object(PROFILE, "_sync_viewport", return_value=[1280, 720]),
            mock.patch.object(PROFILE, "_receive_ws_frame", return_value=512),
            mock.patch.object(PROFILE, "_box_publish_localhost", return_value=("http://127.0.0.1:4848", 4848)),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            with self.assertRaises(RuntimeError) as ctx:
                self.invoke("handover", "start", "t1")
            self.assertNotIn("belongs to another session", str(ctx.exception))
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)

        # 4. Same-boot record whose dashboard PID died but still owns created_localhost_forward is NOT pruned!
        ho_pending = self.root / "runtime" / "handovers" / "ho_pending_fwd.json"
        ho_pending.parent.mkdir(parents=True, exist_ok=True)
        ho_pending.write_text(json.dumps({
            "handover_id": "ho_pending_fwd",
            "port": 4848,
            "boot_id": PROFILE._current_boot_id(),
            "dashboard_pid": 99999999,
            "dashboard_starttime": "12345",
            "started_dashboard": False,
            "created_localhost_forward": True,
        }))
        active = PROFILE._list_active_handovers(prune_stale=True)
        self.assertEqual([d["handover_id"] for _, d in active], ["ho_pending_fwd"])
        self.assertTrue(ho_pending.exists())

        # 5. Record lacking dashboard_pid cannot receive started_dashboard ownership transfer.
        rec_with_pid = {
            "port": 4848, "boot_id": "b1",
            "dashboard_pid": PROFILE.os.getpid(),
            "dashboard_starttime": PROFILE._proc_starttime(PROFILE.os.getpid()),
        }
        rec_no_pid = {"port": 4848, "boot_id": "b1", "dashboard_pid": None, "dashboard_starttime": None}
        self.assertFalse(PROFILE._same_dashboard_instance(rec_with_pid, rec_no_pid))

        # 6. _sync_viewport_locked acquires profile-manager.lock and verifies target profile still exists.
        (self.root / "tasks" / "t_gone" / "profile").mkdir(parents=True)
        (self.root / "tasks" / "t_gone" / "profile").rmdir()
        with self.assertRaisesRegex(RuntimeError, "Unknown task"):
            PROFILE._sync_viewport_locked("t_gone")

    def test_handover_r3_regressions_host_port_guard_uncertain_peer_and_rollback_pid(self):
        # 1. _same_dashboard_instance rejects None boot_id even when both are None.
        rec_none = {
            "port": 4848, "boot_id": None,
            "dashboard_pid": PROFILE.os.getpid(),
            "dashboard_starttime": PROFILE._proc_starttime(PROFILE.os.getpid()),
        }
        self.assertFalse(PROFILE._same_dashboard_instance(rec_none, dict(rec_none)))

        # 2. Stale dead-dashboard record does NOT receive a live handover's forward; mismatched host_port is NOT unpublished.
        boot = PROFILE._current_boot_id() or "boot-test"
        ho_dead = self.root / "runtime" / "handovers" / "ho_dead.json"
        ho_dead.parent.mkdir(parents=True, exist_ok=True)
        ho_dead.write_text(json.dumps({
            "handover_id": "ho_dead",
            "port": 4848,
            "host_port": 40100,
            "boot_id": boot,
            "dashboard_pid": 99999999,
            "dashboard_starttime": "1",
            "started_dashboard": False,
            "created_localhost_forward": True,
        }))
        ho_live = self.root / "runtime" / "handovers" / "ho_live.json"
        ho_live.write_text(json.dumps({
            "handover_id": "ho_live",
            "port": 4848,
            "host_port": 40200,
            "boot_id": boot,
            "dashboard_pid": PROFILE.os.getpid(),
            "dashboard_starttime": PROFILE._proc_starttime(PROFILE.os.getpid()),
            "started_dashboard": True,
            "created_localhost_forward": True,
        }))
        with (
            mock.patch.object(PROFILE, "_current_boot_id", return_value=boot),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[(4848, "localhost", "http://127.0.0.1:40200")]),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            res_live = self.invoke("handover", "stop", "ho_live")
            self.assertTrue(res_live["dashboard_stopped"])
            self.assertTrue(res_live["localhost_unpublished"])
            self.assertFalse(res_live["transferred_localhost"])
            d_stop.assert_called_once()
            unpub.assert_called_once_with(4848)

        # Retrying ho_dead when port 4848 now belongs to a different host_port (40200 vs 40100) does NOT unpublish it.
        with (
            mock.patch.object(PROFILE, "_current_boot_id", return_value=boot),
            mock.patch.object(PROFILE, "_box_publish_list", return_value=[(4848, "localhost", "http://127.0.0.1:40200")]),
            mock.patch.object(PROFILE, "_box_unpublish_localhost") as unpub,
        ):
            with self.assertRaisesRegex(RuntimeError, "different host port"):
                self.invoke("handover", "stop", "ho_dead")
            unpub.assert_not_called()
        ho_dead.unlink(missing_ok=True)

        # 3. Uncertain same-port peer (dashboard_pid=None) prevents stopping the shared dashboard under it.
        ho_a = self.root / "runtime" / "handovers" / "ho_a.json"
        ho_b = self.root / "runtime" / "handovers" / "ho_b.json"
        ho_a.write_text(json.dumps({
            "handover_id": "ho_a", "port": 4848, "host_port": 4848, "boot_id": boot,
            "dashboard_pid": PROFILE.os.getpid(),
            "dashboard_starttime": PROFILE._proc_starttime(PROFILE.os.getpid()),
            "started_dashboard": True, "created_localhost_forward": False,
        }))
        ho_b.write_text(json.dumps({
            "handover_id": "ho_b", "port": 4848, "host_port": 4848, "boot_id": boot,
            "dashboard_pid": None, "dashboard_starttime": None,
            "started_dashboard": False, "created_localhost_forward": False,
        }))
        with (
            mock.patch.object(PROFILE, "_current_boot_id", return_value=boot),
            mock.patch.object(PROFILE, "_dashboard_stop") as d_stop,
        ):
            with self.assertRaisesRegex(RuntimeError, "unverified dashboard identity"):
                self.invoke("handover", "stop", "ho_a")
            d_stop.assert_not_called()

        # 4. Rollback skips global _dashboard_stop if our started dashboard PID already exited.
        with mock.patch.object(PROFILE, "_dashboard_stop") as d_stop:
            errs = PROFILE._rollback_handover(
                4848,
                started_dashboard=True,
                created_localhost_forward=False,
                dashboard_pid=99999999,
                dashboard_starttime="1",
            )
            d_stop.assert_not_called()
            self.assertTrue(any("already exited" in e for e in errs))


if __name__ == "__main__":
    unittest.main()
