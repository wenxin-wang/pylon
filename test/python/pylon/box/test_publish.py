"""Unit tests for pylon.box.publish and [network] publish host configuration."""

import asyncio
import gc
import http.server
import json
import os
from pathlib import Path
import shutil
import socket
import socketserver
import subprocess
import sys
import tempfile
import textwrap
import threading
import time
import unittest
from unittest import mock
import warnings

from pylon import box
from pylon.box import config, publish


def _start_http_server(bind_addr, tag):
    class Handler(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            if self.path == "/redirect":
                self.send_response(302)
                self.send_header("Location", "/target?ok=1")
                self.end_headers()
                return
            self.send_response(200)
            self.send_header("Content-Type", "text/plain")
            self.end_headers()
            self.wfile.write(f"{tag}:{self.path}\n".encode("utf-8"))

        def log_message(self, *args):
            pass

    class ReusableTCPServer(socketserver.ThreadingTCPServer):
        allow_reuse_address = True
        daemon_threads = True

    srv = ReusableTCPServer((bind_addr, 0), Handler)
    port = srv.server_address[1]
    thread = threading.Thread(target=srv.serve_forever, daemon=True)
    thread.start()
    return srv, port


def _start_echo_server(bind_addr):
    """Full-duplex echo server (verifies streaming/WebSocket-style bidirectional TCP)."""
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((bind_addr, 0))
    srv.listen(8)
    port = srv.getsockname()[1]
    stop = threading.Event()

    def handle(conn):
        with conn:
            while True:
                data = conn.recv(4096)
                if not data:
                    break
                conn.sendall(b"ECHO:" + data)

    def loop():
        srv.settimeout(0.1)
        while not stop.is_set():
            try:
                conn, _ = srv.accept()
            except socket.timeout:
                continue
            except OSError:
                break
            threading.Thread(target=handle, args=(conn,), daemon=True).start()

    threading.Thread(target=loop, daemon=True).start()
    return srv, port, stop


def _http_get(host, port, path="/"):
    with socket.create_connection((host, port), timeout=3.0) as conn:
        conn.settimeout(3.0)
        conn.sendall(f"GET {path} HTTP/1.0\r\nHost: {host}:{port}\r\n\r\n".encode("utf-8"))
        chunks = []
        while True:
            data = conn.recv(4096)
            if not data:
                break
            chunks.append(data)
    return b"".join(chunks).decode("utf-8", errors="replace")


def _make_passthrough_nsenter(path):
    """Fake nsenter that strips namespace flags and execs the target command directly."""
    script = textwrap.dedent("""\
        #!/usr/bin/env python3
        import os, sys
        argv = sys.argv[1:]
        sep = argv.index("--")
        cmd = argv[sep + 1:]
        os.execv(cmd[0], cmd)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


class PublishTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pylon-pub-test-"))
        self.owner_home = self.tmp / "home/alice"
        self.owner_home.mkdir(parents=True)
        self.layout = config.Layout(
            state_root=self.tmp / "state/pylon",
            runtime_root=self.tmp / "runtime/pylon/boxes",
            host_config=self.tmp / "config/pylon/host.toml",
            sources_root=self.tmp / "share/agent-policies",
            session_notes_dir=self.tmp / "state/agents",
            owner_home=self.owner_home,
            owner_name="alice",
            uid=os.getuid(),
            gid=os.getgid(),
        )

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

    def test_host_config_network_publish_settings(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[network]\n'
            'allow_egress = ["192.168.10.8:4000"]\n'
            'lan_address = "192.168.10.50"\n'
            'publish_port_range = [42000, 42100]\n',
            encoding="utf-8",
        )
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertEqual(cfg.network.lan_address, "192.168.10.50")
        self.assertEqual(cfg.network.publish_port_range, (42000, 42100))

        # Defaults when omitted
        self.layout.host_config.write_text("[network]\n", encoding="utf-8")
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertEqual(cfg.network.lan_address, "auto")
        self.assertEqual(cfg.network.publish_port_range, config.DEFAULT_PUBLISH_PORT_RANGE)

        # RFC 1918 and RFC 6598 (Tailscale/CGNAT) explicit lan_address accepted
        for good_ip in ("10.0.0.5", "172.16.0.2", "192.168.10.50", "100.64.0.1", "100.100.100.100"):
            with self.subTest(good_ip=good_ip):
                self.layout.host_config.write_text(
                    f'[network]\nlan_address = "{good_ip}"\n', encoding="utf-8"
                )
                cfg = config.read_host_config(self.layout.host_config, self.owner_home)
                self.assertEqual(cfg.network.lan_address, good_ip)

        # Invalid lan_address (public, link-local, benchmark, loopback, etc.) / port ranges rejected
        for bad_toml in (
            '[network]\nlan_address = "8.8.8.8"\n',
            '[network]\nlan_address = "169.254.1.5"\n',
            '[network]\nlan_address = "198.18.0.1"\n',
            '[network]\nlan_address = "127.0.0.1"\n',
            '[network]\nlan_address = "0.0.0.0"\n',
            '[network]\nlan_address = "224.0.0.1"\n',
            '[network]\nlan_address = "240.0.0.1"\n',
            '[network]\nlan_address = "example.com"\n',
            '[network]\nlan_address = "2001:db8::1"\n',
            '[network]\npublish_port_range = [80, 90]\n',
            '[network]\npublish_port_range = [50000, 40000]\n',
            '[network]\npublish_port_range = [40000]\n',
        ):
            with self.subTest(bad_toml=bad_toml):
                self.layout.host_config.write_text(bad_toml, encoding="utf-8")
                with self.assertRaises(config.BoxError):
                    config.read_host_config(self.layout.host_config, self.owner_home)

    def test_detect_lan_ipv4_and_resolve_bind_address(self):
        class FakeUdpSocket:
            def __init__(self, ip):
                self._ip = ip

            def connect(self, _addr):
                pass

            def getsockname(self):
                return (self._ip, 12345)

            def close(self):
                pass

        for good_auto in ("10.0.0.5", "172.16.0.2", "192.168.1.10"):
            with self.subTest(good_auto=good_auto):
                with mock.patch.object(publish.socket, "socket", return_value=FakeUdpSocket(good_auto)):
                    self.assertEqual(publish.detect_lan_ipv4(), good_auto)

        for bad_auto in ("8.8.8.8", "169.254.1.5", "198.18.0.1", "100.64.0.1", "127.0.0.1", "0.0.0.0"):
            with self.subTest(bad_auto=bad_auto):
                with mock.patch.object(publish.socket, "socket", return_value=FakeUdpSocket(bad_auto)):
                    with self.assertRaises(config.BoxError):
                        publish.detect_lan_ipv4()

        self.assertEqual(publish.resolve_bind_address("localhost", "8.8.8.8"), "127.0.0.1")
        self.assertEqual(publish.resolve_bind_address("lan", "192.168.1.20"), "192.168.1.20")
        self.assertEqual(publish.resolve_bind_address("lan", "100.64.0.5"), "100.64.0.5")
        for bad_explicit in ("8.8.8.8", "169.254.1.5", "198.18.0.1", "127.0.0.1", "0.0.0.0"):
            with self.subTest(bad_explicit=bad_explicit):
                with self.assertRaises(config.BoxError):
                    publish.resolve_bind_address("lan", bad_explicit)

    def test_validation_helpers(self):
        self.assertEqual(publish.validate_url_path(""), "")
        self.assertEqual(publish.validate_url_path("/report/?a=1#s"), "/report/?a=1#s")
        self.assertEqual(publish.validate_url_path("?tab=2"), "?tab=2")
        self.assertEqual(publish.validate_url_path("#top"), "#top")

        for bad in ("report", "//evil.com", "/bad path", "/bad\nline", 123):
            with self.subTest(bad=bad):
                with self.assertRaises(config.BoxError):
                    publish.validate_url_path(bad)

        for bad_port in (0, -1, 65536, True, "8080"):
            with self.subTest(bad_port=bad_port):
                with self.assertRaises(config.BoxError):
                    publish.validate_guest_port(bad_port)

    def test_publish_server_localhost_conflict_idempotent_unpublish_and_duplex(self):
        http_srv, http_port = _start_http_server("127.0.0.1", "BOX-A")
        echo_srv, echo_port, echo_stop = _start_echo_server("127.0.0.1")
        # Occupy a host port on 0.0.0.0 with SO_REUSEADDR to prove bind_tcp_listener never shadows it.
        blocker = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        blocker.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        blocker.bind(("0.0.0.0", 0))
        blocker.listen(1)
        blocked_port = blocker.getsockname()[1]

        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter")
        pylon_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        sock_path = self.tmp / "pub/publish.sock"

        # Find a small free fallback port range.
        probe = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        probe.bind(("127.0.0.1", 0))
        base_port = max(41000, min(60000, probe.getsockname()[1]))
        probe.close()

        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [os.sys.executable, str(pylon_bin), "box-publish", "dialer"]
        )
        server = publish.PublishServer(
            "box-a",
            sock_path,
            dialer,
            lan_address="auto",
            port_range=(base_port, base_port + 50),
            lan_detector=lambda: "127.0.0.1",  # test bind on loopback deterministically
        )

        loop = asyncio.new_event_loop()
        ready = threading.Event()
        stop_ev = None

        def run_loop():
            nonlocal stop_ev
            asyncio.set_event_loop(loop)
            stop_ev = asyncio.Event()

            async def main():
                await server.start()
                ready.set()
                await stop_ev.wait()
                await server.close()

            loop.run_until_complete(main())
            loop.close()

        thread = threading.Thread(target=run_loop, daemon=True)
        thread.start()
        self.assertTrue(ready.wait(timeout=5.0))
        try:
            # 1. Publish http_port on localhost. Since http_srv ALREADY holds 127.0.0.1:http_port
            # in the same netns during this unit test, host_port must automatically fall back!
            r1 = publish.publish_port(
                http_port, socket_path=sock_path, scope="localhost", path="/report/?k=1#top"
            )
            self.assertFalse(r1["reused"])
            self.assertNotEqual(r1["host_port"], http_port)
            self.assertEqual(r1["bind_address"], "127.0.0.1")
            self.assertEqual(r1["url"], f"http://127.0.0.1:{r1['host_port']}/report/?k=1#top")

            # Verify HTTP response & redirect work through the relay.
            body = _http_get("127.0.0.1", r1["host_port"], "/report/?k=1")
            self.assertIn("BOX-A:/report/?k=1", body)
            redir = _http_get("127.0.0.1", r1["host_port"], "/redirect")
            self.assertIn("302 Found", redir)
            self.assertIn("Location: /target?ok=1", redir)

            # 2. Idempotent repeat publish reuses the exact same host_port without new listener.
            r2 = publish.publish_port(
                http_port, socket_path=sock_path, scope="localhost", path="/other"
            )
            self.assertTrue(r2["reused"])
            self.assertEqual(r2["host_port"], r1["host_port"])
            self.assertEqual(r2["url"], f"http://127.0.0.1:{r1['host_port']}/other")
            self.assertEqual(len(publish.list_ports(socket_path=sock_path)["forwards"]), 1)

            # 3. Never shadow an existing 0.0.0.0 listener (blocked_port).
            r_blk = publish.publish_port(blocked_port, socket_path=sock_path, scope="localhost")
            self.assertNotEqual(r_blk["host_port"], blocked_port)

            # 4. Bidirectional full-duplex streaming (echo server, same mechanism as WebSocket).
            r_echo = publish.publish_port(echo_port, socket_path=sock_path, scope="localhost")
            with socket.create_connection(("127.0.0.1", r_echo["host_port"]), timeout=3.0) as conn:
                conn.settimeout(3.0)
                conn.sendall(b"frame-1")
                self.assertEqual(conn.recv(64), b"ECHO:frame-1")
                conn.sendall(b"frame-2")
                self.assertEqual(conn.recv(64), b"ECHO:frame-2")

            # 5. Unpublish closes the listener immediately.
            removed = publish.unpublish_port(http_port, socket_path=sock_path, scope="localhost")
            self.assertEqual(len(removed["removed"]), 1)
            with self.assertRaises(OSError):
                socket.create_connection(("127.0.0.1", r1["host_port"]), timeout=1.0)
            # Other published port remains active.
            with socket.create_connection(("127.0.0.1", r_echo["host_port"]), timeout=2.0) as conn:
                conn.sendall(b"still-up")
                self.assertEqual(conn.recv(64), b"ECHO:still-up")
        finally:
            loop.call_soon_threadsafe(stop_ev.set)
            thread.join(timeout=5.0)
            http_srv.shutdown()
            http_srv.server_close()
            echo_stop.set()
            echo_srv.close()
            blocker.close()

    def test_netns_dialer_timeout_no_cross_wire_and_cloexec(self):
        def start_banner_server(banner):
            srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
            srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
            srv.bind(("127.0.0.1", 0))
            srv.listen(8)
            stop = threading.Event()

            def loop():
                srv.settimeout(0.1)
                while not stop.is_set():
                    try:
                        conn, _ = srv.accept()
                    except socket.timeout:
                        continue
                    except OSError:
                        break
                    with conn:
                        conn.sendall(banner)

            threading.Thread(target=loop, daemon=True).start()
            return srv, srv.getsockname()[1], stop

        srv_a, port_a, stop_a = start_banner_server(b"FROM_A")
        srv_b, port_b, stop_b = start_banner_server(b"FROM_B")
        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter-timeout")
        # Sequential dialer that delays port_a past timeout, then serves port_b normally.
        slow_dialer = self.tmp / "slow-dialer.py"
        slow_dialer.write_text(
            textwrap.dedent(f"""\
                #!/usr/bin/env python3
                import array, socket, struct, sys, time
                fd = int(sys.argv[sys.argv.index("--fd") + 1])
                ctrl = socket.socket(fileno=fd)
                while True:
                    data = ctrl.recv(64)
                    if not data:
                        break
                    req_id, port = struct.unpack("!IH", data)
                    if port == {port_a}:
                        time.sleep(0.25)
                    conn = socket.create_connection(("127.0.0.1", port), timeout=2.0)
                    try:
                        ctrl.sendmsg(
                            [struct.pack("!IB", req_id, 0)],
                            [(socket.SOL_SOCKET, socket.SCM_RIGHTS, array.array("i", [conn.fileno()]))],
                        )
                    finally:
                        conn.close()
            """),
            encoding="utf-8",
        )
        slow_dialer.chmod(0o755)
        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [sys.executable, str(slow_dialer)], timeout=0.08
        )
        try:
            with self.assertRaises(TimeoutError):
                dialer.dial(port_a)
            # Wait long enough for delayed port_a response to arrive and be discarded, then dial port_b.
            time.sleep(0.30)
            with dialer.dial(port_b) as conn_b:
                self.assertFalse(os.get_inheritable(conn_b.fileno()))
                conn_b.setblocking(True)
                conn_b.settimeout(2.0)
                self.assertEqual(conn_b.recv(32), b"FROM_B")
        finally:
            dialer.close()
            stop_a.set()
            stop_b.set()
            srv_a.close()
            srv_b.close()

    def test_netns_dialer_unexpected_req_id_invalidates_channel(self):
        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter-bad-id")
        bad_dialer = self.tmp / "bad-id-dialer.py"
        bad_dialer.write_text(
            textwrap.dedent("""\
                #!/usr/bin/env python3
                import socket, struct, sys
                fd = int(sys.argv[sys.argv.index("--fd") + 1])
                ctrl = socket.socket(fileno=fd)
                data = ctrl.recv(64)
                if data:
                    # Reply with mismatched req_id 999999.
                    ctrl.sendmsg([struct.pack("!IB", 999999, 1) + b"bogus"])
            """),
            encoding="utf-8",
        )
        bad_dialer.chmod(0o755)
        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [sys.executable, str(bad_dialer)], timeout=2.0
        )
        try:
            with self.assertRaises(OSError) as ctx:
                dialer.dial(8080)
            self.assertIn("unexpected dialer response id", str(ctx.exception))
        finally:
            dialer.close()

    def test_publish_limits_and_control_socket_boundaries(self):
        echo_srv, echo_port, echo_stop = _start_echo_server("127.0.0.1")
        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter-limits")
        pylon_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        sock_path = self.tmp / "pub-limits/publish.sock"

        probe = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        probe.bind(("127.0.0.1", 0))
        base_port = max(41000, min(60000, probe.getsockname()[1]))
        probe.close()

        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [sys.executable, str(pylon_bin), "box-publish", "dialer"]
        )
        server = publish.PublishServer(
            "box-lim",
            sock_path,
            dialer,
            lan_address="auto",
            port_range=(base_port, base_port + 50),
            lan_detector=lambda: "127.0.0.1",
            max_forwards=2,
            max_connections=1,
        )

        loop = asyncio.new_event_loop()
        ready = threading.Event()
        stop_ev = None
        unhandled = []

        def run_loop():
            nonlocal stop_ev
            asyncio.set_event_loop(loop)
            loop.set_exception_handler(lambda _l, ctx: unhandled.append(ctx))
            stop_ev = asyncio.Event()

            async def main():
                await server.start()
                ready.set()
                await stop_ev.wait()
                await server.close()

            loop.run_until_complete(main())
            loop.close()

        thread = threading.Thread(target=run_loop, daemon=True)
        thread.start()
        self.assertTrue(ready.wait(timeout=5.0))
        try:
            # 1. Oversized request without newline returns invalid_request with no unhandled exception.
            with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as raw_sock:
                raw_sock.settimeout(3.0)
                raw_sock.connect(str(sock_path))
                raw_sock.sendall(b"x" * (70 * 1024))
                raw_sock.shutdown(socket.SHUT_WR)
                resp = json.loads(raw_sock.recv(4096).decode("utf-8"))
                self.assertEqual(resp, {"ok": False, "error": "invalid_request"})
            self.assertEqual(unhandled, [])

            # 2. Enforce max_forwards=2 while preserving idempotent reuse and post-unpublish publish.
            r1 = publish.publish_port(echo_port, socket_path=sock_path, scope="localhost")
            r2 = publish.publish_port(echo_port + 1, socket_path=sock_path, scope="localhost")
            with self.assertRaises(config.BoxError) as ctx:
                publish.publish_port(echo_port + 2, socket_path=sock_path, scope="localhost")
            self.assertIn("limit", str(ctx.exception))
            # Idempotent reuse still succeeds at cap.
            reused = publish.publish_port(echo_port, socket_path=sock_path, scope="localhost", path="/ok")
            self.assertTrue(reused["reused"])
            # After unpublish, publishing a new port succeeds.
            publish.unpublish_port(echo_port + 1, socket_path=sock_path, scope="localhost")
            r3 = publish.publish_port(echo_port + 2, socket_path=sock_path, scope="localhost")
            self.assertEqual(r3["guest_port"], echo_port + 2)
            self.assertNotEqual(r2["guest_port"], r3["guest_port"])

            # 3. Enforce max_connections=1: second concurrent connection is immediately closed.
            with socket.create_connection(("127.0.0.1", r1["host_port"]), timeout=3.0) as c1:
                c1.settimeout(3.0)
                c1.sendall(b"hi")
                self.assertEqual(c1.recv(32), b"ECHO:hi")
                with socket.create_connection(("127.0.0.1", r1["host_port"]), timeout=3.0) as c2:
                    c2.settimeout(2.0)
                    # Wait for server to reject the over-limit connection with EOF or reset.
                    try:
                        data = c2.recv(32)
                        self.assertEqual(data, b"")
                    except ConnectionResetError:
                        pass
            # After c1 closes, a new connection works again.
            time.sleep(0.05)
            with socket.create_connection(("127.0.0.1", r1["host_port"]), timeout=3.0) as c3:
                c3.settimeout(3.0)
                c3.sendall(b"again")
                self.assertEqual(c3.recv(32), b"ECHO:again")
        finally:
            loop.call_soon_threadsafe(stop_ev.set)
            thread.join(timeout=5.0)
            echo_stop.set()
            echo_srv.close()

    def test_control_connection_limit(self):
        sock_path = self.tmp / "pub-control/publish.sock"
        dialer = mock.Mock()
        for limit in (0, -1, True, False, 1.5, "2"):
            with self.subTest(limit=limit), self.assertRaisesRegex(
                config.BoxError, "max_control_connections"
            ):
                publish.PublishServer("b", sock_path, dialer, max_control_connections=limit)

        async def run():
            server = publish.PublishServer("b", sock_path, dialer, max_control_connections=2)
            await server.start()
            writers = []
            try:
                for _ in range(3):
                    reader, writer = await asyncio.open_unix_connection(sock_path)
                    writers.append(writer)
                self.assertEqual(await asyncio.wait_for(reader.read(1), timeout=1.0), b"")
                self.assertEqual(len(server._control_tasks), 2)

                for writer in writers:
                    writer.close()
                await asyncio.wait_for(asyncio.gather(*server._control_tasks), timeout=2.0)
                self.assertFalse(server._control_tasks)
                response = await asyncio.to_thread(publish.list_ports, socket_path=sock_path)
                self.assertEqual(response["forwards"], [])
            finally:
                for writer in writers:
                    writer.close()
                    await writer.wait_closed()
                await server.close()

        asyncio.run(run())

    def test_large_list_response_exceeding_16kib(self):
        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter-biglist")
        pylon_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        sock_path = self.tmp / "pub-biglist/publish.sock"

        probe = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        probe.bind(("127.0.0.1", 0))
        base_port = max(41000, min(60000, probe.getsockname()[1]))
        probe.close()

        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [sys.executable, str(pylon_bin), "box-publish", "dialer"]
        )
        server = publish.PublishServer(
            "box-big",
            sock_path,
            dialer,
            lan_address="auto",
            port_range=(base_port, base_port + 80),
            lan_detector=lambda: "127.0.0.1",
        )

        loop = asyncio.new_event_loop()
        ready = threading.Event()
        stop_ev = None

        def run_loop():
            nonlocal stop_ev
            asyncio.set_event_loop(loop)
            stop_ev = asyncio.Event()

            async def main():
                await server.start()
                ready.set()
                await stop_ev.wait()
                await server.close()

            loop.run_until_complete(main())
            loop.close()

        thread = threading.Thread(target=run_loop, daemon=True)
        thread.start()
        self.assertTrue(ready.wait(timeout=5.0))
        try:
            long_path = "/" + ("a" * 1999)
            for idx in range(10):
                publish.publish_port(
                    20000 + idx, socket_path=sock_path, scope="localhost", path=long_path
                )
            listed = publish.list_ports(socket_path=sock_path)
            self.assertEqual(len(listed["forwards"]), 10)
            self.assertTrue(all(item["path"] == long_path for item in listed["forwards"]))
        finally:
            loop.call_soon_threadsafe(stop_ev.set)
            thread.join(timeout=5.0)

    def test_serve_forever_exits_when_monitored_pid_exits(self):
        nsenter = _make_passthrough_nsenter(self.tmp / "fake-nsenter-pidfd")
        pylon_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        sock_path = self.tmp / "pub-pidfd/publish.sock"
        target_proc = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(30)"])
        serve_proc = None
        try:
            serve_proc = subprocess.Popen(
                [
                    sys.executable,
                    str(pylon_bin),
                    "box-publish",
                    "--socket",
                    str(sock_path),
                    "serve",
                    "--box",
                    "pidfd-box",
                    "--pid",
                    str(target_proc.pid),
                    "--nsenter",
                    str(nsenter),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
            )
            self.addCleanup(serve_proc.stdout.close)
            self.addCleanup(serve_proc.stderr.close)
            deadline = time.monotonic() + 5.0
            while time.monotonic() < deadline and not sock_path.exists():
                self.assertIsNone(serve_proc.poll())
                time.sleep(0.05)
            self.assertTrue(sock_path.exists())
            self.assertEqual(publish.list_ports(socket_path=sock_path)["forwards"], [])

            target_proc.terminate()
            target_proc.wait(timeout=3.0)
            rc = serve_proc.wait(timeout=5.0)
            self.assertEqual(rc, 0)
            self.assertFalse(sock_path.exists())
        finally:
            if target_proc.poll() is None:
                target_proc.kill()
                target_proc.wait(timeout=2.0)
            if serve_proc is not None and serve_proc.poll() is None:
                serve_proc.kill()
                serve_proc.wait(timeout=2.0)

    def test_port_range_validation_and_inode_safe_close(self):
        class DummyDialer:
            def close(self):
                pass

        for bad_range in ((80, 90), (50000, 40000), (1024, 70000), (1024,)):
            with self.subTest(bad_range=bad_range):
                with self.assertRaises(config.BoxError):
                    publish.PublishServer("b", self.tmp / "s.sock", DummyDialer(), port_range=bad_range)
                with self.assertRaises(config.BoxError):
                    publish.bind_tcp_listener("127.0.0.1", 8080, port_range=bad_range)

        sock_path = self.tmp / "pub-inode/publish.sock"
        server = publish.PublishServer("b", sock_path, DummyDialer())

        async def run():
            await server.start()
            # Replace socket path with a newer file (different inode) before close.
            sock_path.unlink()
            sock_path.write_text("replacement", encoding="utf-8")
            await server.close()

        asyncio.run(run())
        self.assertTrue(sock_path.is_file())
        self.assertEqual(sock_path.read_text(encoding="utf-8"), "replacement")

    def test_unpublish_closes_cancelled_dial_socket(self):
        async def run(sockets, pause_after_dial):
            loop = asyncio.get_running_loop()
            ready = asyncio.Event()
            release = threading.Event()

            class Dialer:
                def dial(self, port):
                    if not pause_after_dial:
                        loop.call_soon_threadsafe(ready.set)
                        if not release.wait(timeout=5.0):
                            raise TimeoutError
                    sock = socket.socket()
                    sockets.append(sock)
                    return sock

                def close(self):
                    pass

            # Also force cancellation after the worker returns but before the relay resumes.
            to_thread = asyncio.to_thread

            async def dial_in_thread(func, *args):
                result = await to_thread(func, *args)
                if pause_after_dial:
                    ready.set()
                    await asyncio.Future()
                return result

            server = publish.PublishServer("b", self.tmp / "publish.sock", Dialer())
            pub = await server._publish(8080, "localhost", "http", "")
            forward = server._forwards[(8080, "localhost")]
            try:
                with mock.patch.object(asyncio, "to_thread", dial_in_thread):
                    _, writer = await asyncio.open_connection("127.0.0.1", pub["host_port"])
                    try:
                        await asyncio.wait_for(ready.wait(), timeout=2.0)
                        self.assertEqual(server._active_connections, 1)
                        await asyncio.wait_for(server._unpublish(8080, "localhost"), timeout=1.0)
                        self.assertEqual(server._active_connections, 0)
                        self.assertFalse(forward.tasks)
                    finally:
                        writer.close()
                        await writer.wait_closed()
            finally:
                release.set()
                await server.close()

        for pause_after_dial in (False, True):
            with self.subTest(pause_after_dial=pause_after_dial):
                sockets = []
                with warnings.catch_warnings(record=True) as caught:
                    warnings.simplefilter("always", ResourceWarning)
                    asyncio.run(run(sockets, pause_after_dial))
                    fd = sockets.pop().fileno()
                    gc.collect()
                self.assertEqual([w.message for w in caught if w.category is ResourceWarning], [])
                self.assertEqual(fd, -1)

    def test_unpublish_and_close_do_not_hang_with_stalled_tcp_or_idle_control(self):
        # Backend server that streams data continuously to fill client send buffers.
        flood_srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        flood_srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        flood_srv.bind(("127.0.0.1", 0))
        flood_srv.listen(8)
        flood_port = flood_srv.getsockname()[1]
        flood_stop = threading.Event()
        flood_bytes = [0]
        chunk = b"X" * 65536

        def flood_client(conn):
            with conn:
                conn.settimeout(0.2)
                while not flood_stop.is_set():
                    try:
                        conn.sendall(chunk)
                        flood_bytes[0] += len(chunk)
                    except socket.timeout:
                        continue
                    except OSError:
                        break

        def flood_accept():
            flood_srv.settimeout(0.1)
            while not flood_stop.is_set():
                try:
                    conn, _ = flood_srv.accept()
                except socket.timeout:
                    continue
                except OSError:
                    break
                threading.Thread(target=flood_client, args=(conn,), daemon=True).start()

        threading.Thread(target=flood_accept, daemon=True).start()

        nsenter_args_file = self.tmp / "nsenter-args.json"
        nsenter = self.tmp / "fake-nsenter-record"
        nsenter.write_text(
            textwrap.dedent(f"""\
                #!/usr/bin/env python3
                import json, os, sys
                argv = sys.argv[1:]
                sep = argv.index("--")
                with open({str(nsenter_args_file)!r}, "w", encoding="utf-8") as fh:
                    json.dump(argv[:sep], fh)
                cmd = argv[sep + 1:]
                os.execv(cmd[0], cmd)
            """),
            encoding="utf-8",
        )
        nsenter.chmod(0o755)
        pylon_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        sock_path = self.tmp / "pub-hang/publish.sock"

        probe = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        probe.bind(("127.0.0.1", 0))
        base_port = max(41000, min(60000, probe.getsockname()[1]))
        probe.close()

        dialer = publish.NetnsDialer(
            os.getpid(), nsenter, [sys.executable, str(pylon_bin), "box-publish", "dialer"]
        )
        server = publish.PublishServer(
            "box-hang",
            sock_path,
            dialer,
            lan_address="auto",
            port_range=(base_port, base_port + 50),
            lan_detector=lambda: "127.0.0.1",
        )

        loop = asyncio.new_event_loop()
        ready = threading.Event()
        stop_ev = None
        close_elapsed = []

        def run_loop():
            nonlocal stop_ev
            asyncio.set_event_loop(loop)
            stop_ev = asyncio.Event()

            async def main():
                await server.start()
                ready.set()
                await stop_ev.wait()
                t0 = time.monotonic()
                await server.close()
                close_elapsed.append(time.monotonic() - t0)

            loop.run_until_complete(main())
            loop.close()

        thread = threading.Thread(target=run_loop, daemon=True)
        thread.start()
        self.assertTrue(ready.wait(timeout=5.0))
        stalled_tcp = None
        idle_ctrl = None
        try:
            # (a) Backend streams continuously while TCP client stops reading; unpublish must finish < 1s.
            r1 = publish.publish_port(flood_port, socket_path=sock_path, scope="localhost")
            stalled_tcp = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
            stalled_tcp.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
            stalled_tcp.settimeout(3.0)
            stalled_tcp.connect(("127.0.0.1", r1["host_port"]))
            # Let the relay dial and saturate the non-reading client's write buffer.
            deadline = time.monotonic() + 3.0
            while time.monotonic() < deadline and (
                not nsenter_args_file.exists() or flood_bytes[0] < 512 * 1024
            ):
                time.sleep(0.02)
            self.assertTrue(nsenter_args_file.exists())
            self.assertGreaterEqual(flood_bytes[0], 512 * 1024)
            self.assertIn("--preserve-credentials", json.loads(nsenter_args_file.read_text(encoding="utf-8")))
            time.sleep(0.1)

            t0 = time.monotonic()
            removed = publish.unpublish_port(flood_port, socket_path=sock_path, scope="localhost")
            unpublish_dt = time.monotonic() - t0
            self.assertEqual(len(removed["removed"]), 1)
            self.assertLess(unpublish_dt, 1.0)
            with self.assertRaises(OSError):
                socket.create_connection(("127.0.0.1", r1["host_port"]), timeout=1.0)

            # (b) Idle control client holds unix socket open without sending newline; close() must finish < 1s.
            r2 = publish.publish_port(flood_port, socket_path=sock_path, scope="localhost")
            # The publish request may still be closing. Wait for the new idle client.
            previous = server._control_tasks.copy()
            idle_ctrl = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            idle_ctrl.connect(str(sock_path))
            deadline = time.monotonic() + 2.0
            while time.monotonic() < deadline and not server._control_tasks.difference(previous):
                time.sleep(0.01)
            self.assertTrue(server._control_tasks.difference(previous))

            loop.call_soon_threadsafe(stop_ev.set)
            thread.join(timeout=3.0)
            self.assertFalse(thread.is_alive())
            self.assertEqual(len(close_elapsed), 1)
            self.assertLess(close_elapsed[0], 1.0)
            self.assertFalse(sock_path.exists())
            with self.assertRaises(OSError):
                socket.create_connection(("127.0.0.1", r2["host_port"]), timeout=1.0)
        finally:
            if idle_ctrl is not None:
                idle_ctrl.close()
            if stalled_tcp is not None:
                stalled_tcp.close()
            if thread.is_alive():
                loop.call_soon_threadsafe(stop_ev.set)
                thread.join(timeout=5.0)
            flood_stop.set()
            flood_srv.close()

    def test_unpublish_and_close_cancel_tasks_still_in_close_writer(self):
        class LoopbackDialer:
            def dial(self, port):
                return socket.create_connection(("127.0.0.1", port), timeout=2.0)

            def close(self):
                pass

        probe = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        probe.bind(("127.0.0.1", 0))
        base_port = max(41000, min(60000, probe.getsockname()[1]))
        probe.close()
        sock_path = self.tmp / "pub-close-writer/publish.sock"

        async def run():
            tcp_entered_close = asyncio.Event()
            tcp_aborted = asyncio.Event()
            ctrl_entered_close = asyncio.Event()
            ctrl_aborted = asyncio.Event()

            class SlowClosePublishServer(publish.PublishServer):
                async def _handle_tcp_client(self, forward, client_reader, client_writer):
                    orig_wait_closed = client_writer.wait_closed
                    orig_abort = client_writer.transport.abort

                    def tracked_abort():
                        tcp_aborted.set()
                        return orig_abort()

                    async def slow_wait_closed():
                        tcp_entered_close.set()
                        await tcp_aborted.wait()
                        await orig_wait_closed()

                    client_writer.transport.abort = tracked_abort
                    client_writer.wait_closed = slow_wait_closed
                    await super()._handle_tcp_client(forward, client_reader, client_writer)

                async def _handle_control(self, reader, writer):
                    orig_wait_closed = writer.wait_closed
                    orig_abort = writer.transport.abort

                    def tracked_abort():
                        ctrl_aborted.set()
                        return orig_abort()

                    async def slow_wait_closed():
                        ctrl_entered_close.set()
                        await ctrl_aborted.wait()
                        await orig_wait_closed()

                    writer.transport.abort = tracked_abort
                    writer.wait_closed = slow_wait_closed
                    await super()._handle_control(reader, writer)

            async def backend_handler(_reader, writer):
                writer.write(b"done")
                await writer.drain()
                writer.close()
                await writer.wait_closed()

            backend = await asyncio.start_server(backend_handler, "127.0.0.1", 0)
            backend_port = backend.sockets[0].getsockname()[1]
            server = SlowClosePublishServer(
                "box-cw",
                sock_path,
                LoopbackDialer(),
                lan_address="auto",
                port_range=(base_port, base_port + 50),
                lan_detector=lambda: "127.0.0.1",
            )
            await server.start()
            try:
                pub = await server._publish(backend_port, "localhost", "http", "")
                forward = server._forwards[(backend_port, "localhost")]

                reader, writer = await asyncio.open_connection("127.0.0.1", pub["host_port"])
                self.assertEqual(await reader.read(), b"done")
                writer.write_eof()

                await asyncio.wait_for(tcp_entered_close.wait(), timeout=2.0)
                self.assertEqual(len(forward.tasks), 1)

                t0 = time.monotonic()
                removed = await server._unpublish(backend_port, "localhost")
                unpublish_dt = time.monotonic() - t0
                self.assertEqual(len(removed["removed"]), 1)
                self.assertTrue(tcp_aborted.is_set())
                self.assertLess(unpublish_dt, 0.5)
                self.assertEqual(len(forward.tasks), 0)
                self.assertEqual(server._active_connections, 0)
                writer.close()
                await writer.wait_closed()

                # Same for a control connection paused inside _close_writer during close().
                c_reader, c_writer = await asyncio.open_unix_connection(str(sock_path))
                c_writer.write(b'{"action":"list"}\n')
                await c_writer.drain()
                self.assertIn(b'"ok": true', await c_reader.readline())

                await asyncio.wait_for(ctrl_entered_close.wait(), timeout=2.0)
                self.assertEqual(len(server._control_tasks), 1)

                t0 = time.monotonic()
                await server.close()
                close_dt = time.monotonic() - t0
                self.assertTrue(ctrl_aborted.is_set())
                self.assertLess(close_dt, 0.5)
                self.assertEqual(len(server._control_tasks), 0)
                c_writer.close()
                await c_writer.wait_closed()
            finally:
                if server._control_server is not None:
                    await server.close()
                backend.close()
                await backend.wait_closed()

        asyncio.run(run())


if __name__ == "__main__":
    unittest.main()
