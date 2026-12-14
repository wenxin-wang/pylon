"""Unit tests for pylon.box.publish and [network] publish host configuration."""

import asyncio
import http.server
import os
from pathlib import Path
import shutil
import socket
import socketserver
import tempfile
import textwrap
import threading
import time
import unittest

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

        # Invalid lan_address / port ranges rejected
        for bad_toml in (
            '[network]\nlan_address = "127.0.0.1"\n',
            '[network]\nlan_address = "0.0.0.0"\n',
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


if __name__ == "__main__":
    unittest.main()
