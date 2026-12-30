"""Exercise the standalone OpenCode entry point with real pipes, signals and loopback HTTP."""

import base64
import http.server
from itertools import repeat
import json
import os
from pathlib import Path
import secrets
import select
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest import mock
import urllib.parse

from pylon.box import opencode_wrapper as wrapper


FAKE = r"""
import json
import os
import signal
import sys

if "TEST_URL" not in os.environ:
    print(json.dumps([os.getpid(), *sys.argv]))
    sys.exit(23)


def stop(signum, frame):
    os.write(2, signal.Signals(signum).name.encode() + b"\n")
    if "IGNORE_TERM" in os.environ and signum == signal.SIGTERM:
        return
    if signum == signal.SIGINT:
        sys.exit(17)
    signal.signal(signum, signal.SIG_DFL)
    os.kill(os.getpid(), signum)


signal.signal(signal.SIGTERM, stop)
signal.signal(signal.SIGINT, stop)
os.write(1, b"\xffserver listen")
os.write(2, b"started\n")
# Wait until the test has received the partial line before completing it.
os.read(0, 1)
os.write(1, b"ing on " + os.environ["TEST_URL"].encode() + b"\r\n")
os.write(1, b"after\x00")
os.read(0, 1)
os.write(1, b"last bytes")
sys.exit(27)
"""

IDLE = (200, b'{"data":{}}')
BUSY = (200, b'{"data":{"session":{"type":"running"}}}')
ACTIVE = "/api/session/active"
LOCATIONS = "/api/debug/location"
EMPTY = (200, b'{"data":[]}')


def project_path(endpoint, directory):
    return f"/api/{endpoint}?" + urllib.parse.urlencode({"location[directory]": directory})


def project_routes(*directories):
    locations = [{"directory": directory} for directory in directories]
    routes = {LOCATIONS: (200, json.dumps(locations).encode())}
    for directory in directories:
        for endpoint in ("shell", "pty", "permission/request", "form"):
            routes[project_path(endpoint, directory)] = EMPTY
    return routes


class OpenCodeWrapperTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.entry = self.root / "wrappers/opencode"
        self.entry.parent.mkdir()
        shutil.copyfile(wrapper.__file__, self.entry)
        self.entry.chmod(0o755)
        self.local = self.root / "local/bin"
        self.local.mkdir(parents=True)
        self.profile = self.root / "box-harnesses"
        self.a = self.root / "A/bin/opencode"
        self.a.parent.mkdir(parents=True)
        self.a.write_text(f"#!{sys.executable} -I\n" + FAKE)
        self.a.chmod(0o755)
        self.b = self.root / "B/bin/opencode"
        self.b.parent.mkdir(parents=True)
        shutil.copy(self.a, self.b)
        self.profile.symlink_to(self.a.parents[1])
        self.env = {
            "PATH": f"{self.local}:{self.entry.parent}:{self.profile}/bin",
            "PYLON_OPENCODE_RELOAD_POLL_SECONDS": "0.04",
            "PYLON_OPENCODE_RELOAD_IDLE_SECONDS": "0.08",
            "HTTP_PROXY": "http://127.0.0.1:1",
        }

    def switch(self, executable):
        new = self.root / "next"
        new.symlink_to(executable.parents[1])
        new.replace(self.profile)

    def launch(self, *args, **env):
        proc = subprocess.Popen(
            [sys.executable, "-I", self.entry, *args], env={**self.env, **env},
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, bufsize=0,
        )
        self.addCleanup(self.cleanup_process, proc)
        return proc

    @staticmethod
    def cleanup_process(proc):
        if proc.poll() is None:
            proc.terminate()
        proc.wait(timeout=7)
        proc.stdin.close()
        proc.stdout.close()
        proc.stderr.close()

    def test_find_skips_self_symlinks_and_non_executables(self):
        alias = self.root / "alias/opencode"
        alias.parent.mkdir()
        alias.symlink_to(self.entry)
        path = f"{alias.parent}:{self.env['PATH']}"
        local = self.local / "opencode"
        local.touch()
        self.assertEqual(wrapper.find_real_opencode(path, self.entry),
                         (str(self.profile / "bin/opencode"), str(self.a)))
        local.chmod(0o755)
        self.assertEqual(wrapper.find_real_opencode(path, alias), (str(local), str(local)))
        local.unlink()
        local.mkdir()
        self.profile.unlink()
        self.assertEqual(wrapper.find_real_opencode(path, self.entry), (None, None))
        proc = self.launch("serve", PATH=path)
        self.assertEqual(proc.communicate(timeout=3), (b"", b"opencode: command not found\n"))
        self.assertEqual(proc.returncode, 127)

    def test_passthrough_keeps_pid_arguments_and_status(self):
        for args in ([], ["--version"], ["run", "hello world"], ["auth"], ["models"],
                     ["serve", "--help"], ["serve", "--port", "0", "-h"], ["--flag", "serve"], ["serve"]):
            with self.subTest(args=args):
                env = {"PYLON_OPENCODE_WRAPPER": "0"} if args == ["serve"] else {}
                proc = self.launch(*args, **env)
                stdout, stderr = proc.communicate(timeout=3)
                self.assertEqual(stderr, b"")
                self.assertEqual(json.loads(stdout), [proc.pid, str(self.a), *args])
                self.assertEqual(proc.returncode, 23)

    def test_invalid_intervals_fall_back_to_defaults(self):
        for value in ("", "invalid", "-1", "0", "inf", "nan", "1e100"):
            with mock.patch.dict(os.environ, {"INTERVAL": value}):
                self.assertEqual(wrapper._seconds("INTERVAL", 2.0), 2.0)

    def expect(self, stream, data):
        while data:
            self.assertTrue(select.select([stream], [], [], 3)[0], "timed out waiting for output")
            chunk = stream.read(len(data))
            self.assertTrue(chunk)
            self.assertEqual(chunk, data[:len(chunk)])
            data = data[len(chunk):]

    def serve(self, url="http://localhost:1", **env):
        proc = self.launch("serve", TEST_URL=url, **env)
        self.expect(proc.stderr, b"started\n")
        self.expect(proc.stdout, b"\xffserver listen")
        proc.stdin.write(b"1")
        self.expect(proc.stdout, b"ing on " + url.encode() + b"\r\nafter\x00")
        return proc

    def endpoint(self, replies, password=None, routes=None):
        expected = None
        if password:
            expected = "Basic " + base64.b64encode(("opencode:" + password).encode()).decode()
        checks = []
        sequence = iter(replies)
        if routes is None:
            routes = project_routes("/project")

        class Handler(http.server.BaseHTTPRequestHandler):
            def log_message(self, *args):
                pass

            def do_GET(self):
                valid = self.headers.get("Authorization") == expected
                checks.append((self.path, time.monotonic(), valid))
                if self.path == ACTIVE:
                    status, body = next(sequence, BUSY)
                else:
                    status, body = routes.get(self.path, (404, b""))
                self.send_response(status if valid else 401)
                if status == 302:
                    self.send_header("Location", "/redirect")
                self.end_headers()
                try:
                    self.wfile.write(body)
                except BrokenPipeError:
                    pass  # The child may have exited during this request.

        httpd = http.server.HTTPServer(("127.0.0.1", 0), Handler)
        self.addCleanup(httpd.server_close)
        thread = threading.Thread(target=httpd.serve_forever, args=(0.01,), daemon=True)
        thread.start()
        self.addCleanup(thread.join)
        self.addCleanup(httpd.shutdown)
        return f"http://127.0.0.1:{httpd.server_port}", checks

    def test_unchanged_and_missing_profile_never_probe_and_child_exit_is_preserved(self):
        url, checks = self.endpoint([IDLE, IDLE])
        proc = self.serve(url)
        time.sleep(0.2)
        self.profile.unlink()
        time.sleep(0.2)
        self.assertIsNone(proc.poll())
        self.assertEqual(checks, [])
        proc.stdin.write(b"2")
        self.assertEqual(proc.wait(timeout=2), 27)
        self.assertEqual(proc.stdout.read(), b"last bytes")

    def test_switch_requires_two_consecutive_idle_responses_and_bypasses_proxy(self):
        failures = [BUSY, (500, IDLE[1]), (200, b"invalid"), (200, b"[]"), (200, b"{}"),
                    (200, b'{"data":[]}'), (200, b'{"data":null}'), (302, IDLE[1])]
        replies = [response for failure in failures for response in (IDLE, failure)] + [IDLE, IDLE]
        password = secrets.token_hex(12)
        url, checks = self.endpoint(replies, password)
        proc = self.serve(url, OPENCODE_PASSWORD=password, OPENCODE_SERVER_PASSWORD=secrets.token_hex(12))
        self.switch(self.b)
        self.assertEqual(proc.wait(timeout=5), 0)
        self.assertEqual(proc.stderr.read(), b"SIGTERM\n")
        times = [t for path, t, _ in checks if path == ACTIVE]
        self.assertEqual(len(times), len(replies))
        self.assertTrue(all(valid and path != "/redirect" for path, _, valid in checks))
        self.assertGreaterEqual(times[-1] - times[-2], 0.075)

    def test_rollback_during_second_check_and_later_local_override(self):
        restored = threading.Event()

        def replies():
            yield IDLE
            self.switch(self.a)
            restored.set()
            yield IDLE
            yield IDLE
            yield IDLE

        password = secrets.token_hex(12)
        url, checks = self.endpoint(replies(), password)
        proc = self.serve(url, OPENCODE_SERVER_PASSWORD=password)
        self.switch(self.b)
        self.assertTrue(restored.wait(timeout=3))
        time.sleep(0.2)
        self.assertIsNone(proc.poll())
        (self.local / "opencode").symlink_to(self.b)
        self.assertEqual(proc.wait(timeout=3), 0)
        self.assertEqual(sum(path == ACTIVE for path, _, _ in checks), 4)
        self.assertEqual(proc.stderr.read(), b"SIGTERM\n")

    def test_background_shell_in_second_project_delays_reload_until_finished(self):
        project = "/tmp/second & +项目"
        routes = project_routes("/first", "/first", project)
        shell = project_path("shell", project)
        routes[shell] = (200, b'{"data":[{"status":"running"}]}')

        def replies():
            # The session list stays empty throughout the background command.
            yield IDLE
            yield IDLE
            routes[shell] = (200, b'{"data":[{"status":"completed"}]}')
            yield IDLE
            yield IDLE

        url, checks = self.endpoint(replies(), routes=routes)
        proc = self.serve(url)
        self.switch(self.b)
        self.assertEqual(proc.wait(timeout=3), 0)
        self.assertEqual(proc.stderr.read(), b"SIGTERM\n")
        full = [ACTIVE, *routes]
        busy = full[:full.index(shell) + 1]
        self.assertEqual([path for path, _, _ in checks], busy * 2 + full * 2)

    def test_project_activity_or_location_failure_resets_idle_confirmation(self):
        project = "/project"
        for path, response in (
            (project_path("pty", project), (200, b'{"data":[{"status":"running"}]}')),
            (project_path("pty", project), (200, b'{"data":[{}]}')),
            (project_path("permission/request", project), (200, b'{"data":[{}]}')),
            (project_path("form", project), (200, b'{"data":[{}]}')),
            (LOCATIONS, (500, b'[]')),
        ):
            with self.subTest(path=path, response=response):
                routes = project_routes(project)

                def replies():
                    yield IDLE
                    original = routes[path]
                    routes[path] = response
                    yield IDLE
                    yield IDLE
                    routes[path] = original
                    yield IDLE
                    yield IDLE

                self.switch(self.a)
                url, checks = self.endpoint(replies(), routes=routes)
                proc = self.serve(url)
                self.switch(self.b)
                self.assertEqual(proc.wait(timeout=3), 0)
                self.assertEqual(sum(route == ACTIVE for route, _, _ in checks), 5)

    @mock.patch.dict(os.environ, {}, clear=True)
    def test_unexpected_project_responses_are_busy(self):
        routes = project_routes("/project")
        url, _ = self.endpoint(repeat(IDLE), routes=routes)
        for path, original in routes.items():
            with self.subTest(path=path, status=201):
                routes[path] = (201, original[1])
                self.assertFalse(wrapper._idle(url))
            invalid = [b"bad JSON", b"{}", b'{"data":{}}']
            if path == LOCATIONS:
                invalid.extend([b"[null]", b"[{}]", b'[{"directory":""}]', b'[{"directory":1}]'])
            else:
                invalid.extend([b"[]", b'{"data":[null]}'])
            for body in invalid:
                with self.subTest(path=path, body=body):
                    routes[path] = (200, body)
                    self.assertFalse(wrapper._idle(url))
            routes[path] = original
        self.assertTrue(wrapper._idle(url))
        routes[LOCATIONS] = (200, b"[]")
        self.assertTrue(wrapper._idle(url))

    def test_timeout_is_busy(self):
        with mock.patch("urllib.request.OpenerDirector.open", side_effect=TimeoutError) as probe:
            self.assertFalse(wrapper._idle("http://[::1]:1"))
            self.assertEqual(probe.call_args.kwargs["timeout"], 2.0)

    def test_child_exit_does_not_wait_for_a_stalled_probe(self):
        started = threading.Event()
        release = threading.Event()

        def replies():
            started.set()
            release.wait(3)
            yield BUSY

        url, _ = self.endpoint(replies())
        proc = self.serve(url)
        self.addCleanup(release.set)
        self.switch(self.b)
        self.assertTrue(started.wait(timeout=3))
        proc.stdin.write(b"2")
        self.assertEqual(proc.wait(timeout=1), 27)
        self.assertEqual(proc.stdout.read(), b"last bytes")

    def test_forward_signals_and_preserve_exit_code(self):
        for sig, code in ((signal.SIGTERM, 143), (signal.SIGINT, 17)):
            with self.subTest(sig=sig):
                proc = self.serve(PYLON_OPENCODE_RELOAD_POLL_SECONDS="60")
                proc.send_signal(sig)
                self.assertEqual(proc.wait(timeout=2), code)
                self.assertEqual(proc.stderr.read(), sig.name.encode() + b"\n")

    def test_term_escalates_to_kill_after_grace_period(self):
        proc = self.serve(IGNORE_TERM="1", PYLON_OPENCODE_RELOAD_POLL_SECONDS="60")
        before = time.monotonic()
        proc.terminate()
        self.expect(proc.stderr, b"SIGTERM\n")
        self.assertEqual(proc.wait(timeout=7), 137)
        self.assertGreaterEqual(time.monotonic() - before, 4.9)


if __name__ == "__main__":
    unittest.main()
