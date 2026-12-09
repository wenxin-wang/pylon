"""Check the optional browser Home in a disposable HOME with no login snapshot."""

import argparse
import base64
import hashlib
import json
import os
from pathlib import Path
import shutil
import socket
import struct
import subprocess
import tempfile
import time
import urllib.request


def receive_frame(port, stream_port):
    """Verify the dashboard sends an actual image, using a read-only WS client."""
    origin = f"http://127.0.0.1:{port}"
    key = base64.b64encode(os.urandom(16)).decode()
    with socket.create_connection(("127.0.0.1", port), timeout=15) as connection:
        connection.sendall((
            f"GET /api/session/{stream_port}/stream HTTP/1.1\r\n"
            f"Host: 127.0.0.1:{port}\r\nUpgrade: websocket\r\n"
            f"Connection: Upgrade\r\nSec-WebSocket-Key: {key}\r\n"
            f"Sec-WebSocket-Version: 13\r\nOrigin: {origin}\r\n\r\n"
        ).encode())
        buffered = b""
        while b"\r\n\r\n" not in buffered:
            chunk = connection.recv(4096)
            if not chunk:
                raise RuntimeError("dashboard closed during WebSocket handshake")
            buffered += chunk
        headers, buffered = buffered.split(b"\r\n\r\n", 1)
        expected = base64.b64encode(hashlib.sha1(
            (key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest())
        assert b" 101 " in headers and expected in headers

        def read(size):
            nonlocal buffered
            while len(buffered) < size:
                chunk = connection.recv(max(4096, size - len(buffered)))
                if not chunk:
                    raise RuntimeError("dashboard closed before an image arrived")
                buffered += chunk
            result, buffered = buffered[:size], buffered[size:]
            return result

        deadline = time.monotonic() + 15
        while time.monotonic() < deadline:
            first, second = read(2)
            length = second & 127
            if length == 126:
                length = struct.unpack("!H", read(2))[0]
            elif length == 127:
                length = struct.unpack("!Q", read(8))[0]
            assert length < 16 * 1024 * 1024
            assert not second & 128, "server frames must be unmasked"
            payload = read(length)
            if first & 15 == 8:
                raise RuntimeError("dashboard closed the image stream")
            if first & 15 == 1:
                message = json.loads(payload)
                if message.get("type") == "frame":
                    image = base64.b64decode(message["data"], validate=True)
                    assert len(image) > 100
                    return len(image)
        raise RuntimeError("dashboard sent no actual image")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--generation", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    options = parser.parse_args()
    generation = options.generation.resolve(strict=True)
    output = options.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    home = output / "home"
    home.mkdir(mode=0o700)
    (home / ".guix-home").symlink_to(generation)
    # Short sockets also work when --output is a deeply nested project path.
    state = Path(tempfile.mkdtemp(prefix="pb-"))
    entry = generation / "files/.local/bin/paseo-home"
    environment = {"HOME": str(home), "PATH": "/nonexistent"}
    report = {"result": "incomplete", "generation": str(generation)}
    task = None
    dashboard = False
    counter = 0

    def run(*args):
        nonlocal counter
        counter += 1
        result = subprocess.run(
            [str(entry), "shell", "--noprofile", "--norc", "-c",
             'export BROWSER_PROFILE_ROOT="$1"; shift; exec browser-profile "$@"',
             "--", str(state), *args],
            env=environment, text=True, capture_output=True, timeout=60)
        log = output / f"{counter:02d}-{args[0]}.log"
        log.write_text(result.stdout + result.stderr)
        if result.returncode:
            raise RuntimeError(f"browser command failed; see {log}")
        return result.stdout

    try:
        created = json.loads(run("create"))
        task = created["task"]
        assert created["logins"] is False
        run("run", task, "open", "https://example.com")
        assert "Learn more" in run("run", task, "snapshot", "-i")
        graphics = json.loads(run("run", task, "eval", """(() => {
          const gl = document.createElement('canvas').getContext('webgl');
          const ext = gl && gl.getExtension('WEBGL_debug_renderer_info');
          return {viewport: [innerWidth, innerHeight],
                  renderer: ext ? gl.getParameter(ext.UNMASKED_RENDERER_WEBGL) : null};
        })()"""))
        assert graphics["renderer"], "WebGL renderer is unavailable"
        report["graphics"] = graphics
        run("run", task, "set", "viewport", *map(str, graphics["viewport"]))
        run("run", task, "screenshot", str(output / "page.png"))
        assert (output / "page.png").read_bytes().startswith(b"\x89PNG\r\n\x1a\n")
        # A dashboard command supplies the session, without its launch profile.
        # Keep a disposable marker to detect a relaunch that loses page state.
        run("run", task, "eval",
            f"sessionStorage.setItem('pylon-browser-check', {json.dumps(task)})")
        with socket.socket() as probe:
            probe.bind(("127.0.0.1", 0))
            port = probe.getsockname()[1]
        run("dashboard", "start", "--port", str(port))
        dashboard = True
        origin = f"http://127.0.0.1:{port}"
        for attempt in range(20):
            try:
                request = urllib.request.Request(origin + "/api/sessions",
                                                 headers={"Origin": origin})
                with urllib.request.urlopen(request, timeout=2) as response:
                    sessions = json.load(response)
                session = next(s for s in sessions if s["session"] == "task-" + task)
                break
            except (OSError, StopIteration):
                if attempt == 19:
                    raise
                time.sleep(0.2)
        report["frameBytes"] = receive_frame(port, session["port"])
        request = urllib.request.Request(
            origin + "/api/exec",
            data=json.dumps({"args": [
                "--session", "task-" + task, "eval",
                "sessionStorage.getItem('pylon-browser-check')",
            ]}).encode(),
            headers={"Origin": origin, "Content-Type": "application/json"})
        with urllib.request.urlopen(request, timeout=30) as response:
            executed = json.load(response)
        (output / "dashboard-exec.json").write_text(
            json.dumps(executed, indent=2) + "\n")
        assert executed["success"], "dashboard command failed"
        result = json.loads(executed["stdout"])
        assert result["success"] and result["data"]["result"] == task, (
            "dashboard command lost the task's page state")
        report["dashboardState"] = "preserved"
        report["result"] = "passed"
    finally:
        try:
            if dashboard:
                run("dashboard", "stop")
            if task:
                run("finish", task)
                assert not (state / "tasks" / task).exists()
            shutil.rmtree(state)
            report["cleanup"] = "passed"
        except Exception:
            report["cleanup"] = "failed"
            report["remainingState"] = str(state)
            raise
        finally:
            (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(output / "report.json")


if __name__ == "__main__":
    main()
