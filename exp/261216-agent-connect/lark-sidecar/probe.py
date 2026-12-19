"""Read-only lark-cli v1.0.101 experiment. Run with Python 3 on a Guix guest.

Build from the unmodified upstream tag, then run inside the box with bwrap:
    go build -tags authsidecar -o /path/to/client .
    go build -tags authsidecar_demo -o /path/to/server ./sidecar/server-demo
    python3 probe.py /path/to/client /path/to/server

Uses the current login for user_info and a one-item Wiki list. No private
results are printed. The temporary grants here are not V2 policy files.
"""

import concurrent.futures
import contextlib
import hashlib
import hmac
import http.client
import http.server
import json
import os
from pathlib import Path
import secrets
import socket
import socketserver
import subprocess
import sys
import tempfile
import threading
import time

USER = "/open-apis/authen/v1/user_info"
WIKI = "/open-apis/wiki/v2/spaces"
TARGET = "open.feishu.cn"
QUIET = {"LARKSUITE_CLI_NO_UPDATE_NOTIFIER": "1", "LARKSUITE_CLI_NO_SKILLS_NOTIFIER": "1"}
PREFIX = "X-Lark-Proxy-"


@contextlib.contextmanager
def serving(server):
    with server:
        worker = threading.Thread(target=server.serve_forever, args=(0.05,))
        worker.start()
        try:
            yield server
        finally:
            server.shutdown()
            worker.join()


class LocalConnection(http.client.HTTPConnection):
    def connect(self):
        self.sock = socket.socket(socket.AF_UNIX)
        self.sock.settimeout(15)
        self.sock.connect("/run/box.sock")


class Relay(http.server.BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def forward(self, conn, headers):
        with contextlib.closing(conn):
            conn.request("GET", self.path, headers=headers)
            response = conn.getresponse()
            data = response.read(1024 * 1024 + 1)
            if len(data) > 1024 * 1024:
                self.send_error(502)
                return
            self.send_response(response.status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)


class Guest(Relay):
    def do_GET(self):
        headers = {k: v for k, v in self.headers.items() if k.lower().startswith("x-lark-")}
        headers["X-Account"] = self.server.alias
        self.forward(LocalConnection("localhost"), headers)


class Gate(Relay):
    """One listener per simulated box. Only two exact read paths are in scope."""

    def do_GET(self):
        alias = self.headers.get("X-Account")
        account = self.server.allowed.get(alias)
        self.server.events.append((alias, self.path, bool(account)))
        if (not account or self.path.split("?")[0] not in (USER, WIKI)
                or self.headers.get(PREFIX + "Target") != "https://" + TARGET
                or self.headers.get(PREFIX + "Identity") != "user"
                or self.headers.get(PREFIX + "Auth-Header") != "Authorization"
                or self.headers.get(PREFIX + "Version") != "v1"):
            self.send_error(403)
            return
        port, key = account
        # Rebuild the trusted hop. Never pass the real proxy key to a guest.
        timestamp = str(int(time.time()))
        digest = hashlib.sha256(b"").hexdigest()
        fields = ("v1", "GET", TARGET, self.path, digest, timestamp, "user", "Authorization")
        signature = hmac.new(key, "\n".join(fields).encode(), "sha256").hexdigest()
        headers = {PREFIX + "Version": "v1", PREFIX + "Target": "https://" + TARGET,
                   PREFIX + "Timestamp": timestamp, PREFIX + "Signature": signature,
                   PREFIX + "Auth-Header": "Authorization", PREFIX + "Identity": "user",
                   "X-Lark-Body-SHA256": digest}
        self.forward(http.client.HTTPConnection("127.0.0.1", port, timeout=12), headers)


def guest():
    if socket.if_nameindex() != [(1, "lo")] or list(Path.home().iterdir()):
        raise RuntimeError("Expected an isolated client")
    app, command = json.load(sys.stdin)
    # Consume the leading profile here. Upstream proxy mode can ignore it.
    alias = "personal"
    if command[:1] == ["--profile"]:
        alias, command = command[1], command[2:]
    if any(arg.split("=")[0] == "--profile" for arg in command):
        raise ValueError("Expected one leading profile at most")
    with serving(http.server.ThreadingHTTPServer(("127.0.0.1", 0), Guest)) as server:
        server.alias = alias
        env = dict(QUIET, HOME=str(Path.home()), LARKSUITE_CLI_APP_ID=app,
                   LARKSUITE_CLI_AUTH_PROXY=f"http://127.0.0.1:{server.server_port}",
                   LARKSUITE_CLI_PROXY_KEY=secrets.token_hex(32), LARKSUITE_CLI_BRAND="feishu",
                   LARKSUITE_CLI_STRICT_MODE="user", LARKSUITE_CLI_DEFAULT_AS="user")
        result = subprocess.run(["/client", *command, "--as", "user"], env=env,
                                capture_output=True, timeout=25)
        if any(f.name in {"config.json", "master.key"} or f.suffix == ".enc"
               for f in Path.home().rglob("*")):
            raise RuntimeError("Unexpected credential storage")
        if result.returncode:
            sys.exit(1)
        sys.stdout.buffer.write(result.stdout)


def request(client, listener, alias, app, command):
    args = ["bwrap", "--unshare-all", "--die-with-parent", "--new-session",
            "--clearenv", "--ro-bind", "/gnu/store", "/gnu/store", "--proc", "/proc",
            "--dev", "/dev", "--tmpfs", "/tmp", "--dir", "/home/test",
            "--setenv", "HOME", "/home/test", "--chdir", "/home/test",
            "--ro-bind", client, "/client", "--ro-bind", listener.server_address, "/run/box.sock",
            "--ro-bind", Path(__file__).resolve(), "/probe.py",
            sys.executable, "/probe.py", "--guest"]
    if alias is not None:
        command = ["--profile", alias, *command]
    r = subprocess.run(args, input=json.dumps([app, command]).encode(),
                       stdout=subprocess.PIPE, timeout=35)
    if r.returncode:
        return None
    return json.loads(r.stdout)


@contextlib.contextmanager
def sidecar(binary, root, home):
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    keyfile = root / "proxy.key"
    env = dict(QUIET, HOME=str(home), SSL_CERT_FILE="/etc/ssl/certs/ca-certificates.crt")
    # The demo prints a key prefix on startup. Suppress all server output.
    proc = subprocess.Popen([binary, "--listen", f"127.0.0.1:{port}", "--key-file", keyfile],
                            env=env, cwd=root, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        for _ in range(100):
            if proc.poll() is not None:
                raise RuntimeError("Sidecar startup failed")
            with socket.socket() as sock:
                if keyfile.exists() and sock.connect_ex(("127.0.0.1", port)) == 0:
                    break
            time.sleep(.03)
        else:
            raise TimeoutError("Sidecar startup")
        yield port, keyfile.read_bytes()
    finally:
        proc.terminate()
        proc.wait(timeout=8)


def box(stack, path, accounts):
    listener = socketserver.ThreadingUnixStreamServer(str(path), Gate)
    listener.events = []
    listener.allowed = dict(accounts)
    return stack.enter_context(serving(listener))


def check(condition, description):
    if not condition:
        raise RuntimeError(description)
    print("PASS", description, flush=True)


def main(client, binary):
    os.umask(0o077)
    with tempfile.TemporaryDirectory() as tmp, contextlib.ExitStack() as stack:
        root = Path(tmp)
        env = dict(QUIET, HOME=str(Path.home()))
        status = json.loads(subprocess.check_output([client, "auth", "status", "--json"],
                                                    cwd=root, env=env, stderr=subprocess.DEVNULL))
        info = status["identities"]["user"]
        check(status.get("tokenType") == "DPoP" and info["tokenStatus"] == "valid"
              and status["dpopKeyStatus"] == "available", "current DPoP login ready")
        app, user = status["appId"], info["openId"]
        route = stack.enter_context(sidecar(binary, root, Path.home()))
        a, b = [box(stack, root / name, {"personal": route}) for name in ("alpha", "beta")]

        def read(listener, alias="personal"):
            return request(client, listener, alias, app, ["api", "GET", USER])

        def matches(reply):
            return (reply and reply.get("ok") and reply.get("identity") == "user"
                    and reply["data"].get("open_id") == user)

        with concurrent.futures.ThreadPoolExecutor(2) as pool:
            results = list(pool.map(read, [a, b]))
        check(all(map(matches, results)), "two isolated clients see the expected identity")
        wiki = request(client, b, "personal", app, ["wiki", "spaces", "list", "--page-size", "1"])
        check(wiki and wiki.get("ok") and wiki.get("identity") == "user" and
              any(path.split("?")[0] == WIKI for _, path, _ in b.events), "Wiki list")
        check(matches(read(a, None)), "default account resolves to the expected user")
        check(read(a, "unknown") is None and a.events[-1][0] == "unknown"
              and not a.events[-1][2], "unknown alias denied")
        a.allowed.clear()
        check(read(a) is None and a.events[-1][0] == "personal" and not a.events[-1][2],
              "next request denied after revocation")
        check(matches(read(b)), "other box remains authorized")
        a.allowed["personal"] = route
        check(matches(read(a)), "restored access without another login")


if __name__ == "__main__":
    if sys.argv[1:] == ["--guest"]:
        guest()
    else:
        main(*(Path(arg).resolve(strict=True) for arg in sys.argv[1:]))
