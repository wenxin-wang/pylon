"""Direct Unix socket trial for lark-cli v1.0.101 on Linux with Bubblewrap.

In a clean upstream checkout:
    git apply /path/to/unix.patch
    go build -tags authsidecar -o /tmp/client .
    go build -tags authsidecar_demo -o /tmp/server ./sidecar/server-demo
Then run python3 unix_probe.py /tmp/client /tmp/server from this directory.

Uses the current valid Feishu login for user_info and Wiki list only. Two demo
processes share the account HOME. Each client gets just its own socket and
temporary proxy key. No Pylon policy is loaded or changed.
"""

import concurrent.futures
import contextlib
import json
import os
from pathlib import Path
import stat
import subprocess
import sys
import tempfile
import time

from probe import QUIET, USER, check


def no_tcp(pid):
    fds = {os.readlink(p) for p in Path(f"/proc/{pid}/fd").iterdir()}
    for table in ("tcp", "tcp6"):
        for line in Path(f"/proc/net/{table}").read_text().splitlines()[1:]:
            fields = line.split()
            if fields[3] == "0A" and f"socket:[{fields[9]}]" in fds:
                return False
    return True


@contextlib.contextmanager
def grant(server, directory, env):
    directory.mkdir(mode=0o700, exist_ok=True)
    sock = directory / "lark.sock"
    key = directory / "proxy.key"
    process = subprocess.Popen(
        [server, "--listen", f"unix://{sock}", "--key-file", key],
        cwd=directory, env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
    )
    try:
        for _ in range(150):
            if process.poll() is not None:
                raise RuntimeError("Sidecar startup failed")
            if sock.is_socket() and stat.S_IMODE(sock.stat().st_mode) == 0o600:
                break
            time.sleep(.02)
        else:
            raise TimeoutError("Unix listener")
        check(no_tcp(process.pid), "Sidecar has no TCP listener")
        yield key.read_text()
    finally:
        if process.poll() is None:
            process.terminate()
        process.wait(timeout=8)
        key.unlink(missing_ok=True)
        check(not sock.exists(), "listener removed on exit")


def main(client, server):
    os.umask(0o077)
    env = dict(QUIET, HOME=str(Path.home()), SSL_CERT_FILE="/etc/ssl/certs/ca-certificates.crt")
    status = json.loads(subprocess.check_output(
        [client, "auth", "status", "--json"], env=env, stderr=subprocess.DEVNULL))
    user = status["identities"]["user"]
    check(status.get("tokenType") == "DPoP" and status.get("dpopKeyStatus") == "available"
          and user["tokenStatus"] == "valid", "current DPoP login ready")

    def call(directory, key, *, wiki=False, reject=False):
        # stdin carries only a disposable per-instance key, never the Feishu login.
        command = ["wiki", "spaces", "list", "--page-size", "1"] if wiki else ["api", "GET", USER]
        result = subprocess.run([
            "bwrap", "--unshare-all", "--die-with-parent", "--new-session", "--clearenv",
            "--ro-bind", "/gnu/store", "/gnu/store", "--proc", "/proc", "--dev", "/dev",
            "--tmpfs", "/tmp", "--setenv", "HOME", "/tmp", "--chdir", "/tmp",
            "--ro-bind", directory / "lark.sock", "/run/lark.sock",
            "--ro-bind", client, "/client", sys.executable, "-c",
            """import os, sys, json
env = json.load(sys.stdin)
os.execve('/client', ['/client', *sys.argv[1:]], env)
""", *command, "--as", "user",
        ], input=json.dumps(dict(
            QUIET, HOME="/tmp", LARKSUITE_CLI_APP_ID=status["appId"],
            LARKSUITE_CLI_BRAND="feishu", LARKSUITE_CLI_STRICT_MODE="user",
            LARKSUITE_CLI_PROXY_KEY=key, LARKSUITE_CLI_AUTH_PROXY="unix:///run/lark.sock",
        )).encode(), capture_output=True, timeout=25)
        if reject:
            return result.returncode != 0 and b"HMAC verification failed" in result.stderr
        if result.returncode:
            return False
        reply = json.loads(result.stdout)
        return (reply.get("ok") and reply.get("identity") == "user"
                and (wiki or reply["data"].get("open_id") == user["openId"]))

    with tempfile.TemporaryDirectory() as tmp:
        a, b = Path(tmp) / "a", Path(tmp) / "b"
        with grant(server, b, env) as kb:
            with grant(server, a, env) as ka:
                with concurrent.futures.ThreadPoolExecutor(2) as pool:
                    check(all(pool.map(call, (a, b), (ka, kb))), "same user in two isolated clients")
                check(call(b, kb, wiki=True), "Wiki list")
                check(call(b, ka, reject=True), "wrong grant key refused")
            check(call(b, kb), "second client still works after the first grant stops")
            with grant(server, a, env) as fresh:
                check(call(a, ka, reject=True), "previous grant key refused after restart")
                check(call(a, fresh), "access restored without login")


if __name__ == "__main__":
    main(*(Path(arg).resolve(strict=True) for arg in sys.argv[1:]))
