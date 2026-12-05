"""Check explicit-target credential renewal using local HTTP and per-box sockets.

All credentials and policy are synthetic. Native gh is tested through auth token,
and native Git through credential fill; no GitHub API or remote Git access occurs.
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
from dataclasses import replace
from datetime import datetime, timezone
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import shlex
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import time
import traceback
from urllib.request import build_opener, ProxyHandler, Request

from github_credentials import Broker, Credential, CredentialError, MAX_MESSAGE, Policy, Route, serve
from github_credential_client import request


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--backend", choices=("local", "bwrap", "podman"), default="local")
    parser.add_argument("--gh", type=Path, default=shutil.which("gh"))
    parser.add_argument("--git", type=Path, default=shutil.which("git"))
    parser.add_argument("--podman", default=shutil.which("podman"))
    args = parser.parse_args()
    os.umask(0o077)
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    checks, issued, calls, runtime = [], [], [], []
    tools = {}
    now = [time.time()]
    mode = {"fail": False, "bad_expiry": False, "bad_token": False, "during_issue": None}
    client = Path(__file__).with_name("github_credential_client.py").resolve()

    def check(name, condition):
        checks.append({"name": name, "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    def digest(value):
        return hashlib.sha256(value.encode()).hexdigest()

    class IssuerHandler(BaseHTTPRequestHandler):
        def log_message(self, *arguments):
            pass

        def do_POST(self):
            body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            calls.append({"path": self.path, "body": body})
            if mode["fail"]:
                self.send_response(503)
                self.end_headers()
                self.wfile.write(b"private upstream diagnostic must not reach clients")
                return
            token = "invalid\nheader" if mode["bad_token"] else f"synthetic-installation-token-{len(calls)}"
            issued.append(token)
            expires = now[0] + (10 if mode["bad_expiry"] else 3600)
            response = {"token": token,
                "expires_at": datetime.fromtimestamp(expires, timezone.utc).isoformat(),
                "permissions": body["permissions"], "repositories": body["repositories"]}
            if mode["during_issue"]:
                mode["during_issue"]()
            data = json.dumps(response).encode()
            self.send_response(201)
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

    def raw(path, payload):
        with socket.socket(socket.AF_UNIX) as connection:
            connection.settimeout(5)
            connection.connect(str(path))
            connection.sendall(payload)
            with connection.makefile("rb") as stream:
                return json.loads(stream.readline(MAX_MESSAGE + 1))

    def refused(name, operation, code):
        before = len(calls)
        try:
            operation()
        except CredentialError as error:
            check(name, str(error) == code)
        else:
            check(name, False)
        check(name + ": no issuance", len(calls) == before)

    try:
        gh, git = args.gh.resolve(strict=True), args.git.resolve(strict=True)
        tools = {"gh": str(gh), "git": str(git), "python": str(Path(sys.executable).resolve())}
        with ExitStack() as stack:
            temporary = stack.enter_context(tempfile.TemporaryDirectory(prefix="pylon-creds-"))
            root = Path(temporary)
            server = ThreadingHTTPServer(("127.0.0.1", 0), IssuerHandler)
            worker = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.05})
            worker.start()

            def close_http():
                server.shutdown()
                server.server_close()
                worker.join()

            stack.callback(close_http)
            installations = {"app-one:personal": 101, "app-one:organization": 202}

            def issue(route):
                installation = installations[route.source]
                body = {"repositories": [route.repository.split("/")[1]],
                        "permissions": dict(route.permissions)}
                url = f"http://127.0.0.1:{server.server_port}/app/installations/{installation}/access_tokens"
                # This is a fixture-only HTTP issuer, with no JWT or real secret.
                with build_opener(ProxyHandler({})).open(Request(url, data=json.dumps(body).encode(),
                        headers={"Content-Type": "application/json"}), timeout=3) as response:
                    result = json.load(response)
                if result["permissions"] != body["permissions"] or result["repositories"] != body["repositories"]:
                    raise ValueError("fixture returned a different scope")
                return Credential(result["token"], datetime.fromisoformat(result["expires_at"]).timestamp())

            permissions = (("contents", "write"), ("pull_requests", "write"))
            one = Route("fixture-owner/one", "development", "app-one:personal", permissions)
            two = Route("fixture-org/two", "development", "app-one:organization", permissions)
            fork = Route("fixture-owner/fork", "development", "app-one:personal", permissions)
            application = Route("fixture-policy/access", "permission-issue", "app-one:personal", (("issues", "write"),))
            original = Policy({"a": frozenset((one.repository, two.repository)),
                "b": frozenset((fork.repository,)), "empty": frozenset()},
                (one, two, fork, application), application.repository)
            current = {"policy": original}
            broker = Broker(lambda: current["policy"], issue, clock=lambda: now[0])
            sockets = {}
            for box in original.development:
                directory = root / box
                directory.mkdir(mode=0o700)
                path = directory / "credentials.sock"
                stack.enter_context(serve(broker, box, path))
                sockets[box] = path
            a, b, empty = (sockets[name] for name in ("a", "b", "empty"))
            first = request(a, "Fixture-Owner/One.git")
            check("canonical repository gets a restricted installation token", calls[-1] == {
                "path": "/app/installations/101/access_tokens",
                "body": {"repositories": ["one"], "permissions": dict(permissions)}})
            before = len(calls)
            check("valid credential is reused", request(a, one.repository) == first and len(calls) == before)
            check("another organization selects another installation", request(a, two.repository) != first
                  and calls[-1]["path"] == "/app/installations/202/access_tokens")
            refused("box cannot obtain another box's repository", lambda: request(a, fork.repository), "denied")
            refused("empty development grant denies code credentials", lambda: request(empty, one.repository), "denied")
            request(empty, application.repository, "permission-issue")
            check("empty development grant still permits issue-only request", calls[-1]["body"] == {
                "repositories": ["access"], "permissions": {"issues": "write"}})
            refused("issue purpose cannot request development repository", lambda: request(a, one.repository, "permission-issue"), "denied")
            for name, patch in (("self-reported box", {"box": "b"}),
                    ("self-selected source", {"source": two.source}), ("unknown host", {"host": "other.invalid"})):
                message = {"host": "github.com", "repository": one.repository,
                           "purpose": "development", "action": "get", **patch}
                before = len(calls)
                check(name + " is rejected", raw(a, json.dumps(message).encode() + b"\n") == {"error": "invalid_request"}
                      and len(calls) == before)
            for invalid in ("../one", "https://github.com/fixture-owner/one", "fixture-owner/..", "fixture-owner/one\n"):
                refused("invalid repository is rejected", lambda: request(a, invalid), "invalid_repository")
            for payload in (b"not-json\n", b"[1,2]\n", b"x" * (MAX_MESSAGE + 1) + b"\n"):
                check("malformed or oversized request has no credentials", "error" in raw(a, payload))
            current["policy"] = replace(original, routes=original.routes + (one,))
            refused("ambiguous sources deny even a cached token", lambda: request(a, one.repository), "ambiguous_source")
            current["policy"] = replace(original, routes=tuple(route for route in original.routes if route != one))
            refused("unmapped source is refused", lambda: request(a, one.repository), "unknown_source")
            current["policy"] = replace(original, routes=(replace(application, permissions=permissions),))
            refused("permission issue cannot inherit code permissions", lambda: request(empty, application.repository, "permission-issue"), "invalid_policy")
            current["policy"] = original
            now[0] += 3301
            renewed = request(a, one.repository)
            check("near expiry is renewed before handing out a token", renewed != first)
            now[0] += 2 * 86400
            check("authorization remains usable two days later without human reapproval", request(a, one.repository) != renewed)
            current["policy"] = replace(original, development={**original.development, "a": frozenset()})
            refused("revocation blocks cache hits immediately", lambda: request(a, one.repository), "denied")
            check("other box remains usable", request(b, fork.repository).valid(now[0]))
            current["policy"] = replace(original, routes=(replace(one, source=two.source), *original.routes[1:]))
            request(a, one.repository)
            check("source change cannot reuse the previous source token", calls[-1]["path"] == "/app/installations/202/access_tokens")
            current["policy"] = replace(original, routes=(replace(one, permissions=(("contents", "read"),)), *original.routes[1:]))
            request(a, one.repository)
            check("permission reduction cannot reuse a broader token", calls[-1]["body"]["permissions"] == {"contents": "read"})
            current["policy"] = original
            request(a, one.repository, action="forget")
            before = len(calls)
            with ThreadPoolExecutor(max_workers=8) as executor:
                concurrent = list(executor.map(lambda _: request(a, one.repository).token, range(8)))
            check("concurrent callers share one issuance", len(set(concurrent)) == 1 and len(calls) == before + 1)
            now[0] += 3600
            mode["fail"] = True
            try:
                request(a, one.repository)
            except CredentialError as error:
                check("issuer failure has no stale-token fallback or private diagnostic", str(error) == "issuer_unavailable")
            else:
                check("issuer failure has no stale-token fallback or private diagnostic", False)
            mode["fail"], mode["bad_expiry"] = False, True
            try:
                request(a, one.repository)
            except CredentialError as error:
                check("unusable issuer expiry is rejected", str(error) == "invalid_credential")
            else:
                check("unusable issuer expiry is rejected", False)
            mode["bad_expiry"] = False
            mode["bad_token"] = True
            try:
                request(a, one.repository)
            except CredentialError as error:
                check("unsafe token contents are rejected without disclosure", str(error) == "invalid_credential")
            else:
                check("unsafe token contents are rejected without disclosure", False)
            mode["bad_token"] = False
            mode["during_issue"] = lambda: current.update(policy=replace(original,
                development={**original.development, "a": frozenset()}))
            try:
                request(a, one.repository)
            except CredentialError as error:
                check("revocation during issuance prevents token delivery", str(error) == "denied")
            else:
                check("revocation during issuance prevents token delivery", False)
            mode["during_issue"] = None
            current["policy"] = original
            try:
                with serve(broker, "a", a):
                    pass
            except OSError:
                check("starting over a live socket refuses replacement", a.is_socket())
            else:
                check("starting over a live socket refuses replacement", False)

            home = root / "home"
            home.mkdir()
            env = {"HOME": str(home), "PATH": os.environ["PATH"], "LC_ALL": "C",
                   "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_CONFIG_NOSYSTEM": "1", "GIT_TERMINAL_PROMPT": "0"}

            def launch(repo, arguments, **extra):
                return subprocess.run([sys.executable, str(client), "--socket", str(a), "run",
                    "--repository", repo, "--", *map(str, arguments)], env={**env, **extra},
                    capture_output=True, text=True, timeout=15)

            selected = request(a, one.repository)
            result = launch(one.repository, [gh, "auth", "token", "--hostname", "github.com"])
            check("native gh reads the supplied GH_TOKEN", result.returncode == 0 and result.stdout.strip() == selected.token)
            consumer = "import os,sys,json,hashlib; print(json.dumps({'argv':sys.argv[1:], 'token':hashlib.sha256(os.environ['GH_TOKEN'].encode()).hexdigest(), 'repo':os.environ['GH_REPO'], 'host':os.environ['GH_HOST'], 'old':any(k in os.environ for k in ('GITHUB_TOKEN','GH_ENTERPRISE_TOKEN','GITHUB_ENTERPRISE_TOKEN'))}))"
            arguments = ["--repo", "untouched/target", "--body", "literal $(must-not-execute) `text`\nnext line"]
            result = launch(one.repository, [sys.executable, "-c", consumer, *arguments],
                GH_TOKEN="parent-secret", GITHUB_TOKEN="parent-secret", GH_REPO="wrong/target",
                GH_HOST="wrong.invalid", GH_ENTERPRISE_TOKEN="parent-secret", GITHUB_ENTERPRISE_TOKEN="parent-secret")
            received = json.loads(result.stdout)
            check("argv is forwarded literally and auth environment is replaced", result.returncode == 0
                  and received == {"argv": arguments, "token": digest(selected.token),
                      "repo": "github.com/" + one.repository, "host": "github.com", "old": False})
            marker = home / "executions"
            command = [sys.executable, "-c", "from pathlib import Path; import sys; p=Path(sys.argv[1]); p.write_text(p.read_text()+'x' if p.exists() else 'x'); sys.exit(37)", marker]
            result = launch(one.repository, command)
            check("child failure preserves exit status and is never replayed", result.returncode == 37 and marker.read_text() == "x")
            result = launch(fork.repository, command)
            check("denial never starts the child or falls back", result.returncode == 1 and marker.read_text() == "x" and not result.stdout)
            unavailable = subprocess.run([sys.executable, str(client), "--socket", str(root / "absent.sock"),
                "run", "--repository", one.repository, "--", *map(str, command)],
                env=env, capture_output=True, text=True, timeout=10)
            check("unavailable broker never starts the child", unavailable.returncode == 1
                  and marker.read_text() == "x" and not unavailable.stdout
                  and "broker_unavailable_or_invalid" in unavailable.stderr)
            helper = "!" + shlex.join([sys.executable, str(client), "--socket", str(a), "git"])

            def git_credential(operation, repo):
                return subprocess.run([str(git), "-c", "credential.helper=", "-c", "credential.helper=" + helper,
                    "-c", "credential.useHttpPath=true", "credential", operation], env=env,
                    input=f"protocol=https\nhost=github.com\npath={repo}.git\n\n",
                    capture_output=True, text=True, timeout=15)

            for route in (one, two):
                selected = request(a, route.repository)
                result = git_credential("fill", route.repository)
                check("native Git helper selects " + route.repository, result.returncode == 0
                      and f"password={selected.token}\n" in result.stdout)
            selected = request(a, one.repository)
            check("Git rejects can forget a cached credential", git_credential("reject", one.repository).returncode == 0
                  and request(a, one.repository) != selected)
            for text in ("protocol=https\nhost=github.com\n\n", "protocol=https\nhost=other.invalid\npath=fixture-owner/one\n\n"):
                result = subprocess.run([sys.executable, str(client), "--socket", str(a), "git", "get"],
                    input=text, env=env, capture_output=True, text=True, timeout=10)
                check("missing path or unsupported host stops credential fallback", result.returncode == 1
                      and result.stdout == "quit=true\n\n")
            check("no synthetic token is persisted in test HOME", all(token.encode() not in path.read_bytes()
                for path in home.rglob("*") if path.is_file() for token in issued))
            result = subprocess.run([sys.executable, str(client), "--socket", str(a), "git", "future-operation"],
                env=env, capture_output=True, text=True, timeout=10)
            check("unknown Git helper operation is silently ignored", result.returncode == 0
                  and not result.stdout and not result.stderr)

            if args.backend != "local":
                sys.path.insert(0, str(client.parents[1] / "home-ssh-box_20261203"))
                from run import Probe
                runtime_root = Path(tempfile.mkdtemp(prefix="pylon-box-"))
                runtime_output = output / "runtime"
                runtime_output.mkdir()
                probe = Probe(runtime_output, runtime_root, args.backend, args.podman)
                probe.report["scope"] = "per-box credential sockets; offline namespaces; no SSH authentication"
                try:
                    if args.backend == "podman":
                        probe.podman = probe.podman_command(runtime_root)
                        info = probe.command(probe.podman + ["info", "--format=json"])
                        if not json.loads(info.stdout)["host"]["security"]["rootless"]:
                            raise ValueError("use rootless Podman")
                        probe.podman_ready = True
                    empty_agent = runtime_root / "empty-agent"
                    empty_agent.mkdir()
                    trust = runtime_root / "trust"
                    trust.mkdir()
                    for box, generation, allowed, denied in (("a", 1, one.repository, fork.repository),
                            ("a", 2, one.repository, fork.repository), ("b", 1, fork.repository, one.repository)):
                        argv = probe.box_command(box, generation, empty_agent / "absent.sock", trust,
                            extra_mounts=[(sockets[box].parent, "/run/box-credentials", True),
                                          (client.parent, "/credential-probe", True)], network="none")
                        result = probe.command(argv + [sys.executable, "/credential-probe/check_credentials.py",
                            gh, git, allowed, denied, root, str(generation)])
                        report = json.loads(result.stdout)
                        checks.extend(report["checks"])
                        runtime.append({"box": box, "generation": generation, "exit_code": result.returncode})
                    probe.report.update(status="passed", checks=runtime)
                    probe.save()
                finally:
                    try:
                        probe.close()
                        if runtime_root.exists():
                            shutil.rmtree(runtime_root)
                    except Exception:
                        probe.report.update(status="failed", cleanup={"status": "failed", "root": str(runtime_root)})
                        probe.save()
                        raise
                    probe.report["cleanup"] = {"status": "passed"}
                    probe.save()
                check("namespace runtime is fully cleaned", not runtime_root.exists())
            socket_paths = list(sockets.values())
        check("all credential sockets and temporary state are removed", not root.exists()
              and all(not path.exists() for path in socket_paths))
        # Only assertion results and non-secret issuer requests are retained.
        (output / "issuer-requests.json").write_text(json.dumps(calls, indent=2) + "\n")
        check("retained reports contain no synthetic credentials", all(token.encode() not in path.read_bytes()
            for path in output.rglob("*") if path.is_file() for token in issued))
        status = "passed"
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
        status = "failed"
    (output / "report.json").write_text(json.dumps({"status": status, "backend": args.backend,
        "checks": checks, "runtime": runtime, "tools": tools,
        "scope": "synthetic issuer and policy; native gh auth token and Git credential fill; no real App signing or remote operations"}, indent=2) + "\n")
    print(json.dumps({"status": status, "checks": len(checks)}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
