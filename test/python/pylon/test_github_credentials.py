import base64
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
from datetime import datetime, timezone
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import io
import json
import os
from pathlib import Path
import shlex
import shutil
import select
import socket
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest import mock
from urllib.error import HTTPError
from urllib.request import build_opener, ProxyHandler, Request

from pylon import box_policy, github_credential_client as client, skills
from pylon.github_app import AppIssuer, AppSigner, GitHubAPI, NoRedirect
from pylon.github_credentials import Broker, Credential, CredentialError, PublishedPolicy, Route, serve

ROOT = Path(__file__).resolve().parents[3]
COMMAND = ROOT / "bin/pylon"
PERMISSIONS = (("contents", "write"), ("pull_requests", "write"))
ONE = Route("fixture-owner/one", "development", "99", PERMISSIONS)
TWO = Route("fixture-org/two", "development", "99", PERMISSIONS)


def decode(data):
    return base64.urlsafe_b64decode(data + b"=" * (-len(data) % 4))


def token_response(repo=ONE.repository, permissions=None):
    return {"token": "synthetic-installation-token", "repository_selection": "selected",
            "repositories": [{"full_name": repo}],
            "permissions": dict(PERMISSIONS) if permissions is None else permissions,
            "expires_at": datetime.fromtimestamp(time.time() + 3600, timezone.utc).isoformat()}


def native_gh():
    gh = os.environ.get("PYLON_TEST_GH") or shutil.which("gh")
    if not gh:
        raise unittest.SkipTest("use PYLON_TEST_GH to select a native gh ELF")
    with Path(gh).open("rb") as stream:
        if stream.read(4) != b"\x7fELF":
            raise unittest.SkipTest("use PYLON_TEST_GH to select a native gh ELF")
    return str(Path(gh).resolve())


class RSAFixture(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.openssl = os.environ.get("PYLON_TEST_OPENSSL") or shutil.which("openssl")
        if not cls.openssl:
            raise unittest.SkipTest("OpenSSL is required for real RSA signing checks")
        cls.temporary = tempfile.TemporaryDirectory()
        cls.key = Path(cls.temporary.name) / "synthetic.pem"
        subprocess.run([cls.openssl, "genpkey", "-algorithm", "RSA", "-pkeyopt",
                        "rsa_keygen_bits:2048", "-out", str(cls.key)], check=True, capture_output=True)
        cls.key.chmod(0o600)
        cls.public = cls.key.with_suffix(".pub")
        subprocess.run([cls.openssl, "pkey", "-in", str(cls.key), "-pubout", "-out", str(cls.public)],
                       check=True, capture_output=True)

    @classmethod
    def tearDownClass(cls):
        cls.temporary.cleanup()

    def verify(self, jwt):
        header, claims, signature = jwt.encode().split(b".")
        with tempfile.NamedTemporaryFile() as file:
            file.write(decode(signature))
            file.flush()
            result = subprocess.run([self.openssl, "dgst", "-sha256", "-verify", str(self.public),
                                     "-signature", file.name], input=header + b"." + claims,
                                    capture_output=True)
        self.assertEqual(result.returncode, 0)
        return json.loads(decode(header)), json.loads(decode(claims))


class SignerTest(RSAFixture):
    def test_real_rsa_signature_claims_and_tamper_rejection(self):
        signer = AppSigner(99, self.key, openssl=self.openssl, clock=lambda: 2000000000)
        jwt = signer.jwt()
        header, claims = self.verify(jwt)
        self.assertEqual(header, {"alg": "RS256", "typ": "JWT"})
        self.assertEqual(claims, {"iss": "99", "iat": 1999999940, "exp": 2000000540})
        modified = jwt.split(".")
        modified[1] = base64.urlsafe_b64encode(b'{"iss":"other"}').decode().rstrip("=")
        with self.assertRaises(AssertionError):
            self.verify(".".join(modified))

    def test_unsafe_key_permissions_and_symlinks_are_rejected(self):
        try:
            self.key.chmod(0o644)
            with self.assertRaisesRegex(CredentialError, "unsafe_private_key"):
                AppSigner(99, self.key, openssl=self.openssl).jwt()
        finally:
            self.key.chmod(0o600)
        link = self.key.with_suffix(".link")
        link.symlink_to(self.key)
        with self.assertRaises(CredentialError):
            AppSigner(99, link, openssl=self.openssl).jwt()

    def test_signing_failure_never_discloses_openssl_output(self):
        with mock.patch("pylon.github_app.subprocess.run", return_value=
                        subprocess.CompletedProcess([], 1, b"private-marker", b"private-marker")):
            with self.assertRaises(CredentialError) as error:
                AppSigner(99, self.key, openssl=self.openssl).jwt()
        self.assertEqual(str(error.exception), "app_signing_failed")
        with self.assertRaisesRegex(CredentialError, "app_signing_failed"):
            AppSigner(99, self.key, openssl="/missing-openssl").jwt()


class IssuerTest(unittest.TestCase):
    def setUp(self):
        self.signer = mock.Mock(app_id=99)
        self.signer.jwt.return_value = "synthetic.jwt"
        self.installation = {"id": 101, "app_id": 99, "account": {"login": "fixture-owner"},
                             "suspended_at": None}
        self.api = mock.Mock(side_effect=[self.installation, token_response()])
        self.issuer = AppIssuer(self.signer, api=self.api)

    def test_both_restrictions_are_explicit_and_metadata_read_is_accepted(self):
        response = token_response(permissions={**dict(PERMISSIONS), "metadata": "read"})
        self.api.side_effect = [self.installation, response]
        credential = self.issuer(ONE)
        self.assertEqual(credential.token, response["token"])
        self.assertNotIn(credential.token, repr(credential))
        self.assertEqual(self.api.call_args_list, [
            mock.call("GET", "/repos/fixture-owner/one/installation", "synthetic.jwt"),
            mock.call("POST", "/app/installations/101/access_tokens", "synthetic.jwt",
                      {"repositories": ["one"], "permissions": dict(PERMISSIONS)})])

    def test_wrong_app_owner_suspended_or_malformed_installation_is_rejected(self):
        for patch in [{"app_id": 100}, {"id": True}, {"id": 0}, {"account": {}},
                      {"account": {"login": "other"}}, {"suspended_at": "now"}]:
            self.api.reset_mock()
            self.api.side_effect = [{**self.installation, **patch}]
            with self.subTest(patch=patch), self.assertRaises(CredentialError):
                self.issuer(ONE)
            self.assertEqual(self.api.call_count, 1)

    def test_wrong_scope_permissions_expiry_or_token_is_rejected(self):
        for patch in [{"repositories": []}, {"repositories": [{"full_name": "other/repo"}]},
                      {"repositories": [{"full_name": ONE.repository}] * 2},
                      {"repository_selection": "all"}, {"permissions": {"contents": "write"}},
                      {"permissions": {**dict(PERMISSIONS), "administration": "write"}},
                      {"permissions": {**dict(PERMISSIONS), "metadata": "write"}},
                      {"expires_at": "2000-01-01T00:00:00Z"}, {"expires_at": "2030-01-01"},
                      {"expires_at": "2030-01-01T00:00:00Z"}, {"token": "private-marker\nheader"}]:
            self.api.side_effect = [self.installation, {**token_response(), **patch}]
            with self.subTest(patch=patch), self.assertRaises(CredentialError) as error:
                self.issuer(ONE)
            self.assertEqual(str(error.exception), "invalid_installation_token")

    def test_issue_purpose_requests_only_issues_permission(self):
        route = Route(ONE.repository, "permission-issue", "99", (("issues", "write"),))
        self.api.side_effect = [self.installation, token_response(permissions={"issues": "write"})]
        self.issuer(route)
        self.assertEqual(self.api.call_args.args[3]["permissions"], {"issues": "write"})

    def test_unknown_app_does_not_sign_or_make_api_requests(self):
        with self.assertRaisesRegex(CredentialError, "unknown_source"):
            self.issuer(Route(ONE.repository, "development", "other", PERMISSIONS))
        self.signer.jwt.assert_not_called()
        self.api.assert_not_called()

    def test_api_errors_do_not_echo_bodies_or_authorization(self):
        api = GitHubAPI()
        for failure in [OSError("private-marker"),
                        HTTPError("https://api.github.com", 403, "private-marker", {},
                                  io.BytesIO(b"private-marker"))]:
            with mock.patch.object(api.opener, "open", side_effect=failure):
                with self.assertRaises(CredentialError) as error:
                    api("GET", "/app", "private-marker")
                self.assertNotIn("private-marker", str(error.exception))


class IntegrationTest(RSAFixture):
    def setUp(self):
        self.stack = ExitStack()
        self.addCleanup(self.stack.close)
        self.root = Path(self.stack.enter_context(tempfile.TemporaryDirectory()))
        self.checkout = self.root / "sources/policy"
        self.checkout.mkdir(parents=True)
        skills.git(self.checkout, "init", "-q", "-b", "main")
        skills.git(self.checkout, "config", "user.name", "synthetic human")
        skills.git(self.checkout, "config", "user.email", "human@example.invalid")
        self.remote = "https://github.com/fixture-owner/policy.git"
        skills.git(self.checkout, "remote", "add", "origin", self.remote)
        (self.checkout / "boxes").mkdir()
        self.policy_file = self.checkout / "boxes/a.toml"
        self.policy_file.write_text('version = 1\n[github]\n'
                                    'repositories = ["fixture-owner/one", "fixture-org/two"]\n')
        self.commit()
        self.load = PublishedPolicy(self.root / "sources", "a", 99,
                                    sources={"policy": self.remote}, permission_issue="fixture-owner/policy")
        self.calls, self.mode, self.now = [], {}, [time.time()]
        fixture = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *args):
                pass

            def handle_api(self):
                try:
                    jwt = self.headers["Authorization"].removeprefix("Bearer ")
                    _, claims = fixture.verify(jwt)
                    if claims["iss"] != "99" or not claims["iat"] <= fixture.now[0] < claims["exp"]:
                        raise ValueError
                except Exception:
                    self.send_response(401)
                    self.end_headers()
                    return
                body = json.loads(self.rfile.read(int(self.headers.get("Content-Length", "0"))) or b"null")
                fixture.calls.append((self.command, self.path, body))
                if fixture.mode.get("fail"):
                    self.send_response(503)
                    self.end_headers()
                    self.wfile.write(b"private-upstream-diagnostic")
                    return
                if fixture.mode.get("redirect"):
                    self.send_response(302)
                    self.send_header("Location", fixture.base + "/redirect-target")
                    self.end_headers()
                    return
                if self.command == "GET":
                    owner = self.path.split("/")[2]
                    result = {"id": 202 if owner == "fixture-org" else 101, "app_id": 99,
                              "account": {"login": owner}, "suspended_at": None}
                else:
                    owner = "fixture-org" if "/202/" in self.path else "fixture-owner"
                    result = token_response(owner + "/" + body["repositories"][0], body["permissions"])
                    result["token"] += "-" + str(len(fixture.calls))
                    result["expires_at"] = datetime.fromtimestamp(fixture.now[0] + 3600, timezone.utc).isoformat()
                self.send_response(201 if self.command == "POST" else 200)
                self.send_header("Content-Type", "application/json")
                self.end_headers()
                self.wfile.write(json.dumps(result).encode())

            do_GET = do_POST = handle_api

        server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        worker = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.02})
        worker.start()
        def close():
            server.shutdown()
            server.server_close()
            worker.join()
        self.stack.callback(close)
        self.base = f"http://127.0.0.1:{server.server_port}"
        api = GitHubAPI()
        opener = build_opener(ProxyHandler({}), NoRedirect())
        def local_request(request, timeout):
            # Only this fixture rewrites the destination. The CLI has no API URL override.
            path = request.full_url.removeprefix("https://api.github.com")
            return opener.open(Request(self.base + path, data=request.data,
                                       headers=dict(request.header_items()), method=request.get_method()),
                               timeout=timeout)
        api.opener.open = local_request
        signer = AppSigner(99, self.key, openssl=self.openssl, clock=lambda: self.now[0])
        self.issuer = AppIssuer(signer, api=api, clock=lambda: self.now[0])
        self.broker = Broker(self.load, self.issuer, clock=lambda: self.now[0])
        directory = self.root / "socket-a"
        directory.mkdir(mode=0o700)
        self.socket = directory / "credentials.sock"
        self.stack.enter_context(serve(self.broker, "a", self.socket))

    def commit(self):
        skills.git(self.checkout, "add", "-A")
        skills.git(self.checkout, "commit", "-qm", "synthetic accepted policy")

    def test_signed_http_issuance_selects_installation_and_caches(self):
        one = client.request(self.socket, "Fixture-Owner/One.git")
        self.assertEqual(client.request(self.socket, ONE.repository), one)
        self.assertEqual(len(self.calls), 2)
        two = client.request(self.socket, TWO.repository)
        self.assertNotEqual(one.token, two.token)
        self.assertEqual(self.calls[-1], ("POST", "/app/installations/202/access_tokens",
                                          {"repositories": ["two"], "permissions": dict(PERMISSIONS)}))

    def test_cache_hit_rechecks_revocation_and_missing_file_denies_development(self):
        client.request(self.socket, ONE.repository)
        self.policy_file.unlink()
        self.commit()
        with self.assertRaisesRegex(CredentialError, "denied"):
            client.request(self.socket, ONE.repository)
        self.assertEqual(len(self.calls), 2)
        client.request(self.socket, "fixture-owner/policy", "permission-issue")
        self.assertEqual(self.calls[-1][2]["permissions"], {"issues": "write"})

    def test_changed_policy_during_issuance_prevents_delivery(self):
        def revoke(route):
            credential = self.issuer(route)
            self.policy_file.write_text("version = 1\n")
            self.commit()
            return credential
        self.broker.issue = revoke
        with self.assertRaisesRegex(CredentialError, "denied"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.broker.cache)

    def test_bad_or_dirty_policy_fails_closed(self):
        self.policy_file.write_text("version = true\n")
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.commit()
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.calls)

    def test_wrong_origin_missing_source_and_wrong_branch_fail_closed(self):
        skills.git(self.checkout, "remote", "set-url", "origin", "https://github.com/other/policy.git")
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        skills.git(self.checkout, "remote", "set-url", "origin", self.remote)
        skills.git(self.checkout, "checkout", "-qb", "other")
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.load.root = self.root / "missing"
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.calls)

    def test_duplicate_box_across_accepted_sources_denies_issuance(self):
        other = self.root / "sources/other"
        subprocess.run(["git", "clone", "-q", str(self.checkout), str(other)],
                       check=True, capture_output=True)
        skills.git(other, "remote", "set-url", "origin", self.remote)
        self.load.sources = {"policy": self.remote, "other": self.remote}
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.calls)

    def test_bad_other_box_does_not_revoke_this_box(self):
        (self.checkout / "boxes/b.toml").write_text("version = true\n")
        self.commit()
        client.request(self.socket, ONE.repository)
        with self.assertRaises(box_policy.Error):
            box_policy.from_git(self.checkout, skills.git(self.checkout, "rev-parse", "HEAD"))

    def test_concurrent_requests_issue_once_and_failure_does_not_reuse_stale_token(self):
        with ThreadPoolExecutor(max_workers=8) as pool:
            credentials = list(pool.map(lambda _: client.request(self.socket, ONE.repository), range(8)))
        self.assertEqual(len({item.token for item in credentials}), 1)
        self.assertEqual(len(self.calls), 2)
        self.now[0] += 3400  # A token near expiry must be renewed, never reused on failure.
        self.mode["fail"] = True
        with self.assertRaisesRegex(CredentialError, "github_api_503"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.broker.cache)

    def test_authorization_continues_across_token_expiry_without_manual_login(self):
        one = client.request(self.socket, ONE.repository)
        self.now[0] += 2 * 86400
        two = client.request(self.socket, ONE.repository)
        self.assertNotEqual(one.token, two.token)
        self.assertEqual(len(self.calls), 4)

    def test_redirects_are_not_followed(self):
        self.mode["redirect"] = True
        with self.assertRaisesRegex(CredentialError, "github_api_302"):
            client.request(self.socket, ONE.repository)
        self.assertEqual(len(self.calls), 1)

    def test_native_gh_git_helper_and_failed_write_are_not_replayed(self):
        env = {"PATH": os.environ["PATH"], "HOME": str(self.root), "GH_CONFIG_DIR": str(self.root / "gh"),
               "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_TERMINAL_PROMPT": "0",
               "GH_TOKEN": "wrong-old-identity", "GITHUB_TOKEN": "wrong-old-identity"}
        gh = native_gh()
        expected = client.request(self.socket, ONE.repository).token
        launch = [sys.executable, str(COMMAND), "github-credentials", "--socket", str(self.socket), "run", "--repository",
                  ONE.repository, "--"]
        result = subprocess.run(launch + [gh, "auth", "token", "--hostname", "github.com"],
                                env=env, capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), expected)
        helper = "!" + shlex.join([sys.executable, str(COMMAND), "github-credentials", "--socket", str(self.socket), "git"])
        result = subprocess.run([shutil.which("git"), "-c", "credential.helper=", "-c",
                                 "credential.helper=" + helper, "-c", "credential.useHttpPath=true",
                                 "credential", "fill"], input="protocol=https\nhost=github.com\n"
                                 "path=fixture-owner/one.git\n\n", env=env,
                                capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("password=" + expected, result.stdout)
        counter = self.root / "calls"
        script = "from pathlib import Path; import sys; p=Path(sys.argv[1]); " \
                 "p.write_text(p.read_text()+'x' if p.exists() else 'x'); sys.exit(37)"
        result = subprocess.run(launch + [sys.executable, "-c", script, str(counter)],
                                env=env, capture_output=True, timeout=15)
        self.assertEqual(result.returncode, 37)
        self.assertEqual(counter.read_text(), "x")

    def test_helper_denial_stops_fallback_and_unknown_operations_are_silent(self):
        command = [sys.executable, str(COMMAND), "github-credentials", "--socket", str(self.socket), "git"]
        result = subprocess.run(command + ["get"], input="protocol=https\nhost=github.com\n\n",
                                capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stdout, "quit=true\n\n")
        result = subprocess.run(command + ["unknown"], capture_output=True, timeout=15)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, b"", b""))

    def test_socket_replacement_and_self_reported_identity_are_rejected(self):
        with self.assertRaises(OSError):
            with serve(self.broker, "other", self.socket):
                self.fail("must not replace an existing listener")
        message = {"host": "github.com", "repository": ONE.repository, "purpose": "development",
                   "action": "get", "box": "other"}
        with socket.socket(socket.AF_UNIX) as connection:
            connection.connect(str(self.socket))
            connection.sendall(json.dumps(message).encode() + b"\n")
            self.assertEqual(json.loads(connection.recv(16384)), {"error": "invalid_request"})

    def test_service_sigterm_cleans_socket_without_signing_an_installation_token(self):
        checkout = self.checkout.with_name("agent-policy")
        self.checkout.rename(checkout)
        skills.git(checkout, "remote", "set-url", "origin", skills.SOURCES["agent-policy"])
        directory = self.root / "foreground"
        directory.mkdir(mode=0o700)
        path = directory / "credentials.sock"
        process = subprocess.Popen([sys.executable, str(COMMAND), "github-credentials", "--socket", str(path), "serve",
                                    "--box", "a", "--app-id", "99", "--private-key", str(self.key),
                                    "--openssl", self.openssl, "--sources-root", str(checkout.parent)],
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        try:
            self.assertTrue(select.select([process.stdout], [], [], 10)[0])
            self.assertEqual(process.stdout.readline().strip(), "GitHub credential service ready for box a")
            self.assertTrue(path.is_socket())
            process.terminate()
            stdout, stderr = process.communicate(timeout=10)
            self.assertEqual((process.returncode, stdout, stderr), (0, "", ""))
            self.assertFalse(path.exists())
        finally:
            if process.poll() is None:
                process.kill()
                process.communicate()

    @unittest.skipUnless(os.environ.get("PYLON_TEST_NAMESPACE") == "1", "explicit namespace check")
    def test_isolated_client_uses_only_its_socket_and_keeps_home_across_rebuilds(self):
        bwrap = shutil.which("bwrap")
        self.assertIsNotNone(bwrap)
        home = self.root / "box-home"
        home.mkdir()
        python = str(Path(sys.executable).resolve())
        gh, git = native_gh(), str(Path(shutil.which("git")).resolve())
        shell = str(Path(shutil.which("sh")).resolve())
        probe = self.root / "probe.py"
        probe.write_text('''import json, os, pathlib, shlex, subprocess, sys
python, gh, git, hidden_key = sys.argv[1:]
command = [python, "/pylon/bin/pylon", "github-credentials"]
result = subprocess.run(command + ["run", "--repository", "fixture-owner/one", "--", gh,
                                  "auth", "token", "--hostname", "github.com"], capture_output=True, text=True)
assert result.returncode == 0, result.stderr
token = result.stdout.strip()
assert token.startswith("synthetic-installation-token-")
helper = "!" + shlex.join(command + ["git"])
result = subprocess.run([git, "-c", "credential.helper=", "-c", "credential.helper=" + helper,
    "-c", "credential.useHttpPath=true", "credential", "fill"], capture_output=True, text=True,
    input="protocol=https\\nhost=github.com\\npath=fixture-owner/one.git\\n\\n")
assert result.returncode == 0, result.stderr
assert "password=" + token in result.stdout
result = subprocess.run(command + ["run", "--repository", "other/repo", "--", python, "-c",
                                  "raise AssertionError('denied command must not start')"], capture_output=True, text=True)
assert result.returncode == 1 and "denied" in result.stderr
assert not pathlib.Path(hidden_key).exists()
marker = pathlib.Path.home() / "marker"
generation = int(marker.read_text()) + 1 if marker.exists() else 1
marker.write_text(str(generation))
print(json.dumps({"native_gh": True, "native_git": True, "denied": True,
                  "private_key_absent": True, "generation": generation}))
''')
        argv = [bwrap, "--die-with-parent", "--unshare-all", "--ro-bind", "/gnu/store", "/gnu/store",
                "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp", "--dir", "/run",
                "--dir", "/bin", "--ro-bind", shell, "/bin/sh",
                "--ro-bind", str(self.socket.parent), "/run/box-credentials",
                "--ro-bind", str(ROOT / "src/python"), "/pylon/src/python",
                "--ro-bind", str(COMMAND), "/pylon/bin/pylon",
                "--ro-bind", str(probe), "/probe.py", "--bind", str(home), "/box-home",
                "--chdir", "/box-home", "--", python, "/probe.py", python, gh, git, str(self.key)]
        env = {"PATH": ":".join(str(Path(tool).parent) for tool in (python, gh, git)),
               "HOME": "/box-home", "GH_CONFIG_DIR": "/box-home/gh", "GIT_CONFIG_NOSYSTEM": "1",
               "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_TERMINAL_PROMPT": "0"}
        for generation in (1, 2):
            result = subprocess.run(argv, env=env, capture_output=True, text=True, timeout=30)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(json.loads(result.stdout), {"native_gh": True, "native_git": True,
                "denied": True, "private_key_absent": True, "generation": generation})


if __name__ == "__main__":
    unittest.main()
