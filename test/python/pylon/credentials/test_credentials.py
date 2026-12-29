import base64
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
from datetime import datetime, timezone
from http.client import BadStatusLine
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import io
import json
import os
from pathlib import Path
import shutil
import select
import signal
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

from pylon.credentials import client
from pylon.credentials.app import AppIssuer, AppSigner, GitHubAPI, NoRedirect
from pylon.credentials.broker import Broker, Credential, CredentialError, Policy, PublishedPolicy, Route, serve
from pylon.policy import box_policy, skills

ROOT = Path(__file__).resolve().parents[4]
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
        with mock.patch("pylon.credentials.app.subprocess.run", return_value=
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

    def test_development_requires_exact_read_permissions_in_response(self):
        expected = dict(PERMISSIONS, checks="read", statuses="read")
        route = Route(ONE.repository, "development", "99", tuple(sorted(expected.items())))
        self.api.side_effect = [self.installation, token_response(permissions={**expected, "metadata": "read"})]
        self.issuer(route)
        self.assertEqual(self.api.call_args.args[3], {"repositories": ["one"], "permissions": expected})
        for actual in (dict(PERMISSIONS, checks="read"), dict(PERMISSIONS, statuses="read"),
                       {**expected, "checks": "write"}, {**expected, "statuses": "write"}):
            self.api.side_effect = [self.installation, token_response(permissions=actual)]
            with self.subTest(actual=actual), self.assertRaisesRegex(
                    CredentialError, "invalid_installation_token"):
                self.issuer(route)

    def test_permission_response_must_be_an_object_even_if_last_pair_matches(self):
        route = Route(ONE.repository, "development", "99", (("checks", "read"),) + PERMISSIONS)
        pairs = [["contents", "write"], ["pull_requests", "write"],
                 ["checks", "write"], ["checks", "read"]]
        self.api.side_effect = [self.installation, token_response(permissions=pairs)]
        with self.assertRaisesRegex(CredentialError, "^invalid_installation_token$"):
            self.issuer(route)

    def test_malformed_policy_read_permissions_still_trigger_revocation(self):
        route = Route(ONE.repository, "policy-read", "99", (("contents", "read"),))
        response = token_response(permissions=[["contents", "read"]])
        self.api.side_effect = [self.installation, response]
        with self.assertRaisesRegex(CredentialError, "^invalid_installation_token$"):
            self.issuer(route)
        self.api.revoke.assert_called_once_with(response["token"])

    def test_resolver_and_issuer_reject_invalid_permissions_before_signing(self):
        for purpose, permissions in [
            ("development", ()),
            ("development", None),
            ("development", dict(PERMISSIONS)),
            ("development", (None,)),
            ("development", (("checks",),)),
            ("development", (("checks", "read", "write"),)),
            ("development", [([], "read")]),
            ("development", PERMISSIONS + (("contents", "read"),)),
            ("development", PERMISSIONS + (("administration", "read"),)),
            ("development", PERMISSIONS + (("checks", []),)),
            ("development", PERMISSIONS + (("checks", "write"),)),
            ("development", PERMISSIONS + (("statuses", "write"),)),
            ("permission-issue", (("issues", "read"),)),
            ("permission-issue", (("issues", "write"), ("checks", "read"))),
            ("permission-issue", (("issues", "write"), ("statuses", "read"))),
        ]:
            route = Route(ONE.repository, purpose, "99", permissions)
            policy = Policy({"a": frozenset((ONE.repository,))}, (route,), ONE.repository)
            with self.subTest(route=route):
                with self.assertRaisesRegex(CredentialError, "invalid_policy"):
                    policy.resolve("a", ONE.repository, purpose)
                with self.assertRaisesRegex(CredentialError, "invalid_policy"):
                    self.issuer(route)
        self.signer.jwt.assert_not_called()
        self.api.assert_not_called()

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


class RevocationTest(unittest.TestCase):
    def setUp(self):
        self.api = GitHubAPI()
        self.api.opener.open = self.open = mock.MagicMock()
        self.response = self.open.return_value.__enter__.return_value

    def test_delete_uses_installation_token_and_accepts_empty_204(self):
        self.response.status = 204
        self.response.read.return_value = b""
        self.assertIsNone(self.api.revoke("synthetic"))
        self.open.assert_called_once_with(mock.ANY, timeout=10)
        request = self.open.call_args.args[0]
        self.assertEqual(request.get_method(), "DELETE")
        self.assertEqual(request.full_url, "https://api.github.com/installation/token")
        self.assertEqual(request.get_header("Authorization"), "Bearer synthetic")
        self.assertIsNone(request.data)

    def test_rejects_other_status_or_nonempty_body(self):
        for status, body in [(200, b"{}"), (202, b""), (204, b"unexpected")]:
            with self.subTest(status=status):
                self.response.status = status
                self.response.read.return_value = body
                with self.assertRaisesRegex(CredentialError, "^github_api_unavailable_or_invalid$"):
                    self.api.revoke("synthetic")

    def test_errors_expose_only_public_codes(self):
        for failure, code in [
                (HTTPError("https://api.github.com", 403, "synthetic", {},
                           io.BytesIO(b"synthetic")), "github_api_403"),
                (TimeoutError("synthetic"), "github_api_unavailable_or_invalid"),
                (BadStatusLine("synthetic"), "github_api_unavailable_or_invalid")]:
            with self.subTest(failure=type(failure).__name__):
                self.open.side_effect = failure
                with self.assertRaises(CredentialError) as error:
                    self.api.revoke("synthetic")
                self.assertEqual(str(error.exception), code)
                self.assertTrue(error.exception.__suppress_context__)


class PublishedPolicyNameTest(unittest.TestCase):
    def test_box_name_validation_does_not_depend_on_runtime_services(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ("dev-", "dev--ops", "a" * 64, "Upper"):
                with self.subTest(name=name), self.assertRaisesRegex(
                    CredentialError, "invalid_policy"
                ):
                    PublishedPolicy(Path(root) / "missing", name, 99, sources={})
            self.assertIsInstance(
                PublishedPolicy(Path(root) / "missing", "a" * 63, 99, sources={}),
                PublishedPolicy,
            )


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

    def test_each_explicit_acquisition_signs_for_the_selected_installation(self):
        one = client.request(self.socket, "Fixture-Owner/One.git")
        self.assertNotEqual(client.request(self.socket, ONE.repository).token, one.token)
        self.assertEqual(len(self.calls), 4)
        two = client.request(self.socket, TWO.repository)
        self.assertNotEqual(one.token, two.token)
        self.assertEqual(self.calls[-1], ("POST", "/app/installations/202/access_tokens",
                                          {"repositories": ["two"], "permissions": dict(PERMISSIONS)}))

    def test_extra_permissions_are_scoped_to_one_repository_and_development(self):
        self.policy_file.write_text(
            self.policy_file.read_text() +
            '[github.permissions]\n"Fixture-Owner/One" = { statuses = "read", checks = "read" }\n'
        )
        self.commit()
        self.load.permission_issue = ONE.repository
        client.request(self.socket, ONE.repository)
        self.assertEqual(self.calls[-1][2], {
            "repositories": ["one"], "permissions": dict(PERMISSIONS, checks="read", statuses="read"),
        })
        client.request(self.socket, TWO.repository)
        self.assertEqual(self.calls[-1][2], {"repositories": ["two"], "permissions": dict(PERMISSIONS)})
        client.request(self.socket, ONE.repository, "permission-issue")
        self.assertEqual(self.calls[-1][2], {"repositories": ["one"], "permissions": {"issues": "write"}})

    def test_box_adds_statuses_to_inherited_checks(self):
        (self.checkout / "boxes/_default.toml").write_text(
            'version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n'
            '[github.permissions]\n"fixture-owner/one" = { checks = "read" }\n'
        )
        self.policy_file.write_text(
            'version = 1\n[github.permissions."fixture-owner/one"]\nstatuses = "read"\n'
        )
        self.commit()
        client.request(self.socket, ONE.repository)
        self.assertEqual(self.calls[-1][2]["permissions"], dict(PERMISSIONS, checks="read", statuses="read"))
        self.policy_file.unlink()
        self.commit()
        client.request(self.socket, ONE.repository)
        self.assertEqual(self.calls[-1][2]["permissions"], dict(PERMISSIONS, checks="read"))

    def test_revoking_one_permission_during_issuance_prevents_delivery(self):
        base = self.policy_file.read_text()
        self.policy_file.write_text(base + '[github.permissions]\n"fixture-owner/one" = { checks = "read" }\n')
        self.commit()

        def revoke(route):
            credential = self.issuer(route)
            self.policy_file.write_text(base)
            self.commit()
            return credential

        self.broker.issue = revoke
        with self.assertRaisesRegex(CredentialError, "policy_changed"):
            client.request(self.socket, ONE.repository)
        self.assertEqual(self.calls[-1][2]["permissions"], dict(PERMISSIONS, checks="read"))
        self.broker.issue = self.issuer
        client.request(self.socket, ONE.repository)
        self.assertEqual(self.calls[-1][2]["permissions"], dict(PERMISSIONS))

    def test_invalid_or_dangling_extra_permissions_prevent_issuance(self):
        base = self.policy_file.read_text()
        for entry in ('"fixture-owner/one" = { checks = "write" }',
                      '"fixture-owner/one" = { actions = "read" }',
                      '"fixture-owner/other" = { statuses = "read" }'):
            self.policy_file.write_text(base + "[github.permissions]\n" + entry)
            self.commit()
            with self.subTest(entry=entry), self.assertRaisesRegex(CredentialError, "invalid_policy"):
                client.request(self.socket, ONE.repository)
        self.assertFalse(self.calls)

    def test_published_policy_reloads_host_sources_and_local_grants(self):
        host = self.root / "config/host.toml"
        boxes = host.parent / "boxes"
        boxes.mkdir(parents=True)
        load = PublishedPolicy(self.checkout.parent, "a", 99, host_config=host, owner_home=self.root)
        table = f'[policy.sources.policy]\nrole = "policy"\nremote = "{self.remote}"\n'
        host.write_text(table)
        self.assertIn("fixture-owner/one", load().development["a"])
        local = boxes / "a.toml"
        local.write_text('version = 1\n[github]\nrepositories = ["example/local"]\n')
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            load()
        host.write_text(table.replace('role = "policy"', 'role = "skills"'))
        self.assertEqual(load().development["a"], {"example/local"})
        host.write_text("[policy]\nsources = {}\n")
        local.write_text("version = 1\n")
        self.assertFalse(load().development["a"])
        local.unlink()
        local.symlink_to(self.policy_file)
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            load()
        local.unlink()
        host.write_text("[policy]\nsources = false\n")
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            load()

    def test_default_policy_repositories_apply_to_box_without_own_file(self):
        self.policy_file.unlink()
        default = self.checkout / "boxes/_default.toml"
        default.write_text('version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n')
        self.commit()
        client.request(self.socket, ONE.repository)
        with self.assertRaisesRegex(CredentialError, "denied"):
            client.request(self.socket, TWO.repository)
        self.assertEqual(len(self.calls), 2)
        default.unlink()
        self.commit()
        with self.assertRaisesRegex(CredentialError, "denied"):
            client.request(self.socket, ONE.repository)

    def test_duplicate_default_and_box_repository_fails_closed(self):
        (self.checkout / "boxes/_default.toml").write_text(
            'version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n'
        )
        self.commit()
        with self.assertRaisesRegex(CredentialError, "invalid_policy"):
            client.request(self.socket, ONE.repository)
        self.assertFalse(self.calls)

    def test_new_acquisition_rechecks_revocation_and_empty_policy_allows_only_issue_purpose(self):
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

    def test_concurrent_acquisitions_each_issue_and_failure_never_returns_an_old_token(self):
        with ThreadPoolExecutor(max_workers=8) as pool:
            credentials = list(pool.map(lambda _: client.request(self.socket, ONE.repository), range(8)))
        self.assertTrue(all(item.valid(self.now[0]) for item in credentials))
        self.assertEqual(len(self.calls), 16)
        self.mode["fail"] = True
        with self.assertRaisesRegex(CredentialError, "github_api_503"):
            client.request(self.socket, ONE.repository)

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

    def client_environment(self):
        return {"PATH": os.environ["PATH"], "HOME": str(self.root),
                "GH_CONFIG_DIR": str(self.root / "gh"), "GIT_CONFIG_NOSYSTEM": "1",
                "GIT_TERMINAL_PROMPT": "0"}

    def acquire(self, repo=ONE.repository, purpose="development", env=None):
        return subprocess.run([sys.executable, str(COMMAND), "github-credentials", "--socket",
            str(self.socket), "acquire", "--repository", repo, "--purpose", purpose],
            env=self.client_environment() if env is None else env,
            capture_output=True, text=True, timeout=15)

    def gh_token(self):
        return subprocess.run([native_gh(), "auth", "token", "--hostname", "github.com"],
            env=self.client_environment(), capture_output=True, text=True, timeout=15)

    def test_acquire_then_independent_native_gh_and_git_reuse_login_without_more_requests(self):
        result = self.acquire()
        self.assertEqual(result.returncode, 0, result.stderr)
        first, second = self.gh_token(), self.gh_token()
        self.assertEqual((first.returncode, second.returncode), (0, 0))
        self.assertEqual(first.stdout, second.stdout)
        self.assertNotIn(first.stdout.strip(), result.stdout + result.stderr)
        directory = self.root / "gh"
        self.assertEqual(directory.stat().st_mode & 0o777, 0o700)
        self.assertEqual((directory / "hosts.yml").stat().st_mode & 0o777, 0o600)
        self.assertEqual((directory / "config.yml").stat().st_mode & 0o777, 0o600)
        self.assertEqual((directory / "config.yml").read_text(), 'version: "1"\n')
        setup = subprocess.run([native_gh(), "auth", "setup-git", "--hostname", "github.com"],
            cwd=self.root, env=self.client_environment(), capture_output=True, text=True, timeout=15)
        self.assertEqual(setup.returncode, 0, setup.stderr)
        result = subprocess.run(["git", "credential", "fill"],
            input="protocol=https\nhost=github.com\npath=fixture-owner/one.git\n\n",
            cwd=self.root, env=self.client_environment(), capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("password=" + first.stdout.strip(), result.stdout)
        self.assertEqual(len(self.calls), 2)
        self.assertFalse((self.root / ".config/gh").exists())

    def test_explicit_reacquisition_after_expiry_updates_subsequent_native_gh(self):
        self.assertEqual(self.acquire().returncode, 0)
        old = self.gh_token().stdout
        self.now[0] += 7200
        self.assertEqual(self.acquire().returncode, 0)
        new = self.gh_token()
        self.assertEqual(new.returncode, 0)
        self.assertNotEqual(new.stdout, old)
        self.assertEqual(len(self.calls), 4)

    def test_switching_repository_and_issue_purpose_replaces_the_active_login(self):
        self.assertEqual(self.acquire().returncode, 0)
        old = self.gh_token().stdout
        self.assertEqual(self.acquire(TWO.repository).returncode, 0)
        self.assertNotEqual(self.gh_token().stdout, old)
        self.assertEqual(self.calls[-1][1], "/app/installations/202/access_tokens")
        self.assertEqual(self.acquire("fixture-owner/policy", "permission-issue").returncode, 0)
        self.assertEqual(self.calls[-1][2]["permissions"], {"issues": "write"})

    def test_denied_or_failed_acquisition_removes_previous_login_without_leaking_it(self):
        self.assertEqual(self.acquire().returncode, 0)
        old = self.gh_token().stdout.strip()
        result = self.acquire("other/repo")
        self.assertEqual(result.returncode, 1)
        self.assertIn("denied", result.stderr)
        self.assertNotIn(old, result.stdout + result.stderr)
        self.assertNotEqual(self.gh_token().returncode, 0)
        self.assertEqual(self.acquire().returncode, 0)
        self.mode["fail"] = True
        result = self.acquire()
        self.assertEqual(result.returncode, 1)
        self.assertIn("github_api_503", result.stderr)
        self.assertNotIn("private-upstream-diagnostic", result.stdout + result.stderr)
        self.assertNotEqual(self.gh_token().returncode, 0)

    def interrupt_acquisition(self, cleanup_denied=False):
        self.assertEqual(self.acquire().returncode, 0)
        old = self.gh_token().stdout.strip()
        directory = self.root / "gh"
        path = self.root / "pending.sock"
        with socket.socket(socket.AF_UNIX) as listener:
            listener.bind(str(path))
            listener.listen(1)
            listener.settimeout(10)
            process = subprocess.Popen([sys.executable, str(COMMAND), "github-credentials", "--socket",
                str(path), "acquire", "--repository", "fixture-owner/policy", "--purpose", "permission-issue"],
                env=self.client_environment(), stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
            try:
                connection, _ = listener.accept()
                with connection:
                    connection.settimeout(10)
                    with connection.makefile("rb") as stream:
                        self.assertEqual(json.loads(stream.readline()), {
                            "host": "github.com", "repository": "fixture-owner/policy",
                            "purpose": "permission-issue"})
                        # Interrupt only after the request is received, while the
                        # real client is waiting for its response.
                        if cleanup_denied:
                            directory.chmod(0o500)
                        process.send_signal(signal.SIGINT)
                        stdout, stderr = process.communicate(timeout=10)
            finally:
                directory.chmod(0o700)
                if process.poll() is None:
                    process.kill()
                    process.communicate()
        self.assertNotIn(old, stdout + stderr)
        self.assertNotIn("credentials ready", stdout + stderr)
        return subprocess.CompletedProcess(process.args, process.returncode, stdout, stderr)

    def test_sigint_during_acquisition_fails_and_removes_previous_login(self):
        result = self.interrupt_acquisition()
        self.assertEqual(result.returncode, 130)
        self.assertIn("acquisition_cancelled", result.stderr)
        self.assertFalse((self.root / "gh/hosts.yml").exists())
        self.assertNotEqual(self.gh_token().returncode, 0)

    def test_sigint_during_acquisition_reports_failed_login_cleanup(self):
        result = self.interrupt_acquisition(cleanup_denied=True)
        self.assertEqual(result.returncode, 1)
        self.assertIn("login_cleanup_failed", result.stderr)
        self.assertTrue((self.root / "gh/hosts.yml").exists())

    def test_conflicting_token_environment_and_missing_directory_do_not_request_credentials(self):
        for name in ("GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN"):
            with self.subTest(name=name):
                result = self.acquire(env={**self.client_environment(), name: "synthetic-other-identity"})
                self.assertEqual(result.returncode, 1)
                self.assertIn("github_token_environment_present", result.stderr)
                self.assertNotIn("synthetic-other-identity", result.stdout + result.stderr)
        env = self.client_environment()
        env.pop("GH_CONFIG_DIR")
        self.assertEqual(self.acquire(env=env).returncode, 1)
        self.assertFalse(self.calls)
        self.assertFalse((self.root / "gh").exists())

    def test_unmanaged_login_and_unsafe_paths_are_preserved_without_issuing(self):
        directory = self.root / "gh"
        directory.mkdir(mode=0o700)
        hosts = directory / "hosts.yml"
        hosts.write_text("github.com:\n  oauth_token: synthetic-unmanaged-token\n")
        hosts.chmod(0o600)
        before = hosts.read_bytes()
        self.assertEqual(self.acquire().returncode, 1)
        self.assertEqual(hosts.read_bytes(), before)
        hosts.unlink()
        target = self.root / "unmanaged"
        target.write_bytes(before)
        hosts.symlink_to(target)
        self.assertEqual(self.acquire().returncode, 1)
        self.assertEqual(target.read_bytes(), before)
        hosts.unlink()
        directory.chmod(0o755)
        self.assertEqual(self.acquire().returncode, 1)
        directory.rmdir()
        directory.symlink_to(self.root, target_is_directory=True)
        self.assertEqual(self.acquire().returncode, 1)
        self.assertFalse(self.calls)

    def test_migrated_managed_hosts_is_replaced_while_multi_host_and_nested_markers_are_rejected(self):
        directory = self.root / "gh"
        directory.mkdir(mode=0o700)
        config = directory / "config.yml"
        config.write_text('version: "1"\ngit_protocol: https\n')
        config.chmod(0o600)
        hosts = directory / "hosts.yml"
        # Exact YAML flow shape written by gh >= 2.40 multi-account migration.
        hosts.write_text(
            '{"github.com": {"oauth_token": "old-tok", "pylon_managed": "1", '
            "user: 'wwx-boxer[bot]', users: {'wwx-boxer[bot]': {oauth_token: old-tok}}}}\n"
        )
        hosts.chmod(0o600)
        result = self.acquire()
        self.assertEqual(result.returncode, 0, result.stderr)
        replaced = json.loads(hosts.read_text())
        self.assertEqual(set(replaced), {"github.com"})
        self.assertEqual(replaced["github.com"]["pylon_managed"], "1")
        self.assertEqual(config.read_text(), 'version: "1"\ngit_protocol: https\n')

        rejected_cases = [
            '{"github.com": {"pylon_managed": "1", user: \'bot\'}, "ghe.example": {oauth_token: tok}}\n',
            '{"github.com": {user: \'bot\', users: {\'bot\': {"pylon_managed": "1", oauth_token: tok}}}}\n',
            '{"github.com": {"oauth_token": "tok, \\"pylon_managed\\": \\"1\\"", user: \'bot\'}}\n',
        ]
        calls_before = len(self.calls)
        for payload in rejected_cases:
            with self.subTest(payload=payload):
                hosts.write_text(payload)
                hosts.chmod(0o600)
                before = hosts.read_bytes()
                res = self.acquire()
                self.assertEqual(res.returncode, 1)
                self.assertIn("unmanaged_gh_login", res.stderr)
                self.assertEqual(hosts.read_bytes(), before)
        self.assertEqual(len(self.calls), calls_before)

    def test_socket_replacement_and_self_reported_identity_are_rejected(self):
        with self.assertRaises(OSError):
            with serve(self.broker, "other", self.socket):
                self.fail("must not replace an existing listener")
        message = {"host": "github.com", "repository": ONE.repository, "purpose": "development",
                   "box": "other"}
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
        probe.write_text('''import json, os, pathlib, subprocess, sys
python, gh, git, hidden_key = sys.argv[1:]
command = [python, "/pylon/bin/pylon", "github-credentials", "acquire", "--repository"]
token_command = [gh, "auth", "token", "--hostname", "github.com"]
assert subprocess.run(token_command, capture_output=True).returncode != 0
result = subprocess.run(command + ["fixture-owner/one"], capture_output=True, text=True)
assert result.returncode == 0, result.stderr
first = subprocess.run(token_command, capture_output=True, text=True)
second = subprocess.run(token_command, capture_output=True, text=True)
assert first.returncode == second.returncode == 0
assert first.stdout == second.stdout and first.stdout.startswith("synthetic-installation-token-")
assert not (pathlib.Path.home() / ".config/gh").exists()
result = subprocess.run([gh, "auth", "setup-git", "--hostname", "github.com"], capture_output=True, text=True)
assert result.returncode == 0, result.stderr
result = subprocess.run([git, "credential", "fill"], capture_output=True, text=True,
    input="protocol=https\\nhost=github.com\\npath=fixture-owner/one.git\\n\\n")
assert result.returncode == 0, result.stderr
assert "password=" + first.stdout.strip() in result.stdout
result = subprocess.run(command + ["other/repo"], capture_output=True, text=True)
assert result.returncode == 1 and "denied" in result.stderr
assert subprocess.run(token_command, capture_output=True).returncode != 0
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
               "HOME": "/box-home", "GH_CONFIG_DIR": "/tmp/pylon-gh", "GIT_CONFIG_NOSYSTEM": "1",
               "GIT_TERMINAL_PROMPT": "0"}
        for generation in (1, 2):
            result = subprocess.run(argv, env=env, capture_output=True, text=True, timeout=30)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(json.loads(result.stdout), {"native_gh": True, "native_git": True,
                "denied": True, "private_key_absent": True, "generation": generation})


if __name__ == "__main__":
    unittest.main()
