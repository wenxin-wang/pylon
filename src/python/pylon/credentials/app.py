"""Sign App JWTs with OpenSSL and request repository-scoped installation tokens."""

import base64
from datetime import datetime, timezone
from http.client import HTTPException
import json
import os
from pathlib import Path
import stat
import subprocess
import time
from urllib.error import HTTPError
from urllib.request import build_opener, HTTPRedirectHandler, Request

from pylon.credentials.broker import Credential, CredentialError, repository

API_VERSION = "2026-03-10"
MAX_RESPONSE = 1024 * 1024


def base64url(data):
    return base64.urlsafe_b64encode(data).rstrip(b"=")


class AppSigner:
    def __init__(self, app_id, private_key, *, openssl="openssl", clock=time.time):
        if type(app_id) is not int or app_id <= 0:
            raise CredentialError("invalid_app_id")
        self.app_id, self.private_key = app_id, Path(private_key)
        self.openssl, self.clock = str(openssl), clock

    def jwt(self):
        now = int(self.clock())
        claims = {"iss": str(self.app_id), "iat": now - 60, "exp": now + 540}
        message = b".".join(base64url(json.dumps(value, separators=(",", ":")).encode())
                            for value in ({"alg": "RS256", "typ": "JWT"}, claims))
        fd = None
        try:
            fd = os.open(self.private_key, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
            info = os.fstat(fd)
            if (not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid()
                    or info.st_mode & 0o077):
                raise CredentialError("unsafe_private_key")
            # The child receives the open key descriptor, not key contents in
            # argv, environment, output or a temporary copy. Fail rather than
            # prompting if the host did not supply an unlocked PEM.
            result = subprocess.run(
                [self.openssl, "dgst", "-sha256", "-sign", f"/proc/self/fd/{fd}",
                 "-sigopt", "rsa_padding_mode:pkcs1", "-passin", "pass:"],
                input=message, capture_output=True, pass_fds=(fd,), timeout=10)
            if result.returncode or not result.stdout:
                raise CredentialError("app_signing_failed")
            return (message + b"." + base64url(result.stdout)).decode("ascii")
        except (OSError, subprocess.TimeoutExpired):
            raise CredentialError("app_signing_failed") from None
        finally:
            if fd is not None:
                os.close(fd)


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, request, response, code, message, headers, new_url):
        return None  # Do not forward credentials to a redirected destination.


class GitHubAPI:
    def __init__(self):
        self.opener = build_opener(NoRedirect())

    def revoke(self, token: str) -> None:
        self("DELETE", "/installation/token", token)

    def __call__(self, method, path, jwt, body=None):
        request = Request("https://api.github.com" + path, method=method,
                          data=None if body is None else json.dumps(body).encode(), headers={
                              "Accept": "application/vnd.github+json",
                              "Authorization": "Bearer " + jwt,
                              "X-GitHub-Api-Version": API_VERSION,
                              "Content-Type": "application/json",
                              "User-Agent": "pylon-box-credentials"})
        try:
            with self.opener.open(request, timeout=10) as response:
                data = response.read(MAX_RESPONSE + 1)
                if method == "DELETE":
                    if response.status != 204 or data:
                        raise ValueError
                    return None
                if response.status != (201 if method == "POST" else 200) or len(data) > MAX_RESPONSE:
                    raise ValueError
            result = json.loads(data)
            if not isinstance(result, dict):
                raise ValueError
            return result
        except HTTPError as error:
            error.close()
            raise CredentialError(f"github_api_{error.code}") from None
        except (OSError, ValueError, HTTPException):
            raise CredentialError("github_api_unavailable_or_invalid") from None


class AppIssuer:
    def __init__(self, signer, *, api=None, clock=time.time):
        self.signer, self.api, self.clock = signer, api or GitHubAPI(), clock

    def __call__(self, route):
        if route.source != str(self.signer.app_id):
            raise CredentialError("unknown_source")
        repo = repository(route.repository)
        permissions = dict(route.permissions)
        if (not permissions or permissions.keys() - {"contents", "pull_requests", "issues", "actions"}
                or any(level not in ("read", "write") for level in permissions.values())):
            raise CredentialError("invalid_policy")
        jwt = self.signer.jwt()
        installation = self.api("GET", f"/repos/{repo}/installation", jwt)
        try:
            identity = installation["id"]
            if (type(identity) is not int or identity <= 0
                    or installation["app_id"] != self.signer.app_id
                    or installation["account"]["login"].lower() != repo.split("/")[0]
                    or installation.get("suspended_at") is not None):
                raise ValueError
        except (KeyError, TypeError, AttributeError, ValueError):
            raise CredentialError("invalid_installation") from None
        # Both restrictions are mandatory. Never inherit the installation's
        # full repository or permission scope by omitting a request field.
        result = self.api("POST", f"/app/installations/{identity}/access_tokens", jwt,
                          {"repositories": [repo.split("/")[1]], "permissions": permissions})
        try:
            actual = dict(result["permissions"])
            metadata = actual.pop("metadata", "read")
            repositories = result["repositories"]
            if (actual != permissions or metadata != "read"
                    or result["repository_selection"] != "selected"
                    or len(repositories) != 1 or repositories[0]["full_name"].lower() != repo):
                raise ValueError
            expires = datetime.fromisoformat(result["expires_at"])
            if expires.tzinfo is None or expires.utcoffset() != timezone.utc.utcoffset(expires):
                raise ValueError
            credential = Credential(result["token"], expires.timestamp())
            now = self.clock()
            if not credential.valid(now) or credential.expires_at > now + 3660:
                raise ValueError
            return credential
        except (KeyError, TypeError, AttributeError, ValueError, OverflowError, OSError):
            # A token can already exist even when its scope or expiry is wrong.
            # Use it only to revoke itself, never for reading the source.
            token = result.get("token") if isinstance(result, dict) else None
            if route.purpose == "policy-read" and Credential.valid_token(token):
                try:
                    self.api.revoke(token)
                except CredentialError:
                    raise CredentialError("invalid_installation_token_revocation_unconfirmed") from None
            raise CredentialError("invalid_installation_token") from None
