"""Experimental per-box credential broker; policy loading and signing are injected.

This module does not load host credentials, approve policy or sign real App JWTs.
The fixture supplies a published policy and a synthetic installation-token issuer.
"""

from contextlib import contextmanager
from dataclasses import dataclass, field
import json
import math
import os
from pathlib import Path
import re
import socketserver
import threading
import time

MAX_MESSAGE = 16384
TIMEOUT = 5


class CredentialError(Exception):
    """A public error code, never an upstream response or credential."""


def repository(value):
    if not isinstance(value, str) or not re.fullmatch(
            r"[A-Za-z0-9][A-Za-z0-9-]{0,38}/[A-Za-z0-9_.-]{1,100}", value):
        raise CredentialError("invalid_repository")
    owner, name = value.lower().split("/")
    name = name.removesuffix(".git")
    if name in ("", ".", ".."):
        raise CredentialError("invalid_repository")
    return f"{owner}/{name}"


@dataclass(frozen=True)
class Credential:
    token: str = field(repr=False)
    expires_at: float

    def valid(self, now, margin=0):
        return (isinstance(self.token, str) and 0 < len(self.token) < MAX_MESSAGE // 2
                and all(33 <= ord(char) <= 126 for char in self.token)
                and type(self.expires_at) in (int, float) and math.isfinite(self.expires_at)
                and self.expires_at > now + margin)


@dataclass(frozen=True)
class Route:
    repository: str
    purpose: str
    source: str  # Host-owned identifier for a particular App + installation.
    permissions: tuple  # Sorted (name, level) pairs, part of the cache identity.


@dataclass(frozen=True)
class Policy:
    development: dict  # Box -> frozenset of canonical repository names.
    routes: tuple
    permission_issue: str

    def resolve(self, box, repo, purpose):
        if box not in self.development:
            raise CredentialError("denied")
        if purpose == "development":
            allowed = repo in self.development[box]
        else:
            allowed = purpose == "permission-issue" and repo == self.permission_issue
        if not allowed:
            raise CredentialError("denied")
        routes = [route for route in self.routes
                  if (route.repository, route.purpose) == (repo, purpose)]
        if len(routes) != 1:
            raise CredentialError("ambiguous_source" if routes else "unknown_source")
        route = routes[0]
        permissions = dict(route.permissions)
        # This fixture supports only the agreed App permission families. Policy
        # issue tokens must never inherit development permissions.
        if (not route.source or len(permissions) != len(route.permissions)
                or not permissions or permissions.keys() - {"contents", "pull_requests", "issues", "actions"}
                or any(level not in ("read", "write") for level in permissions.values())
                or (purpose == "permission-issue" and permissions != {"issues": "write"})):
            raise CredentialError("invalid_policy")
        return route


class Broker:
    def __init__(self, load_policy, issue, *, clock=time.time, renew_before=300):
        self.load_policy, self.issue, self.clock = load_policy, issue, clock
        self.renew_before = renew_before
        self.cache = {}
        self.lock = threading.Lock()

    def request(self, box, message):
        if (not isinstance(message, dict)
                or message.keys() != {"host", "repository", "purpose", "action"}
                or message["host"] != "github.com"
                or message["purpose"] not in ("development", "permission-issue")
                or message["action"] not in ("get", "forget")):
            raise CredentialError("invalid_request")
        repo = repository(message["repository"])
        with self.lock:
            # Check on every request, including cache hits. The listener supplies
            # box identity; neither box nor source may be selected in a message.
            route = self.load_policy().resolve(box, repo, message["purpose"])
            key = (box, route)
            if message["action"] == "forget":
                self.cache.pop(key, None)
                return {"status": "forgotten"}
            credential = self.cache.get(key)
            if credential is None or not credential.valid(self.clock(), self.renew_before):
                self.cache.pop(key, None)
                try:
                    credential = self.issue(route)
                except Exception:
                    raise CredentialError("issuer_unavailable") from None
                if not isinstance(credential, Credential) or not credential.valid(self.clock(), self.renew_before):
                    raise CredentialError("invalid_credential")
                # Revocation or a route change during issuance must prevent the
                # newly minted token being returned or cached for this request.
                if self.load_policy().resolve(box, repo, message["purpose"]) != route:
                    raise CredentialError("policy_changed")
                self.cache[key] = credential
            return {"token": credential.token, "expires_at": credential.expires_at}


class Handler(socketserver.StreamRequestHandler):
    def handle(self):
        self.connection.settimeout(TIMEOUT)
        try:
            line = self.rfile.readline(MAX_MESSAGE + 1)
            if len(line) > MAX_MESSAGE or not line.endswith(b"\n"):
                raise CredentialError("invalid_request")
            message = json.loads(line)
            result = self.server.broker.request(self.server.box, message)
        except CredentialError as error:
            result = {"error": str(error)}
        except Exception:
            result = {"error": "request_failed"}
        try:
            self.wfile.write(json.dumps(result).encode() + b"\n")
        except OSError:
            pass  # A disconnected client cannot turn a token into a log entry.


class Server(socketserver.ThreadingMixIn, socketserver.UnixStreamServer):
    daemon_threads = False

    def handle_error(self, request, client_address):
        pass  # Do not let default tracebacks disclose upstream details.


@contextmanager
def serve(broker, box, path):
    """Create a private listener; refuse existing paths rather than unlink them."""
    path = Path(path)
    parent = path.parent.stat()
    if path.parent.is_symlink() or parent.st_uid != os.getuid() or parent.st_mode & 0o077:
        raise ValueError("socket needs a private host-owned directory")
    server = Server(str(path), Handler)
    os.chmod(path, 0o600)
    inode = path.stat().st_ino
    server.broker, server.box = broker, box
    worker = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.05})
    worker.start()
    try:
        yield server
    finally:
        server.shutdown()
        server.server_close()
        worker.join()
        if path.exists() and path.stat().st_ino == inode:
            path.unlink()
