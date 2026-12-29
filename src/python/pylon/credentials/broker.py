"""Per-box GitHub credential sockets, authorization and explicit issuance."""

from contextlib import contextmanager
from dataclasses import dataclass, field
import json
import math
import os
from pathlib import Path
import re
import socketserver
import stat
import threading
import time

from pylon.box.config import BoxError, read_host_config, resolve_policy_sources
from pylon.policy import box_policy, skills

MAX_MESSAGE = 16384
TIMEOUT = 45
ALLOWED_PERMISSIONS = {
    "contents": frozenset(("read", "write")),
    "pull_requests": frozenset(("read", "write")),
    "issues": frozenset(("read", "write")),
    "actions": frozenset(("read", "write")),
    "checks": frozenset(("read",)),
    "statuses": frozenset(("read",)),
}
PUBLIC_ERRORS = {
    "invalid_repository", "invalid_request", "denied", "unknown_source",
    "ambiguous_source", "invalid_policy", "policy_changed", "issuer_unavailable",
    "invalid_credential", "request_failed", "invalid_app_id", "unsafe_private_key",
    "app_signing_failed", "github_api_unavailable_or_invalid", "invalid_installation",
    "invalid_installation_token",
} | {f"github_api_{code}" for code in (301, 302, 307, 308, 401, 403, 404, 422, 429, 500, 502, 503, 504)}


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

    @staticmethod
    def valid_token(token):
        return (isinstance(token, str) and 0 < len(token) < MAX_MESSAGE // 2
                and all(33 <= ord(char) <= 126 for char in token))

    def valid(self, now):
        return (self.valid_token(self.token)
                and type(self.expires_at) in (int, float) and math.isfinite(self.expires_at)
                and self.expires_at > now)


@dataclass(frozen=True)
class Route:
    repository: str
    purpose: str
    source: str  # Host-owned identifier for a particular App + installation.
    permissions: tuple  # Sorted (name, level) pairs, part of the cache identity.

    def checked_permissions(self, allowed):
        if not isinstance(self.permissions, (tuple, list)) or not self.permissions:
            raise CredentialError("invalid_policy")
        permissions = {}
        for pair in self.permissions:
            if not isinstance(pair, (tuple, list)) or len(pair) != 2:
                raise CredentialError("invalid_policy")
            name, level = pair
            if (not isinstance(name, str) or name not in allowed or name in permissions
                    or not isinstance(level, str) or level not in allowed[name]):
                raise CredentialError("invalid_policy")
            permissions[name] = level
        if self.purpose == "permission-issue" and permissions != {"issues": "write"}:
            raise CredentialError("invalid_policy")
        return permissions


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
        if not route.source:
            raise CredentialError("invalid_policy")
        route.checked_permissions(ALLOWED_PERMISSIONS)
        return route


class Broker:
    def __init__(self, load_policy, issue, *, clock=time.time):
        self.load_policy, self.issue, self.clock = load_policy, issue, clock

    def request(self, box, message):
        if (not isinstance(message, dict)
                or message.keys() != {"host", "repository", "purpose"}
                or message["host"] != "github.com"
                or message["purpose"] not in ("development", "permission-issue")):
            raise CredentialError("invalid_request")
        repo = repository(message["repository"])
        route = self.load_policy().resolve(box, repo, message["purpose"])
        try:
            credential = self.issue(route)
        except CredentialError as error:
            code = str(error) if str(error) in PUBLIC_ERRORS else "issuer_unavailable"
            raise CredentialError(code) from None
        except Exception:
            raise CredentialError("issuer_unavailable") from None
        if not isinstance(credential, Credential) or not credential.valid(self.clock()):
            raise CredentialError("invalid_credential")
        # Revocation or a route change during issuance prevents delivery.
        if self.load_policy().resolve(box, repo, message["purpose"]) != route:
            raise CredentialError("policy_changed")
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
            result = {"error": str(error) if str(error) in PUBLIC_ERRORS else "request_failed"}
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
    parent = path.parent.lstat()
    if not stat.S_ISDIR(parent.st_mode) or parent.st_uid != os.getuid() or parent.st_mode & 0o077:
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


class PublishedPolicy:
    """Read this box's grants from locally accepted source commits on each request.

    The human-established starting versions and skills updater are the trust
    boundary. This reader neither fetches nor approves a working copy itself.
    """

    def __init__(self, root, box, app_id, *, permission_issue=None, sources=None,
                 host_config=None, owner_home=None, local_boxes_root=None):
        if not box_policy.valid_box_name(box):
            raise CredentialError("invalid_policy")
        self.root, self.box, self.app_id = Path(root), box, str(app_id)
        self.sources = sources
        self.host_config = Path(host_config) if host_config is not None else None
        self.owner_home = Path(owner_home) if owner_home is not None else Path.home()
        if local_boxes_root is None and self.host_config is not None:
            local_boxes_root = self.host_config.parent
        self.local_boxes_root = local_boxes_root
        self.permission_issue = repository(permission_issue) if permission_issue else ""

    def __call__(self):
        try:
            found = []
            if self.sources is None:
                host = read_host_config(self.host_config, self.owner_home) if self.host_config else None
                configured = resolve_policy_sources(host)
            else:
                configured = skills.normalize_sources(self.sources)
            for name, source in configured.items():
                if source.role != "policy":
                    continue
                checkout = self.root / name
                skills.require_clean_main(checkout)
                if skills.git(checkout, "remote", "get-url", "--all", "origin") != source.remote:
                    raise CredentialError("invalid_policy")
                commit = skills.git(checkout, "rev-parse", "HEAD")
                found.append((name, box_policy.from_git(checkout, commit, source=name, only=self.box)))
                skills.require_clean_main(checkout)
                if skills.git(checkout, "rev-parse", "HEAD") != commit:
                    raise CredentialError("policy_changed")
            if self.local_boxes_root is not None:
                found.append(("host-local", box_policy.from_optional_directory(
                    self.local_boxes_root, source="host-local", only=self.box)))
            policies = box_policy.combine(found, box=self.box)
        except (BoxError, skills.Error, box_policy.Error, OSError, ValueError):
            raise CredentialError("invalid_policy") from None
        policy = policies.get(self.box, box_policy.Policy())
        allowed = frozenset(policy.repositories)
        base_development = (("contents", "write"), ("pull_requests", "write"))
        routes = []
        for repo in sorted(allowed):
            perms = tuple(sorted(base_development + policy.extra_github_permissions(repo)))
            routes.append(Route(repo, "development", self.app_id, perms))
        if self.permission_issue:
            routes.append(Route(self.permission_issue, "permission-issue", self.app_id,
                                (("issues", "write"),)))
        return Policy({self.box: allowed}, tuple(routes), self.permission_issue)
