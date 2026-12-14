"""Explicitly acquire a short-lived login for ordinary gh and Git commands."""

import json
import os
from pathlib import Path
import re
import socket
import stat
import tempfile
import time

from pylon.credentials.broker import (
    Credential, CredentialError, MAX_MESSAGE, PUBLIC_ERRORS, TIMEOUT, repository,
)

_FLOW_PREFIX = re.compile(r'^\{\s*"github\.com"\s*:\s*(?=\{)')
_MANAGED_ENTRY = re.compile(r'^(?:"pylon_managed"|\'pylon_managed\'|pylon_managed)\s*:\s*(?:"1"|\'1\')$')


def _scan_flow_object(text, start):
    """Return index of the '}' matching text[start] == '{', or -1."""
    depth = 0
    quote = None
    index = start
    length = len(text)
    while index < length:
        char = text[index]
        if quote == '"':
            if char == "\\":
                index += 2
                continue
            if char == '"':
                quote = None
        elif quote == "'":
            if char == "'":
                if index + 1 < length and text[index + 1] == "'":
                    index += 2
                    continue
                quote = None
        else:
            if char in ('"', "'"):
                quote = char
            elif char == "{":
                depth += 1
            elif char == "}":
                depth -= 1
                if depth == 0:
                    return index
        index += 1
    return -1


def _split_flow_entries(body):
    """Split top-level comma-separated entries inside a YAML flow mapping."""
    entries = []
    start = 0
    depth = 0
    quote = None
    index = 0
    length = len(body)
    while index < length:
        char = body[index]
        if quote == '"':
            if char == "\\":
                index += 2
                continue
            if char == '"':
                quote = None
        elif quote == "'":
            if char == "'":
                if index + 1 < length and body[index + 1] == "'":
                    index += 2
                    continue
                quote = None
        else:
            if char in ('"', "'"):
                quote = char
            elif char in "{[":
                depth += 1
            elif char in "}]":
                depth -= 1
                if depth < 0:
                    return None
            elif char == "," and depth == 0:
                entries.append(body[start:index].strip())
                start = index + 1
        index += 1
    if quote is not None or depth != 0:
        return None
    tail = body[start:].strip()
    if tail:
        entries.append(tail)
    return entries


def _is_managed_hosts(text):
    """Return True if hosts.yml is a single-host pylon-managed login.

    Accepts both pylon's JSON output and the YAML flow mapping produced if
    newer gh releases migrate hosts.yml in place before config.yml carries
    version: "1".
    """
    try:
        existing = json.loads(text)
        return (isinstance(existing, dict)
                and existing.keys() == {"github.com"}
                and isinstance(existing["github.com"], dict)
                and existing["github.com"].get("pylon_managed") == "1")
    except ValueError:
        pass
    stripped = text.strip()
    match = _FLOW_PREFIX.match(stripped)
    if not match:
        return False
    inner_start = match.end()
    inner_end = _scan_flow_object(stripped, inner_start)
    if inner_end < 0 or stripped[inner_end + 1:].strip() != "}":
        return False
    entries = _split_flow_entries(stripped[inner_start + 1:inner_end])
    return bool(entries) and any(_MANAGED_ENTRY.fullmatch(entry) for entry in entries)


def _ensure_gh_config_version(directory):
    """Seed config.yml with version: "1" when absent.

    gh >= 2.40 otherwise triggers multi-account migration on first command,
    calling api.github.com and rewriting hosts.yml into non-JSON YAML.
    """
    config = directory / "config.yml"
    try:
        fd = os.open(config, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
    except FileExistsError:
        return
    try:
        os.fchmod(fd, 0o600)
        with os.fdopen(fd, "w", encoding="utf-8") as stream:
            fd = None
            stream.write('version: "1"\n')
    finally:
        if fd is not None:
            os.close(fd)


def request(path, repo, purpose="development"):
    message = {"host": "github.com", "repository": repository(repo), "purpose": purpose}
    try:
        with socket.socket(socket.AF_UNIX) as connection:
            connection.settimeout(TIMEOUT)
            connection.connect(str(path))
            connection.sendall(json.dumps(message).encode() + b"\n")
            with connection.makefile("rb") as stream:
                line = stream.readline(MAX_MESSAGE + 1)
        if len(line) > MAX_MESSAGE or not line.endswith(b"\n"):
            raise ValueError
        result = json.loads(line)
        if isinstance(result, dict) and result.keys() == {"error"}:
            raise CredentialError(result["error"] if result["error"] in PUBLIC_ERRORS else "broker_failed")
        if not isinstance(result, dict) or result.keys() != {"token", "expires_at"}:
            raise ValueError
        credential = Credential(**result)
        if not credential.valid(time.time()):
            raise ValueError
        return credential
    except CredentialError:
        raise
    except (OSError, ValueError, TypeError):
        raise CredentialError("broker_unavailable_or_invalid") from None


def acquire(path, repo, purpose="development"):
    # A token in the environment would override the login written below.
    if any(os.environ.get(name) for name in (
            "GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN")):
        raise CredentialError("github_token_environment_present")
    directory = Path(os.environ.get("GH_CONFIG_DIR", ""))
    if not directory.is_absolute():
        raise CredentialError("missing_gh_config_dir")
    directory.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = directory.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
        raise CredentialError("unsafe_gh_config_dir")
    hosts = directory / "hosts.yml"
    if hosts.exists() or hosts.is_symlink():
        info = hosts.lstat()
        if not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
            raise CredentialError("unmanaged_gh_login")
        try:
            if not _is_managed_hosts(hosts.read_text()):
                raise ValueError
        except (OSError, ValueError):
            raise CredentialError("unmanaged_gh_login") from None
    temporary = None
    try:
        credential = request(path, repo, purpose)
        _ensure_gh_config_version(directory)
        # JSON is valid YAML; native gh reads oauth_token. The marker prevents
        # this command from overwriting a login it did not create.
        login = {"github.com": {"oauth_token": credential.token, "pylon_managed": "1"}}
        with tempfile.NamedTemporaryFile(mode="w", dir=directory, delete=False) as stream:
            temporary = Path(stream.name)
            stream.write(json.dumps(login) + "\n")
        temporary.replace(hosts)
        return credential
    except (CredentialError, OSError, KeyboardInterrupt):
        # Failed acquisition must not leave the previous login as a fallback.
        # Tokens already read by another process retain their original expiry.
        try:
            hosts.unlink(missing_ok=True)
        except OSError:
            raise CredentialError("login_cleanup_failed") from None
        raise
    finally:
        if temporary is not None:
            temporary.unlink(missing_ok=True)
