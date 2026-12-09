"""Explicitly acquire a short-lived login for ordinary gh and Git commands."""

import json
import os
from pathlib import Path
import socket
import stat
import tempfile
import time

from pylon.agent.github_credentials import (
    Credential, CredentialError, MAX_MESSAGE, PUBLIC_ERRORS, TIMEOUT, repository,
)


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
            existing = json.loads(hosts.read_text())
            if existing.keys() != {"github.com"} or existing["github.com"].get("pylon_managed") != "1":
                raise ValueError
        except (ValueError, AttributeError):
            raise CredentialError("unmanaged_gh_login") from None
    temporary = None
    try:
        credential = request(path, repo, purpose)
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
