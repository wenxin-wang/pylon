"""Explicit repository credential launcher and Git HTTPS helper.

run does not parse the child command. The native gh receives the original argv,
GH_TOKEN and an explicit default GH_REPO; its token remains scoped by the broker.
"""

import json
import os
import socket
import sys
import time

from pylon.github_credentials import (
    Credential, CredentialError, MAX_MESSAGE, PUBLIC_ERRORS, TIMEOUT, repository,
)


def request(path, repo, purpose="development", action="get"):
    message = {"host": "github.com", "repository": repository(repo),
               "purpose": purpose, "action": action}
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
            # Only fixed broker codes become public errors, never arbitrary text.
            raise CredentialError(result["error"] if result["error"] in PUBLIC_ERRORS else "broker_failed")
        if action == "forget":
            if result != {"status": "forgotten"}:
                raise ValueError
            return result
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


def environment(credential, repo):
    result = dict(os.environ)
    for name in ("GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN"):
        result.pop(name, None)
    result.update(GH_TOKEN=credential.token, GH_HOST="github.com",
                  GH_REPO="github.com/" + repository(repo))
    return result


def git_context(stream):
    fields, size = {}, 0
    for line in stream:
        size += len(line.encode())
        if size > MAX_MESSAGE:
            raise CredentialError("invalid_git_context")
        if line == "\n":
            break
        if "=" not in line or not line.endswith("\n"):
            raise CredentialError("invalid_git_context")
        key, value = line[:-1].split("=", 1)
        if key in ("protocol", "host", "path"):
            if key in fields:
                raise CredentialError("invalid_git_context")
            fields[key] = value
    if fields.get("protocol") != "https" or fields.get("host", "").lower() != "github.com":
        raise CredentialError("unsupported_git_host")
    return repository(fields.get("path"))


def run(path, repo, purpose, command):
    if len(command) < 2 or command[0] != "--":
        raise CredentialError("use_separator_and_command")
    credential = request(path, repo, purpose)
    # No shell evaluation or automatic replay of a possibly successful write.
    os.execvpe(command[1], command[1:], environment(credential, repo))


def git(path, operation):
    if operation not in ("get", "erase"):
        return  # No persistence; unknown helper operations are ignored.
    repo = git_context(sys.stdin)
    credential = request(path, repo, action="forget" if operation == "erase" else "get")
    if operation == "get":
        print(f"username=x-access-token\npassword={credential.token}\n"
              f"password_expiry_utc={int(credential.expires_at)}\n")
