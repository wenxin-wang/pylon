"""Explicit repository credential launcher and Git HTTPS helper for the fixture.

run does not parse the child command. The native gh receives the original argv,
GH_TOKEN and an explicit default GH_REPO; its token remains scoped by the broker.
"""

import argparse
import json
import os
from pathlib import Path
import socket
import sys
import time

from github_credentials import Credential, CredentialError, MAX_MESSAGE, TIMEOUT, repository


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
            codes = {"invalid_repository", "invalid_request", "denied", "unknown_source",
                     "ambiguous_source", "invalid_policy", "policy_changed",
                     "issuer_unavailable", "invalid_credential", "request_failed"}
            raise CredentialError(result["error"] if result["error"] in codes else "broker_failed")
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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--socket", type=Path, default=Path("/run/box-credentials/credentials.sock"))
    commands = parser.add_subparsers(dest="action", required=True)
    run = commands.add_parser("run", help="get credentials for an explicit target and exec the native command")
    run.add_argument("--repository", required=True, help="OWNER/REPO on github.com")
    run.add_argument("--purpose", choices=("development", "permission-issue"), default="development")
    run.add_argument("command", nargs=argparse.REMAINDER)
    git = commands.add_parser("git", help="Git credential-helper protocol; enable credential.useHttpPath")
    git.add_argument("operation")
    args = parser.parse_args()
    try:
        if args.action == "run":
            if len(args.command) < 2 or args.command[0] != "--":
                raise CredentialError("use_separator_and_command")
            repo = repository(args.repository)
            credential = request(args.socket, repo, args.purpose)
            # exec preserves stdin, exit status and signals. No shell evaluation
            # and no replay, including when a child write partly succeeds.
            os.execvpe(args.command[1], args.command[1:], environment(credential, repo))
        elif args.operation not in ("get", "erase"):
            return 0  # No persistence; unknown helper operations are ignored.
        else:
            repo = git_context(sys.stdin)
            credential = request(args.socket, repo, action="forget" if args.operation == "erase" else "get")
            if args.operation == "get":
                print(f"username=x-access-token\npassword={credential.token}\n"
                      f"password_expiry_utc={int(credential.expires_at)}\n")
        return 0
    except (CredentialError, OSError) as error:
        if args.action == "git" and args.operation == "get":
            print("quit=true\n")
        code = str(error) if isinstance(error, CredentialError) else "command_start_failed"
        print(f"credential request failed: {code}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
