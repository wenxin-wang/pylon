"""Inside-only credential checks; print assertions, never synthetic token values."""

import hashlib
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys

from github_credential_client import request


def main():
    gh, git, allowed, denied, outside, generation = sys.argv[1:]
    checks = []

    def check(name, condition):
        checks.append({"name": f"generation {generation}: {name}", "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    socket = Path("/run/box-credentials/credentials.sock")
    client = Path(__file__).with_name("github_credential_client.py")
    credential = request(socket, allowed)
    check("host credential directory is invisible", not Path(outside).exists())
    check("other box has no socket mount", not Path("/run/other-box-credentials").exists())
    command = [sys.executable, str(client), "--socket", str(socket), "run",
               "--repository", allowed, "--", gh, "auth", "token", "--hostname", "github.com"]
    result = subprocess.run(command, text=True, capture_output=True, timeout=15,
        env={**os.environ, "GH_TOKEN": "unselected-parent-token", "GITHUB_TOKEN": "unselected-parent-token"})
    check("native gh uses the requested token", result.returncode == 0
          and result.stdout.strip() == credential.token and not result.stderr)
    rejected = subprocess.run([sys.executable, str(client), "--socket", str(socket), "run",
        "--repository", denied, "--", gh, "auth", "token", "--hostname", "github.com"],
        text=True, capture_output=True, timeout=15)
    check("other box repository is refused before gh starts", rejected.returncode == 1
          and not rejected.stdout and "denied" in rejected.stderr)
    helper = "!" + shlex.join([sys.executable, str(client), "--socket", str(socket), "git"])
    result = subprocess.run([git, "-c", "credential.helper=", "-c", "credential.helper=" + helper,
        "-c", "credential.useHttpPath=true", "credential", "fill"],
        input=f"protocol=https\nhost=github.com\npath={allowed}.git\n\n",
        env={**os.environ, "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null",
             "GIT_TERMINAL_PROMPT": "0"}, text=True, capture_output=True, timeout=15)
    check("native Git obtains the same repository credential", result.returncode == 0
          and f"password={credential.token}\n" in result.stdout)
    marker = Path.home() / "credential-fixture-marker"
    if generation == "2":
        check("same box HOME survives rootfs rebuild", marker.read_text() == "persistent fixture\n")
    else:
        marker.write_text("persistent fixture\n")
    check("no token was written into HOME", all(credential.token.encode() not in path.read_bytes()
          for path in Path.home().rglob("*") if path.is_file()))
    print(json.dumps({"checks": checks, "token_digest": hashlib.sha256(credential.token.encode()).hexdigest()}))


if __name__ == "__main__":
    main()
