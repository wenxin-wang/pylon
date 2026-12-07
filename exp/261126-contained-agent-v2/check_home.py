"""Inside-only checks for home_init.py; all credentials and data are synthetic."""

import errno
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

sys.path.insert(0, str(Path.home()))
from session_client import Client


def run(binary, phase, hidden, sketchpad, pylon, credentials=""):
    home = Path.home()
    sketchpad, pylon = Path(sketchpad), Path(pylon)
    checks = []

    def check(name, condition):
        checks.append({"name": f"{phase}: {name}", "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    check("entry selects the requested repository", Path.cwd() == (sketchpad if phase == "first" else pylon))
    check("both clones keep their host paths with independent Git directories",
          all((path / ".git").is_dir() and not (path / ".git/objects/info/alternates").exists()
              for path in (sketchpad, pylon)))
    origin = subprocess.run(["git", "-C", str(sketchpad), "remote", "get-url", "origin"],
                            text=True, capture_output=True, check=True)
    check("origin uses the forge rather than the host source", origin.stdout.strip() == "https://example.invalid/sketchpad.git")
    # Exercise the actual nested Codex sandbox, not just executable discovery.
    sandbox = [binary, "sandbox", "-c", 'sandbox_mode="read-only"', "--"]
    search = subprocess.run([*sandbox, "/bin/sh", "-c",
        'rg --files "$1" && find "$1" -maxdepth 0', "search", str(sketchpad)],
        text=True, capture_output=True, timeout=30)
    if search.returncode:
        sys.stderr.write(search.stdout + search.stderr)
    check("native Codex sandbox runs repository searches", search.returncode == 0
          and "settings.scm" in search.stdout and not search.stderr)
    forbidden = home / ".codex/pylon-sandbox-forbidden"
    write = subprocess.run([*sandbox, sys.executable, "-I", "-c",
        "from pathlib import Path; import sys; Path(sys.argv[1]).touch()", str(forbidden)],
        text=True, capture_output=True, timeout=30)
    if write.returncode != 1:
        sys.stderr.write(write.stdout + write.stderr)
    check("read-only Codex sandbox rejects HOME writes", write.returncode == 1
          and "Read-only file system" in write.stderr and not forbidden.exists())
    if phase == "first":
        check("clone imports committed content without host working files",
              (sketchpad / "settings.scm").read_text() == "committed sketchpad fixture\n"
              and not (sketchpad / "host-only.txt").exists())
        (sketchpad / "settings.scm").write_text("session sketchpad edit\n")
        (pylon / ".pylon-home-init-edit").write_text("session pylon edit\n")
    else:
        check("edits in both repositories survive rootfs replacement",
              (sketchpad / "settings.scm").read_text() == "session sketchpad edit\n"
              and (pylon / ".pylon-home-init-edit").read_text() == "session pylon edit\n")
    check("host credential and proxy environment is absent", not any(name in os.environ for name in
        ("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GH_TOKEN", "HTTPS_PROXY", "CODEX_AUTH_TOKEN")))
    if credentials:
        client = shutil.which("pylon")
        gh = shutil.which("gh")
        check("explicit GitHub client and native gh are available", bool(client and gh))
        check("entry supplies a temporary login directory", os.environ.get("GH_CONFIG_DIR") == "/tmp/pylon-gh")
        token_command = [gh, "auth", "token", "--hostname", "github.com"]
        result = subprocess.run(token_command, text=True, capture_output=True, timeout=15)
        check("rebuilding starts without the previous runtime login", result.returncode != 0)
        request = [client, "github-credentials", "acquire", "--repository", "fixture-owner/one"]
        result = subprocess.run(request, text=True, capture_output=True, timeout=15)
        check("acquisition succeeds without printing the token", result.returncode == 0
              and "synthetic-box-token" not in result.stdout + result.stderr)
        first = subprocess.run(token_command, text=True, capture_output=True, timeout=15)
        second = subprocess.run(token_command, text=True, capture_output=True, timeout=15)
        check("independent native gh commands reuse the acquired login",
              first.returncode == second.returncode == 0
              and first.stdout.strip() == second.stdout.strip() == "synthetic-box-token")
        result = subprocess.run([*sandbox, *request], text=True, capture_output=True, timeout=30)
        check("read-only network-disabled Codex sandbox refuses acquisition",
              result.returncode == 1 and not result.stdout
              and any(code in result.stderr for code in ("broker_unavailable_or_invalid", "login_cleanup_failed")))
        # The outer fixture stays offline; only this test command can use its
        # socket and temporary login directory inside the nested command sandbox.
        allowed = [binary, "sandbox", "-c", 'sandbox_mode="workspace-write"',
                   "-c", "sandbox_workspace_write.network_access=true", "--"]
        result = subprocess.run([*allowed, *request], text=True, capture_output=True, timeout=30)
        if result.returncode:
            sys.stderr.write(result.stderr)
        check("network-enabled Codex sandbox acquires a reusable login",
              result.returncode == 0 and "synthetic-box-token" not in result.stdout + result.stderr)
        result = subprocess.run([*sandbox, *token_command], text=True, capture_output=True, timeout=30)
        check("native gh reads the login from a later sandboxed command", result.returncode == 0
              and result.stdout.strip() == "synthetic-box-token")
        result = subprocess.run([client, "github-credentials", "acquire", "--repository", "other/repo"],
                                text=True, capture_output=True, timeout=15)
        check("unapproved acquisition fails and clears the previous login",
              result.returncode == 1 and not result.stdout and "denied" in result.stderr
              and subprocess.run(token_command, capture_output=True).returncode != 0)
        try:
            Path("/run/box-credentials/forbidden").touch()
        except OSError as error:
            check("box cannot replace files in the host socket directory", error.errno == errno.EROFS)
        else:
            check("box cannot replace files in the host socket directory", False)
    check("host source and unselected material are absent", not Path(hidden).exists()
          and not (home / ".agents/skills/not-selected").exists()
          and not (home / ".agents/skills/approved-fixture/.git").exists())
    preferences = home / ".codex/AGENTS.md"
    check("both tools resolve the explicit preferences", preferences.read_text().strip() == f"fixture preferences {phase}"
          and (home / ".claude/CLAUDE.md").read_text() == preferences.read_text())
    check("internal skill link still resolves", (home / ".agents/skills/approved-fixture/linked.txt").read_text() == "fixture data")
    try:
        preferences.write_text("attempted box write")
    except OSError as error:
        check("agent policy mount rejects box writes", error.errno == errno.EROFS)
    else:
        check("agent policy mount rejects box writes", False)
    index = subprocess.run([sys.executable, str(home / ".agents/skills/workshop/scripts/llm_wiki_index.py")],
                           cwd=pylon, text=True, capture_output=True, check=True)
    check("canonical workshop path runs the real index script", "llm-wiki index:" in index.stdout)
    check("each entry discards old tmp", not Path("/tmp/pylon-first-use-marker").exists())
    Path("/tmp/pylon-first-use-marker").touch()
    notes = home / ".local/state/agents/fixture.txt"
    if phase == "first":
        notes.write_text("explicit shared notes")
        login = subprocess.run([binary, "login", "--with-api-key"], input="sk-pylon-synthetic-not-a-real-key\n",
                               text=True, capture_output=True)
        check("native Codex accepts a synthetic key on stdin", login.returncode == 0)
        with (home / ".codex/config.toml").open("a") as config:
            config.write("\n# session-owned fixture edit\n")
    else:
        check("explicit shared notes survive", notes.read_text() == "explicit shared notes")
        check("session-owned config survives", "session-owned fixture edit" in (home / ".codex/config.toml").read_text())
    status = subprocess.run([binary, "login", "status"], text=True, capture_output=True)
    check("native Codex reads its own persistent file auth", status.returncode == 0)
    check("file auth is readable by same-user scripts", "sk-pylon-synthetic-not-a-real-key" in (home / ".codex/auth.json").read_text())
    directory = home / f"codex-check-{phase}"
    directory.mkdir()
    client = Client(binary, directory, "http://127.0.0.1:9/v1", project=pylon)
    try:
        client.call("initialize", {"clientInfo": {"name": "pylon_home_init", "version": "1"},
            "capabilities": {"experimentalApi": True}})
        client.send({"method": "initialized"})
        data = client.call("skills/list", {"cwds": [str(pylon)], "forceReload": True})["data"][0]
        skills = {row["name"]: row for row in data["skills"]}
        check("real Codex discovers only selected user skills", not data["errors"]
              and "workshop" in skills and "approved-fixture" in skills and "not-selected" not in skills)
        check("real Codex sees current agent policy snapshot", skills["approved-fixture"]["description"] == f"fixture {phase}")
        check("init does not trust project hooks", client.hooks() == [])
    finally:
        client.close()
    check("inspection does not add project or hook trust", "trust_level" not in (home / ".codex/config.toml").read_text()
          and "trusted_hash" not in (home / ".codex/config.toml").read_text())
    print(json.dumps(checks))


if __name__ == "__main__":
    run(*sys.argv[1:])
