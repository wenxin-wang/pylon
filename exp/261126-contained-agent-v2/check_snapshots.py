"""Inside-only snapshot and local skill checks; no model or authentication."""

import errno
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import time

sys.path.insert(0, str(Path.home()))
from session_client import Client


def run(binary, dependency, phase):
    home = Path.home()
    checks = []

    def check(name, condition):
        checks.append({"name": f"{phase}: {name}", "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    def inventory(client):
        data = client.call("skills/list", {"cwds": [str(Path.cwd())], "forceReload": True})["data"][0]
        check("Codex skill inventory has no discovery errors", not data["errors"])
        return {item["name"]: item for item in data["skills"]}

    check("user skill directories are writable real directories", all(
        (home / directory).is_dir() and not (home / directory).is_symlink()
        and os.access(home / directory, os.W_OK)
        for directory in (".agents/skills", ".claude/skills")))
    preferences = home / ".codex/AGENTS.md"
    check("both preference entries resolve together", preferences.read_text()
          == (home / ".claude/CLAUDE.md").read_text())
    for path in (preferences, home / ".agents/skills/approved-fixture/SKILL.md"):
        try:
            path.write_text("attempted box write")
        except OSError as error:
            check(f"read-only export rejects write: {path.name}", error.errno == errno.EROFS)
        else:
            check(f"read-only export rejects write: {path.name}", False)
    log = home / f"snapshot-codex-{phase}"
    log.mkdir()
    client = Client(binary, log, "http://127.0.0.1:9/v1", project=Path.cwd())
    try:
        client.call("initialize", {"clientInfo": {"name": "pylon_snapshot_check", "version": "1"},
                                  "capabilities": {"experimentalApi": True}})
        client.send({"method": "initialized"})
        skills = inventory(client)
        check("Codex discovers the managed skill", "approved-fixture" in skills)
        if phase == "other":
            check("another HOME has neither local skill nor local binary",
                  "local-fixture" not in skills and shutil.which("fixture-printf") is None)
        else:
            if phase == "live":
                check("initial export has the first version", preferences.read_text() == "preferences one\n"
                      and skills["approved-fixture"]["description"] == "snapshot one")
                previous = preferences.resolve()
                local = home / ".agents/skills/local-fixture"
                local.mkdir()
                (local / "SKILL.md").write_text("---\nname: local-fixture\n"
                    "description: Run fixture-printf from the local user bin directory.\n---\n"
                    "Use `fixture-printf` to print the requested message.\n")
                (home / ".claude/skills/local-fixture").symlink_to(local)
                tools = home / ".local/bin"
                tools.mkdir(parents=True)
                shutil.copyfile(dependency, tools / "fixture-printf")
                (tools / "fixture-printf").chmod(0o700)
                with (home / ".codex/config.toml").open("a") as config:
                    config.write("\n# session-owned snapshot fixture\n")
                check("running Codex discovers the new local skill on explicit reload",
                      "local-fixture" in inventory(client))
                (home / ".snapshot-ready").touch()
                deadline = time.monotonic() + 20
                while not (home / ".snapshot-continue").exists():
                    if time.monotonic() > deadline:
                        raise TimeoutError("host publisher did not finish")
                    time.sleep(0.05)
                check("same mount resolves the second complete preference version",
                      preferences.read_text() == "preferences two\n" and preferences.resolve() != previous)
                check("old snapshot remains readable during the running entry",
                      previous.read_text() == "preferences one\n")
                check("same Codex process discovers the published skill on explicit reload",
                      inventory(client)["approved-fixture"]["description"] == "snapshot two")
            else:
                check("rebuilt rootfs retains local skill and session configuration",
                      "local-fixture" in skills and "session-owned snapshot fixture" in
                      (home / ".codex/config.toml").read_text())
            check("both tools resolve the same local skill", (home / ".claude/skills/local-fixture/SKILL.md")
                  .read_text() == (home / ".agents/skills/local-fixture/SKILL.md").read_text())
            result = subprocess.run(["fixture-printf", "local dependency works\n"],
                                    text=True, capture_output=True, timeout=10)
            check("local ELF dependency executes through PATH", result.returncode == 0
                  and result.stdout == "local dependency works\n" and not result.stderr)
        snapshot = Path("/run/box-instructions/current")
        manifest = json.loads((snapshot / "manifest.json").read_text())
        check("published files match the manifest hashes", all(
            os.readlink(snapshot / name) == row["link"] if "link" in row else
            hashlib.sha256((snapshot / name).read_bytes()).hexdigest() == row["sha256"]
            for name, row in manifest["files"].items()))
        check("skill internal link resolves and excluded source files are absent",
              (home / ".agents/skills/approved-fixture/linked.txt").read_text() == "fixture data\n"
              and not (snapshot / "skills/approved-fixture/.git").exists())
    finally:
        client.close()
    print(json.dumps(checks))


if __name__ == "__main__":
    run(*sys.argv[1:])
