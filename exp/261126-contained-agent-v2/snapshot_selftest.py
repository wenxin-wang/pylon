"""Exercise fixed-selection snapshot publication and local skill installs offline."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time
import traceback
from unittest.mock import patch

from home_init import enter, native, prepare
from agent_policy_snapshots import current_generation, locked, prune, publish
from legacy_policy_fixture import legacy_policy_fixture


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=("bwrap", "podman"), required=True)
    parser.add_argument("--codex", type=Path, required=True)
    parser.add_argument("--podman", default=shutil.which("podman"))
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--legacy-layout", action="store_true", help="check persisted format 3 HOME compatibility")
    args = parser.parse_args()
    os.umask(0o077)
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    checks = []

    def check(name, condition):
        checks.append({"name": name, "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    try:
        binary = native(args.codex)
        dependency = native(shutil.which("printf"))
        version = subprocess.run([str(binary), "--no-daemon", "--version"],
                                 text=True, capture_output=True, check=True).stdout.strip()
        with tempfile.TemporaryDirectory(prefix=".pylon-snapshot-inputs-", dir=Path.home()) as temporary:
            inputs = Path(temporary)
            repository = inputs / "project"
            repository.mkdir()
            git = native(shutil.which("git"))
            environment = {"PATH": str(git.parent), "HOME": str(inputs), "LC_ALL": "C",
                           "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null"}
            for arguments in (("init", "-b", "main"), ("-c", "user.name=Fixture", "-c",
                              "user.email=fixture@example.invalid", "commit", "--allow-empty", "-m", "Fixture")):
                result = subprocess.run([str(git), *arguments], cwd=repository, env=environment,
                                        text=True, capture_output=True, timeout=30)
                if result.returncode:
                    raise RuntimeError(result.stdout + result.stderr)
            sources = []
            for label in ("one", "two"):
                source = inputs / label
                source.mkdir()
                skill = source / "skill"
                skill.mkdir()
                (skill / "SKILL.md").write_text(f"---\nname: approved-fixture\ndescription: snapshot {label}\n---\nFixture.\n")
                (skill / "data.txt").write_text("fixture data\n")
                (skill / "linked.txt").symlink_to("data.txt")
                (skill / ".git").mkdir()
                (skill / ".git/unselected").write_text("not exported\n")
                preferences = source / "preferences.md"
                preferences.write_text(f"preferences {label}\n")
                sources.append((skill, preferences))
            first, second = sources
            seed = inputs / "config.toml"
            seed.write_text('model = "pylon-fixture"\nmodel_provider = "fixture"\n'
                '[model_providers.fixture]\nname = "Offline fixture"\n'
                'base_url = "http://127.0.0.1:9/v1"\nwire_api = "responses"\n')
            state = output / "fixture"
            # Snapshot checks do not need model credentials from the real host.
            box_config = inputs / "box.toml"
            box_config.write_text('[codex]\nauth = "login"\n')

            def cli(label, *arguments):
                command = [sys.executable, str(Path(__file__).with_name("home_init.py")),
                           "--state", str(state), *map(str, arguments)]
                result = subprocess.run(command, text=True, capture_output=True, timeout=30)
                (output / f"{label}.stdout").write_text(result.stdout)
                (output / f"{label}.stderr").write_text(result.stderr)
                if result.returncode:
                    raise RuntimeError(result.stdout + result.stderr)
                return json.loads(result.stdout)

            initialized = cli("cli-init", "init", "--repository", repository, "--preferences", first[1],
                "--skill", f"approved-fixture={first[0]}", "--codex-config", seed,
                "--agent-policy-snapshots", "--source-revision", "synthetic-one", "--box-config", box_config)
            check("CLI creates the opt-in snapshot layout", initialized["status"] == "initialized"
                  and json.loads((state / "fixture.json").read_text())["format"] == 5
                  and os.readlink(state / "home/.codex/AGENTS.md") == "/run/box-agent-policy/current/preferences.md")
            policy = state / "agent-policy"
            policy_lock = state / "agent-policy.lock"
            staging_prefix = ".agent-policy-building-"
            if args.legacy_layout:
                policy, policy_lock, staging_prefix = legacy_policy_fixture(state)
            original = current_generation(policy)
            home = state / "home"
            client_source = Path(__file__).resolve().parents[1] / "codex-home_20261203/session.py"

            def worker(fixture, phase):
                target = fixture / "home"
                shutil.copyfile(Path(__file__).with_name("check_snapshots.py"), target / "check_snapshots.py")
                shutil.copyfile(client_source, target / "session_client.py")
                result = enter(fixture, args.backend, binary,
                    ["-I", str(Path.home() / "check_snapshots.py"), str(binary), str(dependency), phase],
                    podman=args.podman, program=Path(sys.executable), capture=True, timeout=35)
                (output / f"{phase}.stdout").write_text(result.stdout)
                (output / f"{phase}.stderr").write_text(result.stderr)
                logs = target / f"snapshot-codex-{phase}"
                if logs.is_dir():
                    shutil.copytree(logs, output / f"codex-{phase}")
                if result.returncode:
                    raise RuntimeError(f"{phase} worker exited {result.returncode}: {result.stderr}")
                return json.loads(result.stdout)

            with ThreadPoolExecutor(max_workers=1) as executor:
                future = executor.submit(worker, state, "live")
                try:
                    deadline = time.monotonic() + 20
                    while not (home / ".snapshot-ready").exists():
                        if future.done():
                            future.result()
                            raise RuntimeError("worker exited before the publication check")
                        if time.monotonic() > deadline:
                            raise TimeoutError("worker did not become ready")
                        time.sleep(0.05)
                    try:
                        prune(state)
                    except BlockingIOError:
                        check("pruning refuses a running fixture entry", True)
                    else:
                        check("pruning refuses a running fixture entry", False)
                    published = cli("cli-update", "update-agent-policy", "--preferences", second[1],
                        "--skill", f"approved-fixture={second[0]}",
                        "--source-revision", "synthetic-two")["generation"]
                    check("publisher selects the new generation", current_generation(policy) == published
                          and published != original)
                finally:
                    (home / ".snapshot-continue").touch()
                checks.extend(future.result())

            def refused(label, operation, exception=(ValueError, OSError)):
                before = current_generation(policy)
                try:
                    operation()
                except exception:
                    check(label, current_generation(policy) == before)
                else:
                    check(label, False)

            update = lambda: publish(state, [("approved-fixture", second[0])], second[1], "synthetic-retry")
            for label, target in (("external link", inputs / "private-synthetic"),
                                  ("link to an excluded file", second[0] / ".git/unselected"),
                                  ("broken link", second[0] / "missing")):
                if label == "external link":
                    target.write_text("synthetic unselected data\n")
                link = second[0] / "bad-link"
                link.symlink_to(target)
                try:
                    refused(f"{label} leaves the previous snapshot selected", update)
                    check(f"{label} removes incomplete staging directories",
                          not list(state.glob(staging_prefix + "*")))
                finally:
                    link.unlink()
            with patch("agent_policy_snapshots.os.replace", side_effect=OSError("synthetic interrupted publication")):
                refused("failure before current replacement retains the old generation", update)
            check("failed replacement removes the temporary current link",
                  not list(policy.glob(".current-*")))
            with locked(policy_lock):
                refused("overlapping publisher reports busy without changing current", update, BlockingIOError)
            refused("changing the export selection is explicitly refused",
                    lambda: publish(state, [], second[1], "revocation-not-implemented"), ValueError)
            managed = home / ".agents/skills/approved-fixture"
            target = os.readlink(managed)
            managed.unlink()
            managed.mkdir()
            (managed / "local.txt").write_text("local conflict must survive\n")
            refused("a local replacement blocks publication", update, ValueError)
            check("a conflicting local directory is not overwritten",
                  (managed / "local.txt").read_text() == "local conflict must survive\n")
            shutil.rmtree(managed)
            managed.symlink_to(target)
            local_hash = hashlib.sha256((home / ".agents/skills/local-fixture/SKILL.md").read_bytes()).hexdigest()
            config_hash = hashlib.sha256((home / ".codex/config.toml").read_bytes()).hexdigest()
            update()
            check("successful retry preserves local skill and session configuration",
                  hashlib.sha256((home / ".agents/skills/local-fixture/SKILL.md").read_bytes()).hexdigest() == local_hash
                  and hashlib.sha256((home / ".codex/config.toml").read_bytes()).hexdigest() == config_hash)
            abandoned = state / (staging_prefix + "a" * 32)
            abandoned.mkdir()
            (abandoned / "partial").write_text("synthetic interrupted export\n")
            dangling = policy / (".current-" + "b" * 32)
            dangling.symlink_to("versions/" + "c" * 32)
            removed = cli("cli-prune", "prune-agent-policy")["removed"]
            check("stopped fixture pruning retains only the selected complete version", bool(removed)
                  and len(list((policy / "versions").iterdir())) == 1)
            check("pruning removes abandoned partial export and pointer entries",
                  not abandoned.exists() and not dangling.is_symlink())
            checks.extend(worker(state, "rebuilt"))
            other = output / "other"
            prepare(other, [repository], preferences=second[1], skills=[("approved-fixture", second[0])],
                    config=seed, agent_policy_snapshots=True, box_config=box_config)
            if args.legacy_layout:
                legacy_policy_fixture(other)
            checks.extend(worker(other, "other"))
            legacy = output / "legacy"
            prepare(legacy, [repository], box_config=box_config)
            if args.legacy_layout:
                legacy_policy_fixture(legacy)
            refused("snapshot update refuses a non-snapshot layout and preserves current",
                    lambda: publish(legacy, [], None, "legacy"), ValueError)
            reports = [json.loads(path.read_text()) for fixture in (state, other)
                       for path in (fixture / "runs").glob("*/report.json")]
            (output / "runtime-reports.json").write_text(json.dumps(reports, indent=2) + "\n")
            check("all disposable runtimes complete cleanup", len(reports) == 3
                  and all(row.get("cleanup", {}).get("status") == "passed" for row in reports))
            for fixture in (state, other, legacy):
                shutil.rmtree(fixture)
            check("all synthetic HOME states are removed after success",
                  all(not fixture.exists() for fixture in (state, other, legacy)))
        status = "passed"
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
        status = "failed"
    report = {"status": status, "backend": args.backend, "codex": str(args.codex),
              "layout": "legacy" if args.legacy_layout else "agent-policy",
              "version": version if "version" in locals() else None, "checks": checks,
              "scope": "offline fixed-selection publishing; explicit skills reload; copied Guix ELF; no model or login"}
    (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": status, "checks": len(checks), "report": str(output / "report.json")}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
