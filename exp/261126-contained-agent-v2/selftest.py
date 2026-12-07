"""Exercise first-use initialization and real Codex discovery without network."""

import argparse
from contextlib import ExitStack
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import traceback
import time
from unittest.mock import patch

from home_init import config_seed, enter, native, prepare
from legacy_policy_fixture import legacy_policy_fixture


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=("bwrap", "podman"), required=True)
    parser.add_argument("--codex", type=Path, required=True)
    parser.add_argument("--podman", default=shutil.which("podman"))
    parser.add_argument("--workshop", type=Path, default=Path.home() / ".agents/skills/workshop")
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--legacy-layout", action="store_true", help="check persisted format 2 HOME compatibility")
    parser.add_argument("--github-credentials", action="store_true", help="test maintained client with a synthetic per-box socket")
    parser.add_argument("--gh", type=Path, help="native gh ELF for credential integration")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    checks = []

    def check(name, condition):
        checks.append({"name": name, "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    try:
        with tempfile.TemporaryDirectory(prefix=".pylon-init-inputs-", dir=Path.home()) as temporary, ExitStack() as stack:
            inputs = Path(temporary)
            git = native(shutil.which("git"))
            git_environment = {"PATH": str(git.parent), "HOME": str(inputs), "LC_ALL": "C",
                               "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null"}

            def run_git(*arguments):
                result = subprocess.run([str(git), *map(str, arguments)], env=git_environment,
                                        capture_output=True, text=True, timeout=60)
                if result.returncode:
                    raise RuntimeError(f"git {arguments}: {result.returncode}\n{result.stdout}\n{result.stderr}")
                return result

            # Synthetic sketchpad source: no access to the real repository or
            # system configuration. The pylon clone supplies the real wiki/hooks.
            sketchpad = inputs / "src/sketchpad"
            sketchpad.mkdir(parents=True)
            run_git("init", "-b", "main", sketchpad)
            (sketchpad / "settings.scm").write_text("committed sketchpad fixture\n")
            run_git("-C", sketchpad, "add", "settings.scm")
            run_git("-C", sketchpad, "-c", "user.name=Pylon fixture", "-c",
                    "user.email=fixture@example.invalid", "commit", "-m", "Synthetic system config")
            run_git("-C", sketchpad, "remote", "add", "origin", "https://example.invalid/sketchpad.git")
            (sketchpad / "settings.scm").write_text("uncommitted host fixture\n")
            (sketchpad / "host-only.txt").write_text("untracked host fixture\n")
            skill = inputs / "approved-fixture"
            skill.mkdir()
            (skill / "SKILL.md").write_text("---\nname: approved-fixture\ndescription: fixture first\n---\nFixture only.\n")
            (skill / "data.txt").write_text("fixture data")
            (skill / "linked.txt").symlink_to("data.txt")
            (skill / ".git").mkdir()
            (skill / ".git/unselected").write_text("not agent policy data")
            hidden = inputs / "not-selected"
            hidden.write_text("unselected synthetic material")
            preferences = inputs / "preferences.md"
            preferences.write_text("fixture preferences first\n")
            seed = inputs / "config.toml"
            seed.write_text('model = "pylon-fixture"\nmodel_provider = "fixture"\n'
                '[model_providers.fixture]\nname = "Offline fixture"\n'
                'base_url = "http://127.0.0.1:9/v1"\nwire_api = "responses"\n')
            state = output / "fixture"
            repository = Path(__file__).resolve().parents[2]
            repositories = [sketchpad, repository]
            prepare(state, repositories, preferences=preferences,
                    skills=[("approved-fixture", skill), ("workshop", args.workshop)], config=seed)
            policy = state / "agent-policy"
            check("new initialization uses agent policy paths", policy.is_dir()
                  and json.loads((state / "fixture.json").read_text())["format"] == 4
                  and os.readlink(state / "home/.codex/AGENTS.md") == "/run/box-agent-policy/preferences.md")
            if args.legacy_layout:
                policy, _, _ = legacy_policy_fixture(state)
            for label, url in (("local path", str(sketchpad)), ("file URL", sketchpad.as_uri()),
                               ("missing origin", None)):
                if url is None:
                    run_git("-C", sketchpad, "remote", "remove", "origin")
                else:
                    run_git("-C", sketchpad, "remote", "set-url", "origin", url)
                local_state = output / "local-origin"
                prepare(local_state, [sketchpad])
                clone = local_state / "home" / sketchpad.relative_to(Path.home())
                check(f"{label} does not leave a self-referencing origin",
                      run_git("-C", clone, "remote").stdout.strip() == "")
                shutil.rmtree(local_state)
            run_git("-C", sketchpad, "remote", "add", "origin", "https://example.invalid/sketchpad.git")
            for label, paths in (
                    ("duplicate targets", [sketchpad, sketchpad]),
                    ("nested targets", [sketchpad, sketchpad / "nested"]),
                    ("configuration target", [Path.home() / ".codex"]),
                    ("outside-HOME target", [Path("/tmp/pylon-outside-home")])):
                rejected = output / "rejected-paths"
                try:
                    prepare(rejected, paths)
                except ValueError:
                    check(f"refuses {label} without creating state", not rejected.exists())
                else:
                    check(f"refuses {label} without creating state", False)
            try:
                prepare(output / "partial", [sketchpad, inputs / "missing-repository"])
            except FileNotFoundError:
                check("second clone failure removes the entire partial HOME", not (output / "partial").exists())
            else:
                check("second clone failure removes the entire partial HOME", False)
            for label, source in (
                    ("project trust", '[projects."/tmp"]\ntrust_level="trusted"'),
                    ("hook trust", '[hooks.state.fixture]\ntrusted_hash="fake"'),
                    ("inline token", '[model_providers.foo]\nexperimental_bearer_token="fake"'),
                    ("URL credentials", '[model_providers.foo]\nbase_url="https://user:secret@example.invalid/v1"'),
                    ("host keyring", 'cli_auth_credentials_store="keyring"')):
                seed.write_text(source)
                try:
                    config_seed(seed)
                except ValueError:
                    check(f"seed refuses {label}", True)
                else:
                    check(f"seed refuses {label}", False)
            (skill / "escape").symlink_to(hidden)
            try:
                prepare(output / "rejected", repositories, skills=[("fixture", skill)])
            except ValueError:
                check("external skill link fails without leaving partial HOME", not (output / "rejected").exists())
            else:
                check("external skill link fails without leaving partial HOME", False)
            shared_notes = inputs / "notes"
            shared_notes.mkdir()
            credentials = None
            if args.github_credentials:
                sys.path.insert(0, str(repository / "src/python"))
                from pylon.github_credentials import Broker, Credential, Policy, Route, serve
                credentials = inputs / "credentials"
                credentials.mkdir(mode=0o700)
                route = Route("fixture-owner/one", "development", "fixture", (("pull_requests", "write"),))
                grants = Policy({"a": frozenset((route.repository,))}, (route,), "")
                broker = Broker(lambda: grants, lambda route: Credential("synthetic-box-token", time.time() + 3600))
                stack.enter_context(serve(broker, "a", credentials / "credentials.sock"))
            for name in ("check_home.py",):
                shutil.copyfile(Path(__file__).with_name(name), state / "home" / name)
            shutil.copyfile(repository / "exp/codex-home_20261203/session.py", state / "home/session_client.py")
            for phase in ("first", "rebuilt"):
                if phase == "rebuilt":
                    (policy / "preferences.md").write_text("fixture preferences rebuilt\n")
                    path = policy / "skills/approved-fixture/SKILL.md"
                    path.write_text(path.read_text().replace("fixture first", "fixture rebuilt"))
                with patch.dict(os.environ, {name: "synthetic-host-only" for name in
                        ("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GH_TOKEN", "HTTPS_PROXY", "CODEX_AUTH_TOKEN")}):
                    result = enter(state, args.backend, args.codex,
                        ["-I", str(Path.home() / "check_home.py"), str(args.codex), phase,
                         str(hidden), str(sketchpad), str(repository),
                         "credentials" if args.github_credentials else ""],
                        podman=args.podman, program=Path(sys.executable), notes=shared_notes, capture=True,
                        directory=repository if phase == "rebuilt" else None, github_credentials=credentials, gh=args.gh)
                (output / f"{phase}.stdout").write_text(result.stdout)
                (output / f"{phase}.stderr").write_text(result.stderr)
                check(f"{phase}: inside checks finish successfully", result.returncode == 0)
                checks.extend(json.loads(result.stdout))
            check("runtime cleanup retains shared notes", (shared_notes / "fixture.txt").read_text() == "explicit shared notes")
            check("box edits leave both host sources unchanged",
                  (sketchpad / "settings.scm").read_text() == "uncommitted host fixture\n"
                  and (sketchpad / "host-only.txt").read_text() == "untracked host fixture\n"
                  and not (repository / ".pylon-home-init-edit").exists())
            try:
                enter(state, args.backend, args.codex, [], directory=Path.home() / "unselected")
            except ValueError:
                check("entry refuses directories outside the selected repositories", True)
            else:
                check("entry refuses directories outside the selected repositories", False)
            reports = [json.loads(path.read_text()) for path in (state / "runs").glob("*/report.json")]
            check("both disposable runtimes finish cleanup", len(reports) == 2
                  and all(row.get("cleanup", {}).get("status") == "passed" for row in reports))
            config = state / "home/.codex/config.toml"
            before = hashlib.sha256(config.read_bytes()).hexdigest()
            try:
                prepare(state, repositories)
            except FileExistsError:
                check("repeat init refuses and preserves session-owned config", hashlib.sha256(config.read_bytes()).hexdigest() == before)
            else:
                check("repeat init refuses and preserves session-owned config", False)
            # This selftest has synthetic auth only. Interactive use retains the
            # directory until the human explicitly removes it.
            shutil.rmtree(state)
            check("synthetic first-use state is removed after checks", not state.exists())
        status = "passed"
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
        status = "failed"
    report = {"status": status, "backend": args.backend, "checks": checks,
              "layout": "legacy" if args.legacy_layout else "agent-policy",
              "scope": "offline initialization/discovery; synthetic credentials; no human trust or login"}
    (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": status, "checks": len(checks), "report": str(output / "report.json")}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
