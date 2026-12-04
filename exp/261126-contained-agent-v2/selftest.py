"""Exercise first-use initialization and real Codex discovery without network."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import sys
import tempfile
import traceback
from unittest.mock import patch

from home_init import config_seed, enter, prepare


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=("bwrap", "podman"), required=True)
    parser.add_argument("--codex", type=Path, required=True)
    parser.add_argument("--podman", default=shutil.which("podman"))
    parser.add_argument("--workshop", type=Path, default=Path.home() / ".agents/skills/workshop")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    checks = []

    def check(name, condition):
        checks.append({"name": name, "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    try:
        with tempfile.TemporaryDirectory(prefix="pylon-init-inputs-") as temporary:
            inputs = Path(temporary)
            skill = inputs / "approved-fixture"
            skill.mkdir()
            (skill / "SKILL.md").write_text("---\nname: approved-fixture\ndescription: fixture first\n---\nFixture only.\n")
            (skill / "data.txt").write_text("fixture data")
            (skill / "linked.txt").symlink_to("data.txt")
            (skill / ".git").mkdir()
            (skill / ".git/unselected").write_text("not instruction data")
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
            prepare(state, repository, preferences=preferences,
                    skills=[("approved-fixture", skill), ("workshop", args.workshop)], config=seed)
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
                prepare(output / "rejected", repository, skills=[("fixture", skill)])
            except ValueError:
                check("external skill link fails without leaving partial HOME", not (output / "rejected").exists())
            else:
                check("external skill link fails without leaving partial HOME", False)
            shared_notes = inputs / "notes"
            shared_notes.mkdir()
            for name in ("check_home.py",):
                shutil.copyfile(Path(__file__).with_name(name), state / "home" / name)
            shutil.copyfile(repository / "exp/codex-home_20261203/session.py", state / "home/session_client.py")
            for phase in ("first", "rebuilt"):
                if phase == "rebuilt":
                    (state / "instructions/preferences.md").write_text("fixture preferences rebuilt\n")
                    path = state / "instructions/skills/approved-fixture/SKILL.md"
                    path.write_text(path.read_text().replace("fixture first", "fixture rebuilt"))
                with patch.dict(os.environ, {name: "synthetic-host-only" for name in
                        ("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GH_TOKEN", "HTTPS_PROXY", "CODEX_AUTH_TOKEN")}):
                    result = enter(state, args.backend, args.codex,
                        ["-I", str(Path.home() / "check_home.py"), str(args.codex), phase, str(hidden)],
                        podman=args.podman, program=Path(sys.executable), notes=shared_notes, capture=True)
                (output / f"{phase}.stdout").write_text(result.stdout)
                (output / f"{phase}.stderr").write_text(result.stderr)
                check(f"{phase}: inside checks finish successfully", result.returncode == 0)
                checks.extend(json.loads(result.stdout))
            check("runtime cleanup retains shared notes", (shared_notes / "fixture.txt").read_text() == "explicit shared notes")
            reports = [json.loads(path.read_text()) for path in (state / "runs").glob("*/report.json")]
            check("both disposable runtimes finish cleanup", len(reports) == 2
                  and all(row.get("cleanup", {}).get("status") == "passed" for row in reports))
            config = state / "home/.codex/config.toml"
            before = hashlib.sha256(config.read_bytes()).hexdigest()
            try:
                prepare(state, repository)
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
              "scope": "offline initialization/discovery; synthetic credentials; no human trust or login"}
    (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": status, "checks": len(checks), "report": str(output / "report.json")}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
