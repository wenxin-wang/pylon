"""Probe real Codex config, hook trust and sessions across disposable box rebuilds.

Reuses #63's rootfs, mounts and cleanup. The model transport is a loopback fixture;
no host Codex config, login credentials or external model service is used.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import sqlite3
import sys
import tempfile
import traceback

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "home-ssh-box_20261203"))
from run import Probe


class CodexProbe(Probe):
    def run_codex(self, binary, index_script):
        self.report["scope"] = "real Codex client; deterministic loopback model fixture; disposable HOME"
        self.report["codex"] = self.command([binary, "--version"]).stdout.strip()
        self.report["runtime"] = self.command([self.runtime, "--version"]).stdout.strip()
        self.report["inputs"] = {"project_config_sha256": hashlib.sha256(
            (Path(__file__).resolve().parents[2] / ".codex/config.toml").read_bytes()).hexdigest(),
            "index_script_sha256": hashlib.sha256(index_script.read_bytes()).hexdigest()}
        self.env["PATH"] += os.pathsep + str(Path(shutil.which("git")).resolve().parent)
        if shutil.which("bwrap"):
            self.env["PATH"] += os.pathsep + str(Path(shutil.which("bwrap")).resolve().parent)
        if self.backend == "podman":
            self.podman = self.podman_command(self.root)
            info = self.command(self.podman + ["info", "--format=json"])
            if not json.loads(info.stdout)["host"]["security"]["rootless"]:
                raise RuntimeError("run as an ordinary host user, not root")
            self.podman_ready = True
            for previous in self.previous:
                self.recover_previous(previous)
        agent_dir = self.root / "socket-fixture"
        agent_dir.mkdir()
        trust = self.root / "trust-fixture"
        trust.mkdir()
        # This experiment exercises no SSH. Reuse the mounts without loading keys.
        for name in ("a", "b"):
            home = self.root / f"home-{name}"
            home.mkdir(mode=0o700)
            (home / ".codex").mkdir()
            (home / ".codex/config.toml").write_text(
                'model = "pylon-fixture"\nmodel_provider = "fixture"\n'
                '[model_providers.fixture]\nname = "Local deterministic fixture"\n'
                'base_url = "http://127.0.0.1:9/v1"\nwire_api = "responses"\n'
                '[analytics]\nenabled = false\n[feedback]\nenabled = false\n')
            project = home / "project"
            (project / ".codex").mkdir(parents=True)
            self.command([shutil.which("git"), "init", "--quiet", str(project)])
            shutil.copyfile(Path(__file__).resolve().parents[2] / ".codex/config.toml",
                            project / ".codex/config.toml")
            (project / "llm-wiki").mkdir()
            for page in (Path(__file__).resolve().parents[2] / "llm-wiki").glob("*.md"):
                shutil.copyfile(page, project / "llm-wiki" / page.name)
            target = home / ".agents/skills/workshop/scripts/llm_wiki_index.py"
            target.parent.mkdir(parents=True)
            shutil.copyfile(index_script, target)
            shutil.copyfile(Path(__file__).with_name("session.py"), home / "probe-session.py")

        def session(name, generation, phase, prior_thread=None):
            box = self.box(name, generation, agent_dir / "agent.sock", trust)
            try:
                response = self.rpc(box, "run", argv=[self.python, "-I",
                    str(self.home / "probe-session.py"), str(binary), phase,
                    *([prior_thread] if prior_thread else [])], timeout=60)
                checks = self.root / f"home-{name}" / "probe-logs" / phase / "checks.json"
                if checks.exists():
                    for row in json.loads(checks.read_text()):
                        self.check(f"{phase}: {row['name']}", row["passed"])
                if response["returncode"] != 0:
                    raise RuntimeError(f"Codex fixture failed: {response['stderr']}")
            finally:
                self.close_box(box)

        try:
            session("a", 1, "first")
            state = json.loads((self.root / "home-a/probe-state.json").read_text())
            if self.backend == "bwrap":
                shutil.rmtree(self.root / "rootfs-a-1")
            else:
                self.command(self.podman + ["unshare", self.tools["rm"], "-rf", "--",
                                           self.root / "rootfs-a-1"])
            self.check("first rootfs is removed before rebuilding", not (self.root / "rootfs-a-1").exists())
            session("a", 2, "rebuilt")
            databases = sorted((self.root / "home-a/.codex").glob("*.sqlite"))
            self.check("Codex created real SQLite databases in persistent HOME", bool(databases))
            self.report["sqlite_databases"] = [path.name for path in databases]
            found_thread = False
            for path in databases:
                with sqlite3.connect(path.as_uri() + "?mode=ro", uri=True) as connection:
                    self.check(f"rebuilt Codex database {path.name} passes integrity check",
                               connection.execute("pragma integrity_check").fetchall() == [("ok",)])
                    tables = {row[0] for row in connection.execute("select name from sqlite_master where type='table'")}
                    if "threads" in tables:
                        found_thread |= connection.execute("select 1 from threads where id=?",
                                                           (state["thread_id"],)).fetchone() == (1,)
            self.check("Codex database retains the original session", found_thread)
            session("b", 1, "other", state["thread_id"])
        finally:
            for name in ("a", "b"):
                logs = self.root / f"home-{name}" / "probe-logs"
                if logs.exists():
                    shutil.copytree(logs, self.output / f"box-{name}-codex")
        for path in self.output.glob("box-*-codex/*/requests.jsonl"):
            requests = [json.loads(line) for line in path.read_text().splitlines()]
            self.check(f"{path.parent.name}: model requests use fixture without credentials",
                       bool(requests) and all(row["path"] == "/v1/responses"
                       and not row["authorization_present"] for row in requests))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=("bwrap", "podman"), required=True)
    parser.add_argument("--codex", type=Path, required=True, help="native Codex ELF binary in /gnu/store")
    parser.add_argument("--index-script", type=Path,
        default=Path.home() / ".agents/skills/workshop/scripts/llm_wiki_index.py")
    parser.add_argument("--podman", default=shutil.which("podman"))
    parser.add_argument("--cleanup-previous", type=Path, action="append", default=[])
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.cleanup_previous and args.backend != "podman":
        parser.error("--cleanup-previous requires --backend podman")
    binary = args.codex.resolve()
    try:
        with binary.open("rb") as stream:
            native = stream.read(4) == b"\x7fELF"
    except OSError as error:
        parser.error(str(error))
    if not str(binary).startswith("/gnu/store/") or not native:
        parser.error("--codex must be a native /gnu/store binary, not a host wrapper")
    if not shutil.which("git"):
        parser.error("git is required to initialize the disposable project")
    if not args.index_script.is_file():
        parser.error("workshop index script missing; provide --index-script FILE")
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    temporary = Path(tempfile.mkdtemp(prefix="pylon-box-"))
    probe = None
    report = {"status": "running", "backend": args.backend, "checks": []}
    passed = False
    try:
        probe = CodexProbe(output, temporary, args.backend, args.podman, previous=args.cleanup_previous)
        report = probe.report
        probe.run_codex(binary, args.index_script.resolve())
        passed = True
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
    finally:
        report["checks_status"] = "passed" if passed else "failed"
        try:
            if probe:
                probe.close()
            if temporary.exists():
                shutil.rmtree(temporary)
            report["cleanup"] = {"status": "passed"}
        except Exception:
            (output / "cleanup-failure.log").write_text(traceback.format_exc())
            report["cleanup"] = {"status": "failed", "temporary_directory": str(temporary)}
        report["status"] = "passed" if passed and report["cleanup"]["status"] == "passed" else "failed"
        (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": report["status"], "checks": len(report["checks"]),
                      "report": str(output / "report.json")}))
    return 0 if report["status"] == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
