"""Local checks only: these do not build or emulate a successful Guix artifact."""

import contextlib
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from types import SimpleNamespace
import unittest

from run import EXPERIMENT, INPUTS, export_source, run

HERE = Path(__file__).resolve().parent


class PrototypeChecks(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)

    def repository(self):
        repo = self.root / "repo"
        repo.mkdir()
        subprocess.run(["git", "init", "-q", str(repo)], check=True)
        for key, value in (("user.name", "Prototype Test"), ("user.email", "test@example.invalid")):
            subprocess.run(["git", "-C", str(repo), "config", key, value], check=True)
        source = repo / EXPERIMENT
        source.mkdir(parents=True)
        for name in INPUTS:
            shutil.copyfile(HERE / name, source / name)
        subprocess.run(["git", "-C", str(repo), "add", EXPERIMENT], check=True)
        subprocess.run(["git", "-C", str(repo), "-c", "commit.gpgsign=false", "commit", "-qm", "inputs"], check=True)
        return repo, source

    def test_export_ignores_dirty_and_untracked_files(self):
        repo, source = self.repository()
        original = (source / "task.py").read_bytes()
        (source / "task.py").write_text("raise RuntimeError('dirty worktree')\n")
        (source / "untracked-secret").write_text("test fixture only\n")
        first = self.root / "first"
        provenance = export_source(repo, "HEAD", first)
        second = self.root / "second"
        self.assertEqual(provenance, export_source(repo, provenance["commit"], second))
        self.assertEqual((first / "task.py").read_bytes(), original)
        self.assertEqual(set(p.name for p in first.iterdir()), {*INPUTS, "provenance.json"})
        for name in (*INPUTS, "provenance.json"):
            self.assertEqual((first / name).read_bytes(), (second / name).read_bytes())

    def test_python_entry_without_developer_environment(self):
        # A writable local fixture, deliberately not called a store artifact.
        artifact = self.root / "fixture"
        artifact.mkdir()
        for name in ("probe_support.py", "payload.txt"):
            shutil.copyfile(HERE / name, artifact / name)
        entry = artifact / "probe"
        entry.write_text(f"#!{sys.executable} -I\n" + (HERE / "task.py").read_text())
        entry.chmod(0o755)
        cat = shutil.which("cat")
        self.assertIsNotNone(cat)
        (artifact / "runtime.json").write_text(json.dumps({"cat": cat}))
        (artifact / "provenance.json").write_text(json.dumps({"commit": "fixture"}))
        poison = self.root / "poison"
        poison.mkdir()
        (poison / "probe_support.py").write_text("raise RuntimeError('injected')\n")
        (poison / "cat").write_text("#!/bin/sh\nexit 97\n")
        (poison / "cat").chmod(0o755)
        clean = subprocess.check_output([entry], cwd=poison, env={}, text=True)
        noisy = {"PATH": str(poison), "PYTHONPATH": str(poison),
                 "PYTHONHOME": str(poison), "HOME": str(poison)}
        self.assertEqual(clean, subprocess.check_output([entry], cwd=poison, env=noisy, text=True))
        self.assertEqual(json.loads(clean)["message"], "store-artifact-probe:first:packaged-data")
        repeat = json.loads(subprocess.check_output([entry, "--label", "repeat"], env={}, text=True))
        self.assertEqual(repeat["message"], "store-artifact-probe:repeat:packaged-data")
        result = subprocess.run([entry, "--label", "unapproved"], capture_output=True, env={})
        self.assertNotEqual(result.returncode, 0)

    def test_failure_keeps_complete_logs_and_failed_status(self):
        repo, _ = self.repository()
        fake = self.root / "failing-guix"
        failure = "daemon unavailable\n" * 100
        fake.write_text(f"#!{sys.executable}\nimport sys\n"
                        "if '--version' in sys.argv:\n    print('test fixture')\n"
                        f"else:\n    sys.stderr.write({failure!r})\n    sys.exit(17)\n")
        fake.chmod(0o755)
        output = self.root / "output"
        previous = Path.cwd()
        try:
            os.chdir(repo)
            with contextlib.redirect_stdout(io.StringIO()):
                result = run(SimpleNamespace(output=output, guix=str(fake), revision="HEAD"))
        finally:
            os.chdir(previous)
        self.assertEqual(result, 1)
        report = json.loads((output / "report.json").read_text())
        self.assertEqual(report["status"], "failed")
        self.assertEqual(report["checks"], [])
        self.assertEqual((output / "derive.stderr").read_text(), failure)


if __name__ == "__main__":
    unittest.main()
