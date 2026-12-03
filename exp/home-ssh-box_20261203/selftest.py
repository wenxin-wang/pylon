"""Regressions for SSH wrappers, failed cleanup and engine shutdown recreation."""

import argparse
import contextlib
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from unittest.mock import patch

import run


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    with tempfile.TemporaryDirectory(prefix="pylon-box-regression-") as temporary:
        fixtures = Path(temporary)
        # This stand-in cannot run in the box because its interpreter is absent,
        # just like the personal ssh wrapper reported by the human.
        (fixtures / "ssh").write_text("#!/missing-host-interpreter\nexit 99\n")
        (fixtures / "ssh").chmod(0o700)
        env = {**os.environ, "PATH": str(fixtures) + os.pathsep + os.environ["PATH"]}
        result = subprocess.run([sys.executable, str(Path(run.__file__).resolve()),
            "--backend", "bwrap", "--output", str(output / "shadowed-ssh")],
            env=env, capture_output=True, text=True, timeout=60)
        (output / "shadowed-ssh.stdout").write_text(result.stdout)
        (output / "shadowed-ssh.stderr").write_text(result.stderr)
        assert result.returncode == 0, "shadowed ssh run failed; inspect retained logs"
        report = json.loads((output / "shadowed-ssh/report.json").read_text())
        assert report["status"] == "passed" and len(report["checks"]) == 21
        assert "openssh" in report["tools"]["ssh"]
        assert report["cleanup"]["status"] == "passed"

        # A successful experiment followed by failed filesystem cleanup must have
        # a failing exit status, a readable summary, and a retained full traceback.
        failure_output = output / "denied-cleanup"
        summary = io.StringIO()
        argv = ["run.py", "--backend", "bwrap", "--output", str(failure_output)]
        with patch.object(sys, "argv", argv), patch.object(run.Probe, "run"), \
                patch.object(run.shutil, "rmtree", side_effect=PermissionError("fixture denial")), \
                contextlib.redirect_stdout(summary):
            exit_status = run.main()
        (output / "denied-cleanup.stdout").write_text(summary.getvalue())
        report = json.loads((failure_output / "report.json").read_text())
        assert exit_status == 1 and json.loads(summary.getvalue())["status"] == "failed"
        assert report["checks_status"] == "passed" and report["cleanup"]["status"] == "failed"
        assert "fixture denial" in (failure_output / "cleanup-failure.log").read_text()
        shutil.rmtree(report["cleanup"]["temporary_directory"])

        # Model the external engine lifecycle: it executes the real rm child,
        # then its own shutdown recreates a storage lock. An exit status of zero
        # from the child does not mean the directory stays deleted.
        engine = fixtures / "engine.py"
        engine.write_text('''import pathlib, subprocess, sys
root = pathlib.Path(sys.argv[1])
args = sys.argv[2:]
if args[0] == "unshare":
    result = subprocess.run(args[1:])
    (root / "storage").mkdir(parents=True)
    (root / "storage/shutdown.lock").touch()
    raise SystemExit(result.returncode)
''')
        directory = Path(tempfile.mkdtemp(prefix="pylon-box-"))
        # The earlier failed attempt already removed rootfs. Recovery must accept
        # this private storage-only remainder, not demand a rootfs marker again.
        (directory / "storage").mkdir()
        (directory / "storage/fixture").write_text("disposable data")
        engine_output = output / "engine-shutdown"
        engine_output.mkdir()
        probe = run.Probe(engine_output, directory, "bwrap", None)
        with patch.object(probe, "podman_command",
                          return_value=[sys.executable, str(engine), str(directory)]):
            probe.recover_previous(directory)
        assert not directory.exists(), "engine shutdown left temporary files behind"
        residual = json.loads((engine_output / "cleanup-residuals.jsonl").read_text())
        assert any(item["path"] == "storage/shutdown.lock" for item in residual["entries"])
    print(json.dumps({"status": "passed", "regressions": 3,
                      "namespace_checks": 21, "output": str(output)}))


if __name__ == "__main__":
    main()
