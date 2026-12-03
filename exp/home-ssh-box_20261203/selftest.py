"""Regressions for a login PATH's ssh wrapper and failures during final cleanup."""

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
    print(json.dumps({"status": "passed", "regressions": 2,
                      "namespace_checks": 21, "output": str(output)}))


if __name__ == "__main__":
    main()
