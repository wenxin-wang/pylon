"""Check native Codex under procfs submounts without changing the Podman boundary."""

import argparse
import json
import os
from pathlib import Path
import shutil
import tempfile
import traceback

from home_init import Probe, native


COMMAND = r'''
import errno, json, os, socket, stat, sys
from pathlib import Path

policy, layout = sys.argv[1:]
home = Path.home()
checks = []
def check(name, condition):
    checks.append({"name": name, "passed": bool(condition)})
    if not condition:
        raise AssertionError(name)

check("sandbox creates a separate PID namespace",
      os.readlink("/proc/self/ns/pid") != os.environ["PYLON_OUTER_PID_NAMESPACE"])
for target in (home / "forbidden", Path("/proc/sys/kernel/hostname")):
    try:
        # Opening without truncation verifies access without changing procfs data.
        descriptor = os.open(target, os.O_WRONLY)
    except OSError as error:
        check(f"write denied: {target}", error.errno in (errno.EROFS, errno.EACCES, errno.EPERM))
    else:
        os.close(descriptor)
        check(f"write denied: {target}", False)
if layout == "masked-keys":
    check("masked proc keys stays the null device",
          stat.S_ISCHR(os.stat("/proc/keys").st_mode)
          and os.stat("/proc/keys").st_rdev == os.stat("/dev/null").st_rdev)
try:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM):
        pass
except OSError as error:
    check("network socket denied", error.errno in (errno.EPERM, errno.EACCES))
else:
    check("network socket denied", False)
if policy == "workspace-write":
    target = Path.cwd() / "allowed"
    target.write_text("sandbox workspace write\n")
    check("workspace write allowed", target.read_text() == "sandbox workspace write\n")
    target.unlink()
else:
    try:
        (Path.cwd() / "forbidden").touch()
    except OSError as error:
        check("read-only workspace write denied", error.errno == errno.EROFS)
    else:
        check("read-only workspace write denied", False)
print(json.dumps(checks))
'''

DRIVER = r'''
import os, subprocess, sys
from pathlib import Path
binary, policy, layout, command = sys.argv[1:]
os.environ["PYLON_OUTER_PID_NAMESPACE"] = os.readlink("/proc/self/ns/pid")
os.chdir(Path.home() / "workspace")
result = subprocess.run([binary, "sandbox", "-c", f'sandbox_mode="{policy}"',
    "--", sys.executable, "-I", "-c", command, policy, layout])
raise SystemExit(result.returncode)
'''


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--codex", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    binary = native(args.codex)
    bwrap = native(shutil.which("bwrap"))
    os.umask(0o077)
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    root = Path(tempfile.mkdtemp(prefix="pylon-proc-check-"))
    probe = None
    status = "failed"
    try:
        probe = Probe(output, root, "bwrap", None)
        probe.report["scope"] = "offline procfs compatibility; synthetic HOME; no login or model"
        probe.report["codex"] = str(binary)
        probe.report["version"] = probe.command([binary, "--no-daemon", "--version"]).stdout.strip()
        agent, _ = probe.agent("a")
        trust = root / "trust"
        trust.mkdir()
        home = root / "home-a"
        (home / ".codex").mkdir(parents=True)
        (home / "workspace").mkdir()
        (home / "forbidden").write_text("keep unchanged\n")
        for generation, layout in enumerate(("plain", "readonly-sys", "masked-keys"), 1):
            argv = probe.box_command("a", generation, agent, trust, network="none",
                environment={"PATH": f"{binary.parent}:{bwrap.parent}:{probe.env['PATH']}",
                             "CODEX_HOME": str(probe.home / ".codex")})
            if layout == "readonly-sys":
                argv[-1:-1] = ["--ro-bind", "/proc/sys", "/proc/sys"]
            elif layout == "masked-keys":
                argv[-1:-1] = ["--ro-bind", "/dev/null", "/proc/keys"]
            for policy in ("read-only", "workspace-write"):
                result = probe.command([*argv, probe.python, "-I", "-c", DRIVER,
                                        binary, policy, layout, COMMAND], success=None)
                probe.check(f"{layout}: {policy} runs without sandbox errors",
                            result.returncode == 0 and not result.stderr)
                for row in json.loads(result.stdout):
                    probe.check(f"{layout}: {policy}: {row['name']}", row["passed"])
        probe.check("HOME data is unchanged", (home / "forbidden").read_text() == "keep unchanged\n")
        status = "passed"
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
    finally:
        if probe:
            probe.report["status"] = status
            probe.save()
            probe.close()
        if root.exists():
            shutil.rmtree(root)
        if probe:
            probe.report["cleanup"] = {"status": "passed"}
            probe.save()
    print(json.dumps({"status": status, "report": str(output / "report.json")}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
