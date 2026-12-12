"""Build the pinned Home and check it without activating a user environment."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import signal
import subprocess
import tempfile
import time


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
MODULES = ROOT / "src/guix"
CHANNEL_LOCK = ROOT / "env/guix/channels-lock.scm"
HOME_DECLARATION = ROOT / "env/guix/home/paseo.scm"
HOME_ENTRY = ROOT / "src/python/pylon/agent/paseo_home.py"
REGISTER_ROOT = MODULES / "pylon/register-root.scm"


def channel_commits(text):
    return dict(re.findall(r"\(name '([\w-]+)\).*?\(commit \"([0-9a-f]{40})\"\)",
                           text, flags=re.S))


def run(command, log, *, env=None, timeout=120):
    with log.open("w") as output, tempfile.TemporaryFile(mode="w+") as stdout:
        try:
            result = subprocess.run(command, env=env, text=True, stdout=stdout,
                                    stderr=output, timeout=timeout)
        finally:
            stdout.seek(0)
            captured = stdout.read()
            output.write(captured)
    if result.returncode:
        raise RuntimeError(f"command exited {result.returncode}; see {log}")
    return captured.strip()


def check(generation, output, report):
    home = output / "home"
    home.mkdir(mode=0o700)
    (home / ".guix-home").symlink_to(generation)
    entry = generation / "files/.local/bin/paseo-home"
    # Deliberately unusable inherited settings expose accidental host fallback.
    env = {"HOME": str(home), "PATH": "/nonexistent", "PASEO_HOME": "/nonexistent",
           "CODEX_HOME": "/nonexistent", "XDG_CONFIG_HOME": "/nonexistent"}

    def invoke(name, *args):
        return run([str(entry), *args], output / f"{name}.log", env=env, timeout=40)

    details = json.loads(invoke("environment", "check"))
    assert details["environment"]["PATH"] == str(generation / "profile/bin")
    assert details["environment"]["CODEX_HOME"] == str(home / ".codex")
    codex = Path(details["programs"]["codex"])
    assert (codex.parent / "codex-code-mode-host").is_file()
    runtime_tools = invoke("runtime-tools", "shell", "--noprofile", "--norc", "-ec",
                           "command -v ps unshare findmnt bwrap; "
                           "ps --version; unshare --version; findmnt --version; bwrap --version")
    assert runtime_tools.splitlines()[:4] == [
        str(generation / "profile/bin" / name)
        for name in ("ps", "unshare", "findmnt", "bwrap")]
    invoke("launcher-no-config", "shell", "--noprofile", "--norc", "-c", ":")
    assert not (home / ".paseo").exists()
    assert not (home / ".codex").exists()
    assert not (generation / "files/.config/pylon/paseo-example.json").exists()
    report["paseo"] = invoke("paseo-version", "paseo", "--version")
    assert not (home / ".paseo").exists()

    # This fixture belongs only to the disposable test, not to the Home or launcher.
    # Disable optional speech downloads without installing an application policy.
    config_path = home / ".paseo/config.json"
    config_path.parent.mkdir(mode=0o700)
    config = {"version": 1, "daemon": {"relay": {"enabled": False}},
              "features": {"dictation": {"enabled": False},
                           "voiceMode": {"enabled": False}},
              "worktrees": {"root": str(home / "custom-worktrees")}}
    config_path.write_text(json.dumps(config))
    config_path.chmod(0o600)
    fixture_bytes = config_path.read_bytes()
    invoke("launcher-existing-config", "shell", "--noprofile", "--norc", "-c", ":")
    assert config_path.read_bytes() == fixture_bytes

    report["codex"] = invoke("codex-version", "codex", "--version")
    assert "0.177.3" in report["codex"]
    assert "0.19.1" in report["paseo"]
    invoke("git", "shell", "--noprofile", "--norc", "-c", "git init --quiet workspace")

    missing = output / "missing-home"
    missing.mkdir()
    failed = subprocess.run([str(entry), "check"], env={"HOME": str(missing)},
                            text=True, capture_output=True, timeout=20)
    (output / "missing-home.log").write_text(failed.stdout + failed.stderr)
    assert failed.returncode != 0 and ".guix-home" in failed.stderr
    report["checks"] = ["explicit environment despite poisoned caller variables",
                        "ps, unshare, findmnt and bwrap resolve in the selected profile and execute",
                        "shell and Paseo version entry create no Paseo directory or configuration",
                        "Home installs no Paseo configuration template",
                        "launcher leaves existing configuration bytes unchanged",
                        "both pinned CLI versions and Code Mode helper present",
                        "git init in temporary HOME", "missing Home fails"]

    # No pairing, login or agent turn: only a private Unix socket and no relay.
    socket_path = home / "paseo.sock"
    if len(os.fsencode(socket_path)) >= 100:
        raise ValueError("output path too long for the test's Unix socket; use /tmp")
    command = [str(entry), "--listen", str(socket_path), "--no-relay",
               "paseo", "daemon", "run"]
    with (output / "daemon.log").open("w") as log:
        daemon = subprocess.Popen(command, env=env, stdout=log, stderr=log,
                                  start_new_session=True)
        try:
            deadline = time.monotonic() + 90
            while not socket_path.exists():
                if daemon.poll() is not None or time.monotonic() > deadline:
                    raise RuntimeError(f"daemon did not become ready; see {output / 'daemon.log'}")
                time.sleep(0.2)
            while True:
                status = json.loads(invoke("status", "paseo", "daemon", "status", "--json"))
                providers = json.loads(invoke("providers", "paseo", "provider", "ls", "--json"))
                codex_provider = next(p for p in providers if p["provider"] == "codex")
                if status.get("connectedDaemon") == "reachable" and codex_provider["status"] == "available":
                    break
                if daemon.poll() is not None or time.monotonic() > deadline:
                    invoke("codex-diagnostic", "paseo", "provider", "diagnostic", "codex", "--json")
                    raise RuntimeError(f"Codex provider not ready; see logs in {output}")
                time.sleep(0.5)
            assert not status.get("terminals"), status.get("terminals")
            diagnostic = json.loads(invoke("codex-diagnostic", "paseo", "provider",
                                           "diagnostic", "codex", "--json"))
            assert str(generation / "profile/bin/codex") in diagnostic["diagnostic"]
            report["status"] = status
            report["providers"] = providers
            report["codexDiagnostic"] = diagnostic
            report["checks"].append("daemon reachable, terminal worker started, Codex provider available")
            assert json.loads(config_path.read_text())["worktrees"] == config["worktrees"]
        finally:
            if daemon.poll() is None:
                os.killpg(daemon.pid, signal.SIGTERM)
            try:
                daemon.wait(timeout=20)
            except subprocess.TimeoutExpired:
                os.killpg(daemon.pid, signal.SIGKILL)
                daemon.wait()
                raise RuntimeError("daemon required SIGKILL; see daemon.log")
    report["daemonExitCode"] = daemon.returncode
    assert daemon.returncode == 0
    events = []
    for line in (output / "daemon.log").read_text().splitlines():
        try:
            events.append(json.loads(line))
        except ValueError:
            pass
    assert any(e.get("msg") == "Launched terminal worker" for e in events)
    assert not any("background download" in e.get("msg", "").lower() for e in events)
    assert not (home / ".codex/auth.json").exists()
    report["checks"].extend(["existing mutable application setting preserved",
                             "provider diagnostic resolves this generation's Codex",
                             "SIGTERM shuts down cleanly, no speech model download or Codex login"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True, help="new output directory")
    parser.add_argument("--time-machine", action="store_true",
                        help="obtain the locked Guix instead of verifying the current one")
    options = parser.parse_args()
    output = options.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    guix = ["guix"]
    if options.time_machine:
        guix += ["time-machine", "-C", str(CHANNEL_LOCK), "--"]
    started = time.monotonic()
    report = {"source": "pylon", "result": "incomplete"}
    try:
        described = run([*guix, "describe", "--format=channels"], output / "channels.log",
                        timeout=3600)
        locked = channel_commits(CHANNEL_LOCK.read_text())
        if not locked or channel_commits(described) != locked:
            raise ValueError("Guix channels differ from lock; rerun with --time-machine")
        report["channels"] = locked
        inputs = [*MODULES.rglob("*.scm"), CHANNEL_LOCK]
        inputs += [HOME_DECLARATION, HOME_ENTRY, Path(__file__).resolve()]
        report["inputs"] = {str(path.relative_to(ROOT)): hashlib.sha256(path.read_bytes()).hexdigest()
                            for path in sorted(inputs)}
        generation = Path(run([*guix, "home", "build", "-L", str(MODULES), str(HOME_DECLARATION)],
                              output / "build.log", timeout=3600))
        if generation.parent != Path("/gnu/store") or not generation.is_dir():
            raise ValueError("guix home build did not return a store directory")
        run([*guix, "repl", str(REGISTER_ROOT), str(generation),
             str(output / "generation")], output / "root.log")
        report["generation"] = str(generation)
        report["buildSeconds"] = round(time.monotonic() - started, 2)
        check(generation, output, report)
        report["result"] = "passed"
    finally:
        report["elapsedSeconds"] = round(time.monotonic() - started, 2)
        (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(output / "report.json")


if __name__ == "__main__":
    main()
