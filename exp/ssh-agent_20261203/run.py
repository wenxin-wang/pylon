"""Probe dedicated OpenSSH agents with disposable keys; never use host credentials."""

import argparse
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import time
import traceback


class Probe:
    def __init__(self, output, root):
        self.output = output
        self.root = root
        self.tools = {}
        for name in ("ssh", "ssh-agent", "ssh-add", "ssh-keygen"):
            self.tools[name] = shutil.which(name)
            if not self.tools[name]:
                raise RuntimeError(f"missing executable: {name}")
        # Do not inherit authentication, askpass, provider or host HOME settings.
        self.env = {"HOME": str(root), "PATH": os.defpath, "LC_ALL": "C",
                    "SSH_ASKPASS_REQUIRE": "never"}
        self.processes = []
        self.logs = []
        self.sequence = 0
        self.report = {"status": "running", "checks": [], "tools": self.tools}
        self.save()

    def save(self):
        (self.output / "report.json").write_text(
            json.dumps(self.report, indent=2) + "\n")

    def check(self, name, condition):
        if not condition:
            raise AssertionError(name)
        self.report["checks"].append(name)
        self.save()

    def command(self, tool, *args, agent=None, success=True, input_text=None):
        self.sequence += 1
        prefix = self.output / f"{self.sequence:02d}-{tool}"
        argv = [self.tools[tool], *map(str, args)]
        env = dict(self.env)
        if agent:
            env["SSH_AUTH_SOCK"] = str(agent)
        (prefix.with_suffix(".command.json")).write_text(json.dumps(argv) + "\n")
        if input_text is not None:
            prefix.with_suffix(".stdin").write_text(input_text)
        # No controlling terminal or inherited askpass may prompt for a password.
        # All generated keys are unencrypted and get explicit filenames.
        with prefix.with_suffix(".stdout").open("w") as out, \
                prefix.with_suffix(".stderr").open("w") as err:
            stream = {"stdin": subprocess.DEVNULL} if input_text is None else {
                "input": input_text.encode()}
            result = subprocess.run(argv, env=env, **stream,
                                    stdout=out, stderr=err, timeout=10,
                                    start_new_session=True)
        prefix.with_suffix(".status").write_text(str(result.returncode) + "\n")
        if success is not None and (result.returncode == 0) != success:
            raise RuntimeError(f"unexpected exit {result.returncode}: see {prefix}.*")
        return subprocess.CompletedProcess(
            argv, result.returncode, prefix.with_suffix(".stdout").read_text(),
            prefix.with_suffix(".stderr").read_text())

    def start(self, name):
        path = self.root / f"{name}.sock"
        log = (self.output / f"agent-{name}-{len(self.processes)}.log").open("w")
        self.logs.append(log)
        process = subprocess.Popen(
            [self.tools["ssh-agent"], "-D", "-a", str(path)], env=self.env,
            stdin=subprocess.DEVNULL, stdout=log, stderr=log, start_new_session=True)
        self.processes.append(process)
        deadline = time.monotonic() + 5
        while not path.exists():
            if process.poll() is not None or time.monotonic() >= deadline:
                raise RuntimeError(f"agent {name} did not start; see {log.name}")
            time.sleep(0.02)
        return path, process

    @staticmethod
    def stop(process):
        if process.poll() is None:
            process.terminate()
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait(timeout=5)

    def close(self):
        for process in self.processes:
            self.stop(process)
        for log in self.logs:
            log.close()

    def identities(self, agent, *names):
        text = self.command("ssh-add", "-L", agent=agent, success=bool(names)).stdout
        expected = {(self.root / f"{name}.pub").read_text().strip() for name in names}
        if expected:
            return set(text.splitlines()) == expected
        return text.strip() == "The agent has no identities."

    def run(self):
        self.report["version"] = self.command("ssh", "-V").stderr.strip()
        self.save()
        for name in ("key-a", "key-b", "extra", "host-a"):
            self.command("ssh-keygen", "-q", "-t", "ed25519", "-N", "",
                         "-C", name, "-f", self.root / name)
        a, process_a = self.start("a")
        b, _ = self.start("b")
        self.check("new agents are empty", self.identities(a) and self.identities(b))
        self.command("ssh-add", self.root / "key-a", agent=a)
        self.command("ssh-add", self.root / "key-b", agent=b)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a)
        self.command("ssh-add", "-T", self.root / "key-b.pub", agent=b)
        self.command("ssh-add", "-T", self.root / "key-b.pub", agent=a, success=False)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=b, success=False)
        self.check("each socket selects its own usable key",
                   self.identities(a, "key-a") and self.identities(b, "key-b"))

        self.command("ssh-add", "-D", agent=a)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a, success=False)
        self.command("ssh-add", "-T", self.root / "key-b.pub", agent=b)
        self.check("socket client can delete keys without changing the other agent",
                   self.identities(a) and self.identities(b, "key-b"))
        self.command("ssh-add", self.root / "extra", agent=a)
        self.command("ssh-add", "-T", self.root / "extra.pub", agent=a)
        self.check("socket client can add its own key", self.identities(a, "extra"))

        inode = a.stat().st_ino
        self.command("ssh-add", "-D", agent=a)
        self.command("ssh-add", self.root / "key-a", agent=a)
        self.command("ssh-add", "-T", self.root / "extra.pub", agent=a, success=False)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a)
        self.check("clear and reload preserves the live process and socket",
                   process_a.poll() is None and a.stat().st_ino == inode
                   and self.identities(a, "key-a"))

        known_hosts = self.root / "known_hosts"
        known_hosts.write_text("host-a.invalid " +
                              (self.root / "host-a.pub").read_text())
        self.command("ssh-add", "-D", agent=a)
        self.command("ssh-add", "-H", known_hosts, "-h", "test@host-a.invalid",
                     self.root / "key-a", agent=a)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a, success=False)
        self.check("constrained key loads but refuses a generic signing test",
                   self.identities(a, "key-a"))
        self.command("ssh-add", "-H", known_hosts, "-h", "test@missing.invalid",
                     self.root / "extra", agent=a, success=False)
        self.check("failed second load leaves the first identity present",
                   self.identities(a, "key-a"))
        self.stop(process_a)
        self.command("ssh-add", "-L", agent=a, success=False)
        self.command("ssh-add", "-T", self.root / "key-b.pub", agent=b)
        self.check("stopping a partially loaded agent removes access", not a.exists())

        a, process_a = self.start("a")
        self.check("recreated agent starts empty", self.identities(a))
        self.command("ssh-add", "-H", known_hosts, "-h", "test@missing.invalid",
                     self.root / "key-a", agent=a, success=False)
        self.check("missing host trust does not load an unconstrained fallback",
                   self.identities(a))
        self.command("ssh-add", "-t", "1", self.root / "key-a", agent=a)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a)
        time.sleep(2)
        self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a, success=False)
        self.check("key lifetime expiry prevents new signatures", self.identities(a))

        with socket.socket(socket.AF_UNIX) as old_connection:
            old_connection.settimeout(5)
            old_connection.connect(str(a))
            self.stop(process_a)
            a, _ = self.start("a")
            self.command("ssh-add", self.root / "key-a", agent=a)
            self.command("ssh-add", "-T", self.root / "key-a.pub", agent=a)
            self.check("same path after restart needs a new socket connection",
                       old_connection.recv(1) == b"" and self.identities(a, "key-a"))
        self.command("ssh-add", "-T", self.root / "key-b.pub", agent=b)
        self.check("other agent remains usable after refresh and restart",
                   self.identities(b, "key-b"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True,
                        help="new output directory; retains full command and agent logs")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    # Keep Unix socket paths short even when the worktree/output path is long.
    with tempfile.TemporaryDirectory(prefix="pylon-ssh-") as temporary:
        probe = Probe(output, Path(temporary))
        try:
            probe.run()
            probe.report["status"] = "passed"
        except Exception:
            probe.report["status"] = "failed"
            (output / "failure.log").write_text(traceback.format_exc())
        finally:
            probe.close()
            probe.save()
    print(json.dumps(probe.report, indent=2))
    return 0 if probe.report["status"] == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
