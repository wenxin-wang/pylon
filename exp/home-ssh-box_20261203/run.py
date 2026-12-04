"""Probe persistent HOME and SSH mounts with disposable keys and a loopback sshd.

Choose --backend explicitly: podman is the host-side prototype; bwrap checks only
the mount/credential fixture. Neither mode
implements v2's networking, nested Podman, policy approval or coding-agent setup.
"""

import argparse
import json
import os
from pathlib import Path
import pwd
import selectors
import shutil
import socket
import subprocess
import sys
import tempfile
import time
import traceback

# Reuse #62's actual updater rather than a second implementation of its rules.
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "ssh-agent_20261203"))
from sync_keys import Key, KeySync, public_key


class Probe:
    def __init__(self, output, root, backend, podman, openssh=None, previous=None):
        self.output, self.root, self.backend = output, root, backend
        self.previous = previous
        self.podman_ready = False
        self.tools = {}
        # A login PATH may put a personal ssh script ahead of OpenSSH. Use one
        # complete suite, anchored on ssh-keygen, rather than executing that script
        # with its missing interpreter, utilities and host configuration in the box.
        anchor = shutil.which("ssh-keygen")
        if openssh is None and anchor is None:
            raise RuntimeError("OpenSSH missing; use a Guix shell with openssh")
        suite = Path(openssh) if openssh else Path(anchor).resolve().parent.parent
        for name in ("ssh", "sshd", "ssh-keygen", "ssh-agent", "ssh-add"):
            path = suite / ("sbin" if name == "sshd" else "bin") / name
            if not path.is_file() or not os.access(path, os.X_OK):
                raise RuntimeError(f"incomplete OpenSSH suite: {path}; use --openssh PACKAGE")
            with path.open("rb") as stream:
                if stream.read(4) != b"\x7fELF":
                    raise RuntimeError(f"expected a Linux OpenSSH binary, got {path}")
            self.tools[name] = str(path.resolve())
        for name in ("sh", "rm"):
            executable = shutil.which(name)
            if executable is None:
                raise RuntimeError(f"required tool missing: {name}")
            self.tools[name] = str(Path(executable).resolve())
        executable = podman if backend == "podman" else shutil.which("bwrap")
        if executable is None:
            raise RuntimeError(f"required tool missing: {backend}")
        self.runtime = str(Path(executable).resolve())
        self.python = str(Path(sys.executable).resolve())
        self.home = Path(pwd.getpwuid(os.getuid()).pw_dir)
        if str(self.home) in ("/", "/root") or not str(self.home).startswith("/home/"):
            raise RuntimeError("fixture requires an ordinary /home/... user")
        self.env = {"PATH": os.pathsep.join(sorted({str(Path(p).parent)
                    for p in [*self.tools.values(), self.python]})),
                    "HOME": str(root), "LC_ALL": "C"}
        self.processes, self.logs, self.boxes = [], [], []
        self.sequence = 0
        self.report = {"status": "running", "backend": backend, "checks": [],
                       "tools": self.tools,
                       "scope": "disposable HOME/SSH fixture; shared loopback network"}
        self.save()

    def save(self):
        (self.output / "report.json").write_text(json.dumps(self.report, indent=2) + "\n")

    def check(self, name, condition):
        self.report["checks"].append({"name": name, "passed": bool(condition)})
        self.save()
        if not condition:
            raise AssertionError(name)

    def command(self, argv, *, agent=None, success=True):
        env = dict(self.env)
        if agent is not None:
            env["SSH_AUTH_SOCK"] = str(agent)
        result = subprocess.run([str(a) for a in argv], env=env, text=True,
                                capture_output=True, stdin=subprocess.DEVNULL, timeout=30)
        self.record(argv, result.returncode, result.stdout, result.stderr)
        if success is not None and (result.returncode == 0) != success:
            raise RuntimeError(f"unexpected exit {result.returncode}: {argv[0]}")
        return result

    def record(self, argv, code, stdout, stderr):
        self.sequence += 1
        prefix = self.output / f"{self.sequence:03d}"
        prefix.with_suffix(".stdout").write_text(stdout)
        prefix.with_suffix(".stderr").write_text(stderr)
        with (self.output / "commands.jsonl").open("a") as log:
            log.write(json.dumps({"argv": [str(a) for a in argv], "exit": code,
                                  "log": prefix.name}) + "\n")

    def start(self, argv, name):
        log = (self.output / f"{name}.log").open("w")
        self.logs.append(log)
        process = subprocess.Popen([str(a) for a in argv], env=self.env,
                                   stdin=subprocess.DEVNULL, stdout=log, stderr=log)
        self.processes.append(process)
        return process

    @staticmethod
    def stop(process):
        if process.poll() is None:
            process.terminate()
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait(timeout=5)

    def agent(self, name):
        directory = self.root / f"agent-{name}"
        directory.mkdir(mode=0o700)
        path = directory / "agent.sock"
        process = self.start([self.tools["ssh-agent"], "-D", "-a", path], f"agent-{name}")
        deadline = time.monotonic() + 5
        while not path.exists():
            if process.poll() is not None or time.monotonic() >= deadline:
                raise RuntimeError("ssh-agent failed to start")
            time.sleep(0.02)
        return path, process

    def key(self, name):
        path = self.root / name
        self.command([self.tools["ssh-keygen"], "-q", "-t", "ed25519", "-N", "",
                      "-C", name, "-f", path])
        public = path.with_suffix(".pub").read_text()
        derived = self.command([self.tools["ssh-keygen"], "-y", "-P", "", "-f", path]).stdout
        if public_key(derived) != public_key(public):
            raise AssertionError("fixture key pair mismatch")
        return path, public

    def box_command(self, name, generation, agent, trust, *, extra_mounts=(),
                    environment=None, network="host"):
        """Build the fixture launcher; callers can also attach a foreground CLI."""
        home = self.root / f"home-{name}"
        home.mkdir(mode=0o700, exist_ok=True)
        skeleton = self.root / f"rootfs-{name}-{generation}"
        for directory in ("etc", "bin", "gnu/store", str(self.home)[1:],
                          "run/box-agent", "run/box-trust", "probe", "tmp", "proc", "dev"):
            (skeleton / directory).mkdir(parents=True, exist_ok=True)
        user = pwd.getpwuid(os.getuid())
        (skeleton / "etc/passwd").write_text(
            f"{user.pw_name}:x:{os.getuid()}:{os.getgid()}:fixture:{self.home}:/bin/sh\n")
        (skeleton / "etc/group").write_text(f"fixture:x:{os.getgid()}:\n")
        (skeleton / "bin/sh").symlink_to(self.tools["sh"])
        mounts = [(Path("/gnu/store"), "/gnu/store", True),
                  (home.resolve(), str(self.home), False),
                  (agent.parent, "/run/box-agent", True),
                  (trust, "/run/box-trust", True),
                  (Path(__file__).resolve().parent, "/probe", True)]
        mounts.extend(extra_mounts)
        for source, target, _ in extra_mounts:
            destination = skeleton / str(target).lstrip("/")
            destination.parent.mkdir(parents=True, exist_ok=True)
            if Path(source).is_dir():
                destination.mkdir(exist_ok=True)
            else:
                destination.touch()
        env = {**self.env, "HOME": str(self.home),
               "SSH_AUTH_SOCK": "/run/box-agent/agent.sock", **(environment or {})}
        if self.backend == "bwrap":
            argv = [self.runtime, "--die-with-parent", "--new-session", "--unshare-user",
                    "--unshare-pid", "--unshare-ipc", "--unshare-uts",
                    "--ro-bind", str(skeleton), "/", "--proc", "/proc", "--dev", "/dev",
                    "--tmpfs", "/tmp", "--tmpfs", "/run", "--clearenv"]
            if network == "none":
                argv += ["--unshare-net"]
            elif network != "host":
                raise ValueError("bwrap fixture supports only none or host network")
            for source, target, readonly in mounts:
                argv += ["--ro-bind" if readonly else "--bind", str(source), target]
            for key, value in env.items():
                argv += ["--setenv", key, value]
            argv += ["--chdir", str(self.home), "--"]
        else:
            # Shared host network is ONLY for the disposable loopback sshd fixture.
            # Use isolated storage; never touch the human's Podman containers.
            argv = self.podman + ["run", "--rm", "-i", "--name",
                    f"pylon-home-ssh-{self.root.name}-{name}-{generation}",
                    "--userns=keep-id", f"--user={os.getuid()}:{os.getgid()}",
                    f"--network={network}", "--cgroups=disabled", "--read-only",
                    "--cap-drop=ALL", "--security-opt=no-new-privileges",
                    "--tmpfs=/tmp:rw,mode=1777", "--tmpfs=/run:rw,mode=755"]
            for source, target, readonly in mounts:
                argv += ["--volume", f"{source}:{target}:{'ro' if readonly else 'rw'}"]
            for key, value in env.items():
                argv += ["--env", f"{key}={value}"]
            argv += ["--workdir", str(self.home), "--rootfs", str(skeleton)]
        return argv

    def box(self, name, generation, agent, trust):
        argv = self.box_command(name, generation, agent, trust)
        argv += [self.python, "-I", "/probe/inside.py"]
        log = (self.output / f"box-{name}-{generation}.log").open("w")
        self.logs.append(log)
        process = subprocess.Popen(argv, env=self.env, stdin=subprocess.PIPE,
                                   stdout=subprocess.PIPE, stderr=log, text=True, bufsize=1)
        self.processes.append(process)
        self.boxes.append(process)
        self.record(argv, None, "worker started; responses saved separately", "")
        return process

    def rpc(self, process, action, **args):
        process.stdin.write(json.dumps({"action": action, **args}) + "\n")
        process.stdin.flush()
        with selectors.DefaultSelector() as selector:
            selector.register(process.stdout, selectors.EVENT_READ)
            if not selector.select(timeout=args.get("timeout", 15) + 5):
                raise RuntimeError("box worker timed out")
        line = process.stdout.readline()
        if not line:
            raise RuntimeError("box worker exited; see box log")
        response = json.loads(line)
        self.record(["box", action, args], None, line, "")
        if "error" in response:
            raise RuntimeError(response["error"])
        return response["result"]

    def inside(self, box, argv, success=True):
        result = self.rpc(box, "run", argv=[str(a) for a in argv])
        if (result["returncode"] == 0) != success:
            raise RuntimeError(f"unexpected box command result: {result}")
        return result

    def close_box(self, process):
        process.stdin.close()
        process.wait(timeout=10)
        process.stdout.close()
        if process.returncode != 0:
            raise RuntimeError(f"box exited {process.returncode}")

    def login(self, box, public, success=True):
        result = self.inside(box, [self.tools["ssh"], "-F", "/dev/null", "-p", self.port,
            "-o", "BatchMode=yes", "-o", "ConnectTimeout=3", "-o", "ConnectionAttempts=1",
            "-o", "StrictHostKeyChecking=yes", "-o", "GlobalKnownHostsFile=/dev/null",
            "-o", "UserKnownHostsFile=/run/box-trust/known_hosts",
            "-o", "HostKeyAlias=fixture.invalid", "-o", "IdentitiesOnly=yes",
            "-o", "ControlMaster=no", "-o", "ControlPath=none", "-o", "IdentityAgent=/run/box-agent/agent.sock",
            "-i", public, f"{pwd.getpwuid(os.getuid()).pw_name}@127.0.0.1", "ignored"], success)
        if not success and "Permission denied (publickey)" not in result["stderr"]:
            raise RuntimeError(f"expected authentication rejection, got: {result}")
        return result

    def run(self):
        self.report["versions"] = {
            "ssh": self.command([self.tools["ssh"], "-V"]).stderr.strip(),
            "runtime": self.command([self.runtime, "--version"]).stdout.strip()}
        if self.backend == "podman":
            self.podman = self.podman_command(self.root)
            info = self.command(self.podman + ["info", "--format=json"])
            if not json.loads(info.stdout)["host"]["security"]["rootless"]:
                raise RuntimeError("run as an ordinary host user, not root")
            self.podman_ready = True
            for previous in self.previous or ():
                self.recover_previous(previous)
        key_a, public_a = self.key("host-a")
        key_b, public_b = self.key("host-b")
        host_key, host_public = self.key("server")
        a, process_a = self.agent("a")
        b, _ = self.agent("b")
        trust = self.root / "trust"
        trust.mkdir()
        # Trust is derived directly from the generated fixture, never keyscan/TOFU.
        (trust / "known_hosts").write_text("fixture.invalid " + host_public)
        for name, public in (("a", public_a), ("b", public_b)):
            (trust / f"{name}.pub").write_text(public)
        def execute(*args, **kwargs):
            # KeySync may pass public key data through stdin for deletion.
            input_text = kwargs.pop("input_text", None)
            result = subprocess.run([self.tools["ssh-add"], *map(str, args)],
                input=input_text, capture_output=True, text=True, timeout=10,
                env={**self.env, "SSH_AUTH_SOCK": str(a)})
            self.record(["ssh-add", *args], result.returncode, result.stdout, result.stderr)
            return result
        sync = KeySync(self.root / "host-state", a, execute, lambda: self.stop(process_a))
        sync.initialize()
        sync.apply([Key(public_a, key_a, ("fixture.invalid",), trust / "known_hosts")])
        self.command([self.tools["ssh-add"], "-k", key_b], agent=b)

        authorized = self.root / "authorized_keys"
        authorized.write_text(public_a + public_b)
        with socket.socket() as reservation:
            reservation.bind(("127.0.0.1", 0))
            self.port = str(reservation.getsockname()[1])
        config = self.root / "sshd_config"
        config.write_text(f"Port {self.port}\nListenAddress 127.0.0.1\nHostKey {host_key}\n"
            f"PidFile {self.root}/sshd.pid\nAuthorizedKeysFile {authorized}\n"
            "StrictModes no\nPasswordAuthentication no\nKbdInteractiveAuthentication no\n"
            "UsePAM no\nAllowAgentForwarding no\nAllowTcpForwarding no\nX11Forwarding no\n"
            # Several expected auth failures come from this one disposable address.
            "PerSourcePenalties no\n"
            "PermitTunnel no\nPermitUserRC no\nLogLevel VERBOSE\n"
            f"ForceCommand {self.tools['sh']} -c 'printf pylon-box-ssh-ok'\n")
        self.command([self.tools["sshd"], "-t", "-f", config])
        server = self.start([self.tools["sshd"], "-D", "-e", "-f", config], "sshd")
        deadline = time.monotonic() + 5
        while True:
            try:
                with socket.create_connection(("127.0.0.1", int(self.port)), timeout=0.1):
                    break
            except OSError:
                if server.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("fixture sshd failed; see sshd.log")
                time.sleep(0.02)

        # Only these explicit paths are tested for absence; not a complete sandbox audit.
        sentinel = self.root / "host-only"
        sentinel.write_text("not mounted")
        first = self.box("a", 1, a, trust)
        second = self.box("b", 1, b, trust)
        paths = [str(sentinel), str(key_a), str(key_b), str(b),
                 str(self.root / "home-b")]
        info = self.rpc(first, "inspect", paths=paths)
        self.check("box has expected ordinary user and HOME",
                   (info["uid"], info["gid"], info["home"]) ==
                   (os.getuid(), os.getgid(), str(self.home)))
        self.check("worker has separate mount and PID namespaces",
                   all(info["namespaces"][name] != os.readlink(f"/proc/self/ns/{name}")
                       for name in ("mnt", "pid")))
        self.check("host key files, host sentinel and other box paths are absent",
                   not any(info["visible"].values()))
        self.inside(first, [self.python, "-c",
                    "from pathlib import Path; Path('/run/box-agent/extra').touch()"], False)
        self.check("agent directory mount rejects creating files", True)
        self.inside(first, [self.python, "-c",
                    "from pathlib import Path; Path('/run/box-trust/known_hosts').write_text('bad')"], False)
        self.check("host trust mount rejects writes", True)
        self.check("box A authenticates using constrained host key A",
                   self.login(first, "/run/box-trust/a.pub")["stdout"] == "pylon-box-ssh-ok")
        refreshed = trust / "known_hosts.new"
        refreshed.write_text("fixture.invalid " + public_b)
        refreshed.replace(trust / "known_hosts")
        rejected = self.inside(first, [self.tools["ssh"], "-F", "/dev/null", "-p", self.port,
            "-o", "BatchMode=yes", "-o", "StrictHostKeyChecking=yes",
            "-o", "GlobalKnownHostsFile=/dev/null", "-o", "HostKeyAlias=fixture.invalid",
            "-o", "UserKnownHostsFile=/run/box-trust/known_hosts",
            f"{pwd.getpwuid(os.getuid()).pw_name}@127.0.0.1"], False)
        self.check("running box sees atomic trust replacement and rejects wrong host key",
                   "Host key verification failed" in rejected["stderr"])
        refreshed.write_text("fixture.invalid " + host_public)
        refreshed.replace(trust / "known_hosts")
        self.check("restored fixture trust allows a new authenticated connection",
                   self.login(first, "/run/box-trust/a.pub")["stdout"] == "pylon-box-ssh-ok")
        self.login(second, "/run/box-trust/a.pub", False)
        self.check("box B cannot authenticate with A public key", True)
        self.check("box B authenticates using its own key",
                   self.login(second, "/run/box-trust/b.pub")["stdout"] == "pylon-box-ssh-ok")
        self.rpc(first, "seed")
        self.check("other box has its own empty HOME",
                   not any(self.rpc(second, "inspect", paths=[
                       str(self.home / ".config/pylon-probe/settings.toml"),
                       str(self.home / ".local/state/pylon-probe/state.sqlite3")])["visible"].values()))
        self.inside(first, [self.tools["ssh-keygen"], "-q", "-t", "ed25519", "-N", "",
                           "-f", self.home / "extra"])
        self.inside(first, [self.tools["ssh-add"], "-k", self.home / "extra"])
        authorized.write_text(authorized.read_text() + (self.root / "home-a/extra.pub").read_text())
        sync.apply([Key(public_b, key_b, ("fixture.invalid",), trust / "known_hosts")])
        self.login(first, "/run/box-trust/a.pub", False)
        self.check("host withdrawal blocks new A authentication", True)
        self.check("host B replacement authenticates through unchanged socket",
                   self.login(first, "/run/box-trust/b.pub")["stdout"] == "pylon-box-ssh-ok")
        self.check("box-added X remains usable after host incremental update",
                   self.login(first, self.home / "extra.pub")["stdout"] == "pylon-box-ssh-ok")
        self.close_box(first)
        rebuilt = self.box("a", 2, a, trust)
        data = self.rpc(rebuilt, "read")
        self.check("fresh rootfs retains configuration and database in HOME",
                   data["settings"] == '[trust]\nproject = "approved-fixture"\n'
                   and data["rows"] == [["persistent fixture"]])
        self.check("fresh rootfs has a fresh tmp directory", not data["old_tmp"])
        self.check("rebuilt box connects to the same live dedicated agent",
                   self.rpc(rebuilt, "inspect", paths=[])["socket_inode"] == info["socket_inode"]
                   and self.login(rebuilt, self.home / "extra.pub")["stdout"] == "pylon-box-ssh-ok")
        # Restart in the SAME bind-mounted directory, not a mount of the socket inode.
        self.stop(process_a)
        self.login(rebuilt, "/run/box-trust/b.pub", False)
        replacement = self.start([self.tools["ssh-agent"], "-D", "-a", a], "agent-a-replacement")
        deadline = time.monotonic() + 5
        while not a.exists():
            if replacement.poll() is not None or time.monotonic() >= deadline:
                raise RuntimeError("replacement ssh-agent failed")
            time.sleep(0.02)
        self.command([self.tools["ssh-add"], "-k", "-H", trust / "known_hosts", "-h",
                      "fixture.invalid", key_b], agent=a)
        self.check("existing box sees replacement socket in mounted directory",
                   self.login(rebuilt, "/run/box-trust/b.pub")["stdout"] == "pylon-box-ssh-ok")
        self.login(rebuilt, self.home / "extra.pub", False)
        self.check("agent restart requires client to reload X", True)
        self.inside(rebuilt, [self.tools["ssh-add"], "-k", self.home / "extra"])
        self.check("client can reload its persisted key after agent restart",
                   self.login(rebuilt, self.home / "extra.pub")["stdout"] == "pylon-box-ssh-ok")
        self.check("other box remains authenticated after A agent restart",
                   self.login(second, "/run/box-trust/b.pub")["stdout"] == "pylon-box-ssh-ok")
        self.close_box(rebuilt)
        self.close_box(second)

    def podman_command(self, root):
        return [self.runtime, "--root", str(root / "storage"),
                "--runroot", str(root / "runroot"),
                "--storage-driver=vfs", "--cgroup-manager=cgroupfs"]

    def remove_podman_directory(self, root):
        podman = self.podman_command(root)
        # Both the storage and rootfs may contain subordinate-ID-owned files.
        # Use the same user mapping to delete the whole fixture, with an absolute
        # rm path: the intentionally minimal PATH is not a complete host shell.
        self.command(podman + ["rm", "--all", "--force"])
        self.command(podman + ["unshare", self.tools["rm"], "-rf", "--", str(root)])
        if root.exists():
            # Podman shuts its storage engine down AFTER the child exits; taking
            # its storage locks may recreate user-owned directories we just
            # removed. Now the engine is gone, remove those final control files.
            # Retain an inventory if the host still cannot delete them.
            entries = []
            for path in sorted(root.rglob("*")):
                if len(entries) == 40:
                    break
                metadata = path.lstat()
                entries.append({"path": str(path.relative_to(root)),
                                "uid": metadata.st_uid, "gid": metadata.st_gid,
                                "mode": oct(metadata.st_mode & 0o7777)})
            with (self.output / "cleanup-residuals.jsonl").open("a") as log:
                log.write(json.dumps({"root": str(root), "entries": entries}) + "\n")
            shutil.rmtree(root)

    def recover_previous(self, previous):
        root = previous.absolute()
        if (root.is_symlink() or root.parent != Path(tempfile.gettempdir()).resolve()
                or not root.name.startswith("pylon-box-")):
            raise ValueError("cleanup requires an explicit pylon-box-* directory under the temp directory")
        if self.output.is_relative_to(root):
            raise ValueError("cleanup target must not contain this run's output logs")
        if root.exists():
            metadata = root.stat()
            if metadata.st_uid != os.getuid() or metadata.st_mode & 0o077:
                raise ValueError("cleanup requires a private temporary directory owned by this user")
            # An earlier mapped deletion may already have removed rootfs, leaving
            # only the engine's user-owned storage files from its shutdown.
            names = {path.name for path in root.iterdir()}
            if not any(root.glob("rootfs-*")) and not names <= {"storage", "runroot"}:
                raise ValueError("cleanup target is not a previous Podman fixture")
            self.remove_podman_directory(root)
        self.report.setdefault("recovered_previous", []).append(str(root))
        self.save()

    def close(self):
        try:
            for process in reversed(self.processes):
                self.stop(process)
            if self.podman_ready:
                self.remove_podman_directory(self.root)
        finally:
            for process in self.boxes:
                for stream in (process.stdin, process.stdout):
                    if not stream.closed:
                        stream.close()
            for log in self.logs:
                log.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=("podman", "bwrap"), required=True)
    parser.add_argument("--podman", default=shutil.which("podman"))
    parser.add_argument("--openssh", type=Path,
                        help="OpenSSH package/profile directory; defaults to ssh-keygen's package")
    parser.add_argument("--cleanup-previous", type=Path, action="append", default=[],
                        help="remove a previous disposable Podman fixture before retrying; repeatable")
    parser.add_argument("--output", type=Path, required=True, help="new log/report directory")
    args = parser.parse_args()
    if args.cleanup_previous and args.backend != "podman":
        parser.error("--cleanup-previous requires --backend podman")
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    report_path = output / "report.json"
    report = {"status": "running", "backend": args.backend, "checks": []}
    report_path.write_text(json.dumps(report) + "\n")
    temporary = Path(tempfile.mkdtemp(prefix="pylon-box-"))
    probe = None
    passed = False
    try:
        probe = Probe(output, temporary, args.backend, args.podman,
                      args.openssh, args.cleanup_previous)
        report = probe.report
        probe.run()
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
        report_path.write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": report["status"], "checks": len(report.get("checks", [])),
                      "report": str(output / "report.json")}))
    return 0 if report["status"] == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
