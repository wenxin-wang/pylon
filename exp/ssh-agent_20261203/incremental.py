"""Run incremental updates against disposable OpenSSH agents, preserving client keys."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
import threading
import traceback
import tempfile

from run import Probe
from sync_keys import AgentStopped, Key, KeySync, UpdateFailed, public_key


class IncrementalProbe(Probe):
    def key(self, name, **constraints):
        path = self.root / name
        public = (self.root / f"{name}.pub").read_text()
        # The updater requires a verified pair. Only unencrypted fixture keys are
        # prepared here; real host unlock/provisioning is outside this experiment.
        derived = self.command("ssh-keygen", "-y", "-P", "", "-f", path).stdout
        if public_key(derived) != public_key(public):
            raise AssertionError("fixture public/private key mismatch")
        return Key(public, path, **constraints)

    def updater(self, path, process, directory, execute=None):
        def run(*args, **kwargs):
            return self.command("ssh-add", *args, agent=path, success=None, **kwargs)
        return KeySync(directory, path, execute or run, lambda: self.stop(process))

    def usable(self, agent, name, success=True):
        self.command("ssh-add", "-T", self.root / f"{name}.pub",
                     agent=agent, success=success)

    def expect_failure(self, exception, operation):
        try:
            operation()
        except exception as error:
            self.sequence += 1
            (self.output / f"{self.sequence:02d}-expected-failure.log").write_text(
                traceback.format_exc())
            return str(error)
        raise AssertionError(f"expected {exception.__name__}")

    def run(self):
        self.report["version"] = self.command("ssh", "-V").stderr.strip()
        for name in ("key-a", "key-b", "key-c", "extra", "host-a", "revocable"):
            self.command("ssh-keygen", "-q", "-t", "ed25519", "-N", "",
                         "-C", name, "-f", self.root / name)
        a, b, c, extra = (self.key(name) for name in ("key-a", "key-b", "key-c", "extra"))
        path, process = self.start("incremental")
        inode = path.stat().st_ino
        directory = self.root / "host-state"
        sync = self.updater(path, process, directory)
        sync.initialize()
        self.command("ssh-add", extra.private_file, agent=path)
        sync.apply([a])
        self.usable(path, "key-a")
        self.usable(path, "extra")
        self.check("initial host grant preserves a client-added key",
                   self.identities(path, "key-a", "extra"))

        sync.apply([b])
        self.usable(path, "key-a", False)
        self.usable(path, "key-b")
        self.usable(path, "extra")
        self.check("A plus client X becomes B plus client X",
                   self.identities(path, "key-b", "extra"))
        result = sync.apply([b])
        self.check("unchanged apply does not reload or replace the socket",
                   result["added"] == 0 and path.stat().st_ino == inode
                   and process.poll() is None)
        self.command("ssh-add", "-k", "-d", "-", agent=path,
                     input_text=b.public)
        result = sync.apply([b])
        self.usable(path, "key-b")
        self.check("missing managed key is restored without deleting client keys",
                   result["added"] == 1 and self.identities(path, "key-b", "extra"))
        self.command("ssh-add", "-k", "-d", "-", agent=path, input_text=b.public)
        sync.apply([])
        self.check("already absent managed key is treated as successfully revoked",
                   self.identities(path, "extra") and process.poll() is None)
        sync.apply([b])

        known_hosts = self.root / "known_hosts"
        known_hosts.write_text("host-a.invalid " + (self.root / "host-a.pub").read_text())
        constrained = self.key("key-b", destinations=("test@host-a.invalid",),
                               known_hosts=known_hosts)
        sync.apply([constrained])
        self.usable(path, "key-b", False)
        self.usable(path, "extra")
        self.check("constraint replacement preserves the client key",
                   self.identities(path, "key-b", "extra"))
        known_hosts.write_text(known_hosts.read_text() + "# trust source refreshed\n")
        result = sync.apply([constrained])
        self.check("changed trust content at the same path triggers an update",
                   result["added"] == 1 and self.identities(path, "key-b", "extra"))

        trust_bytes = known_hosts.read_bytes() + b"# snapshot test\n"
        known_hosts.write_bytes(trust_bytes)
        def replace_trust_during_load(*args, **kwargs):
            if "-H" in args:
                known_hosts.write_bytes(b"")
            return self.command("ssh-add", *args, agent=path, success=None, **kwargs)
        result = self.updater(path, process, directory, replace_trust_during_load).apply([constrained])
        self.check("key load uses the recorded trust snapshot despite source replacement",
                   result["added"] == 1 and known_hosts.read_bytes() == b""
                   and self.identities(path, "key-b", "extra"))
        known_hosts.write_bytes(trust_bytes)

        missing_trust = self.key("key-b", destinations=("test@host-a.invalid",),
                                known_hosts=self.root / "missing-known-hosts")
        self.expect_failure(UpdateFailed, lambda: sync.apply([missing_trust]))
        self.usable(path, "extra")
        self.check("missing trust source does not prevent revoking the old identity",
                   self.identities(path, "extra") and process.poll() is None)
        sync.apply([constrained])

        bad_constraint = self.key("key-b", destinations=("test@missing.invalid",),
                                  known_hosts=known_hosts)
        self.expect_failure(UpdateFailed, lambda: sync.apply([bad_constraint]))
        self.usable(path, "key-b", False)
        self.usable(path, "extra")
        state = json.loads((directory / "state.json").read_text())
        self.check("failed replacement leaves old access revoked and client key usable",
                   self.identities(path, "extra") and not state["managed"]
                   and not state["pending"] and process.poll() is None)

        bad_file = Key(c.public, self.root / "missing-private-key")
        self.expect_failure(UpdateFailed, lambda: sync.apply([a, b, bad_file]))
        self.usable(path, "key-a")
        self.usable(path, "key-b")
        self.usable(path, "extra")
        state = json.loads((directory / "state.json").read_text())
        self.check("failed addition retains and records earlier valid grants",
                   len(state["managed"]) == 2 and not state["pending"]
                   and self.identities(path, "key-a", "key-b", "extra"))
        self.expect_failure(UpdateFailed, lambda: sync.apply([a, b, extra]))
        self.check("same-public-key ownership conflict is explicit",
                   self.identities(path, "key-a", "key-b", "extra"))

        sync.apply([a])
        def interrupt_after_load(*args, **kwargs):
            result = self.command("ssh-add", *args, agent=path, success=None, **kwargs)
            if args == ("-k", str(b.private_file)):
                raise KeyboardInterrupt("injected controller interruption after real key load")
            return result
        interrupted = self.updater(path, process, directory, interrupt_after_load)
        self.expect_failure(KeyboardInterrupt, lambda: interrupted.apply([a, b]))
        self.usable(path, "key-b")
        state = json.loads((directory / "state.json").read_text())
        self.check("interrupted load has durable pending public-key bookkeeping",
                   public_key(b.public) in state["pending"])
        sync = self.updater(path, process, directory)
        sync.apply([a])
        self.usable(path, "key-b", False)
        self.usable(path, "extra")
        self.check("retry revokes an interrupted load even after its grant is removed",
                   self.identities(path, "key-a", "extra"))

        # Hold the first updater inside a real load while another controller tries
        # to update the same agent. Only controller operations share this lock.
        entered, release, second_started, second_executed = (threading.Event() for _ in range(4))
        def pause_after_load(*args, **kwargs):
            result = self.command("ssh-add", *args, agent=path, success=None, **kwargs)
            if args == ("-k", str(b.private_file)):
                entered.set()
                if not release.wait(5):
                    raise RuntimeError("test controller was not released")
            return result
        def observe_second(*args, **kwargs):
            second_executed.set()
            return self.command("ssh-add", *args, agent=path, success=None, **kwargs)
        def second_update():
            second_started.set()
            return self.updater(path, process, directory, observe_second).apply([a])
        with ThreadPoolExecutor(max_workers=2) as pool:
            first = pool.submit(self.updater(path, process, directory, pause_after_load).apply, [b])
            try:
                if not entered.wait(5):
                    raise AssertionError("first controller did not reach its load")
                second = pool.submit(second_update)
                if not second_started.wait(5):
                    raise AssertionError("second controller did not start")
                blocked = not second_executed.wait(0.1)
            finally:
                release.set()
            first.result(timeout=5)
            second.result(timeout=5)
        self.usable(path, "key-a")
        self.check("controller updates serialize through the host state lock",
                   blocked and self.identities(path, "key-a", "extra"))

        revocable = self.key("revocable")
        sync.apply([a, revocable])
        revocable.private_file.unlink()
        (self.root / "revocable.pub").unlink()
        sync.apply([a])
        self.check("revocation uses stored public key after source files disappear",
                   self.identities(path, "key-a", "extra"))
        self.check("host bookkeeping contains no private key and has private modes",
                   "PRIVATE KEY" not in (directory / "state.json").read_text()
                   and directory.stat().st_mode & 0o777 == 0o700
                   and (directory / "state.json").stat().st_mode & 0o777 == 0o600)

        self.stop(process)
        path, process = self.start("incremental")
        sync = self.updater(path, process, directory)
        sync.apply([a])
        self.usable(path, "key-a")
        self.usable(path, "extra", False)
        self.check("agent restart restores host keys; client keys require their owner to reload",
                   self.identities(path, "key-a"))
        self.command("ssh-add", extra.private_file, agent=path)

        def refuse_removal(*args, **kwargs):
            if args == ("-k", "-d", "-"):
                # Inject failure by requesting removal of a different, absent key.
                kwargs["input_text"] = c.public
            return self.command("ssh-add", *args, agent=path, success=None, **kwargs)
        failing = self.updater(path, process, directory, refuse_removal)
        self.expect_failure(AgentStopped, lambda: failing.apply([]))
        self.command("ssh-add", "-L", agent=path, success=False)
        self.check("unconfirmed revocation stops and waits for the owned agent",
                   process.poll() is not None and not path.exists())

        path, process = self.start("mismatched-pair")
        sync = self.updater(path, process, self.root / "mismatched-state")
        sync.initialize()
        mismatched = Key(a.public, b.private_file)
        self.expect_failure(AgentStopped, lambda: sync.apply([mismatched]))
        self.check("unexpected successful key import stops the owned agent",
                   process.poll() is not None and not path.exists())

        path, process = self.start("lost-history")
        directory = self.root / "lost-history-state"
        sync = self.updater(path, process, directory)
        sync.initialize()
        sync.apply([a])
        (directory / "state.json").unlink()
        self.expect_failure(AgentStopped, lambda: sync.apply([]))
        self.check("lost host history stops the agent instead of treating old grants as client keys",
                   process.poll() is not None and not path.exists())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    output = parser.parse_args().output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    with tempfile.TemporaryDirectory(prefix="pylon-ssh-") as temporary:
        probe = IncrementalProbe(output, Path(temporary))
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
