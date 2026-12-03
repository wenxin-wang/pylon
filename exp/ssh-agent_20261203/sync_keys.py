"""Incremental key updates for an owned test agent, with host-only bookkeeping.

The caller supplies ssh-add execution and stop callbacks bound to ONE dedicated
agent. This is an experiment, not an interface for an arbitrary socket or PID.
"""

import base64
from dataclasses import dataclass
import fcntl
import hashlib
import json
import os
from pathlib import Path
import tempfile


def public_key(text):
    kind, encoded, *_ = text.strip().split()
    base64.b64decode(encoded, validate=True)
    return f"{kind} {encoded}"


@dataclass(frozen=True)
class Key:
    # The controller must verify this public/private pair before handing it here.
    public: str
    private_file: Path
    destinations: tuple = ()
    known_hosts: Path | None = None

    def description(self, trust):
        if self.destinations and self.known_hosts is None:
            raise ValueError("destination constraints require explicit known_hosts")
        return {"private_file": str(self.private_file),
                "destinations": list(self.destinations),
                "known_hosts_sha256": hashlib.sha256(trust).hexdigest()
                if trust is not None else None}


class UpdateFailed(RuntimeError):
    """An update failed; prior successful changes remain recorded."""


class AgentStopped(UpdateFailed):
    """Further key service could not be trusted, so the owned agent was stopped."""


class KeySync:
    def __init__(self, directory, socket_path, execute, stop):
        self.directory = Path(directory)
        self.socket = str(socket_path)
        self.execute = execute
        self.stop = stop

    def locked(self):
        self.directory.mkdir(mode=0o700, parents=True, exist_ok=True)
        lock = os.fdopen(os.open(self.directory / "lock", os.O_CREAT | os.O_RDWR, 0o600), "a")
        try:
            fcntl.flock(lock, fcntl.LOCK_EX)
        except BaseException:
            lock.close()
            raise
        return lock

    def save(self, state):
        # Keep the lock on a separate inode; replace only the JSON state file.
        descriptor, name = tempfile.mkstemp(dir=self.directory, prefix="state-")
        try:
            with os.fdopen(descriptor, "w") as stream:
                json.dump(state, stream, indent=2)
                stream.write("\n")
                stream.flush()
                os.fsync(stream.fileno())
            os.replace(name, self.directory / "state.json")
        finally:
            Path(name).unlink(missing_ok=True)

    def initialize(self):
        """Called once by the controller BEFORE it supplies any host keys."""
        with self.locked():
            if (self.directory / "state.json").exists():
                raise FileExistsError("refusing to overwrite managed-key history")
            self.save({"version": 1, "socket": self.socket, "managed": {}, "pending": {}})

    def abort(self, reason):
        self.stop()  # The caller owns and waits for this process; never kill a supplied PID.
        raise AgentStopped(reason)

    def identities(self):
        try:
            result = self.execute("-L")
            if result.returncode == 0:
                return {public_key(line) for line in result.stdout.splitlines()}
            if result.returncode == 1 and result.stdout.strip() == "The agent has no identities.":
                return set()
        except Exception as error:
            self.abort(f"cannot inspect managed identities: {error}")
        self.abort("cannot inspect managed identities; see ssh-add logs")

    def remove(self, key):
        if key not in self.identities():
            return
        try:
            # Public key comes from host bookkeeping, not a possibly deleted .pub file.
            self.execute("-k", "-d", "-", input_text=key + "\n")
        except Exception:
            # A timeout may happen after the operation took effect. Check the result.
            pass
        if key in self.identities():
            self.abort("cannot confirm revocation; stopped the dedicated agent")

    def apply(self, desired_keys):
        desired = {}
        descriptions = {}
        trust_snapshots = {}
        preparation_errors = {}
        for key in desired_keys:
            name = public_key(key.public)
            if name in desired:
                raise ValueError("one public key must have one host-managed configuration")
            desired[name] = key
            try:
                trust_snapshots[name] = key.known_hosts.read_bytes() if key.known_hosts else None
                descriptions[name] = key.description(trust_snapshots[name])
            except (OSError, ValueError) as error:
                # Preparation failure must not prevent revoking superseded grants.
                preparation_errors[name] = error

        with self.locked():
            try:
                state = json.loads((self.directory / "state.json").read_text())
                if (state["version"] != 1 or state["socket"] != self.socket
                        or not isinstance(state["managed"], dict)
                        or not isinstance(state["pending"], dict)
                        or any(not isinstance(value, dict) for group in ("managed", "pending")
                               for value in state[group].values())):
                    raise ValueError("invalid state version, socket or identity maps")
                for name in {*state["managed"], *state["pending"]}:
                    if public_key(name) != name:
                        raise ValueError("invalid public key in state")
            except Exception as error:
                self.abort(f"cannot trust host-managed history: {error}")

            # A previous process may have exited between loading a key and saving
            # success. Remove these uncertain loads before retrying their grants.
            for name in list(state["pending"]):
                self.remove(name)
                state["managed"].pop(name, None)
                del state["pending"][name]
                self.save(state)

            # Revoke first. For tightened constraints, the old identity must be
            # absent before attempting to load its replacement.
            for name, old in list(state["managed"].items()):
                if descriptions.get(name) != old:
                    self.remove(name)
                    del state["managed"][name]
                    self.save(state)

            present = self.identities()
            added = 0
            for name, key in desired.items():
                if name in preparation_errors:
                    raise UpdateFailed("cannot prepare replacement; superseded grants "
                                       "stay revoked") from preparation_errors[name]
                if name in state["managed"] and name in present:
                    continue
                if name not in state["managed"] and name in present:
                    raise UpdateFailed("public key already present without host ownership; "
                                       "explicitly resolve the ownership conflict")
                # Persist intent BEFORE loading: a retry can clean up even if the
                # controller is interrupted or its next state write fails.
                state["pending"][name] = descriptions[name]
                self.save(state)
                try:
                    # Load from the same trust bytes whose digest we record, even
                    # if the original known_hosts is replaced during this update.
                    with tempfile.NamedTemporaryFile(dir=self.directory) as trust_file:
                        args = ["-k"]  # Do not implicitly load adjacent certificates.
                        if trust_snapshots[name] is not None:
                            trust_file.write(trust_snapshots[name])
                            trust_file.flush()
                            args.extend(["-H", trust_file.name])
                        for destination in key.destinations:
                            args.extend(["-h", destination])
                        args.append(str(key.private_file))
                        result = self.execute(*args)
                    loaded = name in self.identities()
                    if result.returncode == 0 and not loaded:
                        self.abort("loader succeeded without the expected public key; "
                                   "cannot safely account for the imported identity")
                    loaded = loaded and result.returncode == 0
                except AgentStopped:
                    raise
                except Exception:
                    loaded = False
                if not loaded:
                    self.remove(name)
                    del state["pending"][name]
                    self.save(state)
                    raise UpdateFailed("loading failed; revoked keys stay removed, "
                                       "other granted and client-added keys remain")
                state["managed"][name] = descriptions[name]
                del state["pending"][name]
                self.save(state)
                added += 1
            return {"added": added, "managed": len(state["managed"])}
