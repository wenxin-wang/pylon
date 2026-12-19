"""Host login for the dedicated privileged box. Only public data and the socket are mounted."""

import os
from pathlib import Path
import stat
import subprocess
import time

from pylon.box.config import BoxError, ensure_private_dir, resolve_tool
from pylon.policy.box_policy import HOST_LOOPBACK

MOUNT = Path("/run/box-agent")
NETWORK = f"pasta:--map-host-loopback,{HOST_LOOPBACK}"


def client_config(port):
    return f"""Host pylon-host
    HostName {HOST_LOOPBACK}
    Port {port}
    HostKeyAlias pylon-host
    UserKnownHostsFile {MOUNT}/known_hosts
    GlobalKnownHostsFile none
    StrictHostKeyChecking yes
    BatchMode yes
    IdentitiesOnly yes
    IdentityFile {MOUNT}/login.pub
    PreferredAuthentications publickey
    IdentityAgent {MOUNT}/agent.sock
"""


def _ssh_add(directory, profile, *args, stdin=subprocess.DEVNULL):
    binary = resolve_tool("ssh-add", profile, allow_path=profile is None)
    try:
        result = subprocess.run(
            [binary, *args], stdin=stdin, capture_output=True, timeout=5,
            env={"SSH_AUTH_SOCK": str(directory / "agent.sock"), "SSH_ASKPASS_REQUIRE": "never"},
            start_new_session=True,
        )
    except subprocess.TimeoutExpired:
        raise BoxError("timed out contacting the dedicated SSH agent") from None
    if args == ("-L",) and result.returncode == 1 and result.stdout.strip() == b"The agent has no identities.":
        return b""
    if result.returncode:
        raise BoxError("ssh-add failed for the dedicated host identity")
    return result.stdout


def launch(runtime, uid, profile):
    directory = ensure_private_dir(runtime / "ssh", uid, strict_existing_mode=True)
    binary = resolve_tool("ssh-agent", profile, allow_path=profile is None)
    return subprocess.Popen(
        [binary, "-D", "-P", "", "-a", directory / "agent.sock"],
        stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
        start_new_session=True, env={},
    )


def load(layout, runtime, profile, process, port):
    directory = runtime / "ssh"
    source = layout.host_config.parent / "privileged-ssh"
    info = source.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != layout.uid or info.st_mode & 0o077:
        raise BoxError(f"expected private host SSH directory: {source}")
    host = source / "host.pub"
    if host.is_symlink() or not host.is_file():
        raise BoxError(f"expected a regular host public key: {host}")
    fields = host.read_bytes().split()
    if len(fields) < 2 or fields[0] != b"ssh-ed25519":
        raise BoxError(f"expected the verified Ed25519 host public key in {host}")
    known = directory / "known_hosts"
    known.write_bytes(b"pylon-host " + b" ".join(fields[:2]) + b"\n")
    (directory / "config").write_text(client_config(port), encoding="ascii")

    deadline = time.monotonic() + 5
    while not (directory / "agent.sock").is_socket():
        if process.poll() is not None or time.monotonic() >= deadline:
            raise BoxError("dedicated SSH agent did not start")
        time.sleep(0.02)

    # Pass only the checked file descriptor. Never load an adjacent certificate,
    # consult a desktop keyring, or try the user's default SSH identities.
    fd = os.open(source / "id_ed25519", os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    with os.fdopen(fd, "rb") as key:
        info = os.fstat(fd)
        if not stat.S_ISREG(info.st_mode) or info.st_uid != layout.uid or info.st_mode & 0o077:
            raise BoxError("expected a private regular host login key owned by the box owner")
        _ssh_add(directory, profile, "-H", known, "-h", f"{layout.owner_name}@pylon-host", "-", stdin=key)
    identity = _ssh_add(directory, profile, "-L")
    if not identity.startswith(b"ssh-ed25519 ") or len(identity.splitlines()) != 1:
        raise BoxError("expected one dedicated Ed25519 SSH identity")
    (directory / "login.pub").write_bytes(identity)
    (runtime / "host-ssh.pub").write_bytes(identity)


def active(runtime, port):
    directory = runtime / "ssh"
    saved = runtime / "host-ssh.pub"
    return (saved.is_file() and saved.read_bytes().startswith(b"ssh-ed25519 ")
            and (directory / "agent.sock").is_socket()
            and (directory / "config").read_text() == client_config(port))


def revoke(runtime, profile):
    """Remove only the host-provided key, even if the source key has changed."""
    saved = runtime / "host-ssh.pub"
    identity = saved.read_bytes()
    if identity == b"revoked\n":
        return
    if not identity.startswith(b"ssh-ed25519 ") or len(identity.splitlines()) != 1:
        raise BoxError("invalid host SSH identity record")

    # A locked agent also reports an empty list. Require acknowledgement
    # of deletion before accepting a negative inventory check.
    with saved.open("rb") as public:
        _ssh_add(runtime / "ssh", profile, "-d", "-", stdin=public)
    keys = _ssh_add(runtime / "ssh", profile, "-L").splitlines()
    if any(key.split()[:2] == identity.split()[:2] for key in keys):
        raise BoxError("could not confirm removal of host SSH identity")
    saved.write_bytes(b"revoked\n")
