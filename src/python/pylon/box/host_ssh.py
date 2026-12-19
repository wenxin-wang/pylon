"""Host login for the dedicated privileged box. System Shepherd owns the login socket."""

from contextlib import contextmanager
import fcntl
import json
import os
from pathlib import Path
import pwd
import shlex
import shutil
import socket
import stat
import subprocess
import time

from pylon.box.config import BoxError, atomic_write_json, ensure_private_dir, resolve_tool


MOUNT = Path("/run/box-agent")
LOGIN = Path("/run/box-ssh")
ENDPOINT = Path("/run/box-sshd")
PROXY = f"""import socket
with socket.socket(socket.AF_UNIX) as sock:
    try:
        sock.connect('{ENDPOINT}/host.sock')
    except OSError:
        raise SystemExit('pylon host SSH socket unavailable') from None
    socket.send_fds(socket.socket(fileno=1), [b'x'], [sock.fileno()])
"""


def client_config(python_bin):
    return f"""Host pylon-host
    ProxyCommand {shlex.quote(str(python_bin))} -I {LOGIN}/connect.py
    ProxyUseFdpass yes
    HostKeyAlias pylon-host
    UserKnownHostsFile {LOGIN}/known_hosts
    GlobalKnownHostsFile none
    StrictHostKeyChecking yes
    BatchMode yes
    IdentitiesOnly yes
    IdentityFile {LOGIN}/login.pub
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


def _run(command):
    try:
        result = subprocess.run(command, stdin=subprocess.DEVNULL, capture_output=True, timeout=5, env={})
    except subprocess.TimeoutExpired:
        raise BoxError(f"timed out running {command[0].name} for host SSH") from None
    if result.returncode:
        raise BoxError(f"{command[0].name} failed while preparing host SSH")


def _check_runtime(runtime, uid):
    # OpenSSH StrictModes checks ancestors of AuthorizedKeysFile up to the
    # user's home or /. In particular, the /tmp fallback cannot be used.
    home = Path(pwd.getpwuid(uid).pw_dir).resolve()
    path = runtime.resolve(strict=True)
    for directory in (path, *path.parents):
        info = directory.stat()
        if info.st_uid not in (0, uid) or info.st_mode & 0o022:
            raise BoxError("host SSH requires a secure runtime path; check PYLON_RUNTIME_DIR")
        if directory == home:
            break


def socket_dir(uid):
    return Path(f"/run/pylon-host-ssh-{uid}")


def check_socket(uid):
    path = socket_dir(uid) / "host.sock"
    try:
        info = path.lstat()
    except FileNotFoundError:
        raise BoxError("missing host SSH socket; check the pylon-host-ssh Shepherd service") from None
    parent = path.parent.lstat()
    if (not stat.S_ISDIR(parent.st_mode) or parent.st_uid not in (0, uid) or parent.st_mode & 0o022
            or not stat.S_ISSOCK(info.st_mode) or info.st_uid != uid or stat.S_IMODE(info.st_mode) != 0o600):
        raise BoxError("unsafe host SSH socket; expected mode 0600 and the box owner")


def prepare(layout, runtime, profile, process, python_bin):
    if layout.uid == 0 or layout.uid != os.getuid():
        raise BoxError("host SSH requires the non-root box owner")
    check_socket(layout.uid)
    # Podman may have created these managed directories with the caller's umask.
    if runtime.parent.name == "boxes":
        ensure_private_dir(runtime.parent, layout.uid)
    ensure_private_dir(runtime, layout.uid)
    _check_runtime(runtime, layout.uid)
    private = runtime / "ssh-private"
    public = runtime / "ssh-login"
    private.mkdir(mode=0o700)
    atomic_write_json(private / "sessions.json", [])
    public.mkdir(mode=0o700)
    keygen = resolve_tool("ssh-keygen", profile, allow_path=profile is None)
    for name in ("host", "login"):
        _run([keygen, "-q", "-t", "ed25519", "-N", "", "-C", name, "-f", private / name])
    known = public / "known_hosts"
    known.write_bytes(b"pylon-host " + (private / "host.pub").read_bytes())
    (public / "config").write_text(client_config(python_bin), encoding="utf-8")
    (public / "connect.py").write_text(PROXY, encoding="ascii")
    authorized = private / "pending"
    authorized.write_bytes(b"restrict " + (private / "login.pub").read_bytes())
    authorized.chmod(0o600)
    (private / "login.pub").rename(public / "login.pub")
    wait_ready(process, runtime / "ssh/agent.sock", "SSH agent")
    with (private / "login").open("rb") as key:
        _ssh_add(runtime / "ssh", profile, "-H", known, "-h", f"{layout.owner_name}@pylon-host", "-", stdin=key)
    (private / "login").unlink()

    _run([*server_command(layout, profile), "-t"])


def server_command(layout, profile):
    # Do not inherit the system daemon's authentication or forwarding rules.
    private = layout.box_runtime("privileged") / "ssh-private"
    sshd = resolve_tool("sshd", profile, allow_path=profile is None, subdirs=("sbin", "bin"))
    path = str(private / "authorized_keys")
    if any(c in path for c in '\n\r"\\%'):
        raise BoxError("unsupported SSH runtime path")
    return [
        sshd, "-f", "/dev/null", "-h", private / "host",
        "-o", f'AuthorizedKeysFile="{path}"', "-o", f"AllowUsers={layout.owner_name}",
        "-o", "AuthenticationMethods=publickey", "-o", "PasswordAuthentication=no",
        "-o", "KbdInteractiveAuthentication=no", "-o", "DisableForwarding=yes",
        "-o", "PermitTTY=no", "-o", "PermitUserRC=no",
    ]


@contextmanager
def session_lock(private):
    # The directory is unique to this run. Do not admit a connection that
    # waited for the lock while a stop/rebuild replaced the directory.
    fd = os.open(private, os.O_DIRECTORY | os.O_NOFOLLOW)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        if not os.path.samestat(os.fstat(fd), private.stat()):
            raise BoxError("host SSH runtime changed")
        yield
    finally:
        os.close(fd)


def enable(layout, runtime):
    private = runtime / "ssh-private"
    (private / "pending").rename(private / "authorized_keys")
    # A socket left on disk does not prove that Shepherd is accepting
    # connections or that the service can find this run's host key.
    try:
        with socket.socket(socket.AF_UNIX) as probe:
            probe.settimeout(5)
            probe.connect(str(socket_dir(layout.uid) / "host.sock"))
            # recv may return a short read even on a local stream.
            with probe.makefile("rb") as stream:
                if stream.read(4) != b"SSH-":
                    raise BoxError("host SSH service did not start sshd; check its profile and runtime directory")
                # Only our handler registers the probe in this run before exec.
                if not json.loads((private / "sessions.json").read_bytes()):
                    raise BoxError("host SSH service used a different runtime; check PYLON_RUNTIME_DIR")
    except (OSError, ValueError) as error:
        raise BoxError("cannot verify the pylon-host-ssh Shepherd service") from error


def wait_ready(process, path, description):
    deadline = time.monotonic() + 5
    while True:
        if process.poll() is not None or time.monotonic() >= deadline:
            raise BoxError(f"{description} did not start")
        if path.exists():
            return
        time.sleep(0.02)


def cleanup(runtime):
    for name in ("ssh-private", "ssh-login", "ssh"):
        directory = runtime / name
        if directory.exists():
            shutil.rmtree(directory)


def revoke(runtime, profile):
    """Remove only the host identity from this run's agent."""
    saved = runtime / "ssh-login/login.pub"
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
