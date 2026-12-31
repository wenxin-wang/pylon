"""Run the host connected-hosts daemon in a minimal bubblewrap filesystem."""

import fcntl
import json
import os
from pathlib import Path

from pylon.approvals.protocol import DECISION_SOCKET_NAME
from pylon.box.config import BoxError, ensure_private_dir, expand_owner_path, resolve_tool
from pylon.box.gc_roots import register_runtime_gc_root

CA_BUNDLE = "/etc/ssl/certs/ca-certificates.crt"
HOSTS = Path("/etc/hosts")
RESOLV = Path("/etc/resolv.conf")
APPROVALS_PLUGIN_RELPATH = Path("share/pylon/src/javascript/pylon/paseo-approvals-plugin")


def _resolve_approvals_plugin_dir(resolved_profile):
    packaged = resolved_profile / APPROVALS_PLUGIN_RELPATH
    if packaged.is_dir() and (packaged / "paseo-plugin.json").is_file():
        return packaged.resolve(strict=True)
    repo_candidate = Path(__file__).resolve().parents[4] / "src/javascript/pylon/paseo-approvals-plugin"
    if repo_candidate.is_dir() and (repo_candidate / "paseo-plugin.json").is_file():
        return repo_candidate.resolve(strict=True)
    return None


def _etc_mounts(layout, shell):
    etc = ensure_private_dir(layout.paseo_host_etc_dir, layout.uid)
    user = layout.owner_name
    files = {
        "passwd": (f"root:x:0:0:root:/root:{shell}\n"
                   f"{user}:x:{layout.uid}:{layout.gid}:{user}:{layout.owner_home}:{shell}\n"),
        "group": f"root:x:0:\n{user}:x:{layout.gid}:\n",
        "nsswitch.conf": "passwd: files\ngroup: files\nhosts: files dns\n",
    }
    args = []
    if HOSTS.is_file():
        args += ["--ro-bind", str(HOSTS), "/etc/hosts"]
    else:
        files["hosts"] = "127.0.0.1 localhost\n::1 localhost\n"
    for name, content in files.items():
        (etc / name).write_text(content, encoding="utf-8")
        args += ["--ro-bind", str(etc / name), f"/etc/{name}"]
    if RESOLV.is_file():
        args += ["--ro-bind", str(RESOLV), "/etc/resolv.conf"]
    return args


def check(layout, *, host_profile=None, paseo_home=None, listen=None):
    profile = expand_owner_path(host_profile or layout.host_profile, layout.owner_home)
    if not profile.is_dir():
        raise BoxError(f"host profile not found: {profile}")
    resolved = profile.resolve(strict=True)
    programs = {
        tool: str(resolve_tool(tool, resolved, allow_path=False))
        for tool in ("bwrap", "paseo", "git", "bash", "env")
    }
    bundle = resolved / CA_BUNDLE.lstrip("/")
    if not bundle.is_file():
        raise BoxError(f"missing CA bundle: {bundle}")

    home = expand_owner_path(paseo_home or layout.paseo_host_dir, layout.owner_home)
    if not home.is_dir() or not (home / "config.json").is_file():
        raise BoxError(f"host Paseo requires an existing {home / 'config.json'}")
    home = home.resolve(strict=True)
    protected = (
        layout.boxes_dir.resolve(), layout.podman_root.resolve(), layout.policy_snapshot_dir.resolve(),
        layout.approvals_state_dir.resolve(),
        Path(os.path.abspath(profile)), Path(os.path.abspath(layout.host_profile)),
        Path(os.path.abspath(layout.guest_profile)),
        resolved, layout.guest_profile.resolve() if layout.guest_profile.exists() else layout.guest_profile,
        layout.sources_root.resolve(), layout.session_notes_dir.resolve(), layout.runtime_base.resolve(),
    )
    if (layout.owner_home.resolve().is_relative_to(home)
            or layout.state_root.resolve().is_relative_to(home)
            or any(home.is_relative_to(path) or path.is_relative_to(home) for path in protected)):
        raise BoxError(f"expected a dedicated Paseo home: {home}")
    config = home / "config.json"
    try:
        if not isinstance(json.loads(config.read_text(encoding="utf-8")), dict):
            raise ValueError
    except (OSError, ValueError):
        raise BoxError(f"invalid Paseo config {config}") from None

    sockets = ensure_private_dir(layout.paseo_sockets_dir, layout.uid)
    ensure_private_dir(layout.approvals_dir, layout.uid)
    approvals_host = ensure_private_dir(layout.approvals_host_dir, layout.uid)
    approvals_socket = approvals_host / DECISION_SOCKET_NAME
    approvals_plugin = _resolve_approvals_plugin_dir(resolved)
    env = {
        "HOME": str(layout.owner_home),
        "USER": layout.owner_name,
        "LOGNAME": layout.owner_name,
        "PATH": str(resolved / "bin"),
        "SHELL": programs["bash"],
        "LANG": "C.UTF-8",
        "TMPDIR": "/tmp",
        "PASEO_HOME": str(home),
        "PYLON_APPROVALS_SOCKET": str(approvals_socket),
        "SSL_CERT_DIR": str(resolved / "etc/ssl/certs"),
        "SSL_CERT_FILE": CA_BUNDLE,
        "GIT_SSL_CAINFO": CA_BUNDLE,
        "NODE_EXTRA_CA_CERTS": CA_BUNDLE,
    }
    if listen is not None:
        env["PASEO_LISTEN"] = listen

    profile_mounts = (
        [] if str(resolved).startswith("/gnu/store/")
        else ["--ro-bind", str(resolved), str(resolved)]
    )
    plugin_mounts = []
    if approvals_plugin is not None:
        in_store = str(approvals_plugin).startswith("/gnu/store/")
        in_profile = approvals_plugin.is_relative_to(resolved)
        if not in_store and not in_profile:
            plugin_mounts = ["--ro-bind", str(approvals_plugin), str(approvals_plugin)]
    argv = [
        programs["bwrap"], "--unshare-user", "--uid", str(layout.uid), "--gid", str(layout.gid),
        "--unshare-pid", "--unshare-ipc", "--unshare-uts", "--die-with-parent", "--clearenv",
        "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp",
        "--dir", str(layout.owner_home),
        "--ro-bind", "/gnu/store", "/gnu/store",
        *profile_mounts,
        *plugin_mounts,
        "--symlink", programs["bash"], "/bin/sh",
        "--symlink", programs["env"], "/usr/bin/env",
        "--ro-bind", str(bundle), CA_BUNDLE,
        *_etc_mounts(layout, programs["bash"]),
        "--bind", str(home), str(home),
        "--ro-bind", str(sockets), str(sockets),
        "--ro-bind", str(approvals_host), str(approvals_host),
        "--chdir", str(layout.owner_home),
    ]
    for key, value in env.items():
        argv += ["--setenv", key, value]
    argv += ["--", programs["paseo"], "daemon", "run", "--home", str(home)]
    return {
        "host_profile": str(profile),
        "resolved_host_profile": str(resolved),
        "paseo_home": str(home),
        "paseo_sockets_dir": str(sockets),
        "approvals_host_dir": str(approvals_host),
        "approvals_socket": str(approvals_socket),
        "approvals_plugin_dir": str(approvals_plugin) if approvals_plugin is not None else None,
        "programs": programs,
        "argv": argv,
    }


def run(layout, *, host_profile=None, paseo_home=None, listen=None):
    base = ensure_private_dir(layout.runtime_base, layout.uid)
    fd = os.open(base / "paseo-host.lock", os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
    try:
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise BoxError("host Paseo daemon is already running") from None
        os.fchmod(fd, 0o600)
        plan = check(layout, host_profile=host_profile, paseo_home=paseo_home, listen=listen)
        register_runtime_gc_root(layout.gcroots_dir / "paseo-host", plan["resolved_host_profile"])
        (Path(plan["paseo_home"]) / "paseo.pid").unlink(missing_ok=True)
        os.set_inheritable(fd, True)
        # Have bwrap retain the descriptor for the lifetime of the sandbox.
        argv = plan["argv"]
        os.execv(argv[0], [argv[0], "--sync-fd", str(fd), *argv[1:]])
    finally:
        os.close(fd)
