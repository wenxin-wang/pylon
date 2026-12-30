"""Generate disposable box rootfs, in-box init script, nested Podman config and GPU mounts."""

import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys

from pylon.box.config import (
    BOX_HELPERS_MOUNT,
    BOX_RUN_MOUNT,
    BOX_WRAPPERS_MOUNT,
    BoxError,
    CREDENTIALS_MOUNT,
    NESTED_SUBID_COUNT,
    NESTED_SUBID_START,
    NETWORK_READY_NAME,
    PASEO_SOCKET_NAME,
    POLICY_MOUNT,
    PROFILES_MOUNT,
    PUBLISH_MOUNT,
    podman_env,
    resolve_tool,
)


def discover_gpu_mounts(dev_dri=Path("/dev/dri"), sys_dev_char=Path("/sys/dev/char")):
    """Discover /dev/dri/renderD* devices and minimal read-only sysfs paths for Mesa."""
    if not dev_dri.is_dir():
        return [], []
    devices = []
    sysfs_dirs = []
    seen_sysfs = set()
    for entry in sorted(dev_dri.iterdir()):
        if not entry.name.startswith("renderD"):
            continue
        try:
            st = entry.stat()
        except OSError:
            continue
        if not stat.S_ISCHR(st.st_mode):
            continue
        devices.append(entry)
        major = os.major(st.st_rdev)
        minor = os.minor(st.st_rdev)
        char_link = sys_dev_char / f"{major}:{minor}"
        if char_link.exists():
            resolved = char_link.resolve()
            device_dir = resolved.parent.parent if resolved.parent.name == "drm" else resolved.parent
            if device_dir.is_dir() and str(device_dir) not in seen_sysfs:
                seen_sysfs.add(str(device_dir))
                sysfs_dirs.append(device_dir)
    mounts = []
    if devices and sys_dev_char.is_dir():
        mounts.append((sys_dev_char, str(sys_dev_char), True))
        for directory in sysfs_dirs:
            mounts.append((directory, str(directory), True))
    return devices, mounts


def render_box_init_script(
    *,
    uid,
    gid,
    owner_home,
    nested_podman,
    wait_for_network=False,
    newuidmap_bin=None,
    newgidmap_bin=None,
    setcap_bin=None,
    paseo_bin=None,
    agent_connect_bin=None,
    schedule_guard_bin=None,
    sleep_bin=None,
):
    """Generate the in-box init script that sets up nested Podman helpers, drops privileges, and execs."""
    network_ready_expr = f"Path({str(BOX_RUN_MOUNT / NETWORK_READY_NAME)!r})" if wait_for_network else "None"
    return f"""#!/usr/bin/env python3
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import time

UID = {uid}
GID = {gid}
OWNER_HOME = Path({str(owner_home)!r})
HELPERS_DIR = Path({str(BOX_HELPERS_MOUNT)!r})
PASEO_SOCK = Path({str(BOX_RUN_MOUNT / PASEO_SOCKET_NAME)!r})
NETWORK_READY = {network_ready_expr}
NETWORK_READY_TIMEOUT = 30.0
NESTED_PODMAN = {bool(nested_podman)!r}
NEWUIDMAP = {str(newuidmap_bin) if newuidmap_bin else None!r}
NEWGIDMAP = {str(newgidmap_bin) if newgidmap_bin else None!r}
SETCAP = {str(setcap_bin) if setcap_bin else None!r}
PASEO_BIN = {str(paseo_bin) if paseo_bin else None!r}
AGENT_CONNECT_BIN = {str(agent_connect_bin) if agent_connect_bin else None!r}
SCHEDULE_GUARD_BIN = {str(schedule_guard_bin) if schedule_guard_bin else None!r}
SLEEP_BIN = {str(sleep_bin) if sleep_bin else None!r}


def setup_nested_podman():
    HELPERS_DIR.mkdir(mode=0o755, parents=True, exist_ok=True)
    os.chmod(HELPERS_DIR, 0o755)
    for src, cap in ((NEWUIDMAP, "cap_setuid=ep"), (NEWGIDMAP, "cap_setgid=ep")):
        src_path = Path(src)
        dst = HELPERS_DIR / src_path.name
        shutil.copyfile(src_path, dst)
        os.chown(dst, 0, 0)
        os.chmod(dst, 0o755)
        subprocess.run([SETCAP, cap, str(dst)], check=True)


def wait_for_network_ready():
    deadline = time.monotonic() + NETWORK_READY_TIMEOUT
    while not NETWORK_READY.exists():
        if time.monotonic() >= deadline:
            raise SystemExit(f"timed out waiting for network isolation marker {{NETWORK_READY}}")
        time.sleep(0.02)


def main():
    if NESTED_PODMAN and os.geteuid() == 0:
        setup_nested_podman()
    if os.geteuid() == 0:
        os.setgid(GID)
        os.setuid(UID)
    if NETWORK_READY is not None:
        wait_for_network_ready()
    if PASEO_BIN:
        (OWNER_HOME / ".paseo/paseo.pid").unlink(missing_ok=True)
        PASEO_SOCK.unlink(missing_ok=True)
        if AGENT_CONNECT_BIN:
            # The listener waits for Paseo and lives in the same container.
            _listener = subprocess.Popen(
                [AGENT_CONNECT_BIN, "agent-connect", "listen"], stdin=subprocess.DEVNULL,
            )
        if SCHEDULE_GUARD_BIN:
            _guard = subprocess.Popen(
                [SCHEDULE_GUARD_BIN, "schedule-guard", "serve"], stdin=subprocess.DEVNULL,
            )
        os.execv(PASEO_BIN, [PASEO_BIN, "daemon", "run", "--home", str(OWNER_HOME / ".paseo")])
    os.execv(SLEEP_BIN, [SLEEP_BIN, "infinity"])


if __name__ == "__main__":
    main()
"""


def remove_tree(path, layout, *, podman_bin=None, host_profile=None):
    """Remove a runtime directory, falling back to 'podman unshare' for subuid-owned entries."""
    if not path.exists() and not path.is_symlink():
        return
    shutil.rmtree(path, ignore_errors=True)
    if not path.exists() and not path.is_symlink():
        return
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(podman_bin) if podman_bin else resolve_tool("podman", profile, allow_path=profile is None)
    result = subprocess.run(
        [str(binary), "unshare", "rm", "-rf", "--", str(path)],
        env=podman_env(layout, host_profile=host_profile),
        capture_output=True, text=True,
    )
    if result.returncode != 0 or path.exists():
        detail = result.stderr.strip() or f"path still exists: {path}"
        raise BoxError(f"failed to remove {path}: {detail}")


def chown_rootfs_etc(rootfs, paths, layout, *, podman_bin=None, host_profile=None):
    """Set rootfs /etc system files to be owned by in-box root (0:0) via podman unshare.

    Under rootless Podman with --userns=keep-id, host UID maps to the same UID inside the
    container while the first subordinate ID (uid 1 in 'podman unshare') maps to container 0:0.
    """
    if not paths:
        return
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(podman_bin) if podman_bin else resolve_tool("podman", profile, allow_path=profile is None)
    result = subprocess.run(
        [str(binary), "unshare", "chown", "1:1", "--", *(str(p) for p in paths)],
        env=podman_env(layout, host_profile=host_profile),
        capture_output=True, text=True,
    )
    if result.returncode != 0:
        detail = result.stderr.strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to chown rootfs system files: {detail}")


def _mkdir_rootfs_dir(rootfs, rel):
    target = rootfs / rel
    target.mkdir(parents=True, exist_ok=True)
    current = target
    while True:
        current.chmod(0o755)
        if current == rootfs:
            break
        current = current.parent


def _write_rootfs_file(path, content, *, mode=0o644):
    path.write_text(content, encoding="utf-8")
    path.chmod(mode)


def has_fhs_loader(guest_profile):
    lib = guest_profile / "lib"
    return lib.is_dir() and any(
        path.is_file() and os.access(path, os.X_OK) for path in lib.glob("ld-linux-*.so.*")
    )


def _setup_fhs_rootfs(rootfs, guest_profile, root_owned):
    if not has_fhs_loader(guest_profile):
        print(f"warning: no Linux loader in {guest_profile}/lib, skipping FHS setup", file=sys.stderr)
        return False

    lib = (guest_profile / "lib").resolve()
    for rel in ("lib", "lib64", "usr/lib", "usr/lib64"):
        (rootfs / rel).symlink_to(lib)
    conf = rootfs / "etc/ld.so.conf"
    _write_rootfs_file(conf, f"{lib}\n")
    root_owned.append(conf)

    # Use the pinned guest tools and never update symlinks in the store.
    cache = rootfs / "etc/ld.so.cache"
    for ldconfig in (guest_profile / "sbin/ldconfig", guest_profile / "bin/ldconfig"):
        if not ldconfig.is_file() or not os.access(ldconfig, os.X_OK):
            continue
        result = subprocess.run(
            [str(ldconfig), "-C", str(cache), "-f", str(conf), "-X"],
            capture_output=True, text=True,
        )
        if result.returncode:
            raise BoxError(f"ldconfig failed: {result.stderr.strip()}")
        cache.chmod(0o644)
        root_owned.append(cache)
        break
    else:
        print(f"warning: no ldconfig in {guest_profile}, /etc/ld.so.cache was not generated",
              file=sys.stderr)
    return True


def codex_hooks(current):
    """Select explicit entry points at boot. Updates still replace the scripts."""
    handlers = []
    for path in sorted((current / "skills").glob("*/scripts/pylon-codex.py")):
        name = path.parents[1].name
        if not re.fullmatch(r"[\w-]+", name, re.ASCII) or not path.is_file():
            continue
        script = f'"$HOME/.agents/skills/{name}/scripts/pylon-codex.py"'
        # A skill can disappear between box starts. Never copy a shell command
        # from a skill or look up a user-writable executable on PATH.
        env = "PYLON_HOOK_HARNESS=codex"
        handler = {"type": "command"}
        if name == "workshop":
            # The entry and wiki index share one handler. Policy updates also
            # reach boxes that still have the old, smaller registration.
            limit = 5000
            handler["additionalContextLimit"] = limit
            env += f" PYLON_CODEX_CONTEXT_LIMIT={limit}"
        handler["command"] = f"if [ -f {script} ]; then {env} /usr/bin/python3 -I {script}; fi"
        handlers.append(handler)
    return {"hooks": {"SessionStart": [{"hooks": handlers}]} if handlers else {}}


def build_rootfs(
    rootfs,
    guest_profile,
    layout,
    *,
    ca_bundle=None,
    podman_bin=None,
    host_profile=None,
    nested_podman=False,
    fuse_overlayfs_bin=None,
    init_script=None,
    extra_mount_dirs=(),
    chown_root_files=False,
    opencode_wrapper=False,
    fhs=False,
):
    """Rebuild the disposable root and report whether the FHS loader was configured."""
    remove_tree(rootfs, layout, podman_bin=podman_bin, host_profile=host_profile)
    rootfs.mkdir(mode=0o755, parents=True)
    rootfs.chmod(0o755)
    dirs = [
        "etc",
        "etc/codex",
        "etc/containers",
        "etc/ssl/certs",
        "bin",
        "usr/bin",
        "gnu/store",
        str(layout.owner_home).lstrip("/"),
        str(BOX_RUN_MOUNT).lstrip("/"),
        str(BOX_HELPERS_MOUNT).lstrip("/"),
        str(POLICY_MOUNT).lstrip("/"),
        str(PROFILES_MOUNT).lstrip("/"),
        str(CREDENTIALS_MOUNT).lstrip("/"),
        str(PUBLISH_MOUNT).lstrip("/"),
        "tmp",
        "var/tmp",
        "proc",
        "sys",
        "dev",
    ]
    for mount_dir in extra_mount_dirs:
        dirs.append(str(mount_dir).lstrip("/"))
    for rel in dirs:
        _mkdir_rootfs_dir(rootfs, rel)

    shell = guest_profile / "bin/bash"
    if not shell.exists():
        shell = guest_profile / "bin/sh"
    if not shell.exists():
        raise BoxError(f"guest profile {guest_profile} is missing bin/bash and bin/sh")
    shell_resolved = shell.resolve()
    (rootfs / "bin/sh").symlink_to(shell_resolved)

    # Keep system registration out of the shared snapshot. Older policy writers
    # publish the same skill files but know nothing about Codex.
    hooks = codex_hooks(layout.policy_snapshot_dir / "current")
    _write_rootfs_file(rootfs / "etc/codex/hooks.json", json.dumps(hooks, indent=2) + "\n")
    _write_rootfs_file(rootfs / "etc/codex/config.toml", "[features]\nomit_skill_descriptions = false\n")
    (rootfs / "usr/bin/python3").symlink_to((guest_profile / "bin/python3").resolve())

    env_bin = guest_profile / "bin/env"
    if env_bin.exists():
        (rootfs / "usr/bin/env").symlink_to(env_bin.resolve())

    root_owned = []
    fhs_enabled = bool(fhs) and _setup_fhs_rootfs(rootfs, guest_profile, root_owned)
    passwd_path = rootfs / "etc/passwd"
    _write_rootfs_file(
        passwd_path,
        f"root:x:0:0:root:/root:{shell_resolved}\n"
        f"{layout.owner_name}:x:{layout.uid}:{layout.gid}:box:{layout.owner_home}:{shell_resolved}\n",
    )
    root_owned.append(passwd_path)

    group_path = rootfs / "etc/group"
    _write_rootfs_file(
        group_path,
        f"root:x:0:\n{layout.owner_name}:x:{layout.gid}:\n",
    )
    root_owned.append(group_path)

    subuid_path = rootfs / "etc/subuid"
    _write_rootfs_file(
        subuid_path,
        f"{layout.owner_name}:{NESTED_SUBID_START}:{NESTED_SUBID_COUNT}\n",
    )
    root_owned.append(subuid_path)

    subgid_path = rootfs / "etc/subgid"
    _write_rootfs_file(
        subgid_path,
        f"{layout.owner_name}:{NESTED_SUBID_START}:{NESTED_SUBID_COUNT}\n",
    )
    root_owned.append(subgid_path)

    _write_rootfs_file(
        rootfs / "etc/nsswitch.conf",
        "passwd: files\ngroup: files\nhosts: files dns\n",
    )
    _write_rootfs_file(
        rootfs / "etc/hosts",
        "127.0.0.1 localhost\n::1 localhost\n",
    )

    if nested_podman:
        _write_rootfs_file(
            rootfs / "etc/containers/policy.json",
            '{"default": [{"type": "insecureAcceptAnything"}]}\n',
        )
        _write_rootfs_file(
            rootfs / "etc/containers/registries.conf",
            'unqualified-search-registries = ["docker.io"]\n',
        )
        storage_lines = [
            '[storage]',
            'driver = "overlay"',
            '',
            '[storage.options]',
            'ignore_chown_errors = "true"',
        ]
        if fuse_overlayfs_bin is not None:
            storage_lines += [
                '',
                '[storage.options.overlay]',
                f'mount_program = "{fuse_overlayfs_bin}"',
            ]
        _write_rootfs_file(
            rootfs / "etc/containers/storage.conf",
            "\n".join(storage_lines) + "\n",
        )

    if init_script is not None:
        init_path = rootfs / "etc/pylon-box-init.py"
        _write_rootfs_file(init_path, init_script, mode=0o755)
        root_owned.append(init_path)

    if opencode_wrapper:
        wrappers = BOX_WRAPPERS_MOUNT.relative_to("/")
        _mkdir_rootfs_dir(rootfs, wrappers)
        wrapper = rootfs / wrappers / "opencode"
        shutil.copyfile(Path(__file__).resolve().with_name("opencode_wrapper.py"), wrapper)
        wrapper.chmod(0o755)
        root_owned.append(wrapper)

    if ca_bundle is not None:
        ca_path = rootfs / "etc/ssl/certs/ca-certificates.crt"
        ca_path.touch()
        ca_path.chmod(0o644)

    if chown_root_files:
        chown_rootfs_etc(rootfs, root_owned, layout, podman_bin=podman_bin, host_profile=host_profile)
    return fhs_enabled


def find_ca_bundle(guest_profile):
    for candidate in (
        guest_profile / "etc/ssl/certs/ca-certificates.crt",
        Path("/etc/ssl/certs/ca-certificates.crt"),
    ):
        if candidate.is_file():
            return candidate.resolve()
    return None
