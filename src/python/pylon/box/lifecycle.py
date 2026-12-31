"""Box lifecycle operations: create, start, stop, rebuild, enter, status, list and add-repo."""

import csv
import ctypes
from datetime import datetime, timezone
import errno
import io
import json
import os
import re
from pathlib import Path
import shutil
import signal
import socket
import stat
import subprocess
import sys
import tempfile
import time

from pylon.box import (
    agent_auth,
    codex_auth,
    host_ssh,
    network as box_network,
    paseo as box_paseo,
    publish as box_publish,
    rootfs as box_rootfs,
    shared_paths as box_shared_paths,
    snapshot as box_snapshot,
)
from pylon.box.config import (
    AGENT_CONNECT_MOUNT,
    APPROVALS_MOUNT,
    BOX_HELPERS_MOUNT,
    BOX_RUN_MOUNT,
    BOX_SHM_SIZE,
    BOX_WRAPPERS_MOUNT,
    BoxError,
    CODEX_AUTH_MOUNT,
    CREDENTIALS_MOUNT,
    DEFAULT_PUBLISH_PORT_RANGE,
    GH_CONFIG_DIR,
    GUIX_DAEMON_SOCKET,
    GUIX_DAEMON_SOCKET_DIR,
    HOT_PROFILES,
    NETWORK_READY_NAME,
    PASEO_LISTEN_URI,
    PASEO_SOCKET_NAME,
    POLICY_MOUNT,
    PROFILES_MOUNT,
    PUBLISH_MOUNT,
    PUBLISH_SOCKET_NAME,
    RESERVED_HOME_DIRS,
    atomic_write_json,
    box_lock,
    container_name,
    container_state,
    ensure_private_dir,
    expand_owner_path,
    hook_links_format,
    is_remote_url,
    load_meta,
    parse_repo_spec,
    pid_alive,
    podman_base_cmd,
    podman_env,
    read_host_config,
    resolve_tool,
    trash_lock,
    validate_box_name,
    validate_codex_seed,
)
from pylon.box.gc_roots import register_runtime_gc_root
from pylon.policy import box_policy, skills


def _check_target_overlap(layout, name, target, existing_targets):
    reserved = [layout.owner_home / rel for rel in RESERVED_HOME_DIRS]
    profiles = layout.box_guix_profiles_dir(name)
    if profiles.is_relative_to(layout.owner_home):
        reserved.append(profiles)
    for other in reserved + list(existing_targets):
        if target.is_relative_to(other) or other.is_relative_to(target):
            raise BoxError(f"repository target {target} overlaps with {other}")


def _remove_tree_fd(fd):
    for name in os.listdir(fd):
        info = os.stat(name, dir_fd=fd, follow_symlinks=False)
        if stat.S_ISDIR(info.st_mode):
            child = os.open(name, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=fd)
            try:
                _remove_tree_fd(child)
            finally:
                os.close(child)
            os.rmdir(name, dir_fd=fd)
        else:
            os.unlink(name, dir_fd=fd)


def _rename_noreplace(src_dir_fd, src_name, dst_dir_fd, dst_name):
    libc = ctypes.CDLL(None, use_errno=True)
    renameat2 = getattr(libc, "renameat2", None)
    if renameat2 is None:
        raise OSError(errno.ENOSYS, os.strerror(errno.ENOSYS))
    renameat2.argtypes = [
        ctypes.c_int, ctypes.c_char_p, ctypes.c_int, ctypes.c_char_p, ctypes.c_uint,
    ]
    renameat2.restype = ctypes.c_int
    if renameat2(
        src_dir_fd, os.fsencode(src_name), dst_dir_fd, os.fsencode(dst_name), 1
    ) != 0:
        code = ctypes.get_errno()
        raise OSError(code, os.strerror(code))


def _clone_repository(git_bin, home, owner_home, source, is_remote, target):
    parts = target.relative_to(owner_home).parts
    env = {
        "PATH": str(git_bin.parent),
        "HOME": str(home),
        "LC_ALL": "C",
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_CONFIG_GLOBAL": "/dev/null",
    }
    name = parts[-1]
    home_fd = parent_fd = staging_fd = staging_parent_fd = None
    staging_name = None
    published = False
    try:
        staging_parent_fd = os.open(home.parent, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        staging_path = Path(tempfile.mkdtemp(prefix=".repo-staging-", dir=home.parent))
        staging_name = staging_path.name
        staging_fd = os.open(
            staging_name, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=staging_parent_fd
        )
        destination = f"/proc/self/fd/{staging_fd}"

        def run_git(*args, check=True):
            result = subprocess.run(
                [str(git_bin), *map(str, args)],
                env=env, capture_output=True, text=True, timeout=300, pass_fds=(staging_fd,),
            )
            if check and result.returncode != 0:
                raise BoxError(f"git {' '.join(map(str, args[:3]))} failed: {result.stderr.strip()}")
            return result

        if is_remote:
            run_git("clone", "--", source, destination)
        else:
            src_path = Path(source).resolve(strict=True)
            run_git("clone", "--no-hardlinks", "--dissociate", "--", src_path, destination)
            origin = run_git("-C", src_path, "config", "--get", "remote.origin.url", check=False)
            if origin.returncode not in (0, 1):
                raise BoxError(f"failed to read origin of {src_path}: {origin.stderr.strip()}")
            url = origin.stdout.strip()
            if url and is_remote_url(url):
                run_git("-C", destination, "remote", "set-url", "origin", url)
            else:
                run_git("-C", destination, "remote", "remove", "origin", check=False)

        try:
            home_fd = box_snapshot._open_box_home_fd(home)
            parent_fd = box_snapshot._open_dir_chain(home_fd, parts[:-1], create=True)
        except BoxError as error:
            raise BoxError(
                f"repository target traverses a symlink or non-directory: {target}: {error}"
            ) from None
        try:
            _rename_noreplace(staging_parent_fd, staging_name, parent_fd, name)
        except OSError as error:
            if error.errno == errno.EEXIST:
                try:
                    info = os.stat(name, dir_fd=parent_fd, follow_symlinks=False)
                except FileNotFoundError:
                    raise BoxError(f"repository destination changed during add: {target}") from None
                if stat.S_ISLNK(info.st_mode):
                    raise BoxError(f"repository target is a symlink: {target}")
                raise BoxError(f"repository destination already exists: {target}")
            raise BoxError(
                f"cannot publish repository target {target}: {error.strerror}"
            ) from None
        published = True
        try:
            check_fd = box_snapshot._open_dir_chain(home_fd, parts, create=False)
        except BoxError as error:
            raise BoxError(f"repository target changed during clone: {target}: {error}") from None
        if check_fd is None:
            raise BoxError(f"repository target changed during clone: {target}")
        try:
            if not os.path.samestat(os.fstat(check_fd), os.fstat(staging_fd)):
                raise BoxError(f"repository target changed during clone: {target}")
        finally:
            os.close(check_fd)
    except BaseException as error:
        if not published:
            if staging_fd is not None:
                try:
                    _remove_tree_fd(staging_fd)
                except OSError:
                    pass
            if staging_parent_fd is not None and staging_name is not None:
                try:
                    os.rmdir(staging_name, dir_fd=staging_parent_fd)
                except OSError:
                    pass
        else:
            error.add_note(
                f"published repository target {target} was preserved; check before retrying"
            )
        raise
    finally:
        for fd in (staging_fd, staging_parent_fd, parent_fd, home_fd):
            if fd is not None:
                os.close(fd)


def _resolve_pylon_cmd(layout, *, pylon_bin=None, host_profile=None):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    if pylon_bin is not None:
        return [str(pylon_bin)]
    default_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
    if default_bin.is_file():
        return [sys.executable, str(default_bin)]
    return [str(resolve_tool("pylon", profile, allow_path=True))]


def current_boot_id():
    return Path("/proc/sys/kernel/random/boot_id").read_text(encoding="ascii").strip()


def proc_starttime(pid):
    # comm can itself contain spaces and parentheses. Field 3 follows its final ')'.
    fields = Path(f"/proc/{pid}/stat").read_bytes().rsplit(b")", 1)[1].split()
    return int(fields[19])


def _helper_record(pid):
    return {"pid": pid, "starttime": proc_starttime(pid), "boot_id": current_boot_id()}


def record_helper(pid_path, pid):
    atomic_write_json(pid_path, _helper_record(pid))


def _record_child(pid_path, process):
    try:
        record_helper(pid_path, process.pid)
    except BaseException:
        # The direct child is still ours to reap, even if its identity could not be saved.
        process.kill()
        process.wait()
        raise


def _helper_alive(record):
    pid = record["pid"]
    try:
        return (record["boot_id"] == current_boot_id()
                and record["starttime"] == proc_starttime(pid)
                and pid_alive(pid))
    except (FileNotFoundError, ProcessLookupError):
        return False


def _valid_record(record):
    return (isinstance(record, dict) and type(record.get("pid")) is int and 0 < record["pid"] < 2**31
            and type(record.get("starttime")) is int and record["starttime"] >= 0
            and isinstance(record.get("boot_id"), str)
            and re.fullmatch(r"[0-9a-f]{8}-(?:[0-9a-f]{4}-){3}[0-9a-f]{12}", record["boot_id"]) is not None)


def _live_helper(pid_path, *, cleanup=True):
    try:
        with pid_path.open(encoding="utf-8") as stream:
            record = json.load(stream)
        if _valid_record(record) and _helper_alive(record):
            return record
    except FileNotFoundError:
        return None
    except ValueError:
        pass
    if cleanup:
        pid_path.unlink(missing_ok=True)
    return None


def _signal_helper(record, sig):
    pid = record["pid"]
    fd = None
    pidfd_open = getattr(os, "pidfd_open", None)
    if pidfd_open is not None:
        try:
            fd = pidfd_open(pid, 0)
        except OSError as error:
            if error.errno not in (errno.ENOSYS, errno.EOPNOTSUPP):
                raise
    try:
        # Verify again after opening the pidfd, in case the PID was just reused.
        if _helper_alive(record):
            if fd is not None:
                signal.pidfd_send_signal(fd, sig)
            else:
                os.kill(pid, sig)
    finally:
        if fd is not None:
            os.close(fd)


def _start_credentials_server(layout, name, app_cfg, *, pylon_bin=None, host_profile=None):
    runtime = layout.box_runtime(name)
    cred_dir = runtime / "credentials"
    cred_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(cred_dir, 0o700)
    sock_path = cred_dir / "credentials.sock"
    pid_path = runtime / "credentials.pid"
    log_path = runtime / "credentials.log"

    old = _live_helper(pid_path)
    if old:
        raise BoxError(f"GitHub credentials service for {name!r} is already running (pid {old['pid']})")
    if sock_path.exists() or sock_path.is_symlink():
        raise BoxError(f"stale credentials socket exists at {sock_path}; run 'pylon box stop {name}' or remove it")

    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    openssl_bin = resolve_tool("openssl", profile, allow_path=profile is None)
    cmd = _resolve_pylon_cmd(layout, pylon_bin=pylon_bin, host_profile=host_profile)

    cmd += [
        "github-credentials",
        "--socket", str(sock_path),
        "serve",
        "--box", name,
        "--app-id", str(app_cfg.app_id),
        "--private-key", str(app_cfg.private_key),
        "--openssl", str(openssl_bin),
        "--sources-root", str(layout.sources_root),
        "--host-config", str(layout.host_config),
    ]
    if app_cfg.permission_issue:
        cmd += ["--permission-issue", app_cfg.permission_issue]

    log_file = log_path.open("ab")
    try:
        process = subprocess.Popen(
            cmd,
            # Policy checks invoke Git both at startup and for every request.
            env=dict(os.environ, PATH=str(profile / "bin")) if profile else None,
            stdin=subprocess.DEVNULL,
            stdout=log_file,
            stderr=log_file,
            start_new_session=True,
        )
    finally:
        log_file.close()

    _record_child(pid_path, process)
    deadline = time.monotonic() + 5.0
    while time.monotonic() < deadline:
        if sock_path.exists():
            return cred_dir
        if process.poll() is not None:
            pid_path.unlink(missing_ok=True)
            tail = log_path.read_text(encoding="utf-8", errors="replace").strip().splitlines()[-3:]
            detail = "; ".join(tail) if tail else f"exit code {process.returncode}"
            raise BoxError(f"GitHub credentials service failed to start: {detail}")
        time.sleep(0.05)

    _stop_credentials_server(layout, name)
    raise BoxError("timed out waiting for GitHub credentials socket")


def _stop_helper(pid_path, sock_path):
    record = _live_helper(pid_path)
    if record:
        for sig in (signal.SIGTERM, signal.SIGKILL):
            try:
                _signal_helper(record, sig)
            except ProcessLookupError:
                break
            deadline = time.monotonic() + 5.0
            while time.monotonic() < deadline and _helper_alive(record):
                time.sleep(0.05)
            if not _helper_alive(record):
                break
        else:
            raise BoxError(f"helper {pid_path} (pid {record['pid']}) is still running")
        pid_path.unlink(missing_ok=True)
    sock_path.unlink(missing_ok=True)


def _ssh_sessions(private):
    try:
        records = json.loads((private / "sessions.json").read_text(encoding="utf-8"))
    except (OSError, ValueError):
        raise BoxError("cannot read host SSH session records") from None
    if not isinstance(records, list) or not all(map(_valid_record, records)):
        raise BoxError("invalid host SSH session records")
    return [record for record in records if _helper_alive(record)]


def ssh_session(layout, *, host_profile=None):
    """System Shepherd hands one accepted stream to this unprivileged process."""
    if not layout.uid or layout.uid != os.getuid():
        raise BoxError("host SSH requires the non-root box owner")
    if os.getpid() != os.getsid(0):
        raise BoxError("host SSH requires a dedicated Shepherd session")
    with socket.socket(fileno=os.dup(0)) as conn:
        if conn.family != socket.AF_UNIX or conn.type != socket.SOCK_STREAM:
            raise BoxError("host SSH requires a Unix stream socket")
        conn.getpeername()
    private = layout.box_runtime("privileged") / "ssh-private"
    with host_ssh.session_lock(private):
        if not (private / "authorized_keys").is_file():
            raise BoxError("host SSH disabled")
        command = host_ssh.server_command(layout, host_profile)
        # exec preserves the recorded PID and start time. The lock is
        # close-on-exec, so stop sees this connection or denies admission.
        sessions = _ssh_sessions(private)
        sessions.append(_helper_record(os.getpid()))
        atomic_write_json(private / "sessions.json", sessions)
        os.execve(command[0], [*command, "-i"], {})


def _check_host_ssh_runtime(layout, name, metadata):
    saved = metadata.get("host_ssh_runtime")
    if saved is None:
        return
    if not isinstance(saved, str) or not Path(saved).is_absolute():
        raise BoxError("invalid host SSH runtime in box metadata")
    # After a host reboot the old runtime may have disappeared altogether.
    if saved != str(layout.box_runtime(name).resolve()) and Path(saved).exists():
        raise BoxError("host SSH uses a different runtime; check PYLON_RUNTIME_DIR")


def _close_ssh_sessions(runtime):
    private = runtime / "ssh-private"
    with host_ssh.session_lock(private):
        (private / "authorized_keys").unlink(missing_ok=True)
        (private / "host").unlink(missing_ok=True)
        sessions = _ssh_sessions(private)
        for sig in (signal.SIGTERM, signal.SIGKILL):
            for record in sessions:
                # sshd-auth also holds the connection during authentication.
                # Each Shepherd child leads its own process group.
                pid = record["pid"]
                try:
                    if os.getpgid(pid) == pid and _helper_alive(record):
                        os.killpg(pid, sig)
                except ProcessLookupError:
                    pass
            deadline = time.monotonic() + 5
            while sessions and time.monotonic() < deadline:
                sessions = [record for record in sessions if _helper_alive(record)]
                if sessions:
                    time.sleep(0.05)
            if not sessions:
                return
        raise BoxError("could not stop all host SSH sessions")


def _ssh_agent_state(runtime):
    if _live_helper(runtime / "ssh.pid", cleanup=False):
        return "running"
    agent = runtime / "ssh/agent.sock"
    if not agent.exists():
        return "stopped"
    # A stale socket may outlive the agent. A reachable socket alone
    # cannot identify the process we would have to stop.
    with socket.socket(socket.AF_UNIX) as probe:
        probe.settimeout(1)
        try:
            probe.connect(str(agent))
        except (ConnectionRefusedError, FileNotFoundError):
            return "stopped"
        except OSError:
            return "unknown"
    return "unknown"


def _stop_host_ssh(runtime):
    try:
        if (runtime / "ssh-private").exists():
            _close_ssh_sessions(runtime)
    finally:
        if _ssh_agent_state(runtime) == "unknown":
            raise BoxError("cannot confirm SSH agent stopped without a valid process record")
        _stop_helper(runtime / "ssh.pid", runtime / "ssh/agent.sock")
    host_ssh.cleanup(runtime)


def _stop_credentials_server(layout, name):
    runtime = layout.box_runtime(name)
    _stop_helper(runtime / "credentials.pid", runtime / "credentials/credentials.sock")


def _start_publish_server(
    layout,
    name,
    pid,
    network_cfg,
    *,
    nsenter_bin,
    pylon_bin=None,
    host_profile=None,
):
    runtime = layout.box_runtime(name)
    pub_dir = runtime / "publish"
    pub_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(pub_dir, 0o700)
    sock_path = pub_dir / PUBLISH_SOCKET_NAME
    pid_path = runtime / "publish.pid"
    log_path = runtime / "publish.log"

    old = _live_helper(pid_path)
    if old:
        raise BoxError(f"publish service for {name!r} is already running (pid {old['pid']})")
    if sock_path.exists() or sock_path.is_symlink():
        sock_path.unlink(missing_ok=True)

    lan_address = network_cfg.lan_address if network_cfg is not None else "auto"
    port_min, port_max = (
        network_cfg.publish_port_range if network_cfg is not None else DEFAULT_PUBLISH_PORT_RANGE
    )
    cmd = _resolve_pylon_cmd(layout, pylon_bin=pylon_bin, host_profile=host_profile)
    cmd += [
        "box-publish",
        "--socket", str(sock_path),
        "serve",
        "--box", name,
        "--pid", str(pid),
        "--nsenter", str(nsenter_bin),
        "--lan-address", lan_address,
        "--port-min", str(port_min),
        "--port-max", str(port_max),
    ]

    log_file = log_path.open("ab")
    try:
        process = subprocess.Popen(
            cmd,
            stdin=subprocess.DEVNULL,
            stdout=log_file,
            stderr=log_file,
            start_new_session=True,
        )
    finally:
        log_file.close()

    _record_child(pid_path, process)
    deadline = time.monotonic() + 5.0
    while time.monotonic() < deadline:
        if sock_path.exists():
            return sock_path
        if process.poll() is not None:
            pid_path.unlink(missing_ok=True)
            tail = log_path.read_text(encoding="utf-8", errors="replace").strip().splitlines()[-3:]
            detail = "; ".join(tail) if tail else f"exit code {process.returncode}"
            raise BoxError(f"publish service failed to start: {detail}")
        time.sleep(0.05)

    _stop_publish_server(layout, name)
    raise BoxError("timed out waiting for publish service socket")


def _stop_publish_server(layout, name):
    runtime = layout.box_runtime(name)
    _stop_helper(runtime / "publish.pid", runtime / "publish" / PUBLISH_SOCKET_NAME)


def _sync_models(layout, name, host_home, *, force=False):
    try:
        return agent_auth.sync_models(
            layout.box_home(name), host_home=layout.owner_home if host_home is None else host_home, force=force,
        )
    except (OSError, ValueError) as error:
        raise BoxError(f"agent-collaboration models.toml sync failed: {error}") from None


def _opencode_bin(guest_profile, host_profile, *, hot_profiles=(), allow_path=True):
    try:
        hot = [path for _, path in hot_profiles]
        return resolve_tool("opencode", *hot, guest_profile, host_profile, allow_path=allow_path)
    except BoxError:
        return None


def _ensure_codex_auth_dir(layout):
    directory = ensure_private_dir(layout.codex_auth_dir, layout.uid, strict_existing_mode=True)
    if stat.S_IMODE(directory.lstat().st_mode) != 0o700:
        raise BoxError(f"unsafe shared Codex auth directory {directory}: expected mode 0700")
    return directory


def _box_codex_auth_mode(metadata, name):
    mode = metadata.get("codex_auth")
    if mode is None:
        return None
    if not isinstance(mode, str) or mode not in codex_auth.MODES:
        raise BoxError(
            f"invalid codex_auth {mode!r} in metadata for box {name!r}; expected one of {codex_auth.MODES}"
        )
    if mode == "shared" and (name == "privileged" or metadata.get("privileged") is True):
        raise BoxError("privileged box cannot use shared Codex auth")
    return mode


def create_box(
    layout,
    name,
    *,
    repos=(),
    privileged=False,
    codex_auth_mode=None,
    codex_config=None,
    claude_auth_mode=None,
    opencode_auth_mode=None,
    antigravity_auth_mode=None,
    box_profile=None,
    host_profile=None,
    host_home=None,
    git_bin=None,
):
    validate_box_name(name)
    if privileged != (name == "privileged"):
        raise BoxError("the name 'privileged' is reserved for --privileged, which cannot use another name")
    if privileged and repos:
        raise BoxError("create privileged with an empty HOME before adding repositories")
    default_codex_mode = "login" if privileged else "shared"
    auth_mode = codex_auth_mode if codex_auth_mode is not None else default_codex_mode
    if auth_mode not in codex_auth.MODES:
        raise BoxError(f"invalid codex auth mode {auth_mode!r}; expected one of {codex_auth.MODES}")
    if privileged and auth_mode == "shared":
        raise BoxError("privileged box cannot use shared Codex auth")

    claude_mode = claude_auth_mode if claude_auth_mode is not None else "copy-host"
    if claude_mode not in agent_auth.MODES:
        raise BoxError(f"invalid claude auth mode {claude_mode!r}; expected one of {agent_auth.MODES}")

    opencode_mode = opencode_auth_mode if opencode_auth_mode is not None else "copy-host"
    if opencode_mode not in agent_auth.MODES:
        raise BoxError(f"invalid opencode auth mode {opencode_mode!r}; expected one of {agent_auth.MODES}")

    antigravity_mode = antigravity_auth_mode if antigravity_auth_mode is not None else "copy-host"
    if antigravity_mode not in agent_auth.MODES:
        raise BoxError(
            f"invalid antigravity auth mode {antigravity_mode!r}; expected one of {agent_auth.MODES}"
        )

    seed = validate_codex_seed(codex_config)
    parsed_repos = []
    targets = []
    for spec in repos:
        source, is_remote, target = parse_repo_spec(spec, layout.owner_home)
        _check_target_overlap(layout, name, target, targets)
        parsed_repos.append((source, is_remote, target))
        targets.append(target)
    if targets:
        policy, _ = box_shared_paths.load_box_policy(layout, name, host_profile=host_profile)
        box_shared_paths.check_repo_shared_path_conflicts(
            targets,
            [box_shared_paths.expand_policy_path(layout, item.path) for item in policy.shared_paths],
        )

    profile_path = (
        expand_owner_path(box_profile, layout.owner_home)
        if box_profile is not None else layout.guest_profile
    )

    layout.boxes_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    box_dir = layout.box_dir(name)
    git = (Path(git_bin) if git_bin else resolve_tool(
        "git", host_profile or (layout.host_profile if layout.host_profile.exists() else None),
        allow_path=True,
    ))

    # Do not claim the name while a delete could still roll back or a
    # restore is about to publish its box directory.
    with trash_lock(layout):
        if os.path.lexists(box_dir):
            raise BoxError(f"box {name!r} already exists")
        box_dir.mkdir(mode=0o700)
    try:
        home = layout.box_home(name)
        home.mkdir(mode=0o700)
        layout.box_podman_dir(name).mkdir(mode=0o700)
        ensure_private_dir(layout.box_guix_profiles_dir(name), layout.uid)
        for rel in (".codex", ".claude", ".agents/skills", ".claude/skills",
                    ".qoder/skills", ".config/opencode", ".local/share/opencode",
                    ".gemini/antigravity-cli",
                    ".local/state/agents", ".local/bin", ".local/share/containers/storage", ".paseo"):
            (home / rel).mkdir(mode=0o700, parents=True, exist_ok=True)

        box_paseo.ensure_paseo_config(home)

        codex_cfg = home / ".codex/config.toml"
        codex_cfg.write_text(seed, encoding="utf-8")
        codex_cfg.chmod(0o600)

        if auth_mode == "shared":
            _ensure_codex_auth_dir(layout)
        try:
            auth_result = codex_auth.initialize(
                home,
                auth_mode,
                host_home=(Path(host_home) / ".codex" if host_home is not None else None),
                shared_mount=CODEX_AUTH_MOUNT,
            )
        except (OSError, ValueError) as error:
            raise BoxError(f"Codex auth initialization failed: {error}") from None

        try:
            claude_result = agent_auth.initialize_claude(
                home, claude_mode, host_home=host_home, allow_missing=(claude_auth_mode is None)
            )
        except (OSError, ValueError) as error:
            raise BoxError(f"Claude Code auth initialization failed: {error}") from None

        try:
            opencode_result = agent_auth.initialize_opencode(
                home, opencode_mode, host_home=host_home, allow_missing=(opencode_auth_mode is None),
                opencode_bin=_opencode_bin(profile_path, host_profile or layout.host_profile,
                                           hot_profiles=layout.hot_profiles()),
                host_profile=host_profile or layout.host_profile,
            )
        except (OSError, ValueError) as error:
            raise BoxError(f"OpenCode auth initialization failed: {error}") from None

        try:
            antigravity_result = agent_auth.initialize_antigravity(
                home,
                antigravity_mode,
                host_home=host_home,
                allow_missing=(antigravity_auth_mode is None),
            )
        except (OSError, ValueError) as error:
            raise BoxError(f"Antigravity auth initialization failed: {error}") from None

        try:
            agent_auth.ensure_antigravity_settings(home)
        except (OSError, ValueError) as error:
            raise BoxError(f"Antigravity settings initialization failed: {error}") from None

        models_result = _sync_models(layout, name, host_home)

        repo_records = []
        for source, is_remote, target in parsed_repos:
            _clone_repository(git, home, layout.owner_home, source, is_remote, target)
            repo_records.append({
                "source": source,
                "target": str(target),
                "kind": "remote" if is_remote else "local",
            })

        layout.box_lock(name).touch(mode=0o600)
        metadata = {
            "format": 1,
            "name": name,
            "created_at": datetime.now(timezone.utc).isoformat(),
            "box_profile": str(profile_path),
            "profiles_mount": True,
            "codex_auth": auth_mode,
            "codex_auth_result": auth_result,
            "claude_auth": claude_mode,
            "claude_auth_result": claude_result,
            "opencode_auth": opencode_mode,
            "opencode_auth_result": opencode_result,
            "antigravity_auth": antigravity_mode,
            "antigravity_auth_result": antigravity_result,
            "models_result": models_result,
            "repositories": repo_records,
            "privileged": privileged,
        }
        with skills.source_lock(layout.sources_root, shared=True):
            snapshot = box_snapshot.sync_agent_policy_snapshot(
                layout, host_profile=host_profile
            ) or (None, False)
            managed_links, guest_links, _ = box_snapshot.sync_box_policy_links(
                home, (), *snapshot, guest_profile=profile_path, hot_profiles=layout.hot_profiles(),
            )
            box_snapshot.record_links(metadata, managed_links)
            metadata["managed_guest_skill_links"] = guest_links
            atomic_write_json(layout.box_meta(name), metadata)
        return metadata
    except BaseException:
        shutil.rmtree(box_dir, ignore_errors=True)
        raise


def add_repo(layout, name, source, *, target=None, host_profile=None, git_bin=None):
    validate_box_name(name)
    with box_lock(layout, name):
        metadata = load_meta(layout, name)
        parsed_source, is_remote, parsed_target = parse_repo_spec(
            source, layout.owner_home, explicit_target=target
        )
        existing_targets = [Path(entry["target"]) for entry in metadata.get("repositories", [])]
        _check_target_overlap(layout, name, parsed_target, existing_targets)
        policy, _ = box_shared_paths.load_box_policy(layout, name, host_profile=host_profile)
        declared_shared = [
            box_shared_paths.expand_policy_path(layout, item.path) for item in policy.shared_paths
        ]
        box_shared_paths.check_repo_shared_path_conflicts([parsed_target], declared_shared)
        previous = box_shared_paths.shared_destinations_from_metadata(metadata)
        norm_target = os.path.normpath(str(parsed_target))
        if (
            any(box_policy.paths_overlap(norm_target, dest) for dest in previous)
            and container_state(layout, name, host_profile=host_profile) == "running"
        ):
            box_shared_paths.check_repo_shared_path_conflicts([parsed_target], previous)

        git = (Path(git_bin) if git_bin else resolve_tool(
            "git", host_profile or (layout.host_profile if layout.host_profile.exists() else None),
            allow_path=True,
        ))
        _clone_repository(
            git, layout.box_home(name), layout.owner_home,
            parsed_source, is_remote, parsed_target,
        )
        metadata.setdefault("repositories", []).append({
            "source": parsed_source,
            "target": str(parsed_target),
            "kind": "remote" if is_remote else "local",
        })
        atomic_write_json(layout.box_meta(name), metadata)
        return metadata


def _configure_box_paseo(layout, name, host_cfg, sock, *, paseo_bin, host_profile, guest_profile):
    if name != "privileged" and host_cfg.reflection is not None:
        box_paseo.ensure_reflection_schedule(
            layout, sock, host_cfg.reflection,
            paseo_bin=paseo_bin, host_profile=host_profile, guest_profile=guest_profile,
        )
    if host_cfg.paseo is not None:
        return box_paseo.register_paseo_host(
            layout, name, host_cfg.paseo, sock, paseo_bin=paseo_bin, host_profile=host_profile,
        )


def autostart_boxes(
    layout,
    *,
    names=None,
    wait_paseo_timeout=20.0,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
    paseo_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    host_cfg = read_host_config(layout.host_config, layout.owner_home)
    targets = tuple(dict.fromkeys(names or (host_cfg.boxes.autostart if host_cfg.boxes else ())))
    if not targets:
        return []
    if host_profile is None:
        if layout.host_profile.exists():
            host_profile = layout.host_profile
        elif podman_bin is None or (host_cfg.paseo and paseo_bin is None):
            raise BoxError(f"host profile not found: {layout.host_profile}")
    if host_cfg.paseo:
        box_paseo.wait_for_host_paseo(
            layout, host_cfg.paseo, timeout=wait_paseo_timeout,
            paseo_bin=paseo_bin, host_profile=host_profile,
        )
    results = []
    for name in targets:
        try:
            validate_box_name(name)
            with box_lock(layout, name):
                metadata = load_meta(layout, name)
                state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
                if state == "running":
                    sock = layout.box_run_dir(name) / PASEO_SOCKET_NAME
                    if (host_cfg.paseo or host_cfg.reflection) and box_paseo.paseo_socket_ready(sock):
                        running = layout.gcroots_dir / f"box-{name}-guest"
                        _configure_box_paseo(
                            layout, name, host_cfg, sock,
                            paseo_bin=paseo_bin, host_profile=host_profile,
                            guest_profile=running if running.is_dir() else Path(metadata["box_profile"]),
                        )
                    results.append({"name": name, "status": "already_running"})
                else:
                    _start_box_locked(
                        layout, name, metadata, state, host_profile=host_profile, podman_bin=podman_bin,
                        pylon_bin=pylon_bin, paseo_bin=paseo_bin, nft_bin=nft_bin, nsenter_bin=nsenter_bin,
                    )
                    results.append({"name": name, "status": "started"})
        except (BoxError, OSError) as error:
            detail = "\n".join([str(error), *getattr(error, "__notes__", ())])
            results.append({"name": name, "status": "failed", "error": detail})
    return results


def _discard_container_db(layout, name, *, podman_bin, host_profile):
    # Only the outer --rootfs container lives here. Nested storage is in box_dir.
    for path in (layout.box_podman_root(name), layout.box_runtime(name) / "runroot"):
        box_rootfs.remove_tree(path, layout, podman_bin=podman_bin, host_profile=host_profile)
        if path.exists() or path.is_symlink():
            raise BoxError(f"failed to remove disposable Podman state: {path}")


def _remove_container(layout, name, state, *, podman_bin, host_profile):
    """Return False only for a stopped container whose DB needs manual removal."""
    if state == "absent":
        return True
    cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    result = subprocess.run(
        [*cmd, "rm", "-f", "-t", "5", container_name(name)],
        env=podman_env(layout, host_profile=host_profile), capture_output=True, text=True,
    )
    if result.returncode and state != "stopped":
        raise BoxError(f"podman rm failed: {result.stderr.strip()}")
    return result.returncode == 0


def _release_box_roots(layout, name):
    if not layout.gcroots_dir.exists():
        return
    ensure_private_dir(layout.gcroots_dir, layout.uid)
    for role in ("guest", "host"):
        (layout.gcroots_dir / f"box-{name}-{role}").unlink(missing_ok=True)


def start_box(
    layout,
    name,
    *,
    network=True,
    fhs=True,
    guix_daemon=True,
    guix_daemon_socket=None,
    publish=True,
    github_credentials=True,
    paseo=True,
    nested_podman=True,
    gpu=True,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
    paseo_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    validate_box_name(name)
    with box_lock(layout, name):
        metadata = load_meta(layout, name)
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        return _start_box_locked(
            layout, name, metadata, state, network=network, publish=publish,
            fhs=fhs, guix_daemon=guix_daemon, guix_daemon_socket=guix_daemon_socket,
            github_credentials=github_credentials, paseo=paseo, nested_podman=nested_podman, gpu=gpu,
            host_profile=host_profile, podman_bin=podman_bin, pylon_bin=pylon_bin,
            paseo_bin=paseo_bin, nft_bin=nft_bin, nsenter_bin=nsenter_bin,
        )


def _resolve_schedule_guard_bin(guest_profile):
    """Return guest pylon binary when it supports schedule-guard, else warn and return None."""
    try:
        pylon_bin = resolve_tool("pylon", guest_profile)
    except BoxError:
        print(
            f"warning: guest profile {guest_profile} does not provide 'pylon'; "
            "starting Paseo without schedule-guard",
            file=sys.stderr,
        )
        return None
    try:
        probe = subprocess.run(
            [str(pylon_bin), "schedule-guard", "--help"],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=5,
        )
    except (OSError, subprocess.SubprocessError):
        probe = None
    if probe is None or probe.returncode != 0:
        print(
            f"warning: guest 'pylon' in {guest_profile} does not support 'schedule-guard'; "
            "starting Paseo without schedule-guard",
            file=sys.stderr,
        )
        return None
    return pylon_bin


def _ensure_home_mount_dir(home, rel, *, require_empty=False):
    home_fd = box_snapshot._open_box_home_fd(home)
    mount_fd = None
    try:
        mount_fd = box_snapshot._open_dir_chain(home_fd, rel.parts, create=True)
        if require_empty and os.listdir(mount_fd):
            raise BoxError(
                f"box Guix profiles mount point {rel} is not empty. "
                "Move existing files aside before starting the box."
            )
    finally:
        os.close(home_fd)
        if mount_fd is not None:
            os.close(mount_fd)


def _guix_daemon_dir(sock_path):
    sock_path = GUIX_DAEMON_SOCKET if sock_path is None else Path(sock_path)
    try:
        parent = sock_path.parent.resolve(strict=True)
        if parent == sock_path.parent.absolute() and stat.S_ISSOCK(sock_path.lstat().st_mode):
            return parent
    except (OSError, RuntimeError):
        # Hosts without a daemon can still use packages installed earlier.
        pass
    return None


def _start_box_locked(
    layout,
    name,
    metadata,
    state,
    *,
    network=True,
    fhs=True,
    guix_daemon=True,
    guix_daemon_socket=None,
    publish=True,
    github_credentials=True,
    paseo=True,
    nested_podman=True,
    gpu=True,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
    paseo_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    _check_host_ssh_runtime(layout, name, metadata)
    if state == "running":
        raise BoxError(f"box {name!r} is already running")
    if host_profile is None and layout.host_profile.exists():
        host_profile = layout.host_profile
    if host_profile is not None:
        host_profile = Path(host_profile).resolve(strict=True)
    _stop_publish_server(layout, name)
    _stop_credentials_server(layout, name)
    if name == "privileged":
        _stop_host_ssh(layout.box_runtime(name))
    if state == "stopped":
        if not _remove_container(layout, name, state, podman_bin=podman_bin, host_profile=host_profile):
            _discard_container_db(layout, name, podman_bin=podman_bin, host_profile=host_profile)

    guest_profile = Path(metadata["box_profile"])
    if not guest_profile.is_dir():
        raise BoxError(f"guest profile not found: {guest_profile}")

    # Use the same generation for executables, PATH and bundled skills.
    guest_profile = guest_profile.resolve(strict=True)
    install_opencode_wrapper = _opencode_bin(
        guest_profile, None, hot_profiles=layout.hot_profiles(), allow_path=False,
    ) is not None
    python_bin = resolve_tool("python3", guest_profile)
    paseo_guest_bin = resolve_tool("paseo", guest_profile) if paseo else None
    sleep_bin = None if paseo else resolve_tool("sleep", guest_profile)
    newuidmap_bin = newgidmap_bin = setcap_bin = fuse_overlayfs_bin = None
    if nested_podman:
        newuidmap_bin = resolve_tool("newuidmap", guest_profile)
        newgidmap_bin = resolve_tool("newgidmap", guest_profile)
        setcap_bin = resolve_tool("setcap", guest_profile, subdirs=("bin", "sbin"))
        fuse_overlayfs_bin = resolve_tool("fuse-overlayfs", guest_profile)
    resolved_nft = resolved_nsenter = None
    if network:
        resolved_nft, resolved_nsenter = box_network.resolve_network_tools(
            layout, host_profile=host_profile, nft_bin=nft_bin, nsenter_bin=nsenter_bin
        )

    home = layout.box_home(name)
    _ensure_home_mount_dir(home, Path(".local/share/containers/storage"))
    layout.box_podman_dir(name).mkdir(mode=0o700, parents=True, exist_ok=True)
    if paseo:
        box_paseo.ensure_paseo_config(home)
    try:
        agent_auth.ensure_antigravity_settings(home)
    except (OSError, ValueError, RecursionError) as error:
        # Keep an existing box accessible so the user can repair its settings.
        print(f"warning: {name}: could not configure the Antigravity sandbox: {error}", file=sys.stderr)

    with skills.source_lock(layout.sources_root, shared=True):
        host_cfg = read_host_config(layout.host_config, layout.owner_home)
        policy, revisions = box_shared_paths.load_box_policy(layout, name, host_profile=host_profile)
        if policy.host_ssh:
            if name != "privileged" or metadata.get("privileged") is not True:
                raise BoxError("host SSH requires a fresh box created with 'pylon box create --privileged'")
            resolve_tool("ssh", guest_profile)
        resolved_shared = box_shared_paths.resolve_shared_paths(layout, policy, host_cfg=host_cfg)
        extra_mount_dirs = box_shared_paths.prepare_box_mount_points(
            layout, home, resolved_shared, repositories=metadata.get("repositories", ()),
        )
        snapshot = box_snapshot.sync_agent_policy_snapshot(
            layout, host_profile=host_profile, expected_revisions=revisions
        )
        overrides = _sync_box_links(layout, name, metadata, snapshot, guest_profile=guest_profile)

    # The host daemon must be able to follow the exact generation paths
    # registered by the in-box Guix client, including after a box restart.
    guix_profiles = ensure_private_dir(layout.box_guix_profiles_dir(name), layout.uid)
    box_guix_profile = guix_profiles / "user"
    if guix_profiles.is_relative_to(layout.owner_home):
        _ensure_home_mount_dir(home, guix_profiles.relative_to(layout.owner_home), require_empty=True)
    else:
        extra_mount_dirs.append(guix_profiles)

    daemon_dir = _guix_daemon_dir(guix_daemon_socket) if network and guix_daemon else None
    if daemon_dir is not None:
        extra_mount_dirs.append(str(GUIX_DAEMON_SOCKET_DIR))

    runtime = layout.box_runtime(name)
    runtime.mkdir(mode=0o700, parents=True, exist_ok=True)
    ensure_private_dir(layout.paseo_sockets_dir, layout.uid)
    run_dir = ensure_private_dir(layout.box_run_dir(name), layout.uid)
    paseo_sock = run_dir / PASEO_SOCKET_NAME
    paseo_sock.unlink(missing_ok=True)
    network_ready = run_dir / NETWORK_READY_NAME
    network_ready.unlink(missing_ok=True)
    connect_dir = connect_bin = guard_bin = None
    codex_auth_dir = None
    if _box_codex_auth_mode(metadata, name) == "shared":
        codex_auth_dir = _ensure_codex_auth_dir(layout)
        try:
            codex_auth.ensure_shared_links(home, shared_mount=CODEX_AUTH_MOUNT)
        except (OSError, ValueError) as error:
            raise BoxError(f"Codex shared auth setup failed: {error}") from None
        extra_mount_dirs.append(CODEX_AUTH_MOUNT)
    if paseo:
        guard_bin = _resolve_schedule_guard_bin(guest_profile)
    if paseo and (policy.weixin or policy.feishu):
        connect_bin = resolve_tool("pylon", guest_profile)
        connect_dir = layout.agent_connect_dir / name
        for directory in (layout.agent_connect_dir, connect_dir):
            ensure_private_dir(directory, layout.uid, strict_existing_mode=True)
            if stat.S_IMODE(directory.lstat().st_mode) != 0o700:
                raise BoxError(f"unsafe runtime directory {directory}: expected mode 0700")
        extra_mount_dirs.append(AGENT_CONNECT_MOUNT)
    approvals_box_dir = layout.approvals_boxes_dir / name
    for directory in (layout.approvals_dir, layout.approvals_boxes_dir, approvals_box_dir):
        ensure_private_dir(directory, layout.uid, strict_existing_mode=True)
        if stat.S_IMODE(directory.lstat().st_mode) != 0o700:
            raise BoxError(f"unsafe runtime directory {directory}: expected mode 0700")
    extra_mount_dirs.append(APPROVALS_MOUNT)
    rootfs = runtime / "rootfs"

    if policy.host_ssh:
        extra_mount_dirs.extend((host_ssh.MOUNT, host_ssh.LOGIN, host_ssh.ENDPOINT, "/etc/ssh"))
    gpu_devices, gpu_sysfs_mounts = box_rootfs.discover_gpu_mounts() if gpu else ([], [])
    ca_bundle = box_rootfs.find_ca_bundle(guest_profile) if network else None
    init_script = box_rootfs.render_box_init_script(
        uid=layout.uid,
        gid=layout.gid,
        owner_home=layout.owner_home,
        nested_podman=nested_podman,
        wait_for_network=network or policy.host_ssh,
        newuidmap_bin=newuidmap_bin,
        newgidmap_bin=newgidmap_bin,
        setcap_bin=setcap_bin,
        paseo_bin=paseo_guest_bin,
        agent_connect_bin=connect_bin,
        schedule_guard_bin=guard_bin,
        sleep_bin=sleep_bin,
    )
    fhs_enabled = box_rootfs.build_rootfs(
        rootfs,
        guest_profile,
        layout,
        fhs=fhs,
        ca_bundle=ca_bundle,
        podman_bin=podman_bin,
        host_profile=host_profile,
        nested_podman=nested_podman,
        fuse_overlayfs_bin=fuse_overlayfs_bin,
        init_script=init_script,
        extra_mount_dirs=[*[dst for _, dst, _ in gpu_sysfs_mounts], *extra_mount_dirs],
        chown_root_files=nested_podman,
        opencode_wrapper=install_opencode_wrapper,
    )

    cred_dir = None
    publish_dir = None
    cred_attempted = container_attempted = publish_attempted = False
    publish_sock = None
    try:
        register_runtime_gc_root(layout.gcroots_dir / f"box-{name}-guest", guest_profile)
        if host_profile is not None:
            register_runtime_gc_root(layout.gcroots_dir / f"box-{name}-host", host_profile)

        if github_credentials and host_cfg.github_app is not None:
            cred_attempted = True
            cred_dir = _start_credentials_server(
                layout, name, host_cfg.github_app,
                pylon_bin=pylon_bin, host_profile=host_profile,
            )

        if network and publish:
            publish_dir = runtime / "publish"
            publish_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
            os.chmod(publish_dir, 0o700)
            (publish_dir / PUBLISH_SOCKET_NAME).unlink(missing_ok=True)

        mounts = [
            (Path("/gnu/store"), "/gnu/store", True),
            (home.resolve(), str(layout.owner_home), False),
            (guix_profiles, str(guix_profiles), False),
            (layout.box_podman_dir(name).resolve(),
             str(layout.owner_home / ".local/share/containers/storage"), False),
            (run_dir.resolve(), str(BOX_RUN_MOUNT), False),
        ]
        if daemon_dir is not None:
            mounts.append((daemon_dir, str(GUIX_DAEMON_SOCKET_DIR), True))
        if policy.host_ssh:
            process = host_ssh.launch(runtime, layout.uid, host_profile)
            _record_child(runtime / "ssh.pid", process)
            host_ssh.prepare(layout, runtime, host_profile, process, python_bin)
            mounts.append(((runtime / "ssh").resolve(), str(host_ssh.MOUNT), True))
            mounts.append(((runtime / "ssh-login").resolve(), str(host_ssh.LOGIN), True))
            mounts.append((host_ssh.socket_dir(layout.uid), str(host_ssh.ENDPOINT), True))
            (rootfs / "etc/ssh/ssh_config").symlink_to(host_ssh.LOGIN / "config")
        # Even the first policy update must be visible without restarting the box.
        layout.policy_snapshot_dir.mkdir(mode=0o755, exist_ok=True)
        mounts.append((layout.policy_snapshot_dir.resolve(), str(POLICY_MOUNT), True))
        # Mount the directory so Guix can switch generations under the running box.
        layout.profiles_dir.mkdir(mode=0o755, parents=True, exist_ok=True)
        mounts.append((layout.profiles_dir.resolve(), str(PROFILES_MOUNT), True))
        if cred_dir is not None:
            mounts.append((cred_dir.resolve(), str(CREDENTIALS_MOUNT), True))
        if codex_auth_dir is not None:
            mounts.append((codex_auth_dir.resolve(), str(CODEX_AUTH_MOUNT), False))
        if connect_dir is not None:
            mounts.append((connect_dir.resolve(), str(AGENT_CONNECT_MOUNT), True))
        mounts.append((approvals_box_dir.resolve(), str(APPROVALS_MOUNT), True))
        if publish_dir is not None:
            mounts.append((publish_dir.resolve(), str(PUBLISH_MOUNT), True))
        if ca_bundle is not None:
            mounts.append((ca_bundle, "/etc/ssl/certs/ca-certificates.crt", True))
        mounts.extend(gpu_sysfs_mounts)

        path_entries = [str(layout.owner_home / ".local/bin")]
        if nested_podman:
            path_entries.append(str(BOX_HELPERS_MOUNT))
        path_entries.append(str(box_guix_profile / "bin"))
        if install_opencode_wrapper:
            path_entries.append(str(BOX_WRAPPERS_MOUNT))
        path_entries.extend(str(PROFILES_MOUNT / profile / "bin") for profile in HOT_PROFILES)
        path_entries.append(str(guest_profile / "bin"))

        box_env = {
            "HOME": str(layout.owner_home),
            "USER": layout.owner_name,
            "PATH": ":".join(path_entries),
            "GH_CONFIG_DIR": GH_CONFIG_DIR,
            "PYLON_BOX_NAME": name,
            "PYLON_BOX_GUIX_PROFILE": str(box_guix_profile),
            "PASEO_HOME": str(layout.owner_home / ".paseo"),
            "PASEO_LISTEN": PASEO_LISTEN_URI,
            "TERM": os.environ.get("TERM", "xterm-256color"),
        }
        if policy.host_ssh:
            box_env["SSH_AUTH_SOCK"] = str(host_ssh.MOUNT / "agent.sock")
        if ca_bundle is not None:
            box_env["SSL_CERT_FILE"] = "/etc/ssl/certs/ca-certificates.crt"
            box_env["GIT_SSL_CAINFO"] = "/etc/ssl/certs/ca-certificates.crt"

        cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        network_mode = "pasta" if network else "none"
        argv = [
            "-d", "--init",
            "--name", container_name(name),
            "--userns=keep-id",
            "--group-add=keep-groups",
            f"--network={network_mode}",
            "--cgroups=disabled",
            "--read-only",
            f"--shm-size={BOX_SHM_SIZE}",
            "--tmpfs=/tmp:rw,mode=1777",
            "--tmpfs=/var/tmp:rw,mode=1777",
            "--tmpfs=/run:rw,mode=755",
        ]
        if nested_podman:
            argv += [
                "--user=0:0",
                "--cap-drop=ALL",
                "--cap-add=SETUID",
                "--cap-add=SETGID",
                "--cap-add=SETFCAP",
                "--cap-add=CHOWN",
                "--cap-add=DAC_OVERRIDE",
                "--security-opt=seccomp=unconfined",
                "--security-opt=unmask=/proc/*",
                f"--tmpfs={BOX_HELPERS_MOUNT}:rw,suid,exec,mode=755",
            ]
            if Path("/dev/fuse").exists():
                argv += ["--device=/dev/fuse"]
            if Path("/dev/net/tun").exists():
                argv += ["--device=/dev/net/tun"]
        else:
            argv += [
                f"--user={layout.uid}:{layout.gid}",
                "--cap-drop=ALL",
                "--security-opt=no-new-privileges",
            ]
        for device in gpu_devices:
            argv += [f"--device={device}"]
        for src, dst, readonly in mounts:
            fields = ["type=bind", f"source={src}", f"destination={dst}"]
            if readonly:
                fields.append("readonly=true")
            buf = io.StringIO()
            csv.writer(buf, lineterminator="").writerow(fields)
            argv += ["--mount", buf.getvalue()]
        for key, value in box_env.items():
            argv += ["--env", f"{key}={value}"]
        argv += [
            "--workdir", str(layout.owner_home),
            "--rootfs", str(rootfs),
            str(python_bin), "/etc/pylon-box-init.py",
        ]
        shared_meta = [item.to_metadata() for item in resolved_shared]
        ssh_runtime = str(runtime.resolve()) if policy.host_ssh else None
        if (metadata.get("profiles_mount") is not True
                or metadata.get("shared_paths", []) != shared_meta
                or metadata.get("host_ssh_runtime") != ssh_runtime):
            metadata["profiles_mount"] = True
            metadata["shared_paths"] = shared_meta
            if ssh_runtime:
                metadata["host_ssh_runtime"] = ssh_runtime
            else:
                metadata.pop("host_ssh_runtime", None)
            atomic_write_json(layout.box_meta(name), metadata)
        with skills.source_lock(layout.sources_root, shared=True):
            _, current = box_snapshot.accepted_revisions(layout, host_profile=host_profile)
            if current != revisions:
                raise BoxError("agent-policy changed before container start; retry")
            container_attempted = True
            result = box_shared_paths.run_container(
                cmd, argv, resolved_shared, podman_env(layout, host_profile=host_profile)
            )
            if result.returncode != 0:
                raise BoxError(f"podman run failed: {result.stderr.strip()}")

            network_result = None
            if network:
                network_result = box_network.apply_box_egress_rules(
                    layout,
                    name,
                    allow_egress=policy.allow_egress,
                    podman_bin=podman_bin,
                    host_profile=host_profile,
                    nft_bin=resolved_nft,
                    nsenter_bin=resolved_nsenter,
                )
            if policy.host_ssh:
                host_ssh.enable(layout, runtime)
        if network or policy.host_ssh:
            if network and publish:
                publish_attempted = True
                publish_sock = _start_publish_server(
                    layout,
                    name,
                    network_result["pid"],
                    host_cfg.network,
                    nsenter_bin=resolved_nsenter,
                    pylon_bin=pylon_bin,
                    host_profile=host_profile,
                )
            network_ready.touch(mode=0o600, exist_ok=False)

        paseo_registered = None
        if paseo:
            box_paseo.wait_for_paseo_socket(
                layout, name, paseo_sock,
                podman_bin=podman_bin, host_profile=host_profile,
            )
            paseo_registered = _configure_box_paseo(
                layout, name, host_cfg, paseo_sock,
                paseo_bin=paseo_bin, host_profile=host_profile, guest_profile=guest_profile,
            )

        return {
            "name": name,
            "container": container_name(name),
            "network": network_mode,
            "fhs": fhs_enabled,
            "guix_daemon": daemon_dir is not None,
            "box_guix_profile": str(box_guix_profile),
            "host_ssh": policy.host_ssh,
            "network_isolated": network_result is not None,
            "allow_egress": network_result["allow_egress"] if network_result is not None else [],
            "publish": publish_sock is not None,
            "publish_socket": str(publish_sock) if publish_sock is not None else None,
            "github_credentials": cred_dir is not None,
            "paseo": paseo,
            "schedule_guard": guard_bin is not None,
            "paseo_socket": str(paseo_sock) if paseo else None,
            "paseo_registered": paseo_registered,
            "nested_podman": nested_podman,
            "gpu_devices": [str(d) for d in gpu_devices],
            "shared_paths": shared_meta,
            "box_profile": metadata["box_profile"],
            "local_overrides": overrides,
        }
    except BaseException as start_error:
        processes_stopped = True
        if policy.host_ssh:
            try:
                _stop_host_ssh(runtime)
            except BaseException as error:
                processes_stopped = False
                start_error.add_note(f"failed to stop host SSH: {error}")
        if publish_attempted:
            try:
                _stop_publish_server(layout, name)
            except BaseException as error:
                processes_stopped = False
                start_error.add_note(f"failed to stop publish service: {error}")
        if container_attempted:
            try:
                current = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
                if current != "absent" and not _remove_container(
                    layout, name, current, podman_bin=podman_bin, host_profile=host_profile,
                ):
                    raise BoxError(f"podman rm failed for box {name!r}")
            except BaseException as error:
                processes_stopped = False
                start_error.add_note(f"failed to remove container: {error}")
        if cred_attempted:
            try:
                _stop_credentials_server(layout, name)
            except BaseException as error:
                processes_stopped = False
                start_error.add_note(f"failed to stop credentials service: {error}")
        try:
            network_ready.unlink(missing_ok=True)
        except BaseException as error:
            start_error.add_note(f"failed to clear network readiness: {error}")
        if processes_stopped:
            try:
                if metadata.get("shared_paths") or "host_ssh_runtime" in metadata:
                    metadata.pop("host_ssh_runtime", None)
                    metadata["shared_paths"] = []
                    atomic_write_json(layout.box_meta(name), metadata)
            except BaseException as error:
                start_error.add_note(f"failed to clear shared_paths metadata: {error}")
            try:
                _release_box_roots(layout, name)
            except BaseException as error:
                start_error.add_note(f"failed to release GC roots: {error}")
        raise


def stop_box(layout, name, *, host_profile=None, podman_bin=None):
    validate_box_name(name)
    with box_lock(layout, name):
        return _stop_box_locked(layout, name, host_profile=host_profile, podman_bin=podman_bin)


def _stop_box_locked(layout, name, *, host_profile=None, podman_bin=None):
    metadata = load_meta(layout, name)
    _check_host_ssh_runtime(layout, name, metadata)
    if name == "privileged":
        _stop_host_ssh(layout.box_runtime(name))
    state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    _stop_publish_server(layout, name)
    _remove_container(layout, name, state, podman_bin=podman_bin, host_profile=host_profile)
    _stop_credentials_server(layout, name)
    # Also covers a failed rm of a confirmed stopped container. A failed
    # rm of a running container raised above, leaving all its roots intact.
    _discard_container_db(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    _release_box_roots(layout, name)
    run_dir = layout.box_run_dir(name)
    (run_dir / PASEO_SOCKET_NAME).unlink(missing_ok=True)
    (run_dir / NETWORK_READY_NAME).unlink(missing_ok=True)
    box_rootfs.remove_tree(
        layout.box_runtime(name) / "rootfs", layout, podman_bin=podman_bin, host_profile=host_profile
    )
    if metadata.get("shared_paths") or "host_ssh_runtime" in metadata:
        metadata.pop("host_ssh_runtime", None)
        metadata["shared_paths"] = []
        atomic_write_json(layout.box_meta(name), metadata)
    return {"name": name, "stopped": state != "absent"}


def rebuild_box(
    layout,
    name,
    *,
    box_profile=None,
    network=True,
    fhs=True,
    guix_daemon=True,
    guix_daemon_socket=None,
    publish=True,
    github_credentials=True,
    paseo=True,
    nested_podman=True,
    gpu=True,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
    paseo_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    validate_box_name(name)
    resolved_profile = expand_owner_path(box_profile, layout.owner_home) if box_profile is not None else None
    with box_lock(layout, name):
        _stop_box_locked(layout, name, host_profile=host_profile, podman_bin=podman_bin)
        metadata = load_meta(layout, name)
        if resolved_profile is not None:
            metadata["box_profile"] = str(resolved_profile)
            atomic_write_json(layout.box_meta(name), metadata)
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        return _start_box_locked(
            layout, name, metadata, state, network=network, publish=publish,
            fhs=fhs, guix_daemon=guix_daemon, guix_daemon_socket=guix_daemon_socket,
            github_credentials=github_credentials, paseo=paseo, nested_podman=nested_podman, gpu=gpu,
            host_profile=host_profile, podman_bin=podman_bin, pylon_bin=pylon_bin,
            paseo_bin=paseo_bin, nft_bin=nft_bin, nsenter_bin=nsenter_bin,
        )


def enter_box(
    layout,
    name,
    *,
    directory=None,
    command=(),
    host_profile=None,
    podman_bin=None,
):
    validate_box_name(name)
    metadata = load_meta(layout, name)
    state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    if state != "running":
        raise BoxError(f"box {name!r} is not running; run 'pylon box start {name}' first")

    workdir = (
        expand_owner_path(directory, layout.owner_home)
        if directory is not None else layout.owner_home
    )
    if command:
        exec_cmd = list(command)
    else:
        guest_profile = Path(metadata["box_profile"])
        bash = guest_profile / "bin/bash"
        exec_cmd = [str(bash.resolve())] if bash.exists() else ["/bin/sh"]

    cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    flags = ["-it"] if sys.stdin.isatty() and sys.stdout.isatty() else ["-i"]
    argv = [
        *cmd, "exec", *flags,
        f"--user={layout.uid}:{layout.gid}",
        "--workdir", str(workdir),
        container_name(name),
        *exec_cmd,
    ]
    result = subprocess.run(argv, env=podman_env(layout, host_profile=host_profile))
    return result.returncode


def apply_network(
    layout,
    name,
    *,
    host_profile=None,
    podman_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    """Apply or refresh nftables egress isolation rules on a running box."""
    validate_box_name(name)
    with box_lock(layout, name):
        load_meta(layout, name)
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        if state != "running":
            raise BoxError(f"box {name!r} is not running; start it before applying network rules")
        with skills.source_lock(layout.sources_root, shared=True):
            policy, _ = box_shared_paths.load_box_policy(layout, name, host_profile=host_profile)
            applied = box_network.apply_box_egress_rules(
                layout,
                name,
                allow_egress=policy.allow_egress,
                podman_bin=podman_bin,
                host_profile=host_profile,
                nft_bin=nft_bin,
                nsenter_bin=nsenter_bin,
            )
        return {"name": name, **applied}


def publish_box_port(layout, name, port, *, scope="lan", scheme="http", path=""):
    """Publish a TCP port from a running box onto host localhost or LAN."""
    validate_box_name(name)
    load_meta(layout, name)
    sock_path = layout.box_runtime(name) / "publish" / PUBLISH_SOCKET_NAME
    if not sock_path.exists():
        raise BoxError(f"publish service is not running for box {name!r}")
    return box_publish.publish_port(
        port, socket_path=sock_path, scope=scope, scheme=scheme, path=path
    )


def unpublish_box_port(layout, name, port, *, scope="all"):
    """Stop publishing a TCP port for a running box."""
    validate_box_name(name)
    load_meta(layout, name)
    sock_path = layout.box_runtime(name) / "publish" / PUBLISH_SOCKET_NAME
    if not sock_path.exists():
        raise BoxError(f"publish service is not running for box {name!r}")
    return box_publish.unpublish_port(port, socket_path=sock_path, scope=scope)


def list_box_ports(layout, name):
    """List active published TCP ports for a running box."""
    validate_box_name(name)
    load_meta(layout, name)
    sock_path = layout.box_runtime(name) / "publish" / PUBLISH_SOCKET_NAME
    if not sock_path.exists():
        return []
    return box_publish.list_ports(socket_path=sock_path)["forwards"]


def box_status(
    layout,
    name,
    *,
    include_overrides=True,
    host_profile=None,
    podman_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    validate_box_name(name)
    metadata = load_meta(layout, name)
    _check_host_ssh_runtime(layout, name, metadata)
    try:
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    except BoxError:
        state = "unknown"
    runtime = layout.box_runtime(name)
    cred_running = _live_helper(runtime / "credentials.pid", cleanup=False) is not None
    pub_running = _live_helper(runtime / "publish.pid", cleanup=False) is not None
    pub_sock = runtime / "publish" / PUBLISH_SOCKET_NAME
    published_ports = []
    if pub_running and pub_sock.exists():
        try:
            published_ports = box_publish.list_ports(socket_path=pub_sock)["forwards"]
        except BoxError:
            published_ports = []
    paseo_sock = layout.box_run_dir(name) / PASEO_SOCKET_NAME
    net_isolation = (
        box_network.check_box_egress_rules(
            layout,
            name,
            podman_bin=podman_bin,
            host_profile=host_profile,
            nft_bin=nft_bin,
            nsenter_bin=nsenter_bin,
        )
        if state == "running"
        else "stopped"
    )
    selected = Path(metadata["box_profile"])
    box_guix_profile = layout.box_guix_profile(name)
    running = layout.gcroots_dir / f"box-{name}-guest"
    return {
        "name": name,
        "state": state,
        "box_profile": metadata["box_profile"],
        "box_guix_profile": str(box_guix_profile),
        "box_guix_profile_target": str(box_guix_profile.resolve()) if box_guix_profile.exists() else None,
        "selected_box_profile": str(selected.resolve()) if selected.exists() else None,
        "running_box_profile": str(running.resolve()) if state == "running" and running.is_symlink() else None,
        "hot_profiles": {profile: str(path.resolve()) if path.exists() else None
                         for profile, path in layout.hot_profiles()},
        "local_skill_overrides": (box_snapshot.detect_local_overrides(layout, name, metadata)
                                  if include_overrides else None),
        "codex_auth": metadata.get("codex_auth"),
        "claude_auth": metadata.get("claude_auth"),
        "opencode_auth": metadata.get("opencode_auth"),
        "antigravity_auth": metadata.get("antigravity_auth"),
        "github_credentials_running": cred_running,
        "host_ssh_enabled": (runtime / "ssh-private/authorized_keys").is_file(),
        "host_ssh_agent": _ssh_agent_state(runtime) if name == "privileged" else "stopped",
        "publish_running": pub_running and pub_sock.exists(),
        "published_ports": published_ports,
        "paseo_ready": state == "running" and paseo_sock.exists(),
        "paseo_socket": str(paseo_sock),
        "network_isolation": net_isolation,
        "shared_paths": metadata.get("shared_paths", []) if state == "running" else [],
        "repositories": metadata.get("repositories", []),
    }


def refresh_paseo(
    layout,
    name,
    *,
    restart=True,
    force=False,
    providers=None,
    timeout=30.0,
    host_profile=None,
    podman_bin=None,
    paseo_bin=None,
):
    """Refresh in-box Paseo provider/model snapshots (restarting only when safe or forced)."""
    validate_box_name(name)
    with box_lock(layout, name):
        metadata = load_meta(layout, name)
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        if state != "running":
            raise BoxError(f"box {name!r} is not running; start it before refreshing Paseo")
        paseo_sock = layout.box_run_dir(name) / PASEO_SOCKET_NAME
        if not paseo_sock.exists():
            raise BoxError(f"in-box Paseo socket not found for {name!r}: {paseo_sock}")
        guest_profile = Path(metadata["box_profile"])
        provider_list = box_paseo.refresh_paseo(
            layout,
            name,
            paseo_sock,
            restart=restart,
            force=force,
            providers=providers,
            timeout=timeout,
            paseo_bin=paseo_bin,
            podman_bin=podman_bin,
            host_profile=host_profile,
            guest_profile=guest_profile if guest_profile.is_dir() else None,
        )
        return {
            "name": name,
            "mode": "restart" if restart else "soft",
            "paseo_socket": str(paseo_sock),
            "providers": provider_list,
        }


def sync_auth(
    layout,
    name,
    *,
    agents=None,
    force=False,
    refresh_paseo_daemon=True,
    force_restart=False,
    timeout=30.0,
    host_home=None,
    host_profile=None,
    podman_bin=None,
    paseo_bin=None,
):
    """Sync model routing and credentials, refreshing Paseo for copied credentials."""
    validate_box_name(name)
    if agents is None:
        selected = agent_auth.AGENTS
        allow_missing = True
    else:
        selected = tuple(agents)
        invalid = [item for item in selected if item not in agent_auth.AGENTS]
        if invalid:
            raise BoxError(f"unknown agent(s): {', '.join(invalid)}; expected one of {agent_auth.AGENTS}")
        allow_missing = False

    with box_lock(layout, name):
        metadata = load_meta(layout, name)
        home = layout.box_home(name)
        results = {}
        for agent in selected:
            try:
                if agent == "codex":
                    if _box_codex_auth_mode(metadata, name) == "shared":
                        results["codex"] = "shared"
                    else:
                        codex_host = Path(host_home) / ".codex" if host_home is not None else None
                        try:
                            results["codex"] = agent_auth.sync_codex(home, host_home=codex_host, force=force)
                        except (FileNotFoundError, ValueError):
                            if allow_missing:
                                results["codex"] = "absent"
                            else:
                                raise
                elif agent == "claude":
                    results["claude"] = agent_auth.initialize_claude(
                        home, "copy-host", host_home=host_home, force=force, allow_missing=allow_missing,
                    )
                elif agent == "opencode":
                    guest_profile = metadata["box_profile"]
                    rootfs = layout.box_runtime(name) / "rootfs"
                    hot_profiles = layout.hot_profiles()
                    if not box_snapshot.has_profiles_mount(rootfs, metadata):
                        hot_profiles = ()
                    running = layout.gcroots_dir / f"box-{name}-guest"
                    registered = running.is_symlink()
                    if registered or rootfs.is_dir():
                        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
                        if state == "running":
                            if not registered or not running.is_dir():
                                raise BoxError(f"cannot determine running guest profile for box {name!r}")
                            guest_profile = running.resolve(strict=True)
                    results["opencode"] = agent_auth.initialize_opencode(
                        home, "copy-host", host_home=host_home, force=force, allow_missing=allow_missing,
                        opencode_bin=_opencode_bin(guest_profile, host_profile or layout.host_profile,
                                                   hot_profiles=hot_profiles),
                        host_profile=host_profile or layout.host_profile,
                    )
                elif agent == "antigravity":
                    results["antigravity"] = agent_auth.initialize_antigravity(
                        home, "copy-host", host_home=host_home, force=force, allow_missing=allow_missing,
                    )
            except (OSError, ValueError) as error:
                raise BoxError(f"{agent} auth sync failed: {error}") from None

        for agent, status in results.items():
            metadata[f"{agent}_auth_result"] = status
        copied_agents = [agent for agent, status in results.items() if status == "copied"]
        try:
            models_result = _sync_models(layout, name, host_home, force=force)
        except BoxError as error:
            if copied_agents:
                atomic_write_json(layout.box_meta(name), metadata)
                error.add_note(f"Already copied auth for {', '.join(copied_agents)}. Paseo was not refreshed.")
            raise
        metadata["models_result"] = models_result
        atomic_write_json(layout.box_meta(name), metadata)

        paseo_refreshed = False
        refresh_mode = "skipped"
        running_agents = []
        providers = None
        if refresh_paseo_daemon and copied_agents:
            paseo_sock = layout.box_run_dir(name) / PASEO_SOCKET_NAME
            state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            if state == "running" and paseo_sock.exists():
                guest_profile = Path(metadata["box_profile"])
                guest_dir = guest_profile if guest_profile.is_dir() else None
                needs_restart = "opencode" in copied_agents
                if needs_restart:
                    if not force_restart:
                        running_agents = box_paseo.list_running_agents(
                            layout,
                            paseo_sock,
                            paseo_bin=paseo_bin,
                            host_profile=host_profile,
                            guest_profile=guest_dir,
                        )
                    if not running_agents or force_restart:
                        providers = box_paseo.refresh_paseo(
                            layout,
                            name,
                            paseo_sock,
                            restart=True,
                            force=True,
                            timeout=timeout,
                            paseo_bin=paseo_bin,
                            podman_bin=podman_bin,
                            host_profile=host_profile,
                            guest_profile=guest_dir,
                        )
                        paseo_refreshed = True
                        refresh_mode = "restart"
                    else:
                        providers = box_paseo.soft_refresh_paseo(
                            layout,
                            paseo_sock,
                            providers=copied_agents,
                            timeout=timeout,
                            paseo_bin=paseo_bin,
                            host_profile=host_profile,
                            guest_profile=guest_dir,
                        )
                        paseo_refreshed = True
                        refresh_mode = "soft_deferred"
                else:
                    providers = box_paseo.soft_refresh_paseo(
                        layout,
                        paseo_sock,
                        providers=copied_agents,
                        timeout=timeout,
                        paseo_bin=paseo_bin,
                        host_profile=host_profile,
                        guest_profile=guest_dir,
                    )
                    paseo_refreshed = True
                    refresh_mode = "soft"

        return {
            "name": name,
            "agents": results,
            "models_result": models_result,
            "paseo_refreshed": paseo_refreshed,
            "paseo_refresh_mode": refresh_mode,
            "running_agents": running_agents,
            "providers": providers,
        }


def _box_names(layout):
    if not layout.boxes_dir.is_dir():
        return []
    return sorted(entry.name for entry in layout.boxes_dir.iterdir()
                  if entry.is_dir() and (entry / "box.json").is_file())


def list_boxes(layout, *, host_profile=None, podman_bin=None):
    return [box_status(layout, name, host_profile=host_profile, podman_bin=podman_bin, include_overrides=False)
            for name in _box_names(layout)]


def _sync_box_links(layout, name, metadata, snapshot, *, guest_profile=None):
    hot_profiles = layout.hot_profiles()
    previous = box_snapshot.managed_links(metadata)
    # With no checkout, any existing hook records must wait for a real snapshot.
    hooks_reconciled = snapshot is not None or not metadata.get("managed_hook_links")
    if guest_profile is None:
        rootfs = layout.box_runtime(name) / "rootfs"
        guest_profile = box_snapshot.active_guest_profile(layout, name, metadata)
        if not box_snapshot.has_profiles_mount(rootfs, metadata):
            hot_profiles = None
        # Leave existing hooks and their format alone until the interpreter is available.
        if snapshot and rootfs.is_dir() and not (rootfs / "usr/bin/python3").is_symlink():
            snapshot = snapshot[:2]
            previous = metadata.get("managed_policy_links", [])
            hooks_reconciled = False
    previous_guest = metadata.get("managed_guest_skill_links", {})
    allow_legacy_hooks = hook_links_format(metadata) == 1

    def save(managed, guest_links):
        if managed != previous or guest_links != previous_guest or (hooks_reconciled and allow_legacy_hooks):
            updated = metadata.copy()
            box_snapshot.record_links(updated, managed, hooks_reconciled=hooks_reconciled)
            updated["managed_guest_skill_links"] = guest_links
            atomic_write_json(layout.box_meta(name), updated)
            metadata.update(updated)

    _, _, overrides = box_snapshot.sync_box_policy_links(
        layout.box_home(name), previous, *(snapshot or (None, False)),
        guest_profile=guest_profile, hot_profiles=hot_profiles, previous_guest_links=previous_guest,
        allow_legacy_hooks=allow_legacy_hooks, save=save,
    )
    return overrides


def _box_meta_exists_or_inaccessible(path):
    try:
        return stat.S_ISREG(os.stat(path).st_mode)
    except (FileNotFoundError, NotADirectoryError):
        return False
    except OSError:
        return True


def _sync_model_targets(layout, names):
    if isinstance(names, (str, bytes)):
        return [names]
    if names:
        return list(dict.fromkeys(names))
    try:
        entries = sorted(layout.boxes_dir.iterdir(), key=lambda item: item.name)
    except FileNotFoundError:
        return []
    targets = []
    for entry in entries:
        try:
            is_dir = stat.S_ISDIR(os.stat(entry).st_mode)
        except (FileNotFoundError, NotADirectoryError):
            continue
        except OSError:
            is_dir = box_policy.valid_box_name(entry.name)
        if not is_dir:
            continue
        try:
            has_meta = stat.S_ISREG(os.stat(entry / "box.json").st_mode)
        except (FileNotFoundError, NotADirectoryError):
            has_meta = False
        except OSError:
            has_meta = box_policy.valid_box_name(entry.name)
        if has_meta:
            targets.append(entry.name)
    return targets


def sync_models(layout, names=(), *, force=False, host_home=None):
    """Copy host agent-collaboration models.toml into selected boxes without auth or Paseo."""
    targets = _sync_model_targets(layout, names)
    if not targets:
        return []
    for name in targets:
        validate_box_name(name)
    if not any(_box_meta_exists_or_inaccessible(layout.box_meta(name)) for name in targets):
        raise BoxError("no such box: " + ", ".join(targets))

    source_home = layout.owner_home if host_home is None else host_home
    try:
        raw = agent_auth.read_host_models(source_home)
    except (OSError, ValueError) as error:
        raise BoxError(f"agent-collaboration models.toml sync failed: {error}") from None

    results = []
    for name in targets:
        try:
            with box_lock(layout, name):
                metadata = load_meta(layout, name)
                status = agent_auth.write_box_models(layout.box_home(name), raw, force=force)
                if metadata.get("models_result") != status:
                    metadata["models_result"] = status
                    try:
                        atomic_write_json(layout.box_meta(name), metadata)
                    except OSError as error:
                        if status == "copied":
                            raise BoxError(
                                f"models.toml was copied to box {name!r}, "
                                f"but saving box.json failed: {error}"
                            ) from None
                        raise BoxError(
                            f"models.toml={status}, but saving box.json failed: {error}"
                        ) from None
            results.append({"name": name, "status": status})
        except (BoxError, OSError, ValueError) as error:
            results.append({"name": name, "status": "failed", "error": str(error)})
    return results


def sync_policy(layout, names=(), *, host_profile=None, expected_revisions=None,
                git_timeout=None, git_env=None):
    """Publish one shared snapshot and reconcile selected HOME links without Podman."""
    targets = list(dict.fromkeys(names)) if names else _box_names(layout)
    if not targets:
        return []
    for name in targets:
        validate_box_name(name)
    if not any(layout.box_meta(name).is_file() for name in targets):
        raise BoxError("no such box: " + ", ".join(targets))

    results = []
    with skills.source_lock(layout.sources_root, shared=True):
        snapshot = box_snapshot.sync_agent_policy_snapshot(
            layout, host_profile=host_profile, expected_revisions=expected_revisions,
            git_timeout=git_timeout, git_env=git_env,
        )
        if snapshot is None:
            raise BoxError("no accepted agent-policy source; run 'pylon skills update' first")
        for name in targets:
            try:
                with box_lock(layout, name):
                    metadata = load_meta(layout, name)
                    overrides = _sync_box_links(layout, name, metadata, snapshot)
                results.append({"name": name, "status": "synced", "overrides": overrides})
            except (BoxError, OSError, ValueError) as error:
                results.append({"name": name, "status": "failed", "error": str(error)})
    return results
