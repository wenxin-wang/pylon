"""Box lifecycle operations: create, start, stop, rebuild, enter, status, list and add-repo."""

from datetime import datetime, timezone
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import time

from pylon.box import (
    agent_auth,
    codex_auth,
    network as box_network,
    paseo as box_paseo,
    publish as box_publish,
    rootfs as box_rootfs,
    snapshot as box_snapshot,
)
from pylon.box.config import (
    BOX_HELPERS_MOUNT,
    BOX_RUN_MOUNT,
    BoxError,
    CREDENTIALS_MOUNT,
    DEFAULT_PUBLISH_PORT_RANGE,
    GH_CONFIG_DIR,
    NETWORK_READY_NAME,
    PASEO_LISTEN_URI,
    PASEO_SOCKET_NAME,
    POLICY_MOUNT,
    PUBLISH_MOUNT,
    PUBLISH_SOCKET_NAME,
    RESERVED_HOME_DIRS,
    atomic_write_json,
    box_lock,
    container_name,
    container_state,
    expand_owner_path,
    is_remote_url,
    load_meta,
    parse_repo_spec,
    podman_base_cmd,
    podman_env,
    read_host_config,
    resolve_tool,
    trash_lock,
    validate_box_name,
    validate_codex_seed,
)


def _check_target_overlap(target, owner_home, existing_targets):
    reserved = [owner_home / rel for rel in RESERVED_HOME_DIRS]
    for other in reserved + list(existing_targets):
        if target.is_relative_to(other) or other.is_relative_to(target):
            raise BoxError(f"repository target {target} overlaps with {other}")


def _clone_repository(git_bin, home, owner_home, source, is_remote, target):
    destination = home / target.relative_to(owner_home)
    if destination.exists():
        raise BoxError(f"repository destination already exists: {target}")
    destination.parent.mkdir(parents=True, exist_ok=True)
    env = {
        "PATH": str(git_bin.parent),
        "HOME": str(home),
        "LC_ALL": "C",
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_CONFIG_GLOBAL": "/dev/null",
    }

    def run_git(*args, check=True):
        result = subprocess.run(
            [str(git_bin), *map(str, args)],
            env=env, capture_output=True, text=True, timeout=300,
        )
        if check and result.returncode != 0:
            raise BoxError(f"git {' '.join(map(str, args[:3]))} failed: {result.stderr.strip()}")
        return result

    try:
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
    except BaseException:
        shutil.rmtree(destination, ignore_errors=True)
        raise


def _pid_alive(pid):
    try:
        waited, _ = os.waitpid(pid, os.WNOHANG)
        if waited == pid:
            return False
    except ChildProcessError:
        pass
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:
        return True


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


def _start_credentials_server(layout, name, app_cfg, *, pylon_bin=None, host_profile=None):
    runtime = layout.box_runtime(name)
    cred_dir = runtime / "credentials"
    cred_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(cred_dir, 0o700)
    sock_path = cred_dir / "credentials.sock"
    pid_path = runtime / "credentials.pid"
    log_path = runtime / "credentials.log"

    if pid_path.is_file():
        try:
            old_pid = int(pid_path.read_text(encoding="utf-8").strip())
        except ValueError:
            old_pid = None
        if old_pid and _pid_alive(old_pid):
            raise BoxError(f"GitHub credentials service for {name!r} is already running (pid {old_pid})")
        pid_path.unlink(missing_ok=True)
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
    ]
    if app_cfg.permission_issue:
        cmd += ["--permission-issue", app_cfg.permission_issue]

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

    pid_path.write_text(f"{process.pid}\n", encoding="utf-8")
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


def _stop_credentials_server(layout, name):
    runtime = layout.box_runtime(name)
    pid_path = runtime / "credentials.pid"
    sock_path = runtime / "credentials/credentials.sock"
    if pid_path.is_file():
        try:
            pid = int(pid_path.read_text(encoding="utf-8").strip())
        except ValueError:
            pid = None
        if pid and _pid_alive(pid):
            try:
                os.kill(pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            deadline = time.monotonic() + 5.0
            while time.monotonic() < deadline and _pid_alive(pid):
                time.sleep(0.05)
            if _pid_alive(pid):
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
        pid_path.unlink(missing_ok=True)
    if sock_path.exists() or sock_path.is_symlink():
        sock_path.unlink(missing_ok=True)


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

    if pid_path.is_file():
        try:
            old_pid = int(pid_path.read_text(encoding="utf-8").strip())
        except ValueError:
            old_pid = None
        if old_pid and _pid_alive(old_pid):
            raise BoxError(f"publish service for {name!r} is already running (pid {old_pid})")
        pid_path.unlink(missing_ok=True)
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

    pid_path.write_text(f"{process.pid}\n", encoding="utf-8")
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
    pid_path = runtime / "publish.pid"
    sock_path = runtime / "publish" / PUBLISH_SOCKET_NAME
    if pid_path.is_file():
        try:
            pid = int(pid_path.read_text(encoding="utf-8").strip())
        except ValueError:
            pid = None
        if pid and _pid_alive(pid):
            try:
                os.kill(pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            deadline = time.monotonic() + 5.0
            while time.monotonic() < deadline and _pid_alive(pid):
                time.sleep(0.05)
            if _pid_alive(pid):
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
        pid_path.unlink(missing_ok=True)
    if sock_path.exists() or sock_path.is_symlink():
        sock_path.unlink(missing_ok=True)


def create_box(
    layout,
    name,
    *,
    repos=(),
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
    auth_mode = codex_auth_mode if codex_auth_mode is not None else "copy-host"
    if auth_mode not in codex_auth.MODES:
        raise BoxError(f"invalid codex auth mode {auth_mode!r}; expected one of {codex_auth.MODES}")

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
        _check_target_overlap(target, layout.owner_home, targets)
        parsed_repos.append((source, is_remote, target))
        targets.append(target)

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
        for rel in (".codex", ".claude", ".agents/skills", ".claude/skills",
                    ".qoder/skills", ".config/opencode", ".local/share/opencode",
                    ".gemini/antigravity-cli",
                    ".local/state/agents", ".local/bin", ".local/share/containers/storage", ".paseo"):
            (home / rel).mkdir(mode=0o700, parents=True, exist_ok=True)

        box_paseo.ensure_paseo_config(home)

        codex_cfg = home / ".codex/config.toml"
        codex_cfg.write_text(seed, encoding="utf-8")
        codex_cfg.chmod(0o600)

        try:
            auth_result = codex_auth.initialize(
                home, auth_mode, host_home=(Path(host_home) / ".codex" if host_home is not None else None)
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
                home, opencode_mode, host_home=host_home, allow_missing=(opencode_auth_mode is None)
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

        skill_names, has_preferences = box_snapshot.sync_agent_policy_snapshot(layout) or (None, False)
        managed_links, guest_links = box_snapshot.sync_box_policy_links(
            home, (), skill_names, has_preferences, guest_profile=profile_path
        )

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
            "codex_auth": auth_mode,
            "codex_auth_result": auth_result,
            "claude_auth": claude_mode,
            "claude_auth_result": claude_result,
            "opencode_auth": opencode_mode,
            "opencode_auth_result": opencode_result,
            "antigravity_auth": antigravity_mode,
            "antigravity_auth_result": antigravity_result,
            "repositories": repo_records,
            "managed_policy_links": managed_links,
            "managed_guest_skill_links": guest_links,
        }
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
        _check_target_overlap(parsed_target, layout.owner_home, existing_targets)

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


def start_box(
    layout,
    name,
    *,
    network=True,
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
        if state == "running":
            raise BoxError(f"box {name!r} is already running")
        _stop_publish_server(layout, name)
        if state == "stopped":
            cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            subprocess.run(
                [*cmd, "rm", "-f", container_name(name)],
                env=podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )

        guest_profile = Path(metadata["box_profile"])
        if not guest_profile.is_dir():
            raise BoxError(f"guest profile not found: {guest_profile}")

        # Use the same generation for executables, PATH and bundled skills.
        guest_profile = guest_profile.resolve()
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
        (home / ".local/share/containers/storage").mkdir(mode=0o700, parents=True, exist_ok=True)
        layout.box_podman_dir(name).mkdir(mode=0o700, parents=True, exist_ok=True)
        if paseo:
            box_paseo.ensure_paseo_config(home)

        skill_names, has_preferences = box_snapshot.sync_agent_policy_snapshot(layout) or (None, False)
        previous = metadata.get("managed_policy_links", [])
        previous_guest = metadata.get("managed_guest_skill_links", {})
        managed, guest_links = box_snapshot.sync_box_policy_links(
            home, previous, skill_names, has_preferences,
            guest_profile=guest_profile, previous_guest_links=previous_guest,
        )
        if managed != previous or guest_links != previous_guest:
            metadata["managed_policy_links"] = managed
            metadata["managed_guest_skill_links"] = guest_links
            atomic_write_json(layout.box_meta(name), metadata)

        layout.session_notes_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
        runtime = layout.box_runtime(name)
        runtime.mkdir(mode=0o700, parents=True, exist_ok=True)
        run_dir = runtime / "run"
        run_dir.mkdir(mode=0o700, exist_ok=True)
        paseo_sock = run_dir / PASEO_SOCKET_NAME
        paseo_sock.unlink(missing_ok=True)
        network_ready = run_dir / NETWORK_READY_NAME
        network_ready.unlink(missing_ok=True)
        rootfs = runtime / "rootfs"

        gpu_devices, gpu_sysfs_mounts = box_rootfs.discover_gpu_mounts() if gpu else ([], [])
        ca_bundle = box_rootfs.find_ca_bundle(guest_profile) if network else None
        init_script = box_rootfs.render_box_init_script(
            uid=layout.uid,
            gid=layout.gid,
            owner_home=layout.owner_home,
            nested_podman=nested_podman,
            wait_for_network=network,
            newuidmap_bin=newuidmap_bin,
            newgidmap_bin=newgidmap_bin,
            setcap_bin=setcap_bin,
            paseo_bin=paseo_guest_bin,
            sleep_bin=sleep_bin,
        )
        box_rootfs.build_rootfs(
            rootfs,
            guest_profile,
            layout,
            ca_bundle=ca_bundle,
            podman_bin=podman_bin,
            host_profile=host_profile,
            nested_podman=nested_podman,
            fuse_overlayfs_bin=fuse_overlayfs_bin,
            init_script=init_script,
            extra_mount_dirs=[dst for _, dst, _ in gpu_sysfs_mounts],
            chown_root_files=nested_podman,
        )

        host_cfg = read_host_config(layout.host_config, layout.owner_home)
        cred_dir = None
        if github_credentials and host_cfg.github_app is not None:
            cred_dir = _start_credentials_server(
                layout, name, host_cfg.github_app,
                pylon_bin=pylon_bin, host_profile=host_profile,
            )

        publish_dir = None
        if network and publish:
            publish_dir = runtime / "publish"
            publish_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
            os.chmod(publish_dir, 0o700)
            (publish_dir / PUBLISH_SOCKET_NAME).unlink(missing_ok=True)

        container_started = False
        publish_sock = None
        try:
            mounts = [
                (Path("/gnu/store"), "/gnu/store", True),
                (home.resolve(), str(layout.owner_home), False),
                (layout.box_podman_dir(name).resolve(),
                 str(layout.owner_home / ".local/share/containers/storage"), False),
                (layout.session_notes_dir.resolve(), str(layout.owner_home / ".local/state/agents"), False),
                (run_dir.resolve(), str(BOX_RUN_MOUNT), False),
            ]
            if layout.policy_snapshot_dir.is_dir() and (layout.policy_snapshot_dir / "current").is_symlink():
                mounts.append((layout.policy_snapshot_dir.resolve(), str(POLICY_MOUNT), True))
            if cred_dir is not None:
                mounts.append((cred_dir.resolve(), str(CREDENTIALS_MOUNT), True))
            if publish_dir is not None:
                mounts.append((publish_dir.resolve(), str(PUBLISH_MOUNT), True))
            if ca_bundle is not None:
                mounts.append((ca_bundle, "/etc/ssl/certs/ca-certificates.crt", True))
            mounts.extend(gpu_sysfs_mounts)

            path_entries = [str(layout.owner_home / ".local/bin")]
            if nested_podman:
                path_entries.append(str(BOX_HELPERS_MOUNT))
            path_entries.append(str(guest_profile / "bin"))

            box_env = {
                "HOME": str(layout.owner_home),
                "USER": layout.owner_name,
                "PATH": ":".join(path_entries),
                "GH_CONFIG_DIR": GH_CONFIG_DIR,
                "PYLON_BOX_NAME": name,
                "PASEO_HOME": str(layout.owner_home / ".paseo"),
                "PASEO_LISTEN": PASEO_LISTEN_URI,
                "TERM": os.environ.get("TERM", "xterm-256color"),
            }
            if ca_bundle is not None:
                box_env["SSL_CERT_FILE"] = "/etc/ssl/certs/ca-certificates.crt"
                box_env["GIT_SSL_CAINFO"] = "/etc/ssl/certs/ca-certificates.crt"

            cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            argv = [
                *cmd, "run", "-d", "--init",
                "--name", container_name(name),
                "--userns=keep-id",
                "--group-add=keep-groups",
                f"--network={'pasta' if network else 'none'}",
                "--cgroups=disabled",
                "--read-only",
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
                spec = f"type=bind,source={src},destination={dst}"
                if readonly:
                    spec += ",readonly=true"
                argv += ["--mount", spec]
            for key, value in box_env.items():
                argv += ["--env", f"{key}={value}"]
            argv += [
                "--workdir", str(layout.owner_home),
                "--rootfs", str(rootfs),
                str(python_bin), "/etc/pylon-box-init.py",
            ]
            result = subprocess.run(
                argv,
                env=podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )
            if result.returncode != 0:
                raise BoxError(f"podman run failed: {result.stderr.strip()}")
            container_started = True

            network_result = None
            if network:
                allow_egress = host_cfg.network.allow_egress if host_cfg.network is not None else ()
                network_result = box_network.apply_box_egress_rules(
                    layout,
                    name,
                    allow_egress=allow_egress,
                    podman_bin=podman_bin,
                    host_profile=host_profile,
                    nft_bin=resolved_nft,
                    nsenter_bin=resolved_nsenter,
                )
                if publish:
                    publish_sock = _start_publish_server(
                        layout,
                        name,
                        network_result["pid"],
                        host_cfg.network,
                        nsenter_bin=resolved_nsenter,
                        pylon_bin=pylon_bin,
                        host_profile=host_profile,
                    )
                network_ready.touch(mode=0o600)

            paseo_registered = None
            if paseo:
                box_paseo.wait_for_paseo_socket(
                    layout, name, paseo_sock,
                    podman_bin=podman_bin, host_profile=host_profile,
                )
                if host_cfg.paseo is not None:
                    paseo_registered = box_paseo.register_paseo_host(
                        layout, name, host_cfg.paseo, paseo_sock,
                        paseo_bin=paseo_bin, host_profile=host_profile,
                    )

            return {
                "name": name,
                "container": container_name(name),
                "network": "pasta" if network else "none",
                "network_isolated": network_result is not None,
                "allow_egress": network_result["allow_egress"] if network_result is not None else [],
                "publish": publish_sock is not None,
                "publish_socket": str(publish_sock) if publish_sock is not None else None,
                "github_credentials": cred_dir is not None,
                "paseo": paseo,
                "paseo_socket": str(paseo_sock) if paseo else None,
                "paseo_registered": paseo_registered,
                "nested_podman": nested_podman,
                "gpu_devices": [str(d) for d in gpu_devices],
                "box_profile": metadata["box_profile"],
            }
        except BaseException:
            if publish_sock is not None or publish_dir is not None:
                _stop_publish_server(layout, name)
            if container_started:
                cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
                subprocess.run(
                    [*cmd, "rm", "-f", "-t", "5", container_name(name)],
                    env=podman_env(layout, host_profile=host_profile),
                    capture_output=True, text=True,
                )
            if cred_dir is not None:
                _stop_credentials_server(layout, name)
            network_ready.unlink(missing_ok=True)
            raise


def stop_box(layout, name, *, host_profile=None, podman_bin=None):
    validate_box_name(name)
    with box_lock(layout, name):
        load_meta(layout, name)
        return _stop_box_locked(layout, name, host_profile=host_profile, podman_bin=podman_bin)


def _stop_box_locked(layout, name, *, host_profile=None, podman_bin=None):
    _stop_publish_server(layout, name)
    state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    # A failed inspect also yields "absent". Confirm removal before discarding
    # runtime storage, ignoring only a genuinely missing container.
    cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    result = subprocess.run(
        [*cmd, "rm", "--ignore", "-f", "-t", "5", container_name(name)],
        env=podman_env(layout, host_profile=host_profile),
        capture_output=True, text=True,
    )
    if result.returncode != 0:
        raise BoxError(f"podman rm failed: {result.stderr.strip()}")
    _stop_credentials_server(layout, name)
    runtime = layout.box_runtime(name)
    (runtime / "run" / PASEO_SOCKET_NAME).unlink(missing_ok=True)
    (runtime / "run" / NETWORK_READY_NAME).unlink(missing_ok=True)
    box_rootfs.remove_tree(runtime / "rootfs", layout, podman_bin=podman_bin, host_profile=host_profile)
    box_rootfs.remove_tree(runtime / "runroot", layout, podman_bin=podman_bin, host_profile=host_profile)
    box_rootfs.remove_tree(
        layout.box_podman_root(name), layout, podman_bin=podman_bin, host_profile=host_profile
    )
    return {"name": name, "stopped": state != "absent"}


def rebuild_box(
    layout,
    name,
    *,
    box_profile=None,
    network=True,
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
    if box_profile is not None:
        resolved_profile = expand_owner_path(box_profile, layout.owner_home)
        with box_lock(layout, name):
            metadata = load_meta(layout, name)
            metadata["box_profile"] = str(resolved_profile)
            atomic_write_json(layout.box_meta(name), metadata)
    stop_box(layout, name, host_profile=host_profile, podman_bin=podman_bin)
    return start_box(
        layout,
        name,
        network=network,
        publish=publish,
        github_credentials=github_credentials,
        paseo=paseo,
        nested_podman=nested_podman,
        gpu=gpu,
        host_profile=host_profile,
        podman_bin=podman_bin,
        pylon_bin=pylon_bin,
        paseo_bin=paseo_bin,
        nft_bin=nft_bin,
        nsenter_bin=nsenter_bin,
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
        host_cfg = read_host_config(layout.host_config, layout.owner_home)
        allow_egress = host_cfg.network.allow_egress if host_cfg.network is not None else ()
        applied = box_network.apply_box_egress_rules(
            layout,
            name,
            allow_egress=allow_egress,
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
    host_profile=None,
    podman_bin=None,
    nft_bin=None,
    nsenter_bin=None,
):
    validate_box_name(name)
    metadata = load_meta(layout, name)
    try:
        state = container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    except BoxError:
        state = "unknown"
    pid_path = layout.box_runtime(name) / "credentials.pid"
    cred_running = False
    if pid_path.is_file():
        try:
            cred_running = _pid_alive(int(pid_path.read_text(encoding="utf-8").strip()))
        except ValueError:
            cred_running = False
    pub_pid_path = layout.box_runtime(name) / "publish.pid"
    pub_sock = layout.box_runtime(name) / "publish" / PUBLISH_SOCKET_NAME
    pub_running = False
    if pub_pid_path.is_file():
        try:
            pub_running = _pid_alive(int(pub_pid_path.read_text(encoding="utf-8").strip()))
        except ValueError:
            pub_running = False
    published_ports = []
    if pub_running and pub_sock.exists():
        try:
            published_ports = box_publish.list_ports(socket_path=pub_sock)["forwards"]
        except BoxError:
            published_ports = []
    paseo_sock = layout.box_runtime(name) / "run" / PASEO_SOCKET_NAME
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
    return {
        "name": name,
        "state": state,
        "box_profile": metadata["box_profile"],
        "codex_auth": metadata.get("codex_auth"),
        "claude_auth": metadata.get("claude_auth"),
        "opencode_auth": metadata.get("opencode_auth"),
        "antigravity_auth": metadata.get("antigravity_auth"),
        "github_credentials_running": cred_running,
        "publish_running": pub_running and pub_sock.exists(),
        "published_ports": published_ports,
        "paseo_ready": state == "running" and paseo_sock.exists(),
        "paseo_socket": str(paseo_sock),
        "network_isolation": net_isolation,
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
        paseo_sock = layout.box_runtime(name) / "run" / PASEO_SOCKET_NAME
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
    """Copy updated host credentials into an existing box and safely refresh Paseo."""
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
                    results["opencode"] = agent_auth.initialize_opencode(
                        home, "copy-host", host_home=host_home, force=force, allow_missing=allow_missing,
                    )
                elif agent == "antigravity":
                    results["antigravity"] = agent_auth.initialize_antigravity(
                        home, "copy-host", host_home=host_home, force=force, allow_missing=allow_missing,
                    )
            except (OSError, ValueError) as error:
                raise BoxError(f"{agent} auth sync failed: {error}") from None

        for agent, status in results.items():
            metadata[f"{agent}_auth_result"] = status
        atomic_write_json(layout.box_meta(name), metadata)

        copied_agents = [agent for agent, status in results.items() if status == "copied"]
        paseo_refreshed = False
        refresh_mode = "skipped"
        running_agents = []
        providers = None
        if refresh_paseo_daemon and copied_agents:
            paseo_sock = layout.box_runtime(name) / "run" / PASEO_SOCKET_NAME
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
            "paseo_refreshed": paseo_refreshed,
            "paseo_refresh_mode": refresh_mode,
            "running_agents": running_agents,
            "providers": providers,
        }


def list_boxes(layout, *, host_profile=None, podman_bin=None):
    if not layout.boxes_dir.is_dir():
        return []
    result = []
    for entry in sorted(layout.boxes_dir.iterdir()):
        if entry.is_dir() and (entry / "box.json").is_file():
            result.append(box_status(layout, entry.name, host_profile=host_profile, podman_bin=podman_bin))
    return result
