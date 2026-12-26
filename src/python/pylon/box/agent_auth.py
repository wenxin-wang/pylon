"""Initialize and synchronize agent credentials and model routing for boxes.

Box HOME is persistent across rebuilds.  Ordinary box start never overwrites
in-box credentials; updates happen only at box creation or via explicit sync.
"""

from contextlib import ExitStack, contextmanager, suppress
from decimal import Decimal, InvalidOperation
from functools import partial
import json
import os
from pathlib import Path
import pwd
import secrets
import shutil
import stat
import subprocess
import tempfile

from pylon.box import codex_auth, secret_service
from pylon.box.config import resolve_tool

MODES = ("login", "copy-host")
AGENTS = ("codex", "claude", "opencode", "antigravity")
MAX_FILE_SIZE = 1024 * 1024
CLAUDE_SETTINGS_KEYS = ("env", "model", "skipDangerousModePermissionPrompt")
CLAUDE_AUTH_ENV_KEYS = ("ANTHROPIC_AUTH_TOKEN", "ANTHROPIC_API_KEY")
OPENCODE_DATA = Path(".local/share/opencode")
OPENCODE_SIDECARS = ("opencode.db-wal", "opencode.db-shm", "opencode.db-journal")
ANTIGRAVITY_REL_DIR = Path(".gemini/antigravity-cli")
ANTIGRAVITY_SANDBOX_STORE_RULE = "read_file(/gnu/store)"
ANTIGRAVITY_TOKEN_NAME = "antigravity-oauth-token"
ANTIGRAVITY_UNIFIED_TOKEN_NAME = "antigravity-oauth-token-unified"
ANTIGRAVITY_UNIFIED_SESSION_NAME = "antigravity-oauth-token-unified-session"
ANTIGRAVITY_KEYRING_SERVICE = "gemini"
ANTIGRAVITY_KEYRING_UNIFIED_USER = "antigravity-unified"
ANTIGRAVITY_KEYRING_USER = "antigravity"


def _default_host_home():
    return Path(pwd.getpwuid(os.getuid()).pw_dir)


def _read_file(path, *, allow_symlink=False, require_private=False, label="file", dir_fd=None):
    flags = os.O_RDONLY | os.O_NONBLOCK
    if not allow_symlink:
        flags |= os.O_NOFOLLOW
    try:
        fd = os.open(path, flags, dir_fd=dir_fd)
    except FileNotFoundError:
        return None
    with os.fdopen(fd, "rb") as stream:
        before = os.fstat(stream.fileno())
        if not stat.S_ISREG(before.st_mode) or before.st_uid != os.getuid():
            raise ValueError(f"{label} must be a regular file owned by this user")
        if require_private and (before.st_mode & 0o077):
            raise ValueError(f"{label} must be private (mode 0600)")
        raw = stream.read(MAX_FILE_SIZE + 1)
        after = os.fstat(stream.fileno())
    if (len(raw) > MAX_FILE_SIZE or before.st_size != len(raw)
            or (before.st_mtime_ns, before.st_ctime_ns) != (after.st_mtime_ns, after.st_ctime_ns)):
        raise ValueError(f"{label} is too large or changed while reading")
    return raw


def _read_json_file(path, *, label="file", **kwargs):
    raw = _read_file(path, label=label, **kwargs)
    if raw is None:
        return None, None
    return raw, _parse_json_bytes(raw, label=label)


def _atomic_write_private(path, content, *, replace=False, dir_fd=None):
    if dir_fd is None:
        path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        os.chmod(path.parent, 0o700)
    tmp_name = f".{path.name}.tmp-{secrets.token_hex(8)}"
    tmp_path = path.parent / tmp_name
    fd = os.open(tmp_path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600, dir_fd=dir_fd)
    try:
        with os.fdopen(fd, "wb") as stream:
            stream.write(content)
            stream.flush()
            os.fsync(stream.fileno())
        if replace:
            os.replace(tmp_path, path, src_dir_fd=dir_fd, dst_dir_fd=dir_fd)
            return True
        try:
            os.link(tmp_path, path, src_dir_fd=dir_fd, dst_dir_fd=dir_fd, follow_symlinks=False)
            return True
        except FileExistsError:
            return False
    finally:
        try:
            os.unlink(tmp_path, dir_fd=dir_fd)
        except FileNotFoundError:
            pass


@contextmanager
def _config_directory(home, app):
    """Pin each component under the untrusted box HOME, including the shared .config."""
    with (
        codex_auth.directory(home) as root,
        codex_auth.directory(".config", parent=root, create=True) as config,
        codex_auth.directory(app, parent=config, create=True) as target,
    ):
        yield target


def _has_config(directory, name, *, accept_link=False, owner="box"):
    try:
        info = os.lstat(name, dir_fd=directory)
    except FileNotFoundError:
        return False
    if accept_link and stat.S_ISLNK(info.st_mode):
        return True
    if not stat.S_ISREG(info.st_mode):
        raise ValueError(f"{owner} {name} must be a regular file")
    return True


def read_host_models(host_home):
    """Read and validate the optional host agent-collaboration models.toml."""
    source = Path(host_home) / ".config/agent-collaboration/models.toml"
    if not source.is_absolute():
        raise ValueError("host home must be an absolute directory")
    return _read_file(source, label="host agent-collaboration models.toml")


def write_box_models(home, raw, *, force=False):
    """Write validated models.toml bytes into a box HOME without following symlinks."""
    if raw is None:
        return "absent"
    with _config_directory(home, "agent-collaboration") as target:
        if _has_config(target, "models.toml") and not force:
            return "retained"
        copied = _atomic_write_private(Path("models.toml"), raw, replace=force, dir_fd=target)
        return "copied" if copied else "retained"


def sync_models(home, *, host_home, force=False):
    """Copy the optional agent-collaboration config independently of harness auth."""
    return write_box_models(home, read_host_models(host_home), force=force)


def _ensure_claude_onboarding(home):
    claude_json = home / ".claude.json"
    if claude_json.exists() or claude_json.is_symlink():
        return
    payload = (json.dumps({"hasCompletedOnboarding": True}, indent=2) + "\n").encode("utf-8")
    _atomic_write_private(claude_json, payload, replace=False)


def _has_claude_env_auth(settings):
    env = settings.get("env")
    if not isinstance(env, dict):
        return False
    return any(isinstance(env.get(key), str) and env[key] for key in CLAUDE_AUTH_ENV_KEYS)


def _claude_box_has_auth(home):
    claude_dir = home / ".claude"
    if (claude_dir / ".credentials.json").is_file():
        return True
    _, existing = _read_json_file(
        claude_dir / "settings.json",
        allow_symlink=False,
        require_private=False,
        label="box Claude settings.json",
    )
    return existing is not None and _has_claude_env_auth(existing)


def initialize_claude(home, mode, *, host_home=None, force=False, allow_missing=False):
    """Initialize or sync Claude Code credentials without copying host-only hooks."""
    if mode not in MODES:
        raise ValueError("claude.auth must be login or copy-host")
    home = Path(home)
    (home / ".claude").mkdir(mode=0o700, parents=True, exist_ok=True)
    if mode == "login":
        _ensure_claude_onboarding(home)
        return "login"
    if not force and _claude_box_has_auth(home):
        _ensure_claude_onboarding(home)
        return "retained"

    src_home = Path(host_home) if host_home is not None else _default_host_home()
    if not src_home.is_absolute():
        raise ValueError("host home must be an absolute directory")
    src_claude = src_home / ".claude"

    creds_raw, creds_data = _read_json_file(
        src_claude / ".credentials.json",
        allow_symlink=False,
        require_private=True,
        label="host Claude .credentials.json",
    )
    _, settings_data = _read_json_file(
        src_claude / "settings.json",
        allow_symlink=True,
        require_private=False,
        label="host Claude settings.json",
    )
    filtered_settings = {}
    if settings_data is not None:
        for key in CLAUDE_SETTINGS_KEYS:
            if key in settings_data:
                filtered_settings[key] = settings_data[key]

    has_creds = bool(creds_data)
    has_env_auth = _has_claude_env_auth(filtered_settings)
    if not has_creds and not has_env_auth:
        _ensure_claude_onboarding(home)
        if allow_missing:
            return "absent"
        raise ValueError("host Claude Code has no credentials to copy")

    if has_creds:
        _atomic_write_private(home / ".claude/.credentials.json", creds_raw, replace=force)

    if filtered_settings:
        target_settings = home / ".claude/settings.json"
        _, existing = _read_json_file(
            target_settings,
            allow_symlink=False,
            require_private=False,
            label="box Claude settings.json",
        )
        merged = dict(existing) if existing is not None else {}
        merged.update(filtered_settings)
        payload = (json.dumps(merged, indent=2, sort_keys=True) + "\n").encode("utf-8")
        _atomic_write_private(target_settings, payload, replace=True)

    _ensure_claude_onboarding(home)
    return "copied"


@contextmanager
def _opencode_data(home, *, create=False):
    with ExitStack() as stack:
        try:
            directory = stack.enter_context(codex_auth.directory(home))
            for part in OPENCODE_DATA.parts:
                directory = stack.enter_context(codex_auth.directory(part, parent=directory, create=create))
        except FileNotFoundError:
            if create:
                raise
            directory = None
        yield directory


def _check_opencode_file(info, name):
    if not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid() or info.st_nlink != 1:
        raise ValueError(f"OpenCode {name} must be a regular file owned by this user with a single link")


@contextmanager
def _opencode_file(data, name, *, host=False):
    flags = os.O_RDONLY | os.O_NONBLOCK | os.O_NOFOLLOW
    if host:
        flags |= os.O_NOATIME
    fd = os.open(name, flags, dir_fd=data)
    try:
        info = os.fstat(fd)
        _check_opencode_file(info, name)
        if host and name == "opencode.db" and stat.S_IMODE(info.st_mode) != 0o600:
            raise ValueError("host OpenCode opencode.db must be private (mode 0600)")
        yield fd
    finally:
        os.close(fd)


@contextmanager
def _opencode_snapshot(source):
    # Even read-only SQLite connections can write shared memory. Copy the
    # database and journals together and let SQLite rebuild its own WAL index.
    def version(info):
        return info.st_dev, info.st_ino, info.st_size, info.st_ctime_ns, info.st_mtime_ns

    with tempfile.TemporaryDirectory(prefix="pylon-opencode-") as tmp, codex_auth.directory(tmp) as data:
        with ExitStack() as stack:
            files = {"opencode.db": stack.enter_context(_opencode_file(source, "opencode.db", host=True))}
            for name in OPENCODE_SIDECARS:
                with suppress(FileNotFoundError):
                    files[name] = stack.enter_context(_opencode_file(source, name, host=True))
            before = {name: version(os.fstat(fd)) for name, fd in files.items()}
            for name, fd in files.items():
                if name == "opencode.db-shm":
                    continue
                dest = os.open(name, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600, dir_fd=data)
                with os.fdopen(dest, "wb") as output, os.fdopen(fd, "rb", closefd=False) as stream:
                    shutil.copyfileobj(stream, output)
            # Reject checkpoints, journal rotation or writes during the copy.
            after = {}
            for name in ("opencode.db", *OPENCODE_SIDECARS):
                with suppress(FileNotFoundError):
                    after[name] = version(os.lstat(name, dir_fd=source))
            if before != after:
                raise ValueError("host OpenCode database changed while copying")
        yield data


@contextmanager
def _opencode_cli(home, data, opencode_bin, host_profile, *, host=False):
    if opencode_bin is None:
        raise ValueError("OpenCode opencode.db credentials require the opencode executable")
    opencode_bin = Path(opencode_bin)
    env = {
        "HOME": str(home),
        "XDG_DATA_HOME": str(home / ".local/share"),
        "XDG_CONFIG_HOME": str(home / ".config"),
        "XDG_CACHE_HOME": str(home / ".cache"),
        "XDG_STATE_HOME": str(home / ".local/state"),
        "PATH": str(opencode_bin.parent),
    }
    # Pin box files across logout and import. Host export sees only a snapshot.
    args = [
        resolve_tool("bwrap", host_profile, allow_path=True),
        "--unshare-all", "--die-with-parent", "--chdir", "/",
        "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp",
        "--ro-bind", "/gnu/store", "/gnu/store",
    ]
    if not opencode_bin.is_relative_to("/gnu/store"):
        args.extend(["--ro-bind", opencode_bin, opencode_bin])
    target = home / OPENCODE_DATA
    with ExitStack() as stack:
        if host:
            data = stack.enter_context(_opencode_snapshot(data))
        args.extend(["--bind-fd", str(data), target])
        fds = [data]
        if not host:
            for name in OPENCODE_SIDECARS:
                with suppress(FileNotFoundError):
                    _check_opencode_file(os.lstat(name, dir_fd=data), name)
            for name in ("opencode.db", "auth.json"):
                with suppress(FileNotFoundError):
                    fd = stack.enter_context(_opencode_file(data, name))
                    fds.append(fd)
                    args.extend(["--bind-fd", str(fd), target / name])
        args.extend(["--", opencode_bin, "auth"])
        yield partial(_opencode_auth, args, env, fds)


def _opencode_auth(args, env, fds, action, *ids, records=None):
    # Never propagate command output or a subprocess exception containing argv.
    try:
        result = subprocess.run(
            [*args, action, "--standalone", *ids], env=env, pass_fds=fds, umask=0o077, timeout=30,
            stdin=subprocess.DEVNULL if records is None else None,
            input=json.dumps(records).encode() if records is not None else None,
            stdout=subprocess.PIPE if action == "export" else subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
    except (OSError, ValueError, subprocess.SubprocessError):
        raise ValueError(f"OpenCode auth {action} failed") from None
    if result.returncode:
        raise ValueError(f"OpenCode auth {action} failed")
    if action == "export":
        return _parse_opencode_export(result.stdout)


def _parse_opencode_export(raw):
    try:
        entries = json.loads(raw)
    except (ValueError, RecursionError):
        raise ValueError("invalid OpenCode auth export JSON") from None
    if not isinstance(entries, list) or not all(
        isinstance(entry, dict) and all(
            isinstance(entry.get(key), str) and entry[key].strip()
            and not entry[key].startswith("-") and "\0" not in entry[key]
            for key in ("id", "integrationID")
        ) for entry in entries
    ):
        raise ValueError("invalid OpenCode auth export credentials")
    # Import can deactivate later credentials for an integration.
    return sorted(entries, key=lambda entry: not entry.get("active"))


def _opencode_payload(entry):
    # Includes both IDs. Only activation can drift as siblings are removed.
    payload = {k: v for k, v in entry.items() if k != "active"}
    return json.dumps(payload, sort_keys=True, separators=(",", ":"))


def _opencode_state(entries):
    return sorted((_opencode_payload(e), bool(e.get("active"))) for e in entries)


def _replace_opencode(run, previous, credentials):
    # OpenCode skips duplicate IDs and keeps an existing integration's active
    # credential even when a replacement has a different ID.
    removed = []
    import_attempted = False
    try:
        # Logging out an active credential promotes a remaining sibling.
        for entry in sorted(previous, key=lambda e: bool(e.get("active"))):
            run("logout", entry["integrationID"], entry["id"])
            removed.append(entry)
        import_attempted = True
        run("import", records=credentials)
    except (OSError, ValueError):
        failed = False
        try:
            if import_attempted:
                # Even a first import into an empty box can fail partway.
                attempted = {_opencode_payload(entry) for entry in credentials}
                occupied = set()
                for entry in run("export"):
                    if _opencode_payload(entry) not in attempted:
                        occupied.add(entry["id"])
                        continue
                    try:
                        run("logout", entry["integrationID"], entry["id"])
                    except (OSError, ValueError):
                        failed = True
                        occupied.add(entry["id"])
                removed = [entry for entry in removed if entry["id"] not in occupied]
            if removed:
                run("import", records=sorted(removed, key=lambda e: not e.get("active")))
        except (OSError, ValueError):
            failed = True
        try:
            if _opencode_state(run("export")) != _opencode_state(previous):
                failed = True
        except (OSError, ValueError):
            failed = True
        if failed:
            raise ValueError("OpenCode replacement failed and recovery failed") from None
        raise


def _host_opencode(home, opencode_bin, host_profile):
    with _opencode_data(home) as source:
        if source is None:
            return [], None
        if _has_config(source, "opencode.db", owner="host"):
            with _opencode_cli(home, source, opencode_bin, host_profile, host=True) as run:
                return run("export"), None
        raw, legacy = _read_json_file(
            "auth.json", dir_fd=source, require_private=True, label="host OpenCode auth.json",
        )
        return [], raw if legacy else None


def initialize_opencode(
    home, mode, *, host_home=None, force=False, allow_missing=False, opencode_bin=None, host_profile=None,
):
    """Initialize or sync OpenCode credentials and provider configuration."""
    if mode not in MODES:
        raise ValueError("opencode.auth must be login or copy-host")
    home = Path(home)
    with _config_directory(home, "opencode") as config, _opencode_data(home, create=True) as data:
        if mode == "login":
            return "login"
        # Retain a locally linked config, or replace the link itself on force.
        has_config = _has_config(config, "opencode.json", accept_link=True)
        has_auth = _has_config(data, "auth.json")
        has_db = _has_config(data, "opencode.db")
        if not force:
            if has_config or has_auth:
                return "retained"
            if has_db:
                with _opencode_cli(home, data, opencode_bin, host_profile) as run:
                    if run("export"):
                        return "retained"

        src_home = Path(host_home) if host_home is not None else _default_host_home()
        if not src_home.is_absolute():
            raise ValueError("host home must be an absolute directory")
        credentials, auth_raw = _host_opencode(src_home, opencode_bin, host_profile)
        cfg_raw, cfg_data = _read_json_file(
            src_home / ".config/opencode/opencode.json", allow_symlink=True, label="host OpenCode opencode.json",
        )
        config_only = not credentials and not auth_raw
        if config_only and cfg_data is None:
            if allow_missing:
                return "absent"
            raise ValueError("host OpenCode has no credentials or opencode.json to copy")

        if credentials:
            with _opencode_cli(home, data, opencode_bin, host_profile) as run:
                # A login may have arrived while we exported the host snapshot.
                previous = run("export")
                if previous and not force:
                    return "retained"
                os.fchmod(data, 0o700)
                with _opencode_file(data, "opencode.db") as db:
                    os.fchmod(db, 0o600)
                _replace_opencode(run, previous, credentials)
            # Reopen the published file in case a concurrent login replaced
            # the pinned database. Report conflicts without rolling them back.
            with _opencode_cli(home, data, opencode_bin, host_profile) as run:
                if _opencode_state(run("export")) != _opencode_state(credentials):
                    raise ValueError("OpenCode credentials changed during sync")
            with _opencode_file(data, "opencode.db") as db:
                os.fchmod(db, 0o600)
                if force and has_auth:
                    os.unlink("auth.json", dir_fd=data)
        elif auth_raw:
            if has_db or _has_config(data, "opencode.db"):
                raise ValueError("existing box opencode.db will not migrate auth.json; log in inside the box")
            os.fchmod(data, 0o700)
            if not _atomic_write_private(Path("auth.json"), auth_raw, replace=force, dir_fd=data):
                return "retained"
        elif not force:
            if _has_config(data, "auth.json"):
                return "retained"
            if _has_config(data, "opencode.db"):
                with _opencode_cli(home, data, opencode_bin, host_profile) as run:
                    if run("export"):
                        return "retained"
        if cfg_data is not None:
            os.fchmod(config, 0o700)
            copied = _atomic_write_private(Path("opencode.json"), cfg_raw, replace=force, dir_fd=config)
            if not copied and config_only:
                return "retained"
        return "copied"


def _parse_json_bytes(raw, *, label="secret"):
    if len(raw) > MAX_FILE_SIZE:
        raise ValueError(f"{label} is too large")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeError, ValueError):
        raise ValueError(f"invalid JSON in {label}") from None
    if not isinstance(data, dict):
        raise ValueError(f"{label} must contain a JSON object")
    return data


def _antigravity_box_has_auth(home):
    agy_dir = home / ANTIGRAVITY_REL_DIR
    return (
        (agy_dir / ANTIGRAVITY_UNIFIED_TOKEN_NAME).is_file()
        or (agy_dir / ANTIGRAVITY_TOKEN_NAME).is_file()
    )


def _read_host_antigravity_auth(src_home, *, allow_keyring=False, allow_missing=False, keyring_reader=None):
    src_dir = src_home / ANTIGRAVITY_REL_DIR
    unified_raw, unified_data = _read_json_file(
        src_dir / ANTIGRAVITY_UNIFIED_TOKEN_NAME,
        allow_symlink=False,
        require_private=True,
        label="host Antigravity unified OAuth token",
    )
    if unified_data:
        return unified_raw, True

    legacy_raw, legacy_data = _read_json_file(
        src_dir / ANTIGRAVITY_TOKEN_NAME,
        allow_symlink=False,
        require_private=True,
        label="host Antigravity OAuth token",
    )
    if legacy_data:
        return legacy_raw, False

    if not allow_keyring and keyring_reader is None:
        return None, False

    reader = keyring_reader if keyring_reader is not None else secret_service.lookup_secret
    for username, unified in (
        (ANTIGRAVITY_KEYRING_UNIFIED_USER, True),
        (ANTIGRAVITY_KEYRING_USER, False),
    ):
        try:
            raw = reader({"service": ANTIGRAVITY_KEYRING_SERVICE, "username": username})
        except secret_service.SecretServiceError as error:
            if allow_missing:
                return None, False
            raise ValueError(str(error)) from None
        if raw is None:
            continue
        data = _parse_json_bytes(raw, label="host Antigravity keyring credentials")
        if data:
            return raw, unified
    return None, False


def initialize_antigravity(
    home,
    mode,
    *,
    host_home=None,
    force=False,
    allow_missing=False,
    keyring_reader=None,
):
    """Initialize or sync Google Antigravity CLI OAuth credentials into file-based storage.

    Boxes run headless without a D-Bus session bus, so agy reads file-based OAuth tokens
    under ~/.gemini/antigravity-cli/.  On the host, credentials may live either in those
    same private files or in the desktop Secret Service keyring.
    """
    if mode not in MODES:
        raise ValueError("antigravity.auth must be login or copy-host")
    home = Path(home)
    agy_dir = home / ANTIGRAVITY_REL_DIR
    agy_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(agy_dir, 0o700)
    if mode == "login":
        return "login"
    if not force and _antigravity_box_has_auth(home):
        return "retained"

    src_home = Path(host_home) if host_home is not None else _default_host_home()
    if not src_home.is_absolute():
        raise ValueError("host home must be an absolute directory")

    raw, unified = _read_host_antigravity_auth(
        src_home,
        allow_keyring=(host_home is None),
        allow_missing=allow_missing,
        keyring_reader=keyring_reader,
    )
    if raw is None:
        if allow_missing:
            return "absent"
        raise ValueError("host Antigravity has no credentials to copy")

    if unified:
        _atomic_write_private(agy_dir / ANTIGRAVITY_UNIFIED_TOKEN_NAME, raw, replace=force)
        _atomic_write_private(agy_dir / ANTIGRAVITY_UNIFIED_SESSION_NAME, b"", replace=True)
        if force:
            (agy_dir / ANTIGRAVITY_TOKEN_NAME).unlink(missing_ok=True)
    else:
        _atomic_write_private(agy_dir / ANTIGRAVITY_TOKEN_NAME, raw, replace=force)
        if force:
            (agy_dir / ANTIGRAVITY_UNIFIED_TOKEN_NAME).unlink(missing_ok=True)
            (agy_dir / ANTIGRAVITY_UNIFIED_SESSION_NAME).unlink(missing_ok=True)
    return "copied"


def ensure_antigravity_settings(home):
    """Give the agy sandbox read access to the Guix loader before the box runs."""

    def unique_fields(pairs):
        # Never silently discard an earlier rule when rewriting duplicate keys.
        fields = dict(pairs)
        if len(fields) != len(pairs):
            raise ValueError("duplicate settings key")
        return fields

    def checked_float(text):
        number = float(text)
        if Decimal(str(number)) != Decimal(text):
            raise ValueError("cannot preserve number")
        return number

    path = Path("settings.json")
    label = "Antigravity settings.json"
    with (
        codex_auth.directory(home) as root,
        codex_auth.directory(".gemini", parent=root, create=True) as gemini,
        codex_auth.directory("antigravity-cli", parent=gemini, create=True) as target,
    ):
        raw = _read_file(path, label=label, dir_fd=target)
        try:
            settings = {} if raw is None else json.loads(
                raw.decode(), object_pairs_hook=unique_fields, parse_float=checked_float,
            )
        except (ValueError, InvalidOperation):
            raise ValueError(f"cannot safely parse {label} (check JSON, duplicate keys and numbers)") from None
        if not isinstance(settings, dict):
            raise ValueError(f"{label} must be an object")
        permissions = settings.setdefault("permissions", {})
        if not isinstance(permissions, dict):
            raise ValueError(f"{label} permissions must be an object")
        allow = permissions.setdefault("allow", [])
        if not isinstance(allow, list):
            raise ValueError(f"{label} permissions.allow must be an array")
        if ANTIGRAVITY_SANDBOX_STORE_RULE in allow:
            return

        allow.append(ANTIGRAVITY_SANDBOX_STORE_RULE)
        # Indentation can multiply an untrusted array's size by its nesting depth.
        payload = (json.dumps(settings, separators=(",", ":"), ensure_ascii=False, allow_nan=False) + "\n").encode()
        if len(payload) > MAX_FILE_SIZE:
            raise ValueError(f"updated {label} would be too large")
        if not _atomic_write_private(path, payload, replace=raw is not None, dir_fd=target):
            raise ValueError(f"{label} appeared during initialization")


def sync_codex(home, *, host_home=None, force=False):
    """Sync host Codex auth.json into a box, optionally replacing an existing file."""
    home = Path(home)
    (home / ".codex").mkdir(mode=0o700, parents=True, exist_ok=True)
    if not force:
        return codex_auth.initialize(home, "copy-host", host_home=host_home)
    src_codex = (
        Path(host_home) if host_home is not None
        else Path(os.environ.get("CODEX_HOME", str(_default_host_home() / ".codex")))
    )
    if not src_codex.is_absolute():
        raise ValueError("host CODEX_HOME must be an absolute directory")
    content = codex_auth.host_credentials(src_codex)
    _atomic_write_private(home / ".codex/auth.json", content, replace=True)
    return "copied"
