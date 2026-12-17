"""Initialize and synchronize agent credentials and model routing for boxes.

Box HOME is persistent across rebuilds.  Ordinary box start never overwrites
in-box credentials; updates happen only at box creation or via explicit sync.
"""

from contextlib import contextmanager
import json
import os
from pathlib import Path
import pwd
import secrets
import stat

from pylon.box import codex_auth, secret_service

MODES = ("login", "copy-host")
AGENTS = ("codex", "claude", "opencode", "antigravity")
MAX_FILE_SIZE = 1024 * 1024
CLAUDE_SETTINGS_KEYS = ("env", "model", "skipDangerousModePermissionPrompt")
CLAUDE_AUTH_ENV_KEYS = ("ANTHROPIC_AUTH_TOKEN", "ANTHROPIC_API_KEY")
ANTIGRAVITY_REL_DIR = Path(".gemini/antigravity-cli")
ANTIGRAVITY_TOKEN_NAME = "antigravity-oauth-token"
ANTIGRAVITY_UNIFIED_TOKEN_NAME = "antigravity-oauth-token-unified"
ANTIGRAVITY_UNIFIED_SESSION_NAME = "antigravity-oauth-token-unified-session"
ANTIGRAVITY_KEYRING_SERVICE = "gemini"
ANTIGRAVITY_KEYRING_UNIFIED_USER = "antigravity-unified"
ANTIGRAVITY_KEYRING_USER = "antigravity"


def _default_host_home():
    return Path(pwd.getpwuid(os.getuid()).pw_dir)


def _read_file(path, *, allow_symlink=False, require_private=False, label="file"):
    flags = os.O_RDONLY | os.O_NONBLOCK
    if not allow_symlink:
        flags |= os.O_NOFOLLOW
    try:
        fd = os.open(path, flags)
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


def _has_config(directory, name, *, accept_link=False):
    try:
        info = os.lstat(name, dir_fd=directory)
    except FileNotFoundError:
        return False
    if accept_link and stat.S_ISLNK(info.st_mode):
        return True
    if not stat.S_ISREG(info.st_mode):
        raise ValueError(f"box {name} must be a regular file")
    return True


def sync_models(home, *, host_home, force=False):
    """Copy the optional agent-collaboration config independently of harness auth."""
    source = Path(host_home) / ".config/agent-collaboration/models.toml"
    if not source.is_absolute():
        raise ValueError("host home must be an absolute directory")
    raw = _read_file(source, label="host agent-collaboration models.toml")
    if raw is None:
        return "absent"

    with _config_directory(home, "agent-collaboration") as target:
        if _has_config(target, source.name) and not force:
            return "retained"
        copied = _atomic_write_private(Path(source.name), raw, replace=force, dir_fd=target)
        return "copied" if copied else "retained"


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


def initialize_opencode(home, mode, *, host_home=None, force=False, allow_missing=False):
    """Initialize or sync OpenCode OAuth auth.json and provider opencode.json."""
    if mode not in MODES:
        raise ValueError("opencode.auth must be login or copy-host")
    home = Path(home)
    (home / ".local/share/opencode").mkdir(mode=0o700, parents=True, exist_ok=True)
    with _config_directory(home, "opencode") as config:
        if mode == "login":
            return "login"
        # Retain a locally linked config, or replace the link itself on force.
        has_config = _has_config(config, "opencode.json", accept_link=True)
        if not force and (has_config or (home / ".local/share/opencode/auth.json").is_file()):
            return "retained"
        return _copy_opencode(home, config, host_home, force, allow_missing)


def _copy_opencode(home, config, host_home, force, allow_missing):
    src_home = Path(host_home) if host_home is not None else _default_host_home()
    if not src_home.is_absolute():
        raise ValueError("host home must be an absolute directory")

    auth_raw, auth_data = _read_json_file(
        src_home / ".local/share/opencode/auth.json",
        allow_symlink=False,
        require_private=True,
        label="host OpenCode auth.json",
    )
    cfg_raw, cfg_data = _read_json_file(
        src_home / ".config/opencode/opencode.json",
        allow_symlink=True,
        require_private=False,
        label="host OpenCode opencode.json",
    )

    if not auth_data and not cfg_data:
        if allow_missing:
            return "absent"
        raise ValueError("host OpenCode has no auth.json or opencode.json to copy")

    if auth_data:
        _atomic_write_private(home / ".local/share/opencode/auth.json", auth_raw, replace=force)
    if cfg_data:
        os.fchmod(config, 0o700)
        _atomic_write_private(Path("opencode.json"), cfg_raw, replace=force, dir_fd=config)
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
