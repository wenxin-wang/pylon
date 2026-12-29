"""Initialize a box's Codex file credentials from its configured local source.

Callers serialize initialization with other users of the box HOME. Ordinary box
entry must not call this module: logout and refreshed credentials belong to Codex.
"""

from contextlib import contextmanager
import json
import os
from pathlib import Path
import pwd
import secrets
import stat
import tomllib

MODES = ("shared", "login", "copy-host")
SHARED_MOUNT = Path("/run/box-codex-auth")
SHARED_FILES = ("auth.json", "auth.lock")
MAX_AUTH_SIZE = 1024 * 1024


def read_config(path=None):
    """Read initialization settings, separate from Codex's own config.toml."""
    if path is None:
        return "copy-host"
    try:
        document = tomllib.loads(Path(path).read_text())
    except (UnicodeError, tomllib.TOMLDecodeError):
        raise ValueError("invalid UTF-8 TOML box configuration") from None
    codex = document.get("codex", {})
    if document.keys() - {"codex"} or not isinstance(codex, dict) or codex.keys() - {"auth"}:
        raise ValueError("box configuration accepts only codex.auth")
    mode = codex.get("auth", "copy-host")
    if mode not in MODES:
        raise ValueError("codex.auth must be shared, login, or copy-host")
    return mode


@contextmanager
def directory(path, *, parent=None, private=False, create=False):
    if create:
        try:
            os.mkdir(path, 0o700, dir_fd=parent)
        except FileExistsError:
            pass
    descriptor = os.open(path, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=parent)
    try:
        info = os.fstat(descriptor)
        if info.st_uid != os.getuid():
            raise ValueError(f"directory {path} must be owned by this user")
        if private and info.st_mode & 0o077:
            raise ValueError(f"directory {path} must be private in the box")
        yield descriptor
    finally:
        os.close(descriptor)


def private_file(info):
    if (not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid()
            or info.st_mode & 0o077):
        raise ValueError("Codex auth.json must be a private regular file owned by this user")


def retained(descriptor):
    try:
        info = os.stat("auth.json", dir_fd=descriptor, follow_symlinks=False)
    except FileNotFoundError:
        return False
    private_file(info)
    return True


def host_credentials(host_home):
    with directory(host_home) as parent:
        # A file cache left over from keyring/ephemeral login may be stale.
        try:
            # Host configs may link to a selected profile or a managed file.
            descriptor = os.open("config.toml", os.O_RDONLY | os.O_NONBLOCK, dir_fd=parent)
        except FileNotFoundError:
            # Use defaults for an absent config, but report a broken link.
            try:
                os.stat("config.toml", dir_fd=parent, follow_symlinks=False)
            except FileNotFoundError:
                settings = {}
            else:
                raise
        else:
            with os.fdopen(descriptor, "rb") as stream:
                if not stat.S_ISREG(os.fstat(stream.fileno()).st_mode):
                    raise ValueError("host Codex configuration must be a regular file")
                try:
                    settings = tomllib.loads(stream.read().decode("utf-8"))
                except (UnicodeError, tomllib.TOMLDecodeError):
                    raise ValueError("invalid host Codex configuration") from None
        if settings.get("cli_auth_credentials_store", "file") != "file":
            raise ValueError("copy-host requires host Codex file credential storage")
        descriptor = os.open("auth.json", os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=parent)
        with os.fdopen(descriptor, "rb") as stream:
            before = os.fstat(stream.fileno())
            private_file(before)
            content = stream.read(MAX_AUTH_SIZE + 1)
            after = os.fstat(stream.fileno())
        if (len(content) > MAX_AUTH_SIZE or before.st_size != len(content)
                or (before.st_mtime_ns, before.st_ctime_ns) != (after.st_mtime_ns, after.st_ctime_ns)):
            raise ValueError("host Codex auth.json is too large or changed while reading")
    try:
        data = json.loads(content)
    except (UnicodeError, ValueError):
        raise ValueError("invalid host Codex auth.json") from None
    if not isinstance(data, dict):
        raise ValueError("host Codex auth.json must contain a JSON object")
    api_key, tokens = data.get("OPENAI_API_KEY"), data.get("tokens")
    if not (isinstance(api_key, str) and api_key or isinstance(tokens, dict)
            and all(isinstance(tokens.get(key), str) and tokens[key]
                    for key in ("access_token", "refresh_token"))):
        raise ValueError("host Codex auth.json has no file credentials to copy")
    return content


def ensure_shared_links(home, *, shared_mount=SHARED_MOUNT):
    """Link box ~/.codex/{auth.json,auth.lock} into the shared mount directory."""
    mount = Path(shared_mount)
    if not mount.is_absolute():
        raise ValueError("shared Codex auth mount must be an absolute directory")
    with directory(home, private=True) as parent, directory(".codex", parent=parent, private=True, create=True) as target:
        missing = []
        for filename in SHARED_FILES:
            expected = str(mount / filename)
            try:
                info = os.stat(filename, dir_fd=target, follow_symlinks=False)
            except FileNotFoundError:
                missing.append((filename, expected))
                continue
            if not stat.S_ISLNK(info.st_mode):
                raise ValueError(
                    f"Codex {filename} already exists in box and is not a symlink to {expected!r}"
                )
            current = os.readlink(filename, dir_fd=target)
            if current != expected:
                raise ValueError(
                    f"Codex {filename} is a symlink to an unexpected target, expected {expected!r}"
                )
        for filename, expected in missing:
            try:
                os.symlink(expected, filename, dir_fd=target)
            except FileExistsError:
                info = os.stat(filename, dir_fd=target, follow_symlinks=False)
                if not stat.S_ISLNK(info.st_mode) or os.readlink(filename, dir_fd=target) != expected:
                    raise ValueError(
                        f"Codex {filename} appeared during initialization and is not a symlink to {expected!r}"
                    ) from None
    return "shared"


def initialize(home, mode, *, host_home=None, shared_mount=SHARED_MOUNT):
    """Initialize Codex credentials in shared, login, or one-time copy-host mode."""
    if mode not in MODES:
        raise ValueError("codex.auth must be shared, login, or copy-host")
    if mode == "login":
        return "login"
    if mode == "shared":
        return ensure_shared_links(home, shared_mount=shared_mount)
    with directory(home, private=True) as parent, directory(".codex", parent=parent, private=True) as target:
        if retained(target):
            return "retained"
        if host_home is None:
            host_home = Path(os.environ.get("CODEX_HOME", str(Path(pwd.getpwuid(os.getuid()).pw_dir) / ".codex")))
        host_home = Path(host_home)
        if not host_home.is_absolute():
            raise ValueError("host CODEX_HOME must be an absolute directory")
        content = host_credentials(host_home)
        temporary = f".auth-copy-{secrets.token_hex(8)}"
        descriptor = os.open(temporary, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600, dir_fd=target)
        try:
            with os.fdopen(descriptor, "wb") as stream:
                stream.write(content)
                stream.flush()
                os.fsync(stream.fileno())
            try:
                # Publish a complete file without replacing a concurrent login.
                os.link(temporary, "auth.json", src_dir_fd=target, dst_dir_fd=target,
                        follow_symlinks=False)
            except FileExistsError:
                retained(target)
                return "retained"
            return "copied"
        finally:
            os.unlink(temporary, dir_fd=target)
