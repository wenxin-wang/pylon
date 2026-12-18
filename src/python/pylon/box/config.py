"""Shared constants, layout, host config, validation and Podman helpers for boxes."""

from contextlib import contextmanager
from dataclasses import dataclass
import fcntl
import ipaddress
import json
import os
from pathlib import Path
import pwd
import re
import shutil
import stat
import subprocess
import tempfile
import tomllib
from urllib.parse import urlsplit

from pylon.policy import box_policy, skills

TRASH_RETENTION_DAYS = 30
SYSTEM_RUNTIME = Path("/run/pylon")
REPO_NAME_RE = re.compile(r"^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$")
REMOTE_URL_RE = re.compile(r"^(?:https?|ssh|git)://")
SCP_REMOTE_RE = re.compile(r"^[^/:\s]+:[^:\s].*$")

POLICY_MOUNT = Path("/run/box-agent-policy")
CREDENTIALS_MOUNT = Path("/run/box-credentials")
PUBLISH_MOUNT = Path("/run/box-publish")
PUBLISH_SOCKET_NAME = "publish.sock"
BOX_RUN_MOUNT = Path("/run/box")
BOX_HELPERS_MOUNT = Path("/run/box-helpers")
DEFAULT_PUBLISH_PORT_RANGE = (40000, 49999)
RFC1918_IPV4_NETWORKS = (
    ipaddress.IPv4Network("10.0.0.0/8"),
    ipaddress.IPv4Network("172.16.0.0/12"),
    ipaddress.IPv4Network("192.168.0.0/16"),
)
# Explicit [network].lan_address permits RFC 1918 LAN plus RFC 6598 shared space (e.g. Tailscale).
ALLOWED_EXPLICIT_LAN_IPV4_NETWORKS = RFC1918_IPV4_NETWORKS + (
    ipaddress.IPv4Network("100.64.0.0/10"),
)
PASEO_SOCKET_NAME = "paseo.sock"
NETWORK_READY_NAME = ".network-ready"
PASEO_LISTEN_URI = f"unix://{BOX_RUN_MOUNT / PASEO_SOCKET_NAME}"
GH_CONFIG_DIR = "/tmp/pylon-gh"
NESTED_SUBID_START = 1001
NESTED_SUBID_COUNT = 64535

RESERVED_HOME_DIRS = (
    ".codex",
    ".claude",
    ".qoder",
    ".agents",
    ".config",
    ".cache",
    ".paseo",
    ".local/state/agents",
)

CODEX_SEED_SCALARS = frozenset({
    "model",
    "model_provider",
    "model_reasoning_effort",
    "web_search",
    "personality",
    "cli_auth_credentials_store",
})


class BoxError(Exception):
    """Raised when a box operation fails validation or runtime checks."""


@dataclass(frozen=True)
class HostGitHubApp:
    app_id: int
    private_key: Path
    permission_issue: str | None = None


@dataclass(frozen=True)
class HostPaseo:
    host: str | None = None
    home: Path | None = None
    label_suffix: str | None = None


@dataclass(frozen=True)
class HostReflectionReader:
    provider: str
    mode: str
    model: str | None = None
    thinking: str | None = None


@dataclass(frozen=True)
class HostReflection:
    provider: str
    mode: str
    cwd: Path
    cron: str = "0 9 1,15 * *"
    timezone: str = "Asia/Shanghai"
    model: str | None = None
    thinking: str | None = None
    readers: tuple[HostReflectionReader, ...] = ()


@dataclass(frozen=True)
class EgressRule:
    address: str
    version: int
    port: int
    protocol: str = "tcp"

    def format_spec(self):
        host = f"[{self.address}]" if self.version == 6 else self.address
        suffix = "" if self.protocol == "tcp" else f"/{self.protocol}"
        return f"{host}:{self.port}{suffix}"


@dataclass(frozen=True)
class HostNetwork:
    allow_egress: tuple[EgressRule, ...] = ()
    lan_address: str = "auto"
    publish_port_range: tuple[int, int] = DEFAULT_PUBLISH_PORT_RANGE


@dataclass(frozen=True)
class HostBoxes:
    autostart: tuple[str, ...] = ()


@dataclass(frozen=True)
class HostConfig:
    github_app: HostGitHubApp | None = None
    paseo: HostPaseo | None = None
    network: HostNetwork | None = None
    boxes: HostBoxes | None = None
    reflection: HostReflection | None = None


def _check_private_dir(path, uid):
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != uid or info.st_mode & 0o077:
        raise BoxError(f"unsafe runtime directory {path}: expected private directory owned by uid {uid}")
    return path


def ensure_private_dir(path, uid, *, strict_existing_mode=False):
    created = False
    try:
        path.mkdir(mode=0o700, parents=True)
        created = True
    except FileExistsError:
        pass
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != uid:
        raise BoxError(f"unsafe runtime directory {path}: expected private directory owned by uid {uid}")
    if info.st_mode & 0o077:
        if strict_existing_mode and not created:
            raise BoxError(f"unsafe runtime directory {path}: expected private directory owned by uid {uid}")
        fd = os.open(path, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        try:
            if os.fstat(fd).st_uid != uid:
                raise BoxError(f"unsafe runtime directory {path}: expected private directory owned by uid {uid}")
            os.fchmod(fd, 0o700)
        finally:
            os.close(fd)
    return path


def _runtime_base(uid):
    override = os.environ.get("PYLON_RUNTIME_DIR")
    if override:
        if not Path(override).is_absolute():
            raise BoxError("PYLON_RUNTIME_DIR must be an absolute path")
        return ensure_private_dir(Path(override), uid, strict_existing_mode=True)
    try:
        return _check_private_dir(SYSTEM_RUNTIME / str(uid), uid)
    except FileNotFoundError:
        pass
    xdg = Path(os.environ.get("XDG_RUNTIME_DIR", ""))
    if xdg.is_absolute():
        return ensure_private_dir(xdg / "pylon", uid)
    return ensure_private_dir(Path(f"/tmp/pylon-runtime-{uid}"), uid, strict_existing_mode=True)


@dataclass(frozen=True)
class Layout:
    state_root: Path
    runtime_root: Path
    host_config: Path
    sources_root: Path
    session_notes_dir: Path
    owner_home: Path
    owner_name: str
    uid: int
    gid: int

    @staticmethod
    def state_base(home):
        xdg_state = os.environ.get("XDG_STATE_HOME")
        return Path(xdg_state) if xdg_state else home / ".local/state"

    @classmethod
    def default(cls):
        uid = os.getuid()
        pw = pwd.getpwuid(uid)
        owner_home = Path(pw.pw_dir)
        state_base = cls.state_base(owner_home)
        xdg_config = os.environ.get("XDG_CONFIG_HOME")
        config_base = Path(xdg_config) if xdg_config else owner_home / ".config"
        return cls(
            state_root=state_base / "pylon",
            runtime_root=_runtime_base(uid) / "boxes",
            host_config=config_base / "pylon/host.toml",
            sources_root=skills.CHECKOUTS,
            session_notes_dir=state_base / "agents",
            owner_home=owner_home,
            owner_name=pw.pw_name,
            uid=uid,
            gid=os.getgid(),
        )

    @property
    def runtime_base(self):
        return self.runtime_root.parent if self.runtime_root.name == "boxes" else self.runtime_root

    def _runtime_dir(self, name):
        return self.runtime_base / (name if self.runtime_root.name == "boxes" else f"_{name}")

    @property
    def paseo_sockets_dir(self):
        return self._runtime_dir("paseo")

    def box_run_dir(self, name):
        return self.paseo_sockets_dir / name

    @property
    def podman_xdg_runtime_dir(self):
        return self._runtime_dir("xdg-runtime")

    @property
    def gcroots_dir(self):
        return self._runtime_dir("gcroots")

    @property
    def paseo_host_etc_dir(self):
        return self._runtime_dir("paseo-host-etc")

    @property
    def paseo_host_dir(self):
        return self.state_root / "paseo-host"

    @property
    def host_profile(self):
        return self.state_root / "profiles/box-host"

    @property
    def guest_profile(self):
        return self.state_root / "profiles/box-guest"

    @property
    def policy_snapshot_dir(self):
        return self.state_root / "agent-policy-snapshot"

    @property
    def policy_snapshot_lock(self):
        return self.state_root / "agent-policy-snapshot.lock"

    @property
    def podman_root(self):
        return self.state_root / "podman"

    @property
    def boxes_dir(self):
        return self.state_root / "boxes"

    @property
    def trash_dir(self):
        return self.state_root / "trash"

    @property
    def trash_lock(self):
        return self.state_root / "trash.lock"

    def trash_entry_dir(self, trash_id):
        return self.trash_dir / validate_trash_id(trash_id)

    def trash_meta(self, trash_id):
        return self.trash_entry_dir(trash_id) / "trash.json"

    def box_dir(self, name):
        return self.boxes_dir / name

    def box_home(self, name):
        return self.box_dir(name) / "home"

    def box_podman_dir(self, name):
        return self.box_dir(name) / "podman"

    def box_meta(self, name):
        return self.box_dir(name) / "box.json"

    def box_lock(self, name):
        return self.box_dir(name) / "box.lock"

    def box_podman_root(self, name):
        return self.podman_root / "boxes" / name

    def box_runtime(self, name):
        return self.runtime_root / name


def validate_box_name(name):
    if not box_policy.valid_box_name(name):
        raise BoxError(
            f"invalid box name {name!r}: use 1-63 lowercase letters or digits, "
            "with single hyphens only between them"
        )
    return name


def validate_trash_id(trash_id):
    if not isinstance(trash_id, str) or not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_-]{0,254}", trash_id):
        raise BoxError(f"invalid trash ID or box name: {trash_id!r}")
    return trash_id


def container_name(name):
    return f"pylon-box-{validate_box_name(name)}"


def expand_owner_path(value, owner_home, *, require_under_home=False):
    text = str(value)
    if not text:
        raise BoxError("path must not be empty")
    if text == "~":
        expanded = owner_home
    elif text.startswith("~/"):
        expanded = owner_home / text[2:]
    elif text.startswith("~"):
        raise BoxError(f"named-user HOME expansion is not supported: {text}")
    else:
        expanded = Path(text)
        if not expanded.is_absolute():
            raise BoxError(f"expected an absolute path or ~/...: {text}")
    normalized = Path(os.path.abspath(expanded))
    if require_under_home and (normalized == owner_home or not normalized.is_relative_to(owner_home)):
        raise BoxError(f"path must be below {owner_home}: {normalized}")
    return normalized


def is_remote_url(source):
    text = str(source)
    if REMOTE_URL_RE.match(text):
        return True
    if "://" not in text and not text.startswith(("file:", "/", "~", ".")) and SCP_REMOTE_RE.fullmatch(text):
        return True
    return False


def parse_repo_spec(spec, owner_home, *, explicit_target=None):
    """Parse '<source>[=<target>]' or explicit source+target into (source, is_remote, target)."""
    if explicit_target is not None:
        source_raw, target_raw = spec, explicit_target
    elif "=" in spec and not is_remote_url(spec):
        source_raw, target_raw = spec.split("=", 1)
    elif "=" in spec and is_remote_url(spec):
        # Allow https://.../repo.git=~/src/repo without splitting query strings (none expected).
        source_raw, target_raw = spec.rsplit("=", 1)
    else:
        source_raw, target_raw = spec, None

    if is_remote_url(source_raw):
        if not target_raw:
            raise BoxError(f"remote repository requires an explicit target path: {source_raw}")
        target = expand_owner_path(target_raw, owner_home, require_under_home=True)
        return source_raw, True, target

    local_source = expand_owner_path(source_raw, owner_home, require_under_home=False)
    if target_raw is None:
        target = expand_owner_path(local_source, owner_home, require_under_home=True)
    else:
        target = expand_owner_path(target_raw, owner_home, require_under_home=True)
    return str(local_source), False, target


def validate_codex_seed(path=None):
    """Validate optional Codex initial config; import only non-secret model/provider settings."""
    text = Path(path).read_text(encoding="utf-8") if path is not None else ""
    try:
        data = tomllib.loads(text)
    except (UnicodeError, tomllib.TOMLDecodeError) as error:
        raise BoxError(f"invalid Codex config seed: {error}") from None

    if data.keys() - CODEX_SEED_SCALARS - {"features", "model_providers"}:
        raise BoxError("Codex config seed may contain only model/provider settings, features.hooks and file auth storage")
    if any(not isinstance(data[key], str) for key in data.keys() & CODEX_SEED_SCALARS):
        raise BoxError("Codex config seed model settings must be strings")
    if data.get("cli_auth_credentials_store", "file") != "file":
        raise BoxError("box Codex config must use cli_auth_credentials_store = 'file'")

    features = data.get("features", {})
    if (not isinstance(features, dict) or features.keys() - {"hooks"}
            or any(not isinstance(value, bool) for value in features.values())):
        raise BoxError("Codex config seed features may contain only hooks = true/false")

    providers = data.get("model_providers", {})
    if not isinstance(providers, dict):
        raise BoxError("Codex config seed model_providers must be a table")
    for provider in providers.values():
        if (not isinstance(provider, dict)
                or provider.keys() - {"name", "base_url", "wire_api", "requires_openai_auth"}):
            raise BoxError("Codex config seed provider accepts only name, base_url, wire_api and requires_openai_auth")
        for key, value in provider.items():
            expected = bool if key == "requires_openai_auth" else str
            if not isinstance(value, expected):
                raise BoxError(f"invalid Codex provider setting type for {key}")
        url = urlsplit(provider.get("base_url", "https://api.openai.com/v1"))
        if (url.scheme not in ("http", "https") or not url.hostname
                or url.username or url.password or url.query or url.fragment):
            raise BoxError("Codex provider base_url must be HTTP(S) without credentials, query or fragment")

    if "cli_auth_credentials_store" not in data:
        text = 'cli_auth_credentials_store = "file"\n' + text
    if "features" not in data:
        text += "\n[features]\nhooks = true\n"
    return text


def parse_egress_rule(raw):
    """Parse '<ipv4>:<port>[/<proto>]' or '[<ipv6>]:<port>[/<proto>]'."""
    if not isinstance(raw, str) or not raw or raw != raw.strip():
        raise BoxError(f"invalid allow_egress entry {raw!r}: expected '<ip>:<port>[/tcp|/udp]'")

    if "/" in raw:
        endpoint, proto = raw.rsplit("/", 1)
        if proto not in ("tcp", "udp"):
            raise BoxError(f"invalid allow_egress protocol in {raw!r}: expected 'tcp' or 'udp'")
    else:
        endpoint, proto = raw, "tcp"

    if endpoint.startswith("["):
        closing = endpoint.find("]:")
        if closing < 0:
            raise BoxError(f"invalid IPv6 allow_egress entry {raw!r}: expected '[<ipv6>]:<port>[/<proto>]'")
        addr_text = endpoint[1:closing]
        port_text = endpoint[closing + 2:]
        expected_version = 6
    else:
        if endpoint.count(":") != 1:
            raise BoxError(f"invalid allow_egress entry {raw!r}: expected '<ipv4>:<port>' or '[<ipv6>]:<port>'")
        addr_text, port_text = endpoint.split(":", 1)
        expected_version = 4

    if "%" in addr_text:
        raise BoxError(f"zone IDs are not supported in allow_egress entry {raw!r}")
    try:
        addr = ipaddress.ip_address(addr_text)
    except ValueError:
        raise BoxError(f"invalid IP address in allow_egress entry {raw!r}: numeric IP literal required") from None
    if addr.version != expected_version:
        raise BoxError(f"address format mismatch in allow_egress entry {raw!r}")
    if addr.is_loopback or addr.is_unspecified or addr.is_multicast or addr.is_reserved:
        raise BoxError(
            f"disallowed address in allow_egress entry {raw!r}: loopback, unspecified, multicast and reserved are rejected"
        )
    if isinstance(addr, ipaddress.IPv6Address) and addr.ipv4_mapped is not None:
        raise BoxError(f"IPv4-mapped IPv6 address is not allowed in allow_egress entry {raw!r}; use IPv4 syntax")

    if not port_text.isascii() or not port_text.isdigit() or str(int(port_text)) != port_text:
        raise BoxError(f"invalid port in allow_egress entry {raw!r}")
    port = int(port_text)
    if not (1 <= port <= 65535):
        raise BoxError(f"port out of range in allow_egress entry {raw!r}: expected 1-65535")

    return EgressRule(address=str(addr), version=addr.version, port=port, protocol=proto)


def is_rfc1918_ipv4(addr):
    return isinstance(addr, ipaddress.IPv4Address) and any(
        addr in net for net in RFC1918_IPV4_NETWORKS
    )


def validate_lan_address(raw, *, allow_auto=True):
    """Validate explicit [network].lan_address (RFC 1918 or RFC 6598 CGNAT/Tailscale IPv4)."""
    if not isinstance(raw, str) or not raw or raw != raw.strip():
        expected = "'auto' or a private IPv4 address" if allow_auto else "a private IPv4 address"
        raise BoxError(f"[network].lan_address must be {expected}")
    if allow_auto and raw == "auto":
        return "auto"
    try:
        parsed = ipaddress.ip_address(raw)
    except ValueError:
        expected = "'auto' or IPv4 literal" if allow_auto else "IPv4 literal"
        raise BoxError(f"invalid [network].lan_address {raw!r}: expected {expected}") from None
    if (
        not isinstance(parsed, ipaddress.IPv4Address)
        or parsed.is_loopback
        or parsed.is_link_local
        or parsed.is_unspecified
        or parsed.is_multicast
        or parsed.is_reserved
        or not any(parsed in net for net in ALLOWED_EXPLICIT_LAN_IPV4_NETWORKS)
    ):
        raise BoxError(
            f"disallowed [network].lan_address {raw!r}: expected an RFC 1918 private or 100.64.0.0/10 IPv4 address"
        )
    return str(parsed)


def validate_publish_port_range(raw):
    """Validate a [min_port, max_port] tuple/list satisfying 1024 <= min <= max <= 65535."""
    if (
        not isinstance(raw, (list, tuple))
        or len(raw) != 2
        or any(not isinstance(v, int) or isinstance(v, bool) for v in raw)
    ):
        raise BoxError("[network].publish_port_range must be a [min_port, max_port] integer pair")
    low, high = raw
    if not (1024 <= low <= high <= 65535):
        raise BoxError("[network].publish_port_range must satisfy 1024 <= min <= max <= 65535")
    return (low, high)


def _reflection_cron(value):
    fields = value.split()
    bounds = ((0, 59), (0, 23), (1, 31), (1, 12), (0, 7))
    if len(fields) != len(bounds):
        raise BoxError("[reflection].cron must be a five-field cron expression")
    for index, (low, high) in enumerate(bounds):
        parts = fields[index].split(",")
        for i, part in enumerate(parts):
            base, slash, step = part.partition("/")
            if slash and (not re.fullmatch(r"[1-9][0-9]?", step) or int(step) > high - low + 1
                          or (base != "*" and "-" not in base)):
                raise BoxError(f"invalid [reflection].cron step in field {index + 1}")
            if base == "*":
                continue
            match = re.fullmatch(r"([0-9]{1,2})(?:-([0-9]{1,2}))?", base)
            if not match:
                raise BoxError(f"invalid [reflection].cron field {index + 1}")
            start = int(match[1])
            end = int(match[2] or match[1])
            if not low <= start <= end <= high:
                raise BoxError(f"[reflection].cron field {index + 1} must be an ascending range within {low}-{high}")
            # Paseo accepts only 0 for Sunday. Apply a range's step before mapping 7 to 0.
            if index == 4 and end == 7:
                parts[i] = ",".join(str(day % 7) for day in range(start, end + 1, int(step or 1)))
        fields[index] = ",".join(parts)
    return " ".join(fields)


def _read_reflection(raw, path, owner_home):
    if not isinstance(raw, dict):
        raise BoxError(f"[reflection] in {path} must be a table")
    unknown = set(raw) - {"provider", "mode", "model", "thinking", "cron", "timezone", "cwd", "readers"}
    if unknown:
        raise BoxError(f"unknown keys in [reflection]: {', '.join(sorted(unknown))}")

    def field(key, default=None, *, prefix="[reflection]", table=raw):
        value = table.get(key, default)
        if not isinstance(value, str) or not value or not value.isprintable() or value != value.strip():
            raise BoxError(f"{prefix}.{key} must be a non-empty printable string without surrounding whitespace")
        if value.startswith("-"):
            raise BoxError(f"{prefix}.{key} must not start with '-'")
        return value

    def optional_id(key, *, prefix="[reflection]", table=raw):
        if key not in table:
            return None
        value = field(key, prefix=prefix, table=table)
        if any(c.isspace() for c in value):
            raise BoxError(f"{prefix}.{key} must be an ID without whitespace")
        return value

    provider = field("provider")
    if "/" in provider or any(c.isspace() for c in provider):
        raise BoxError("[reflection].provider must be a provider ID without whitespace or '/'")
    mode = field("mode")
    if any(c.isspace() for c in mode):
        raise BoxError("[reflection].mode must be an ID without whitespace")
    cron = _reflection_cron(field("cron", HostReflection.cron))
    timezone = field("timezone", HostReflection.timezone)
    # Paseo resolves the time zone at deployment. The host Python may lack tzdata.
    if not re.fullmatch(r"[A-Za-z0-9_+-]+(?:/[A-Za-z0-9_+-]+)*", timezone):
        raise BoxError("[reflection].timezone must be an IANA time zone name")
    cwd = field("cwd", "~")
    try:
        directory = expand_owner_path(cwd, owner_home)
    except BoxError as error:
        raise BoxError(f"[reflection].cwd: {error}") from None

    raw_readers = raw.get("readers", [])
    if not isinstance(raw_readers, list):
        raise BoxError("[reflection].readers must be an array of tables")
    readers = []
    for index, item in enumerate(raw_readers):
        prefix = f"[reflection].readers[{index}]"
        if not isinstance(item, dict):
            raise BoxError(f"{prefix} must be a table")
        unknown = set(item) - {"provider", "mode", "model", "thinking"}
        if unknown:
            raise BoxError(f"unknown keys in {prefix}: {', '.join(sorted(unknown))}")
        reader_provider = field("provider", prefix=prefix, table=item)
        if "/" in reader_provider or any(c.isspace() for c in reader_provider):
            raise BoxError(f"{prefix}.provider must be a provider ID without whitespace or '/'")
        reader_mode = field("mode", prefix=prefix, table=item)
        if any(c.isspace() for c in reader_mode):
            raise BoxError(f"{prefix}.mode must be an ID without whitespace")
        readers.append(HostReflectionReader(
            provider=reader_provider,
            mode=reader_mode,
            model=optional_id("model", prefix=prefix, table=item),
            thinking=optional_id("thinking", prefix=prefix, table=item),
        ))
    return HostReflection(provider=provider, mode=mode, cwd=directory, cron=cron, timezone=timezone,
                          model=optional_id("model"), thinking=optional_id("thinking"), readers=tuple(readers))


def read_host_config(path, owner_home):
    """Read non-secret host configuration (~/.config/pylon/host.toml)."""
    if not path.exists():
        return HostConfig()
    try:
        data = tomllib.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeError, tomllib.TOMLDecodeError) as error:
        raise BoxError(f"invalid host config {path}: {error}") from None
    unknown_top = set(data) - {"github_app", "paseo", "network", "boxes", "reflection"}
    if unknown_top:
        raise BoxError(f"unknown keys in {path}: {', '.join(sorted(unknown_top))}")

    boxes = None
    if "boxes" in data:
        raw_boxes = data["boxes"]
        if not isinstance(raw_boxes, dict):
            raise BoxError(f"[boxes] in {path} must be a table")
        unknown = set(raw_boxes) - {"autostart"}
        if unknown:
            raise BoxError(f"unknown keys in [boxes]: {', '.join(sorted(unknown))}")
        names = raw_boxes.get("autostart", [])
        if not isinstance(names, list):
            raise BoxError("[boxes].autostart must be an array of box names")
        boxes = HostBoxes(autostart=tuple(dict.fromkeys(validate_box_name(name) for name in names)))

    github_app = None
    raw_app = data.get("github_app")
    if raw_app is not None:
        if not isinstance(raw_app, dict):
            raise BoxError(f"[github_app] in {path} must be a table")
        unknown_app = set(raw_app) - {"app_id", "private_key", "permission_issue"}
        if unknown_app:
            raise BoxError(f"unknown keys in [github_app]: {', '.join(sorted(unknown_app))}")
        app_id = raw_app.get("app_id")
        if not isinstance(app_id, int) or isinstance(app_id, bool) or app_id <= 0:
            raise BoxError("[github_app].app_id must be a positive integer")
        raw_key = raw_app.get("private_key")
        if not isinstance(raw_key, str) or not raw_key:
            raise BoxError("[github_app].private_key must be a non-empty path")
        private_key = expand_owner_path(raw_key, owner_home)
        permission_issue = raw_app.get("permission_issue")
        if permission_issue is not None:
            if not isinstance(permission_issue, str) or not REPO_NAME_RE.fullmatch(permission_issue):
                raise BoxError("[github_app].permission_issue must be OWNER/REPO")
        github_app = HostGitHubApp(
            app_id=app_id,
            private_key=private_key,
            permission_issue=permission_issue,
        )

    paseo_cfg = None
    raw_paseo = data.get("paseo")
    if raw_paseo is not None:
        if not isinstance(raw_paseo, dict):
            raise BoxError(f"[paseo] in {path} must be a table")
        unknown_paseo = set(raw_paseo) - {"host", "home", "label_suffix"}
        if unknown_paseo:
            raise BoxError(f"unknown keys in [paseo]: {', '.join(sorted(unknown_paseo))}")
        paseo_host = raw_paseo.get("host")
        if paseo_host is not None and (not isinstance(paseo_host, str) or not paseo_host.strip()):
            raise BoxError("[paseo].host must be a non-empty string")
        raw_paseo_home = raw_paseo.get("home")
        paseo_home = None
        if raw_paseo_home is not None:
            if not isinstance(raw_paseo_home, str) or not raw_paseo_home.strip():
                raise BoxError("[paseo].home must be a non-empty path")
            paseo_home = expand_owner_path(raw_paseo_home, owner_home)
        if (paseo_host is None) == (paseo_home is None):
            raise BoxError("[paseo] must specify exactly one of host or home")
        suffix = raw_paseo.get("label_suffix")
        if suffix is not None:
            if not isinstance(suffix, str) or not suffix.isprintable() or suffix != suffix.strip():
                raise BoxError("[paseo].label_suffix must be a printable string without surrounding whitespace")
            # Paseo allows 256 UTF-16 code units, including up to 63 for the box name.
            if len(suffix.encode("utf-16-le")) > 2 * (256 - 63):
                raise BoxError("[paseo].label_suffix exceeds 193 UTF-16 code units")
        paseo_cfg = HostPaseo(
            host=paseo_host.strip() if paseo_host else None, home=paseo_home, label_suffix=suffix,
        )

    network_cfg = None
    raw_network = data.get("network")
    if raw_network is not None:
        if not isinstance(raw_network, dict):
            raise BoxError(f"[network] in {path} must be a table")
        unknown_net = set(raw_network) - {"allow_egress", "lan_address", "publish_port_range"}
        if unknown_net:
            raise BoxError(f"unknown keys in [network]: {', '.join(sorted(unknown_net))}")
        raw_allow = raw_network.get("allow_egress", [])
        if not isinstance(raw_allow, list):
            raise BoxError("[network].allow_egress must be an array of '<ip>:<port>[/tcp|/udp]' strings")
        seen = set()
        rules = []
        for entry in raw_allow:
            rule = parse_egress_rule(entry)
            if rule not in seen:
                seen.add(rule)
                rules.append(rule)

        raw_lan = raw_network.get("lan_address", "auto")
        lan_address = validate_lan_address(raw_lan, allow_auto=True)

        raw_range = raw_network.get("publish_port_range")
        if raw_range is None:
            port_range = DEFAULT_PUBLISH_PORT_RANGE
        else:
            if not isinstance(raw_range, list):
                raise BoxError("[network].publish_port_range must be a [min_port, max_port] integer pair")
            port_range = validate_publish_port_range(raw_range)

        network_cfg = HostNetwork(
            allow_egress=tuple(rules),
            lan_address=lan_address,
            publish_port_range=port_range,
        )

    reflection = _read_reflection(data["reflection"], path, owner_home) if "reflection" in data else None
    return HostConfig(github_app=github_app, paseo=paseo_cfg, network=network_cfg, boxes=boxes,
                      reflection=reflection)


def atomic_write_json(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", dir=path.parent, prefix=f".{path.name}.", delete=False
    ) as stream:
        tmp = Path(stream.name)
        try:
            json.dump(data, stream, indent=2, sort_keys=True)
            stream.write("\n")
            stream.flush()
            os.fsync(stream.fileno())
            tmp.replace(path)
        finally:
            tmp.unlink(missing_ok=True)


@contextmanager
def box_lock(layout, name):
    lock_path = layout.box_lock(name)
    if not lock_path.exists():
        raise BoxError(f"box {name!r} does not exist")
    with lock_path.open("r+") as stream:
        try:
            fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise BoxError(f"box {name!r} is busy with another operation") from None
        try:
            yield
        finally:
            fcntl.flock(stream, fcntl.LOCK_UN)


@contextmanager
def trash_lock(layout):
    """Serialize trash operations. When deleting, take the box lock first."""
    layout.state_root.mkdir(mode=0o700, parents=True, exist_ok=True)
    layout.trash_lock.touch(mode=0o600, exist_ok=True)
    with layout.trash_lock.open("r+") as stream:
        fcntl.flock(stream, fcntl.LOCK_EX)
        try:
            yield
        finally:
            fcntl.flock(stream, fcntl.LOCK_UN)


def load_meta(layout, name):
    meta_path = layout.box_meta(name)
    if not meta_path.is_file():
        raise BoxError(f"box {name!r} does not exist")
    try:
        data = json.loads(meta_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as error:
        raise BoxError(f"corrupt metadata for box {name!r}: {error}") from None
    if (not isinstance(data, dict) or data.get("format") != 1 or data.get("name") != name
            or not isinstance(data.get("box_profile"), str) or not data["box_profile"].strip()):
        raise BoxError(f"unsupported metadata format for box {name!r}")
    managed = data.get("managed_policy_links", [])
    if not isinstance(managed, list) or not all(isinstance(link, str) for link in managed):
        raise BoxError(f"invalid managed_policy_links for box {name!r}")
    guest_links = data.get("managed_guest_skill_links", {})
    if not isinstance(guest_links, dict) or not all(isinstance(target, str) for target in guest_links.values()):
        raise BoxError(f"invalid managed_guest_skill_links for box {name!r}")
    repos = data.get("repositories", [])
    if not isinstance(repos, list) or not all(
        isinstance(repo, dict) and all(isinstance(repo.get(key), str) for key in ("source", "target", "kind"))
        for repo in repos
    ):
        raise BoxError(f"invalid repositories for box {name!r}")
    shared = data.get("shared_paths", [])
    if not isinstance(shared, list) or not all(
        isinstance(item, dict)
        and all(isinstance(item.get(key), str) for key in ("path", "destination", "mode"))
        and type(item.get("allow_git")) is bool
        for item in shared
    ):
        raise BoxError(f"invalid shared_paths for box {name!r}")
    return data


def resolve_tool(name, *profile_dirs, allow_path=False, subdirs=("bin",)):
    for profile in profile_dirs:
        if profile is None:
            continue
        for subdir in subdirs:
            candidate = Path(profile) / subdir / name
            if candidate.is_file() and os.access(candidate, os.X_OK):
                return candidate.resolve()
    if allow_path:
        found = shutil.which(name)
        if found:
            return Path(found).resolve()
    searched = [
        str(Path(p) / subdir / name)
        for p in profile_dirs if p is not None
        for subdir in subdirs
    ]
    raise BoxError(f"required tool {name!r} not found (searched: {', '.join(searched) or 'PATH'})")


def podman_base_cmd(layout, name, *, podman_bin=None, host_profile=None):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(podman_bin) if podman_bin else resolve_tool("podman", profile, allow_path=profile is None)
    root = layout.box_podman_root(name)
    root.mkdir(mode=0o700, parents=True, exist_ok=True)
    ensure_private_dir(layout.runtime_base, layout.uid)
    runroot = layout.box_runtime(name) / "runroot"
    runroot.mkdir(mode=0o700, parents=True, exist_ok=True)
    return [str(binary), "--root", str(root), "--runroot", str(runroot)]


def podman_env(layout, *, host_profile=None):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    xdg = ensure_private_dir(layout.podman_xdg_runtime_dir, layout.uid)
    env = dict(os.environ, XDG_RUNTIME_DIR=str(xdg), HOME=str(layout.owner_home),
               USER=layout.owner_name, LOGNAME=layout.owner_name)
    paths = [str(profile / "bin"), str(profile / "sbin")] if profile is not None else []
    # Guix's system profile also contains unprivileged copies of the UID/GID helpers.
    for directory in ("/run/privileged/bin", "/run/setuid-programs"):
        if Path(directory).is_dir():
            paths.append(directory)
    paths.extend(env.get("PATH", os.defpath).split(os.pathsep))
    env["PATH"] = os.pathsep.join(dict.fromkeys(paths))
    return env


def pid_alive(pid):
    if pid <= 0:
        return False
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


def container_state(layout, name, *, podman_bin=None, host_profile=None):
    """A persistent Podman DB may still say 'running' after losing its runroot."""
    cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    fmt = "{{.State.Status}}\t{{.State.Pid}}\t{{.State.ConmonPid}}"
    result = subprocess.run(
        [*cmd, "container", "inspect", "--format", fmt, container_name(name)],
        env=podman_env(layout, host_profile=host_profile), capture_output=True, text=True,
    )
    if result.returncode != 0:
        if "database configuration mismatch" in result.stderr or "database run root" in result.stderr:
            match = re.search(r'database run root "([^"]+)"', result.stderr)
            if not match:
                raise BoxError(f"unrecognized Podman database configuration mismatch for box {name!r}")
            old = Path(match[1])
            if old.exists() and (old.parent / "rootfs").is_dir():
                raise BoxError(f"box {name!r} has an active runtime at old runroot {old}")
            return "stopped"
        runroot = layout.box_runtime(name) / "runroot"
        if (
            "conmon.pid: no such file or directory" in result.stderr
            and str(runroot) in result.stderr
            and not (layout.box_runtime(name) / "rootfs").is_dir()
        ):
            return "stopped"
        if "no such container" in result.stderr.lower() or "no such container" in (result.stdout or "").lower():
            return "absent"
        detail = result.stderr.strip() or f"exit code {result.returncode}"
        raise BoxError(f"podman inspect failed for box {name!r}: {detail}")

    parts = result.stdout.rstrip("\r\n").split("\t")
    status = parts[0].strip()
    if status in ("created", "configured", "exited", "stopped"):
        return "stopped"
    if status != "running":
        raise BoxError(f"unexpected container status for box {name!r}: {status!r}")
    if len(parts) == 1:
        return "running"
    pid = int(parts[1]) if parts[1].isdecimal() else 0
    if pid <= 0 or not pid_alive(pid):
        return "stopped"
    conmon = int(parts[2]) if len(parts) > 2 and parts[2].isdecimal() else 0
    if conmon > 0:
        conmon_ok = pid_alive(conmon)
        comm = Path(f"/proc/{conmon}/comm")
        try:
            if conmon_ok and comm.is_file():
                conmon_ok = "conmon" in comm.read_text(encoding="utf-8", errors="replace")
        except FileNotFoundError:
            conmon_ok = False
        rootfs_ok = (layout.box_runtime(name) / "rootfs").is_dir()
        if not rootfs_ok and not conmon_ok:
            return "stopped"
        if not (rootfs_ok and conmon_ok):
            raise BoxError(f"inconsistent container state for box {name!r}: "
                           f"live PID {pid}, conmon={conmon_ok}, rootfs={rootfs_ok}")
    return "running"
