"""Read the initial box policy format, without applying resource grants.

Source updates read blobs from the exact approved commit. Local checks use
directory descriptors and never follow links inside the source's boxes tree.
Both readers call the same field validation; neither executes source code.
"""

from dataclasses import dataclass
import ipaddress
import os
from pathlib import Path
import re
import stat
import subprocess
import tomllib

from pylon.process import run_process

BOX_NAME = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+)*")
BOX_NAME_MAX_LENGTH = 63
REPOSITORY = re.compile(r"[A-Za-z0-9][A-Za-z0-9-]{0,38}/[A-Za-z0-9_.-]{1,100}")
GITHUB_EXTRA_PERMISSIONS = {
    "checks": frozenset(("read",)),
    "statuses": frozenset(("read",)),
}
OID = re.compile(r"(?:[0-9a-f]{40}|[0-9a-f]{64})")
SHARED_PATH_MODES = frozenset(("ro", "rw"))
DEFAULT_POLICY_NAME = "_default"

# Home-relative subtrees that hold host secrets, agent auth/config, pylon state or box-reserved mounts.
RESERVED_HOME_PATHS = (
    "~/.config/pylon",
    "~/.config/agent-collaboration",
    "~/.config/opencode",
    "~/.config/gh",
    "~/.config/git",
    "~/.ssh",
    "~/.gnupg",
    "~/.codex",
    "~/.claude",
    "~/.gemini",
    "~/.qoder",
    "~/.agents",
    "~/.lark-cli",
    "~/.local/bin",
    "~/.local/state/pylon",
    "~/.local/state/agents",
    "~/.local/state/agent-browser",
    "~/.local/state/agent-connect",
    "~/.local/share/agent-policies",
    "~/.local/share/containers",
    "~/.local/share/keyrings",
    "~/.local/share/lark-cli",
    "~/.local/share/opencode",
    "~/.paseo",
)

# Absolute subtrees reserved for the host OS or box container runtime.
RESERVED_ABSOLUTE_SUBTREES = (
    "/gnu/store",
    "/run",
    "/dev",
    "/proc",
    "/sys",
    "/etc",
    "/var/guix/daemon-socket",
    "/var/tmp",
    "/root",
    "/boot",
    "/usr",
    "/bin",
    "/sbin",
    "/lib",
    "/lib64",
    "/tmp/pylon-gh",
)

# Absolute directories forbidden as direct mounts while allowing non-sensitive subdirectories.
RESERVED_ABSOLUTE_EXACT = frozenset(("/tmp", "/home"))


class Error(Exception):
    pass


@dataclass(frozen=True)
class SharedPath:
    path: str
    mode: str
    allow_git: bool = False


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
class Policy:
    repositories: tuple[str, ...] = ()
    shared_paths: tuple[SharedPath, ...] = ()
    allow_egress: tuple[EgressRule, ...] = ()
    host_ssh: bool = False
    weixin: bool = False
    feishu: bool = False
    github_permissions: tuple[tuple[str, tuple[tuple[str, str], ...]], ...] = ()

    def extra_github_permissions(self, repo: str) -> tuple[tuple[str, str], ...]:
        return dict(self.github_permissions).get(repo.lower(), ())


def fail(source, path, field, reason):
    # Do not include source file contents or TOML parser error messages.
    raise Error(f"{source}: {path}: {field}: {reason}") from None


def _validate_repository(raw, *, source, path, field):
    if not isinstance(raw, str) or not REPOSITORY.fullmatch(raw):
        fail(source, path, field, "expected owner/repo without URL, path or wildcard")
    repository = raw.lower()
    name = repository.split("/")[1]
    if name in (".", "..") or name.endswith(".git"):
        fail(source, path, field, "invalid repository name or .git suffix")
    return repository


def _validate_grants(grants, *, source, path):
    if not grants:
        fail(source, path, "github.permissions", "expected at least one permission")
    seen = set()
    for perm, level in grants:
        if not isinstance(perm, str) or perm not in GITHUB_EXTRA_PERMISSIONS:
            fail(source, path, "github.permissions", "unsupported permission")
        if perm in seen:
            fail(source, path, "github.permissions", "duplicate permission")
        seen.add(perm)
        if not isinstance(level, str) or level not in GITHUB_EXTRA_PERMISSIONS[perm]:
            fail(source, path, f"github.permissions.{perm}", "expected 'read'")


def _parse_github_permissions(raw_permissions, *, source, path):
    field = "github.permissions"
    if not isinstance(raw_permissions, dict):
        fail(source, path, field, "expected a table")
    permissions = {}
    for raw_repo, raw_grants in raw_permissions.items():
        repo = _validate_repository(raw_repo, source=source, path=path, field=field)
        if repo in permissions:
            fail(source, path, field, "duplicate repository after lowercase conversion")
        if not isinstance(raw_grants, dict):
            fail(source, path, field, "expected a table")
        _validate_grants(raw_grants.items(), source=source, path=path)
        permissions[repo] = tuple(sorted(raw_grants.items()))
    return tuple(sorted(permissions.items()))


def _check_permission_repositories(policy, *, source, path):
    for repo, _ in policy.github_permissions:
        if repo not in policy.repositories:
            fail(source, path, "github.permissions", "repository is not in github.repositories")


def paths_overlap(left, right):
    return (
        left == right
        or left.startswith(right + "/")
        or right.startswith(left + "/")
    )


def _validate_shared_path(raw, *, source, path, field):
    if not isinstance(raw, str) or not raw:
        fail(source, path, field, "expected a non-empty path string")
    if any(ord(ch) < 32 or ord(ch) == 127 for ch in raw):
        fail(source, path, field, "path contains control characters")
    if "," in raw or '"' in raw:
        fail(source, path, field, "path must not contain commas or quotes")
    if raw.startswith("~/"):
        rest = raw[2:]
        if not rest or rest.startswith("/") or rest.endswith("/") or "//" in rest:
            fail(source, path, field, "expected canonical ~/... path without trailing or duplicate slashes")
        parts = rest.split("/")
        if any(part in ("", ".", "..") for part in parts):
            fail(source, path, field, "path must not contain empty, '.' or '..' segments")
        canonical = "~/" + "/".join(parts)
        if canonical == "~/.cache":
            fail(source, path, field, "cannot mount the entire host cache")
        for reserved in RESERVED_HOME_PATHS:
            if paths_overlap(canonical, reserved):
                fail(source, path, field, "path overlaps a reserved or sensitive home directory")
        return canonical
    if raw.startswith("/"):
        if raw == "/" or raw.endswith("/") or "//" in raw:
            fail(source, path, field, "expected canonical absolute path without trailing or duplicate slashes")
        parts = raw[1:].split("/")
        if any(part in ("", ".", "..") for part in parts):
            fail(source, path, field, "path must not contain empty, '.' or '..' segments")
        canonical = "/" + "/".join(parts)
        if canonical in RESERVED_ABSOLUTE_EXACT:
            fail(source, path, field, "path is a reserved root directory")
        if len(parts) >= 2 and parts[0] == "tmp" and parts[1].startswith("pylon-runtime-"):
            fail(source, path, field, "path overlaps a reserved pylon runtime directory")
        for reserved in RESERVED_ABSOLUTE_SUBTREES:
            if paths_overlap(canonical, reserved):
                fail(source, path, field, "path overlaps a reserved system or box directory")
        return canonical
    fail(source, path, field, "expected a path starting with '~/' or '/'")


def _parse_egress_rule(raw, *, source, path, field):
    """Parse '<ipv4>:<port>[/<proto>]' or '[<ipv6>]:<port>[/<proto>]'."""
    if not isinstance(raw, str) or not raw or raw != raw.strip():
        fail(source, path, field, "expected '<ip>:<port>[/tcp|/udp]'")

    if "/" in raw:
        endpoint, proto = raw.rsplit("/", 1)
        if proto not in ("tcp", "udp"):
            fail(source, path, field, "expected protocol 'tcp' or 'udp'")
    else:
        endpoint, proto = raw, "tcp"

    if endpoint.startswith("["):
        closing = endpoint.find("]:")
        if closing < 0:
            fail(source, path, field, "expected '[<ipv6>]:<port>'")
        addr_text = endpoint[1:closing]
        port_text = endpoint[closing + 2:]
        expected_version = 6
    else:
        if endpoint.count(":") != 1:
            fail(source, path, field, "expected '<ipv4>:<port>' or '[<ipv6>]:<port>'")
        addr_text, port_text = endpoint.split(":", 1)
        expected_version = 4

    if "%" in addr_text:
        fail(source, path, field, "zone IDs are not supported")
    try:
        addr = ipaddress.ip_address(addr_text)
    except ValueError:
        fail(source, path, field, "numeric IP literal required")
    if addr.version != expected_version:
        fail(source, path, field, "address format mismatch")
    if addr.is_loopback or addr.is_unspecified or addr.is_multicast or addr.is_reserved:
        fail(source, path, field, "loopback, unspecified, multicast and reserved addresses are rejected")
    if isinstance(addr, ipaddress.IPv6Address) and addr.ipv4_mapped is not None:
        fail(source, path, field, "IPv4-mapped IPv6 addresses are not allowed")

    if not re.fullmatch(r"[1-9][0-9]{0,4}", port_text):
        fail(source, path, field, "expected port 1-65535 without leading zeros")
    port = int(port_text)
    if port > 65535:
        fail(source, path, field, "port out of range, expected 1-65535")
    return EgressRule(address=str(addr), version=addr.version, port=port, protocol=proto)


def _parse_network(network, *, source, path):
    if not isinstance(network, dict):
        fail(source, path, "network", "expected a table")
    if network.keys() - {"allow_egress"}:
        fail(source, path, "network", "unknown field")
    raw_rules = network.get("allow_egress", [])
    if not isinstance(raw_rules, list):
        fail(source, path, "network.allow_egress", "expected an array")
    seen = set()
    rules = []
    for index, raw in enumerate(raw_rules):
        field = f"network.allow_egress[{index}]"
        rule = _parse_egress_rule(raw, source=source, path=path, field=field)
        if rule in seen:
            fail(source, path, field, "duplicate egress rule after normalization")
        seen.add(rule)
        rules.append(rule)
    return tuple(rules)


def _parse_host_ssh(ssh, *, source, path):
    if not isinstance(ssh, dict):
        fail(source, path, "ssh", "expected a table")
    if ssh.keys() - {"host"}:
        fail(source, path, "ssh", "unknown field")
    if "host" in ssh and path != "boxes/privileged.toml":
        fail(source, path, "ssh.host", "only allowed in boxes/privileged.toml")
    enabled = ssh.get("host", False)
    if type(enabled) is not bool:
        fail(source, path, "ssh.host", "expected a boolean")
    return enabled


def box_name(filename, source):
    if filename == f"{DEFAULT_POLICY_NAME}.toml":
        return DEFAULT_POLICY_NAME
    if not filename.endswith(".toml") or not valid_box_name(filename[:-5]):
        fail(source, "boxes", "filename",
             "expected <lowercase-box-name>.toml or _default.toml "
             "with 1-63 letters/digits and single hyphens")
    return filename[:-5]


def valid_box_name(name):
    return (
        isinstance(name, str)
        and len(name) <= BOX_NAME_MAX_LENGTH
        and BOX_NAME.fullmatch(name) is not None
    )


def parse(data, *, source, path):
    try:
        document = tomllib.loads(data.decode("utf-8"))
    except UnicodeDecodeError:
        fail(source, path, "document", "expected UTF-8")
    except ValueError:
        # Includes TOMLDecodeError and integers exceeding Python's digit limit.
        fail(source, path, "document", "invalid TOML")
    if document.keys() - {"version", "github", "shared_paths", "network", "ssh", "agent_connect"}:
        fail(source, path, "document", "unknown field")
    if type(document.get("version")) is not int or document["version"] != 1:
        fail(source, path, "version", "expected integer 1")
    github = document.get("github", {})
    if not isinstance(github, dict):
        fail(source, path, "github", "expected a table")
    if github.keys() - {"repositories", "permissions"}:
        fail(source, path, "github", "unknown field")
    repositories = github.get("repositories", [])
    if not isinstance(repositories, list):
        fail(source, path, "github.repositories", "expected an array")
    canonical = []
    for index, repository in enumerate(repositories):
        field = f"github.repositories[{index}]"
        repository = _validate_repository(repository, source=source, path=path, field=field)
        if repository in canonical:
            fail(source, path, field, "duplicate repository after lowercase conversion")
        canonical.append(repository)
    github_permissions = _parse_github_permissions(
        github.get("permissions", {}), source=source, path=path
    )
    raw_shared = document.get("shared_paths", [])
    if not isinstance(raw_shared, list):
        fail(source, path, "shared_paths", "expected an array of tables")
    shared_paths = []
    seen_paths = []
    for index, entry in enumerate(raw_shared):
        prefix = f"shared_paths[{index}]"
        if not isinstance(entry, dict):
            fail(source, path, prefix, "expected a table")
        if entry.keys() - {"path", "mode", "allow_git"}:
            fail(source, path, prefix, "unknown field")
        canonical_path = _validate_shared_path(
            entry.get("path"), source=source, path=path, field=f"{prefix}.path"
        )
        mode = entry.get("mode")
        if not isinstance(mode, str) or mode not in SHARED_PATH_MODES:
            fail(source, path, f"{prefix}.mode", "expected 'ro' or 'rw'")
        allow_git = entry.get("allow_git", False)
        if type(allow_git) is not bool:
            fail(source, path, f"{prefix}.allow_git", "expected a boolean")
        for existing in seen_paths:
            if paths_overlap(canonical_path, existing):
                fail(source, path, f"{prefix}.path", "duplicate or overlapping shared path")
        seen_paths.append(canonical_path)
        shared_paths.append(SharedPath(path=canonical_path, mode=mode, allow_git=allow_git))
    allow_egress = _parse_network(document.get("network", {}), source=source, path=path)
    agent_connect = document.get("agent_connect", {})
    if not isinstance(agent_connect, dict):
        fail(source, path, "agent_connect", "expected a table")
    if agent_connect.keys() - {"weixin", "feishu"}:
        fail(source, path, "agent_connect", "unknown field")
    weixin = agent_connect.get("weixin", False)
    if type(weixin) is not bool:
        fail(source, path, "agent_connect.weixin", "expected a boolean")
    feishu = agent_connect.get("feishu", False)
    if type(feishu) is not bool:
        fail(source, path, "agent_connect.feishu", "expected a boolean")
    host_ssh = _parse_host_ssh(document.get("ssh", {}), source=source, path=path)
    policy = Policy(tuple(canonical), tuple(shared_paths), allow_egress, host_ssh=host_ssh,
                    weixin=weixin, feishu=feishu, github_permissions=github_permissions)
    # A per-box file may grant permissions on a repository inherited from another source.
    if Path(path).name == f"{DEFAULT_POLICY_NAME}.toml":
        if weixin:
            fail(source, path, "agent_connect.weixin", "can only be enabled per box")
        if feishu:
            fail(source, path, "agent_connect.feishu", "can only be enabled per box")
        _check_permission_repositories(policy, source=source, path=path)
    return policy


def _tuple_of_pairs(value):
    return isinstance(value, tuple) and all(
        isinstance(pair, tuple) and len(pair) == 2 for pair in value
    )


def _check_github_permissions(policy, *, source, path):
    """Check policies built without parse() before merging can hide duplicates."""
    if not _tuple_of_pairs(policy.github_permissions):
        fail(source, path, "github.permissions", "expected repository and permission pairs")
    seen = set()
    for repo, grants in policy.github_permissions:
        canonical = _validate_repository(repo, source=source, path=path, field="github.permissions")
        if canonical != repo:
            fail(source, path, "github.permissions", "expected lowercase repository")
        if repo in seen:
            fail(source, path, "github.permissions", "duplicate repository after lowercase conversion")
        seen.add(repo)
        if not _tuple_of_pairs(grants):
            fail(source, path, "github.permissions", "expected permission and level pairs")
        _validate_grants(grants, source=source, path=path)


def _check_default(policy, source):
    path = f"boxes/{DEFAULT_POLICY_NAME}.toml"
    if policy.weixin:
        fail(source, path, "agent_connect.weixin", "can only be enabled per box")
    if policy.feishu:
        fail(source, path, "agent_connect.feishu", "can only be enabled per box")
    _check_github_permissions(policy, source=source, path=path)
    _check_permission_repositories(policy, source=source, path=path)


def _merge_default(default, default_owner, name, policy, owner):
    reference = f"boxes/{DEFAULT_POLICY_NAME}.toml"
    if default_owner != owner:
        reference += f" from {default_owner}"
    if set(default.repositories) & set(policy.repositories):
        fail(owner, f"boxes/{name}.toml", "github.repositories",
             f"repository duplicates {reference}")
    permissions = dict(default.github_permissions)
    for repo, grants in policy.github_permissions:
        inherited = permissions.get(repo, ())
        if dict(inherited).keys() & dict(grants).keys():
            fail(owner, f"boxes/{name}.toml", "github.permissions",
                 f"permission duplicates {reference}")
        permissions[repo] = tuple(sorted(inherited + grants))
    for entry in policy.shared_paths:
        if any(paths_overlap(entry.path, other.path) for other in default.shared_paths):
            fail(owner, f"boxes/{name}.toml", "shared_paths",
                 f"shared path duplicates or overlaps {reference}")
    if set(default.allow_egress) & set(policy.allow_egress):
        fail(owner, f"boxes/{name}.toml", "network.allow_egress",
             f"egress rule duplicates {reference}")
    return Policy(default.repositories + policy.repositories,
                  default.shared_paths + policy.shared_paths,
                  default.allow_egress + policy.allow_egress,
                  host_ssh=policy.host_ssh,
                  weixin=policy.weixin,
                  feishu=policy.feishu,
                  github_permissions=tuple(sorted(permissions.items())))


def combine(sources, *, box=None):
    """Merge the optional default policy into each box, including the requested box if given."""
    policies, owners = {}, {}
    default_policy = default_owner = None
    for source, found in sources:
        if DEFAULT_POLICY_NAME in found:
            if default_policy is not None:
                fail(source, f"boxes/{DEFAULT_POLICY_NAME}.toml", "source",
                     f"default policy also declared by {default_owner}")
            default_policy, default_owner = found[DEFAULT_POLICY_NAME], source
            _check_default(default_policy, source)
        for name, policy in found.items():
            if name == DEFAULT_POLICY_NAME:
                continue
            if name in policies:
                fail(source, f"boxes/{name}.toml", "source",
                     f"box also declared by {owners[name]}")
            policies[name], owners[name] = policy, source
    for name, policy in policies.items():
        path = f"boxes/{name}.toml"
        _check_github_permissions(policy, source=owners[name], path=path)
        if default_policy is not None:
            policy = _merge_default(default_policy, default_owner, name, policy, owners[name])
            policies[name] = policy
        _check_permission_repositories(policy, source=owners[name], path=path)
    if default_policy is not None and box is not None and box not in policies:
        policies[box] = default_policy
    return policies


GIT_REPO_ENV_VARS = (
    "GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE",
    "GIT_PREFIX", "GIT_CEILING_DIRECTORIES", "GIT_DISCOVERY_ACROSS_FILESYSTEM",
    "GIT_QUARANTINE_PATH", "GIT_SHALLOW_FILE", "GIT_GRAFT_FILE",
    "GIT_REPLACE_REF_BASE",
)


def git(checkout, source, *args, git_bin="git", timeout=None, env=None):
    run_env = {key: value for key, value in os.environ.items()
               if key not in GIT_REPO_ENV_VARS}
    if env:
        run_env.update(env)
    run_env["GIT_NO_REPLACE_OBJECTS"] = "1"
    run_env["GIT_GRAFT_FILE"] = os.devnull
    try:
        result = run_process([str(git_bin), "-C", str(checkout), *args],
                             timeout=timeout, env=run_env)
    except (OSError, subprocess.TimeoutExpired):
        fail(source, "boxes", "git", "cannot read committed policy")
    if result.returncode:
        fail(source, "boxes", "git", "cannot read committed policy")
    return result.stdout


def entries(data, source):
    found = []
    for entry in data.split(b"\0"):
        if not entry:
            continue
        try:
            metadata, filename = entry.split(b"\t", 1)
            mode, kind, oid = metadata.decode("ascii").split(" ")
            filename = filename.decode("utf-8")
        except (ValueError, UnicodeError):
            fail(source, "boxes", "git", "invalid tree entry or filename encoding")
        found.append((mode, kind, oid, filename))
    return found


def from_git(checkout, commit, *, source=None, only=None, git_bin="git",
             timeout=None, env=None):
    """Read immutable declarations; combine applies any _default policy."""
    source = str(checkout) if source is None else source
    if not isinstance(commit, str) or not OID.fullmatch(commit):
        fail(source, "boxes", "commit", "expected a full commit ID")
    options = {"git_bin": git_bin, "timeout": timeout, "env": env}
    root = entries(git(checkout, source, "ls-tree", "-z", commit, "--", "boxes",
                       **options), source)
    if not root:
        return {}
    if len(root) != 1 or root[0][0:2] != ("040000", "tree"):
        fail(source, "boxes", "type", "expected a directory")
    policies = {}
    default_filename = f"{DEFAULT_POLICY_NAME}.toml"
    for mode, kind, oid, filename in entries(
            git(checkout, source, "ls-tree", "-z", root[0][2], **options), source):
        if only is not None and filename not in (f"{only}.toml", default_filename):
            continue
        name = box_name(filename, source)
        if kind != "blob" or mode not in ("100644", "100755"):
            fail(source, f"boxes/{filename}", "type", "expected a regular file")
        policies[name] = parse(git(checkout, source, "cat-file", "blob", oid, **options),
                               source=source, path=f"boxes/{filename}")
    return policies


def fingerprint(info):
    return (info.st_dev, info.st_ino, info.st_mode, info.st_size,
            info.st_mtime_ns, info.st_ctime_ns)


def from_optional_directory(root, *, source=None, only=None):
    root = Path(root)
    try:
        info = root.lstat()
    except FileNotFoundError:
        return {}
    except OSError:
        fail(source or str(root), "boxes", "filesystem", "cannot inspect policy root")
    if not stat.S_ISDIR(info.st_mode):
        fail(source or str(root), "boxes", "filesystem", "expected a real policy directory")
    return from_directory(root, source=source, only=only)


def from_directory(root, *, source=None, only=None):
    """Check declarations locally; combine applies any _default policy."""
    root = Path(root)
    source = str(root) if source is None else source
    root_fd = boxes_fd = None
    path = "boxes"
    try:
        root_fd = os.open(root, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        root_info = fingerprint(os.fstat(root_fd))
        try:
            boxes_fd = os.open("boxes", os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW,
                               dir_fd=root_fd)
        except FileNotFoundError:
            return {}
        boxes_info = fingerprint(os.fstat(boxes_fd))
        names = sorted(os.listdir(boxes_fd))
        policies, files = {}, {}
        for filename in names:
            if only is not None and filename not in (f"{only}.toml", f"{DEFAULT_POLICY_NAME}.toml"):
                continue
            name = box_name(filename, source)
            path = f"boxes/{filename}"
            # NONBLOCK prevents a FIFO from hanging before fstat can reject it.
            fd = os.open(filename, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK,
                         dir_fd=boxes_fd)
            with os.fdopen(fd, "rb") as stream:
                before = os.fstat(stream.fileno())
                if not stat.S_ISREG(before.st_mode):
                    fail(source, path, "type", "expected a regular file")
                data = stream.read()
                files[filename] = fingerprint(before)
                if fingerprint(os.fstat(stream.fileno())) != files[filename]:
                    fail(source, path, "state", "file changed during check; retry")
            policies[name] = parse(data, source=source, path=path)
        for filename, info in files.items():
            path = f"boxes/{filename}"
            if fingerprint(os.stat(filename, dir_fd=boxes_fd, follow_symlinks=False)) != info:
                fail(source, path, "state", "file changed during check; retry")
        path = "boxes"
        if (fingerprint(os.stat("boxes", dir_fd=root_fd, follow_symlinks=False)) != boxes_info
                or fingerprint(os.stat(root, follow_symlinks=False)) != root_info):
            fail(source, path, "state", "directory changed during check; retry")
        return policies
    except (OSError, UnicodeError):
        fail(source, path, "filesystem", "cannot read regular policy files without links")
    finally:
        if boxes_fd is not None:
            os.close(boxes_fd)
        if root_fd is not None:
            os.close(root_fd)
