"""Manage long-lived contained-agent v2 boxes with rootless Podman and Guix profiles.

This is the minimal v1 of box-manager: single-box lifecycle (create, start,
enter, rebuild, stop, list, status, add-repo), persistent per-box HOME, shared
read-only agent-policy snapshots, and automatic per-box GitHub credential
service management.
"""

from contextlib import contextmanager
from dataclasses import dataclass
from datetime import datetime, timezone
import fcntl
import hashlib
import json
import os
from pathlib import Path
import pwd
import re
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import time
import tomllib
from urllib.parse import urlsplit
import uuid

from pylon.agent import codex_auth, skills

BOX_NAME_RE = re.compile(r"^[a-z0-9][a-z0-9-]{0,62}$")
REPO_NAME_RE = re.compile(r"^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$")
REMOTE_URL_RE = re.compile(r"^(?:https?|ssh|git)://")
SCP_REMOTE_RE = re.compile(r"^[^/:\s]+:[^:\s].*$")

POLICY_MOUNT = Path("/run/box-agent-policy")
CREDENTIALS_MOUNT = Path("/run/box-credentials")
BOX_RUN_MOUNT = Path("/run/box")
GH_CONFIG_DIR = "/tmp/pylon-gh"

RESERVED_HOME_DIRS = (
    ".codex",
    ".claude",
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
class HostConfig:
    github_app: HostGitHubApp | None = None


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

    @classmethod
    def default(cls):
        pw = pwd.getpwuid(os.getuid())
        owner_home = Path(pw.pw_dir)
        xdg_state = os.environ.get("XDG_STATE_HOME")
        state_base = Path(xdg_state) if xdg_state else owner_home / ".local/state"
        xdg_config = os.environ.get("XDG_CONFIG_HOME")
        config_base = Path(xdg_config) if xdg_config else owner_home / ".config"
        xdg_runtime = os.environ.get("XDG_RUNTIME_DIR")
        runtime_base = (Path(xdg_runtime) if xdg_runtime
                        else Path(f"/tmp/pylon-runtime-{os.getuid()}"))
        return cls(
            state_root=state_base / "pylon",
            runtime_root=runtime_base / "pylon/boxes",
            host_config=config_base / "pylon/host.toml",
            sources_root=skills.CHECKOUTS,
            session_notes_dir=state_base / "agents",
            owner_home=owner_home,
            owner_name=pw.pw_name,
            uid=os.getuid(),
            gid=os.getgid(),
        )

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

    def box_runtime(self, name):
        return self.runtime_root / name


def validate_box_name(name):
    if not isinstance(name, str) or not BOX_NAME_RE.fullmatch(name):
        raise BoxError(f"invalid box name {name!r}: use lowercase letters, digits and hyphens")
    return name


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


def read_host_config(path, owner_home):
    """Read non-secret host configuration (~/.config/pylon/host.toml)."""
    if not path.exists():
        return HostConfig()
    try:
        data = tomllib.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeError, tomllib.TOMLDecodeError) as error:
        raise BoxError(f"invalid host config {path}: {error}") from None
    unknown_top = set(data) - {"github_app"}
    if unknown_top:
        raise BoxError(f"unknown keys in {path}: {', '.join(sorted(unknown_top))}")
    raw_app = data.get("github_app")
    if raw_app is None:
        return HostConfig()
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
    return HostConfig(
        github_app=HostGitHubApp(
            app_id=app_id,
            private_key=private_key,
            permission_issue=permission_issue,
        )
    )


def _atomic_write_json(path, data):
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
def _box_lock(layout, name):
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


def _load_meta(layout, name):
    meta_path = layout.box_meta(name)
    if not meta_path.is_file():
        raise BoxError(f"box {name!r} does not exist")
    try:
        data = json.loads(meta_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as error:
        raise BoxError(f"corrupt metadata for box {name!r}: {error}") from None
    if data.get("format") != 1 or data.get("name") != name:
        raise BoxError(f"unsupported metadata format for box {name!r}")
    return data


def _resolve_tool(name, *profile_dirs, allow_path=False):
    for profile in profile_dirs:
        if profile is None:
            continue
        candidate = Path(profile) / "bin" / name
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate.resolve()
    if allow_path:
        found = shutil.which(name)
        if found:
            return Path(found).resolve()
    searched = [str(Path(p) / "bin" / name) for p in profile_dirs if p is not None]
    raise BoxError(f"required tool {name!r} not found (searched: {', '.join(searched) or 'PATH'})")


def _podman_base_cmd(layout, name, *, podman_bin=None, host_profile=None):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(podman_bin) if podman_bin else _resolve_tool("podman", profile, allow_path=profile is None)
    layout.podman_root.mkdir(mode=0o700, parents=True, exist_ok=True)
    runroot = layout.box_runtime(name) / "runroot"
    runroot.mkdir(mode=0o700, parents=True, exist_ok=True)
    return [str(binary), "--root", str(layout.podman_root), "--runroot", str(runroot)]


def _podman_env(layout, *, host_profile=None):
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    env = dict(os.environ)
    if profile is not None:
        env["PATH"] = f"{profile / 'bin'}:{env.get('PATH', '')}"
    return env


def _container_state(layout, name, *, podman_bin=None, host_profile=None):
    """Return 'running', 'stopped', or 'absent' for the box container."""
    cmd = _podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    env = _podman_env(layout, host_profile=host_profile)
    result = subprocess.run(
        [*cmd, "container", "inspect", "--format", "{{.State.Status}}", container_name(name)],
        env=env, capture_output=True, text=True,
    )
    if result.returncode != 0:
        return "absent"
    status = result.stdout.strip()
    return "running" if status == "running" else "stopped"


def _copy_skill_tree(source, target):
    """Copy a skill directory, validating internal symlinks and rejecting special files."""
    source = source.resolve(strict=True)
    if not (source / "SKILL.md").is_file():
        raise BoxError(f"SKILL.md missing in {source}")

    def copy(src_dir, dst_dir):
        dst_dir.mkdir()
        for entry in sorted(src_dir.iterdir()):
            if entry.name in (".git", "__pycache__"):
                continue
            dst = dst_dir / entry.name
            if entry.is_symlink():
                resolved = entry.resolve(strict=True)
                if not resolved.is_relative_to(source):
                    raise BoxError(f"skill symlink escapes skill directory: {entry}")
                dst.symlink_to(os.path.relpath(resolved, entry.parent))
            elif entry.is_dir():
                copy(entry, dst)
            elif entry.is_file():
                shutil.copyfile(entry, dst)
                dst.chmod(entry.stat().st_mode & 0o777)
            else:
                raise BoxError(f"skill contains unsupported special file: {entry}")

    copy(source, target)


def sync_agent_policy_snapshot(layout, *, sources=None):
    """Build or reuse the shared read-only agent-policy snapshot from accepted checkouts.

    Returns (skill_names, has_preferences) or None if no accepted sources exist yet.
    """
    source_names = tuple(sources) if sources is not None else tuple(skills.SOURCES)
    checkouts = [layout.sources_root / name for name in source_names if (layout.sources_root / name).exists()]
    if not checkouts:
        return None

    layout.state_root.mkdir(mode=0o700, parents=True, exist_ok=True)
    layout.policy_snapshot_lock.touch(mode=0o600, exist_ok=True)
    with layout.policy_snapshot_lock.open("r+") as lock_file:
        fcntl.flock(lock_file, fcntl.LOCK_EX)
        try:
            revisions = {}
            skill_dirs = {}
            preferences_file = None
            for checkout in checkouts:
                try:
                    skills.require_clean_main(checkout)
                    revisions[checkout.name] = skills.git(checkout, "rev-parse", "HEAD")
                except skills.Error as error:
                    raise BoxError(f"unclean agent-policy source {checkout}: {error}") from None
                skills_parent = checkout / "skills"
                if skills_parent.is_dir():
                    for candidate in sorted(skills_parent.iterdir()):
                        if candidate.is_dir() and (candidate / "SKILL.md").is_file():
                            if candidate.name in skill_dirs:
                                raise BoxError(f"duplicate global skill {candidate.name!r}")
                            skill_dirs[candidate.name] = candidate
                if checkout.name == skills.POLICY:
                    pref = checkout / "preferences.md"
                    if pref.is_file():
                        preferences_file = pref

            snapshot_dir = layout.policy_snapshot_dir
            versions_dir = snapshot_dir / "versions"
            versions_dir.mkdir(mode=0o755, parents=True, exist_ok=True)

            generation = uuid.uuid4().hex
            staging = layout.state_root / f".agent-policy-staging-{generation}"
            staging.mkdir(mode=0o755)
            try:
                (staging / "skills").mkdir(mode=0o755)
                for skill_name, src in skill_dirs.items():
                    _copy_skill_tree(src, staging / "skills" / skill_name)
                if preferences_file is not None:
                    shutil.copyfile(preferences_file, staging / "preferences.md")
                    (staging / "preferences.md").chmod(0o644)

                files = {}
                for path in sorted(staging.rglob("*")):
                    key = str(path.relative_to(staging))
                    if path.is_symlink():
                        if not path.resolve(strict=True).is_relative_to(staging):
                            raise BoxError(f"snapshot link escapes root: {key}")
                        files[key] = {"link": os.readlink(path)}
                    elif path.is_file():
                        files[key] = {
                            "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                            "mode": path.stat().st_mode & 0o777,
                        }

                current_link = snapshot_dir / "current"
                if current_link.is_symlink():
                    current_manifest = current_link / "manifest.json"
                    if current_manifest.is_file():
                        try:
                            existing = json.loads(current_manifest.read_text(encoding="utf-8"))
                            if (existing.get("source_revisions") == revisions
                                    and existing.get("files") == files):
                                shutil.rmtree(staging)
                                return sorted(skill_dirs), preferences_file is not None
                        except ValueError:
                            pass

                manifest = {
                    "format": 1,
                    "generation": generation,
                    "source_revisions": revisions,
                    "files": files,
                }
                (staging / "manifest.json").write_text(
                    json.dumps(manifest, indent=2, sort_keys=True) + "\n", encoding="utf-8"
                )
                staging.rename(versions_dir / generation)
            except BaseException:
                shutil.rmtree(staging, ignore_errors=True)
                raise

            tmp_link = snapshot_dir / f".current-{uuid.uuid4().hex}"
            try:
                tmp_link.symlink_to(f"versions/{generation}")
                os.replace(tmp_link, snapshot_dir / "current")
            finally:
                tmp_link.unlink(missing_ok=True)
            return sorted(skill_dirs), preferences_file is not None
        finally:
            fcntl.flock(lock_file, fcntl.LOCK_UN)


def sync_box_policy_links(home, previous_managed, skill_names, has_preferences):
    """Maintain per-skill and preference symlinks inside a box HOME without overwriting local files."""
    desired = {}
    for skill_name in skill_names:
        target = str(POLICY_MOUNT / "current/skills" / skill_name)
        desired[f".agents/skills/{skill_name}"] = target
        desired[f".claude/skills/{skill_name}"] = target
    if has_preferences:
        pref_target = str(POLICY_MOUNT / "current/preferences.md")
        for rel in (".codex/AGENTS.md", ".claude/CLAUDE.md", ".config/opencode/AGENTS.md"):
            desired[rel] = pref_target

    for directory in (".agents/skills", ".claude/skills", ".codex", ".claude", ".config/opencode"):
        (home / directory).mkdir(mode=0o700, parents=True, exist_ok=True)

    # Check conflicts before mutating anything.
    conflicts = []
    for rel, target in desired.items():
        link = home / rel
        if link.is_symlink():
            if os.readlink(link) != target and rel not in previous_managed:
                conflicts.append(f"{rel}: symlink points elsewhere ({os.readlink(link)})")
        elif link.exists():
            conflicts.append(f"{rel}: occupied by local file or directory")
    if conflicts:
        raise BoxError("agent-policy link conflict in box HOME: " + "; ".join(conflicts))

    # Remove stale managed links.
    for rel in sorted(set(previous_managed) - set(desired)):
        link = home / rel
        if link.is_symlink() and os.readlink(link).startswith(str(POLICY_MOUNT) + "/"):
            link.unlink()

    # Create or update desired links.
    for rel, target in desired.items():
        link = home / rel
        if link.is_symlink():
            if os.readlink(link) == target:
                continue
            link.unlink()
        link.symlink_to(target)

    return sorted(desired)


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


def create_box(
    layout,
    name,
    *,
    repos=(),
    codex_auth_mode=None,
    codex_config=None,
    box_profile=None,
    host_profile=None,
    git_bin=None,
):
    validate_box_name(name)
    auth_mode = codex_auth_mode if codex_auth_mode is not None else "copy-host"
    if auth_mode not in codex_auth.MODES:
        raise BoxError(f"invalid codex auth mode {auth_mode!r}; expected one of {codex_auth.MODES}")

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
    if box_dir.exists():
        raise BoxError(f"box {name!r} already exists")

    git = (Path(git_bin) if git_bin else _resolve_tool(
        "git", host_profile or (layout.host_profile if layout.host_profile.exists() else None),
        allow_path=True,
    ))

    box_dir.mkdir(mode=0o700)
    try:
        home = layout.box_home(name)
        home.mkdir(mode=0o700)
        layout.box_podman_dir(name).mkdir(mode=0o700)
        for rel in (".codex", ".claude", ".agents/skills", ".claude/skills",
                    ".config/opencode", ".local/state/agents", ".local/bin"):
            (home / rel).mkdir(mode=0o700, parents=True, exist_ok=True)

        codex_cfg = home / ".codex/config.toml"
        codex_cfg.write_text(seed, encoding="utf-8")
        codex_cfg.chmod(0o600)

        try:
            auth_result = codex_auth.initialize(home, auth_mode)
        except (OSError, ValueError) as error:
            raise BoxError(f"Codex auth initialization failed: {error}") from None

        managed_links = []
        snapshot = sync_agent_policy_snapshot(layout)
        if snapshot is not None:
            skill_names, has_preferences = snapshot
            managed_links = sync_box_policy_links(home, (), skill_names, has_preferences)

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
            "repositories": repo_records,
            "managed_policy_links": managed_links,
        }
        _atomic_write_json(layout.box_meta(name), metadata)
        return metadata
    except BaseException:
        shutil.rmtree(box_dir, ignore_errors=True)
        raise


def add_repo(layout, name, source, *, target=None, host_profile=None, git_bin=None):
    validate_box_name(name)
    with _box_lock(layout, name):
        metadata = _load_meta(layout, name)
        parsed_source, is_remote, parsed_target = parse_repo_spec(
            source, layout.owner_home, explicit_target=target
        )
        existing_targets = [Path(entry["target"]) for entry in metadata.get("repositories", [])]
        _check_target_overlap(parsed_target, layout.owner_home, existing_targets)

        git = (Path(git_bin) if git_bin else _resolve_tool(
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
        _atomic_write_json(layout.box_meta(name), metadata)
        return metadata


def _remove_tree(path, layout, *, podman_bin=None, host_profile=None):
    """Remove a runtime directory, falling back to 'podman unshare' for subuid-owned entries."""
    if not path.exists() and not path.is_symlink():
        return
    shutil.rmtree(path, ignore_errors=True)
    if not path.exists() and not path.is_symlink():
        return
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    binary = Path(podman_bin) if podman_bin else _resolve_tool("podman", profile, allow_path=profile is None)
    result = subprocess.run(
        [str(binary), "unshare", "rm", "-rf", "--", str(path)],
        env=_podman_env(layout, host_profile=host_profile),
        capture_output=True, text=True,
    )
    if result.returncode != 0 or path.exists():
        detail = result.stderr.strip() or f"path still exists: {path}"
        raise BoxError(f"failed to remove {path}: {detail}")


def _build_rootfs(rootfs, guest_profile, layout, *, ca_bundle=None, podman_bin=None, host_profile=None):
    _remove_tree(rootfs, layout, podman_bin=podman_bin, host_profile=host_profile)
    rootfs.mkdir(mode=0o755, parents=True)
    for rel in (
        "etc",
        "etc/ssl/certs",
        "bin",
        "usr/bin",
        "gnu/store",
        str(layout.owner_home).lstrip("/"),
        str(BOX_RUN_MOUNT).lstrip("/"),
        str(POLICY_MOUNT).lstrip("/"),
        str(CREDENTIALS_MOUNT).lstrip("/"),
        "tmp",
        "var/tmp",
        "proc",
        "dev",
    ):
        (rootfs / rel).mkdir(parents=True, exist_ok=True)

    shell = guest_profile / "bin/bash"
    if not shell.exists():
        shell = guest_profile / "bin/sh"
    if not shell.exists():
        raise BoxError(f"guest profile {guest_profile} is missing bin/bash and bin/sh")
    shell_resolved = shell.resolve()
    (rootfs / "bin/sh").symlink_to(shell_resolved)

    env_bin = guest_profile / "bin/env"
    if env_bin.exists():
        (rootfs / "usr/bin/env").symlink_to(env_bin.resolve())

    (rootfs / "etc/passwd").write_text(
        f"root:x:0:0:root:/root:{shell_resolved}\n"
        f"{layout.owner_name}:x:{layout.uid}:{layout.gid}:box:{layout.owner_home}:{shell_resolved}\n",
        encoding="utf-8",
    )
    (rootfs / "etc/group").write_text(
        f"root:x:0:\n{layout.owner_name}:x:{layout.gid}:\n",
        encoding="utf-8",
    )
    (rootfs / "etc/nsswitch.conf").write_text(
        "passwd: files\ngroup: files\nhosts: files dns\n",
        encoding="utf-8",
    )
    (rootfs / "etc/hosts").write_text(
        "127.0.0.1 localhost\n::1 localhost\n",
        encoding="utf-8",
    )
    if ca_bundle is not None:
        (rootfs / "etc/ssl/certs/ca-certificates.crt").touch()


def _find_ca_bundle(guest_profile):
    for candidate in (
        guest_profile / "etc/ssl/certs/ca-certificates.crt",
        Path("/etc/ssl/certs/ca-certificates.crt"),
    ):
        if candidate.is_file():
            return candidate.resolve()
    return None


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
    openssl_bin = _resolve_tool("openssl", profile, allow_path=profile is None)

    if pylon_bin is not None:
        cmd = [str(pylon_bin)]
    else:
        default_bin = Path(__file__).resolve().parents[4] / "bin/pylon"
        if default_bin.is_file():
            cmd = [sys.executable, str(default_bin)]
        else:
            cmd = [str(_resolve_tool("pylon", profile, allow_path=True))]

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


def start_box(
    layout,
    name,
    *,
    network=True,
    github_credentials=True,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
):
    validate_box_name(name)
    with _box_lock(layout, name):
        metadata = _load_meta(layout, name)
        state = _container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        if state == "running":
            raise BoxError(f"box {name!r} is already running")
        if state == "stopped":
            cmd = _podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            subprocess.run(
                [*cmd, "rm", "-f", container_name(name)],
                env=_podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )

        guest_profile = Path(metadata["box_profile"])
        if not guest_profile.is_dir():
            raise BoxError(f"guest profile not found: {guest_profile}")
        sleep_bin = _resolve_tool("sleep", guest_profile)

        home = layout.box_home(name)
        snapshot = sync_agent_policy_snapshot(layout)
        if snapshot is not None:
            skill_names, has_preferences = snapshot
            managed = sync_box_policy_links(
                home, metadata.get("managed_policy_links", []), skill_names, has_preferences
            )
            if managed != metadata.get("managed_policy_links", []):
                metadata["managed_policy_links"] = managed
                _atomic_write_json(layout.box_meta(name), metadata)

        layout.session_notes_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
        runtime = layout.box_runtime(name)
        runtime.mkdir(mode=0o700, parents=True, exist_ok=True)
        run_dir = runtime / "run"
        run_dir.mkdir(mode=0o700, exist_ok=True)
        rootfs = runtime / "rootfs"

        ca_bundle = _find_ca_bundle(guest_profile) if network else None
        _build_rootfs(
            rootfs, guest_profile, layout,
            ca_bundle=ca_bundle, podman_bin=podman_bin, host_profile=host_profile,
        )

        host_cfg = read_host_config(layout.host_config, layout.owner_home)
        cred_dir = None
        if github_credentials and host_cfg.github_app is not None:
            cred_dir = _start_credentials_server(
                layout, name, host_cfg.github_app,
                pylon_bin=pylon_bin, host_profile=host_profile,
            )

        try:
            mounts = [
                (Path("/gnu/store"), "/gnu/store", True),
                (home.resolve(), str(layout.owner_home), False),
                (layout.session_notes_dir.resolve(), str(layout.owner_home / ".local/state/agents"), False),
                (run_dir.resolve(), str(BOX_RUN_MOUNT), False),
            ]
            if layout.policy_snapshot_dir.is_dir() and (layout.policy_snapshot_dir / "current").is_symlink():
                mounts.append((layout.policy_snapshot_dir.resolve(), str(POLICY_MOUNT), True))
            if cred_dir is not None:
                mounts.append((cred_dir.resolve(), str(CREDENTIALS_MOUNT), True))
            if ca_bundle is not None:
                mounts.append((ca_bundle, "/etc/ssl/certs/ca-certificates.crt", True))

            box_env = {
                "HOME": str(layout.owner_home),
                "USER": layout.owner_name,
                "PATH": f"{layout.owner_home / '.local/bin'}:{guest_profile.resolve() / 'bin'}",
                "GH_CONFIG_DIR": GH_CONFIG_DIR,
                "PYLON_BOX_NAME": name,
                "TERM": os.environ.get("TERM", "xterm-256color"),
            }
            if ca_bundle is not None:
                box_env["SSL_CERT_FILE"] = "/etc/ssl/certs/ca-certificates.crt"
                box_env["GIT_SSL_CAINFO"] = "/etc/ssl/certs/ca-certificates.crt"

            cmd = _podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            argv = [
                *cmd, "run", "-d", "--init",
                "--name", container_name(name),
                "--userns=keep-id",
                f"--user={layout.uid}:{layout.gid}",
                f"--network={'pasta' if network else 'none'}",
                "--cgroups=disabled",
                "--read-only",
                "--cap-drop=ALL",
                "--security-opt=no-new-privileges",
                "--tmpfs=/tmp:rw,mode=1777",
                "--tmpfs=/run:rw,mode=755",
            ]
            for src, dst, readonly in mounts:
                argv += ["--volume", f"{src}:{dst}:{'ro' if readonly else 'rw'}"]
            for key, value in box_env.items():
                argv += ["--env", f"{key}={value}"]
            argv += [
                "--workdir", str(layout.owner_home),
                "--rootfs", str(rootfs),
                str(sleep_bin), "infinity",
            ]
            result = subprocess.run(
                argv,
                env=_podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )
            if result.returncode != 0:
                raise BoxError(f"podman run failed: {result.stderr.strip()}")
            return {
                "name": name,
                "container": container_name(name),
                "network": "pasta" if network else "none",
                "github_credentials": cred_dir is not None,
                "box_profile": str(guest_profile),
            }
        except BaseException:
            if cred_dir is not None:
                _stop_credentials_server(layout, name)
            raise


def stop_box(layout, name, *, host_profile=None, podman_bin=None):
    validate_box_name(name)
    with _box_lock(layout, name):
        _load_meta(layout, name)
        state = _container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
        if state != "absent":
            cmd = _podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
            result = subprocess.run(
                [*cmd, "rm", "-f", "-t", "5", container_name(name)],
                env=_podman_env(layout, host_profile=host_profile),
                capture_output=True, text=True,
            )
            if result.returncode != 0:
                raise BoxError(f"podman rm failed: {result.stderr.strip()}")
        _stop_credentials_server(layout, name)
        runtime = layout.box_runtime(name)
        _remove_tree(runtime / "rootfs", layout, podman_bin=podman_bin, host_profile=host_profile)
        _remove_tree(runtime / "runroot", layout, podman_bin=podman_bin, host_profile=host_profile)
        return {"name": name, "stopped": state != "absent"}


def rebuild_box(
    layout,
    name,
    *,
    box_profile=None,
    network=True,
    github_credentials=True,
    host_profile=None,
    podman_bin=None,
    pylon_bin=None,
):
    validate_box_name(name)
    if box_profile is not None:
        resolved_profile = expand_owner_path(box_profile, layout.owner_home)
        with _box_lock(layout, name):
            metadata = _load_meta(layout, name)
            metadata["box_profile"] = str(resolved_profile)
            _atomic_write_json(layout.box_meta(name), metadata)
    stop_box(layout, name, host_profile=host_profile, podman_bin=podman_bin)
    return start_box(
        layout,
        name,
        network=network,
        github_credentials=github_credentials,
        host_profile=host_profile,
        podman_bin=podman_bin,
        pylon_bin=pylon_bin,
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
    metadata = _load_meta(layout, name)
    state = _container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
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

    cmd = _podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    flags = ["-it"] if sys.stdin.isatty() and sys.stdout.isatty() else ["-i"]
    argv = [
        *cmd, "exec", *flags,
        f"--user={layout.uid}:{layout.gid}",
        "--workdir", str(workdir),
        container_name(name),
        *exec_cmd,
    ]
    result = subprocess.run(argv, env=_podman_env(layout, host_profile=host_profile))
    return result.returncode


def box_status(layout, name, *, host_profile=None, podman_bin=None):
    validate_box_name(name)
    metadata = _load_meta(layout, name)
    try:
        state = _container_state(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    except BoxError:
        state = "unknown"
    pid_path = layout.box_runtime(name) / "credentials.pid"
    cred_running = False
    if pid_path.is_file():
        try:
            cred_running = _pid_alive(int(pid_path.read_text(encoding="utf-8").strip()))
        except ValueError:
            cred_running = False
    return {
        "name": name,
        "state": state,
        "box_profile": metadata["box_profile"],
        "codex_auth": metadata.get("codex_auth"),
        "github_credentials_running": cred_running,
        "repositories": metadata.get("repositories", []),
    }


def list_boxes(layout, *, host_profile=None, podman_bin=None):
    if not layout.boxes_dir.is_dir():
        return []
    result = []
    for entry in sorted(layout.boxes_dir.iterdir()):
        if entry.is_dir() and (entry / "box.json").is_file():
            result.append(box_status(layout, entry.name, host_profile=host_profile, podman_bin=podman_bin))
    return result
