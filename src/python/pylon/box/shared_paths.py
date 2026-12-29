"""Load per-box shared path grants from accepted policy checkouts and validate mounts."""

from contextlib import ExitStack, contextmanager
import csv
from dataclasses import dataclass
import errno
import io
import json
import os
from pathlib import Path
import stat
import subprocess
import sys

from pylon.box import snapshot
from pylon.box.config import BoxError
from pylon.policy import box_policy, skills


@dataclass(frozen=True)
class ResolvedSharedPath:
    policy_path: str
    destination: str
    mode: str
    allow_git: bool
    dev: int
    ino: int

    def to_metadata(self):
        return {
            "path": self.policy_path,
            "destination": self.destination,
            "mode": self.mode,
            "allow_git": self.allow_git,
        }


def load_box_policy(layout, name, *, sources=None, host_profile=None):
    """Merge this box's local declarations with the accepted Git policy."""
    with skills.source_lock(layout.sources_root, shared=True):
        configured = snapshot.configured_sources(layout, sources)
        git, revisions = snapshot.accepted_revisions(layout, host_profile=host_profile,
                                                     sources=configured)
        try:
            found = [
                (source, box_policy.from_git(layout.sources_root / source, commit,
                                             source=source, only=name, git_bin=git))
                for source, commit in revisions.items() if configured[source].role == "policy"
            ]
            local = box_policy.from_optional_directory(layout.host_config.parent,
                                                       source="host-local", only=name)
            if local and any(source.role == "policy" and key not in revisions
                             for key, source in configured.items()):
                raise BoxError("cannot check local box policy without the configured policy checkout; "
                               "run 'pylon skills update' first")
            found.append(("host-local", local))
            policies = box_policy.combine(found, box=name)
        except box_policy.Error as error:
            raise BoxError(f"invalid box policy for {name!r}: {error}") from None
    return policies.get(name, box_policy.Policy()), revisions


def _norm_str(path):
    return os.path.normpath(str(path))


def expand_policy_path(layout, policy_path):
    if policy_path.startswith("~/"):
        return _norm_str(layout.owner_home / policy_path[2:])
    return _norm_str(policy_path)


def _collect_browser_reserved_paths(layout):
    roots = [layout.owner_home / ".local/state/agent-browser"]
    for env_name in ("BROWSER_PROFILE_ROOT", "BROWSER_PROFILE_PUBLISHED"):
        raw = os.environ.get(env_name)
        if not raw:
            continue
        path = Path(raw)
        if not path.is_absolute():
            raise BoxError(
                f"{env_name} must be an absolute path when resolving shared paths: {raw!r}"
            )
        roots.append(path)

    reserved = set()
    visited_dirs = set()
    queue = []

    def enqueue_dir(path, st):
        key = (st.st_dev, st.st_ino)
        if key not in visited_dirs:
            visited_dirs.add(key)
            queue.append(path)

    for root in roots:
        reserved.add(_norm_str(root))
        try:
            resolved_root = root.resolve()
        except (OSError, RuntimeError) as error:
            raise BoxError(
                f"cannot inspect host browser state path {root}: {error}"
            ) from None
        reserved.add(_norm_str(resolved_root))
        try:
            st = os.stat(resolved_root)
        except FileNotFoundError:
            continue
        except OSError as error:
            raise BoxError(
                f"cannot inspect host browser state path {root}: {error}"
            ) from None
        if stat.S_ISDIR(st.st_mode):
            enqueue_dir(resolved_root, st)

    while queue:
        current = queue.pop()
        try:
            with os.scandir(current) as entries:
                items = list(entries)
        except FileNotFoundError:
            continue
        except OSError as error:
            raise BoxError(
                f"cannot inspect host browser state directory {current}: {error}"
            ) from None
        for entry in items:
            try:
                is_link = entry.is_symlink()
            except FileNotFoundError:
                continue
            except OSError as error:
                raise BoxError(
                    f"cannot inspect host browser state entry {entry.path}: {error}"
                ) from None
            if is_link:
                try:
                    resolved = Path(entry.path).resolve()
                except (OSError, RuntimeError) as error:
                    raise BoxError(
                        f"cannot resolve symlink in host browser state {entry.path}: {error}"
                    ) from None
                reserved.add(_norm_str(resolved))
                try:
                    st = os.stat(resolved)
                except FileNotFoundError:
                    continue
                except OSError as error:
                    raise BoxError(
                        f"cannot inspect symlink target in host browser state {entry.path}: {error}"
                    ) from None
                if stat.S_ISDIR(st.st_mode):
                    enqueue_dir(resolved, st)
            else:
                try:
                    st = entry.stat(follow_symlinks=False)
                except FileNotFoundError:
                    continue
                except OSError as error:
                    raise BoxError(
                        f"cannot inspect host browser state entry {entry.path}: {error}"
                    ) from None
                if stat.S_ISDIR(st.st_mode):
                    enqueue_dir(Path(entry.path), st)

    return reserved


def _reserved_subtrees(layout, host_cfg=None):
    candidates = [Path(p) for p in box_policy.RESERVED_ABSOLUTE_SUBTREES]
    for home_rel in box_policy.RESERVED_HOME_PATHS:
        candidates.append(layout.owner_home / home_rel[2:])
    for layout_dir in (
        layout.state_root,
        layout.host_config.parent,
        layout.sources_root,
        layout.runtime_root,
        layout.runtime_base,
        layout.session_notes_dir,
    ):
        candidates.append(layout_dir)
    codex_home = os.environ.get("CODEX_HOME")
    if codex_home:
        candidates.append(Path(codex_home).expanduser())
    lark_config = os.environ.get("LARKSUITE_CLI_CONFIG_DIR")
    if lark_config:
        candidates.append(Path(lark_config).expanduser())
    lark_data = os.environ.get("LARKSUITE_CLI_DATA_DIR")
    if lark_data:
        candidates.append(Path(lark_data).expanduser() / "lark-cli")
    if host_cfg is not None:
        if host_cfg.github_app is not None:
            candidates.append(host_cfg.github_app.private_key)
            candidates.append(host_cfg.github_app.private_key.parent)
        if host_cfg.paseo is not None and host_cfg.paseo.home is not None:
            candidates.append(host_cfg.paseo.home)

    reserved = _collect_browser_reserved_paths(layout)
    for path in candidates:
        reserved.add(_norm_str(path))
        try:
            reserved.add(_norm_str(path.resolve()))
        except OSError:
            pass
    return reserved


def _check_not_reserved(candidate_str, *, owner_home_variants, reserved, policy_path):
    if "," in candidate_str or '"' in candidate_str:
        raise BoxError(f"shared path {policy_path!r} expands to a path with unsupported characters")
    if candidate_str == "/" or candidate_str in box_policy.RESERVED_ABSOLUTE_EXACT:
        raise BoxError(f"shared path {policy_path!r} targets a reserved root directory")
    if any(candidate_str == f"{home}/.cache" for home in owner_home_variants):
        raise BoxError(f"shared path {policy_path!r} cannot mount the entire host cache")
    if candidate_str in owner_home_variants:
        raise BoxError(f"shared path {policy_path!r} cannot mount the entire owner HOME")
    parts = candidate_str.lstrip("/").split("/")
    if len(parts) >= 2 and parts[0] == "tmp" and parts[1].startswith("pylon-runtime-"):
        raise BoxError(f"shared path {policy_path!r} overlaps a reserved pylon runtime directory")
    for blocked in reserved:
        if box_policy.paths_overlap(candidate_str, blocked):
            raise BoxError(f"shared path {policy_path!r} overlaps a reserved or sensitive directory")


def _open_dir_nofollow(target, policy_path):
    """Open target directory component-by-component with O_NOFOLLOW, rejecting any symlink."""
    norm = Path(_norm_str(target))
    if not norm.is_absolute() or norm == Path("/"):
        raise BoxError(f"shared path {policy_path!r} must resolve to a non-root absolute directory")
    fd = os.open("/", os.O_RDONLY | os.O_DIRECTORY)
    try:
        for part in norm.parts[1:]:
            try:
                next_fd = os.open(part, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=fd)
            except FileNotFoundError:
                raise BoxError(f"shared path {policy_path!r} does not exist on host: {norm}") from None
            except NotADirectoryError:
                try:
                    if stat.S_ISLNK(os.lstat(part, dir_fd=fd).st_mode):
                        raise BoxError(
                            f"shared path {policy_path!r} traverses or targets a symlink: {norm}"
                        ) from None
                except OSError:
                    pass
                raise BoxError(f"shared path {policy_path!r} must be a directory: {norm}") from None
            except OSError as error:
                if error.errno == errno.ELOOP:
                    raise BoxError(
                        f"shared path {policy_path!r} traverses or targets a symlink: {norm}"
                    ) from None
                raise BoxError(
                    f"cannot access shared path {policy_path!r} ({norm}): {error.strerror}"
                ) from None
            os.close(fd)
            fd = next_fd
        st = os.fstat(fd)
        if not stat.S_ISDIR(st.st_mode):
            raise BoxError(f"shared path {policy_path!r} must be a directory: {norm}")
        return fd, (st.st_dev, st.st_ino)
    except BaseException:
        os.close(fd)
        raise


def _check_no_git(source, dir_fd, policy_path):
    if ".git" in source.parts:
        raise BoxError(
            f"shared path {policy_path!r} targets a .git directory; set allow_git = true in box policy to allow"
        )

    def onerror(error):
        raise BoxError(
            f"cannot inspect shared path {policy_path!r} for .git: {error.filename}: {error.strerror}"
        ) from None

    for _, dirs, files, _ in os.fwalk(dir_fd=dir_fd, onerror=onerror, follow_symlinks=False):
        if ".git" in dirs or ".git" in files:
            raise BoxError(
                f"shared path {policy_path!r} contains .git; set allow_git = true in box policy to allow"
            )


def resolve_shared_paths(layout, policy, *, host_cfg=None):
    """Expand and validate a box's declared shared paths on the host."""
    if not policy.shared_paths:
        return ()

    reserved = _reserved_subtrees(layout, host_cfg=host_cfg)
    owner_home_variants = {_norm_str(layout.owner_home)}
    try:
        owner_home_variants.add(_norm_str(layout.owner_home.resolve()))
    except OSError:
        pass

    resolved_items = []
    seen_destinations = []

    for entry in policy.shared_paths:
        dest_str = expand_policy_path(layout, entry.path)
        _check_not_reserved(
            dest_str,
            owner_home_variants=owner_home_variants,
            reserved=reserved,
            policy_path=entry.path,
        )
        for existing in seen_destinations:
            if box_policy.paths_overlap(dest_str, existing):
                raise BoxError(f"shared path {entry.path!r} duplicates or overlaps another shared path")

        target = Path(dest_str)
        fd, (dev, ino) = _open_dir_nofollow(target, entry.path)
        try:
            if not entry.allow_git:
                _check_no_git(target, fd, entry.path)
        finally:
            os.close(fd)

        seen_destinations.append(dest_str)
        resolved_items.append(ResolvedSharedPath(
            policy_path=entry.path,
            destination=dest_str,
            mode=entry.mode,
            allow_git=entry.allow_git,
            dev=dev,
            ino=ino,
        ))

    return tuple(resolved_items)


@contextmanager
def pinned_mounts(shared_paths):
    """Validate and pin each directory in Podman's user namespace through container start."""
    with ExitStack() as stack:
        flags = []
        for item in shared_paths:
            fd, current_id = _open_dir_nofollow(item.destination, item.policy_path)
            stack.callback(os.close, fd)
            if current_id != (item.dev, item.ino):
                raise BoxError(f"shared path {item.policy_path!r} changed before container start; retry")
            if not item.allow_git:
                _check_no_git(Path(item.destination), fd, item.policy_path)
            # Use our PID, not /proc/self: the runtime opens the path in another process.
            fields = [
                "type=bind",
                f"source=/proc/{os.getpid()}/fd/{fd}",
                f"destination={item.destination}",
                "bind-nonrecursive=true",
            ]
            if item.mode == "ro":
                fields.append("readonly=true")
            flags.extend(["--mount", _csv_field(fields)])
        yield flags


def _csv_field(fields):
    buf = io.StringIO()
    csv.writer(buf, lineterminator="").writerow(fields)
    return buf.getvalue()


def _run_pinned():
    """Called by podman unshare, where rootless Podman can open our procfs descriptors."""
    items, command, args = json.load(sys.stdin)
    try:
        with pinned_mounts(ResolvedSharedPath(**item) for item in items) as flags:
            result = subprocess.run([*command, "run", *flags, *args], stdin=subprocess.DEVNULL)
            sys.exit(result.returncode)
    except BoxError as error:
        sys.exit(str(error))


def run_container(command, args, shared_paths, env):
    """Use the normal Podman invocation unless there are host directories to pin."""
    argv = [*command, "run", *args]
    if shared_paths:
        argv = [
            *command, "unshare", sys.executable, "-I", "-B", "-c",
            "import sys; sys.path.insert(0, sys.argv[1]); "
            "from pylon.box.shared_paths import _run_pinned; _run_pinned()",
            str(Path(__file__).resolve().parents[2]),
        ]
        payload = json.dumps([[vars(item) for item in shared_paths], command, args])
    else:
        payload = None
    return subprocess.run(argv, input=payload, env=env, capture_output=True, text=True)


def check_repo_shared_path_conflicts(repo_targets, shared_destinations):
    """Reject any overlap between box repository targets and shared path destinations."""
    norm_repos = [_norm_str(target) for target in repo_targets]
    norm_shared = [_norm_str(dest) for dest in shared_destinations]
    for repo in norm_repos:
        for shared in norm_shared:
            if box_policy.paths_overlap(repo, shared):
                raise BoxError(
                    f"repository target {repo!r} overlaps shared path {shared!r}"
                )


def prepare_box_mount_points(layout, box_home, shared_paths, *, repositories=()):
    """Ensure empty in-HOME mount point directories exist safely; return outside-HOME mount dirs."""
    check_repo_shared_path_conflicts(
        [repo["target"] for repo in repositories],
        [item.destination for item in shared_paths],
    )
    extra_mount_dirs = []
    owner_home = Path(_norm_str(layout.owner_home))
    for item in shared_paths:
        dest = Path(item.destination)
        if dest.is_relative_to(owner_home):
            rel = dest.relative_to(owner_home)
            current = box_home
            for idx, part in enumerate(rel.parts):
                current = current / part
                if os.path.lexists(current):
                    st = os.lstat(current)
                    if stat.S_ISLNK(st.st_mode) or not stat.S_ISDIR(st.st_mode):
                        raise BoxError(
                            f"box HOME mount point for shared path {item.policy_path!r} "
                            f"is occupied by a non-directory or symlink: {current}"
                        )
                    if idx == len(rel.parts) - 1:
                        with os.scandir(current) as entries:
                            if next(entries, None) is not None:
                                raise BoxError(
                                    f"box HOME mount point for shared path {item.policy_path!r} "
                                    f"is non-empty and would hide existing box data: {current}"
                                )
                else:
                    current.mkdir(mode=0o755)
        else:
            extra_mount_dirs.append(item.destination)
    return extra_mount_dirs


def shared_destinations_from_metadata(metadata):
    """Return normalized absolute destinations of shared mounts recorded in box metadata."""
    destinations = []
    for item in metadata.get("shared_paths", ()):
        dest_raw = item.get("destination")
        if isinstance(dest_raw, str):
            norm = _norm_str(dest_raw)
            if norm not in destinations:
                destinations.append(norm)
    return tuple(destinations)


def shared_home_skip_paths(layout, metadata):
    """Return HOME-relative paths of shared mounts to skip during delete inspection."""
    owner_home = Path(_norm_str(layout.owner_home))
    skips = []
    for dest_raw in shared_destinations_from_metadata(metadata):
        dest = Path(dest_raw)
        if dest.is_relative_to(owner_home) and dest != owner_home:
            rel = str(dest.relative_to(owner_home))
            if rel not in skips:
                skips.append(rel)
    return tuple(skips)
