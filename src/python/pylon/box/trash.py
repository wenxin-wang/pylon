"""Inspect a running box, move its persistent state to trash and restore it."""

from contextlib import ExitStack
from datetime import datetime, timedelta, timezone
import json
import math
import os
from pathlib import Path
import subprocess

from pylon.box import (
    gc_roots,
    paseo as box_paseo,
    rootfs as box_rootfs,
    shared_paths as box_shared_paths,
    snapshot as box_snapshot,
)
from pylon.box.config import (
    BoxError,
    PASEO_SOCKET_NAME,
    TRASH_RETENTION_DAYS,
    atomic_write_json,
    box_lock,
    container_name,
    container_state,
    expand_owner_path,
    hook_links_format,
    load_meta,
    podman_base_cmd,
    podman_env,
    read_host_config,
    resolve_tool,
    trash_lock,
    validate_box_name,
    validate_trash_id,
)
from pylon.box.lifecycle import _stop_box_locked, start_box
from pylon.policy import skills


_SKIP = (".local/share/containers/storage", ".local/state/agents", ".git")

# Only the guest interprets repository paths or runs Git and nested Podman.
_INSPECT = r"""
import json
import os
import shutil
import subprocess
import sys

os.environ.update(LC_ALL="C", GIT_TERMINAL_PROMPT="0", GIT_OPTIONAL_LOCKS="0",
                  GIT_NO_LAZY_FETCH="1", GIT_ALLOW_PROTOCOL="")
payload = json.loads(sys.argv[1])
targets, skip = payload[0], payload[1]
shared_roots = [os.path.normpath(p) for p in (payload[2] if len(payload) > 2 else ())]
home = os.environ["HOME"]
warnings = []
findings = []
volumes = []


def is_in_shared(candidate):
    norm = os.path.normpath(candidate)
    for root in shared_roots:
        if norm == root or norm.startswith(root + "/"):
            return True
    return False


def run(*args, cwd=None):
    label = " ".join(args[:2])
    if cwd:
        label += f" in {cwd}"
    try:
        result = subprocess.run(args, cwd=cwd, timeout=30, check=True, capture_output=True)
        return os.fsdecode(result.stdout)
    except subprocess.TimeoutExpired:
        warnings.append(f"{label} timed out")
    except (OSError, subprocess.CalledProcessError):
        warnings.append(f"{label} failed")
    return None


def git(path, *args):
    return run("git", *args, cwd=path)


def check_worktree(path, report_detached=True):
    norm_path = os.path.normpath(path)
    shared_under = [
        root for root in shared_roots
        if root.startswith(norm_path + "/")
    ]
    excludes = [
        f":(exclude,literal){os.path.relpath(root, norm_path)}"
        for root in shared_under
    ]
    status_args = ["status", "--porcelain=v1", "-z", "--untracked-files=all", "--ignore-submodules=none"]
    if excludes:
        status_args.extend(["--", ".", *excludes])
    status = git(path, *status_args)
    changes = {"uncommitted": [], "untracked": []}
    entries = iter((status or "").split("\0"))
    for line in entries:
        if not line:
            continue
        if "R" in line[:2] or "C" in line[:2]:
            next(entries, None)  # -z emits the previous path as a separate field.
        changes["untracked" if line.startswith("??") else "uncommitted"].append(line[3:])
    if shared_under:
        # The excluded pathspec also hides staged entries the box's Git index and
        # object database still own; collect those paths separately.
        staged = git(path, "diff", "--cached", "--no-renames", "--name-only", "-z")
        for item in (staged or "").split("\0"):
            if not item:
                continue
            candidate = os.path.normpath(os.path.join(norm_path, item))
            if any(candidate == root or candidate.startswith(root + "/") for root in shared_under):
                changes["uncommitted"].append(item)
    for kind, files in changes.items():
        if files:
            findings.append(dict(path=path, kind=kind, count=len(files), samples=files[:5]))

    if report_detached and git(path, "branch", "--show-current") == "":
        count = git(path, "rev-list", "--count", "HEAD", "--not", "--remotes")
        if count and int(count):
            findings.append(dict(path=path, kind="detached", count=int(count)))


def worktree_meta_path(common, worktree_path):
    meta_root = os.path.join(common, "worktrees")
    target = os.path.normpath(worktree_path)
    try:
        entries = list(os.scandir(meta_root))
    except OSError:
        return None
    for entry in entries:
        if not entry.is_dir(follow_symlinks=False):
            continue
        try:
            with open(os.path.join(entry.path, "gitdir"), "rb") as stream:
                gitdir = os.fsdecode(stream.read()).strip()
        except OSError:
            continue
        if not gitdir:
            continue
        gitfile = gitdir if os.path.isabs(gitdir) else os.path.normpath(
            os.path.join(entry.path, gitdir)
        )
        if os.path.normpath(os.path.dirname(gitfile)) == target:
            return entry.path
    return None


def worktree_active_at_path(worktree_path, meta_path):
    if not meta_path or not os.path.exists(os.path.join(worktree_path, ".git")):
        return False
    git_dir = git(worktree_path, "rev-parse", "--path-format=absolute", "--git-dir")
    if git_dir is None:
        return False
    return os.path.realpath(git_dir.strip()) == os.path.realpath(meta_path)


def check_linked_worktree_indices(common, repo_path):
    meta_root = os.path.join(common, "worktrees")
    try:
        entries = list(os.scandir(meta_root))
    except FileNotFoundError:
        return
    except OSError as error:
        warnings.append(f"cannot scan linked worktree metadata at {meta_root}: {error.strerror}")
        return
    for entry in entries:
        if not entry.is_dir(follow_symlinks=False):
            continue
        index_path = os.path.join(entry.path, "index")
        if not os.path.isfile(index_path):
            continue
        try:
            with open(os.path.join(entry.path, "gitdir"), "rb") as stream:
                gitdir = os.fsdecode(stream.read()).strip()
        except OSError as error:
            warnings.append(f"cannot read linked worktree metadata at {entry.path}: {error.strerror}")
            continue
        if not gitdir:
            continue
        gitfile = gitdir if os.path.isabs(gitdir) else os.path.normpath(
            os.path.join(entry.path, gitdir)
        )
        worktree_path = os.path.dirname(os.path.normpath(gitfile))
        shared = is_in_shared(worktree_path) or is_in_shared(os.path.realpath(worktree_path))
        if not shared and worktree_active_at_path(worktree_path, entry.path):
            continue
        # The worktree files may live in a shared directory, be gone, or have
        # been replaced by another repository, but its index and staged objects
        # stay in this box's Git directory and disappear with the box.
        staged = run(
            "git", f"--git-dir={entry.path}", "diff", "--cached",
            "--no-renames", "--name-only", "-z",
        )
        if staged is not None:
            files = [item for item in staged.split("\0") if item]
            if files:
                findings.append(dict(
                    path=repo_path, kind="uncommitted", count=len(files), samples=files[:5]
                ))


def check_repo(path):
    stashes = (git(path, "stash", "list") or "").splitlines()
    if stashes:
        findings.append(dict(path=path, kind="stash", count=len(stashes), samples=stashes[:5]))
    remotes = git(path, "remote")
    refs = git(path, "for-each-ref", "--format=%(refname)%09%(upstream)%09%(upstream:track)",
               "refs/heads")
    for line in (refs or "").splitlines():
        ref, upstream, track = line.split("\t")
        branch = ref.removeprefix("refs/heads/")
        if not upstream or upstream.startswith("refs/heads/"):
            count = git(path, "rev-list", "--count", ref, "--not", "--remotes")
            if count and (int(count) or not remotes):
                findings.append(dict(path=path, kind="no_upstream", branch=branch, count=int(count)))
        elif "[gone]" in track:
            findings.append(dict(path=path, kind="upstream_gone", branch=branch, upstream=upstream))
        else:
            count = git(path, "rev-list", "--count", upstream + ".." + ref)
            if count and int(count):
                findings.append(dict(path=path, kind="ahead", branch=branch, upstream=upstream,
                                     count=int(count)))


def walk_error(error):
    warnings.append(f"cannot scan {error.filename}: {error.strerror}")


for root, dirs, files in os.walk(home, onerror=walk_error, followlinks=False):
    if is_in_shared(root):
        dirs[:] = []
        continue
    if ".git" in dirs or ".git" in files:
        targets.append(root)
    elif "HEAD" in files and "objects" in dirs and "refs" in dirs:
        warnings.append(f"possible bare Git repository at {root}, check manually")
    dirs[:] = [
        d for d in dirs
        if d != ".git"
        and os.path.relpath(os.path.join(root, d), home) not in skip
        and not is_in_shared(os.path.join(root, d))
    ]

seen = set()
common_dirs = set()
# The queue grows as worktree list finds paths outside the HOME scan.
for target in targets:
    if is_in_shared(target):
        continue
    path = os.path.realpath(target)
    if path in seen or is_in_shared(path):
        continue
    seen.add(path)
    git_entry = os.path.join(path, ".git")
    if is_in_shared(git_entry) or is_in_shared(os.path.realpath(git_entry)):
        warnings.append(f"cannot inspect local worktree at {path} with shared .git")
        continue
    if not os.path.exists(git_entry):
        warnings.append(f"missing .git at {path}")
        continue
    # A local worktree can keep its Git metadata in a shared main repository.
    # Its files still disappear with the box, unlike the shared refs and stashes.
    common = (git(path, "rev-parse", "--path-format=absolute", "--git-common-dir") or "").removesuffix("\n")
    common_shared = bool(common and (is_in_shared(common) or is_in_shared(os.path.realpath(common))))
    check_worktree(path, report_detached=not common_shared)
    if common_shared:
        continue
    if not common or common in common_dirs:
        continue
    common_dirs.add(common)
    linked = git(path, "worktree", "list", "--porcelain", "-z")
    wt_path = None
    wt_head = None
    wt_detached = False
    for field in [*(linked or "").split("\0"), ""]:
        if not field:
            if wt_path:
                wt_shared = is_in_shared(wt_path) or is_in_shared(os.path.realpath(wt_path))
                wt_active = False
                if not wt_shared:
                    wt_meta = worktree_meta_path(common, wt_path)
                    if wt_meta is None:
                        wt_active = (
                            os.path.realpath(os.path.join(wt_path, ".git"))
                            == os.path.realpath(common)
                        )
                    else:
                        wt_active = worktree_active_at_path(wt_path, wt_meta)
                if not wt_active and wt_detached and wt_head:
                    count = git(path, "rev-list", "--count", wt_head, "--not", "--remotes")
                    if count and int(count):
                        findings.append(dict(path=path, kind="detached", count=int(count)))
                if not wt_shared:
                    targets.append(wt_path)
            wt_path = wt_head = None
            wt_detached = False
        elif field.startswith("worktree "):
            wt_path = field[len("worktree "):]
        elif field.startswith("HEAD "):
            wt_head = field[len("HEAD "):]
        elif field == "detached":
            wt_detached = True
    check_linked_worktree_indices(common, path)
    check_repo(path)


def volume_list(*args):
    raw = run("podman", "volume", *args)
    if raw is None:
        return []
    try:
        items = json.loads(raw)
        if isinstance(items, list) and all(isinstance(item, dict) for item in items):
            return items
    except ValueError:
        pass
    warnings.append(f"invalid podman volume {args[0]} response")
    return []


def check_volume(item):
    name = item.get("Name")
    if not name:
        warnings.append("missing Podman volume name")
        return
    mount = item.get("Mountpoint")
    if not mount:
        details = volume_list("inspect", name)
        mount = details[0].get("Mountpoint") if details else None
    if not mount:
        warnings.append(f"missing mountpoint for Podman volume {name}")
        return
    try:
        with os.scandir(mount) as entries:
            count = sum(1 for _ in entries)
    except PermissionError:
        raw = run("podman", "unshare", "python3", "-c",
                  "import os, sys; print(sum(1 for _ in os.scandir(sys.argv[1])))", mount)
        if not raw or not raw.strip().isdigit():
            warnings.append(f"cannot read Podman volume {name} at {mount} via podman unshare")
            return
        count = int(raw)
    except OSError as error:
        warnings.append(f"cannot read Podman volume {name} at {mount}: {error.strerror}")
        return
    if count:
        volumes.append(dict(name=name, mountpoint=mount, entry_count=count))


if shutil.which("podman"):
    for item in volume_list("ls", "--format", "json"):
        check_volume(item)
else:
    warnings.append("nested Podman is missing from PATH")

print(json.dumps(dict(repo_findings=findings, volumes=volumes, warnings=warnings)))
"""


def inspect_box_for_delete(layout, name, *, host_profile=None, podman_bin=None, paseo_bin=None):
    """Report possible data loss and explicitly identify gaps in the inspection."""
    validate_box_name(name)
    with box_lock(layout, name):
        return _inspect_locked(layout, name, host_profile=host_profile, podman_bin=podman_bin,
                               paseo_bin=paseo_bin)


def _inspect_locked(layout, name, *, host_profile, podman_bin, paseo_bin):
    metadata = load_meta(layout, name)
    try:
        state = container_state(layout, name, host_profile=host_profile, podman_bin=podman_bin)
    except (BoxError, OSError) as error:
        if name == "privileged":
            raise BoxError(
                f"{error}. Pre-delete checks did not stop host SSH. "
                "Run 'pylon box stop privileged' to close SSH before retrying deletion."
            ) from error
        raise
    skip = (*_SKIP, *box_shared_paths.shared_home_skip_paths(layout, metadata))
    profiles = layout.box_guix_profiles_dir(name)
    if profiles.is_relative_to(layout.owner_home):
        skip += (str(profiles.relative_to(layout.owner_home)),)
    shared_destinations = list(box_shared_paths.shared_destinations_from_metadata(metadata))
    report = {
        "name": name,
        "created_at": metadata.get("created_at"),
        "container_running": state == "running",
        "coverage": (
            "Registered repositories and $HOME Git scan including linked worktrees "
            f"(skip symlinks and {', '.join(skip)}); local remote-tracking refs only, no fetch; "
            "nested Podman volumes; running and initializing in-box Paseo agents"
        ),
        "repo_findings": [],
        "volumes": [],
        "running_agents": [],
        "warnings": [],
        "complete": False,
        "clean": False,
    }
    warnings = report["warnings"]
    if state != "running":
        warnings.append("Box is not running. In-box Git/worktree, nested Podman volume "
                        "and Paseo agent checks could not run.")
        return report

    profile = Path(metadata["box_profile"])
    targets = [repo["target"] for repo in metadata.get("repositories", [])]
    try:
        cmd = podman_base_cmd(layout, name, host_profile=host_profile, podman_bin=podman_bin)
        result = subprocess.run(
            [*cmd, "exec", f"--user={layout.uid}:{layout.gid}", container_name(name),
             str(resolve_tool("python3", profile)), "-c", _INSPECT,
             json.dumps([targets, skip, shared_destinations])],
            env=podman_env(layout, host_profile=host_profile), capture_output=True,
            check=True, timeout=300,
        )
        data = json.loads(result.stdout)
        for key, item_type in (("repo_findings", dict), ("volumes", dict), ("warnings", str)):
            items = data[key]
            if not isinstance(items, list) or not all(isinstance(item, item_type) for item in items):
                raise ValueError
            report[key].extend(items)
    except subprocess.TimeoutExpired:
        warnings.append("In-box Git and Podman inspection timed out")
    except (BoxError, OSError, subprocess.CalledProcessError, ValueError, KeyError, TypeError):
        warnings.append("In-box Git and Podman inspection failed or returned invalid JSON")

    sock = layout.box_run_dir(name) / PASEO_SOCKET_NAME
    try:
        if not sock.exists() or sock.is_symlink():
            warnings.append("In-box Paseo socket missing or invalid")
        else:
            agents = box_paseo.list_running_agents(
                layout, sock, paseo_bin=paseo_bin, host_profile=host_profile, guest_profile=profile
            )
            # Keep agent prompts and other session details out of the trash record.
            report["running_agents"] = [
                {k: item[k] for k in ("id", "shortId", "status") if k in item} for item in agents
            ]
    except (BoxError, OSError, ValueError):
        warnings.append("Failed to query in-box Paseo agents")

    report["complete"] = not warnings
    report["clean"] = report["complete"] and not (
        report["repo_findings"] or report["volumes"] or report["running_agents"]
    )
    return report


def delete_box(layout, name, *, host_profile=None, podman_bin=None, paseo_bin=None, preflight=None):
    """Stop and unregister before moving the whole box, including its lock."""
    validate_box_name(name)
    with box_lock(layout, name):
        metadata = load_meta(layout, name)
        if preflight is None:
            preflight = _inspect_locked(
                layout, name, host_profile=host_profile, podman_bin=podman_bin, paseo_bin=paseo_bin
            )
        elif any(key in preflight and preflight[key] != metadata.get(key) for key in ("name", "created_at")):
            raise BoxError(f"box {name!r} changed since inspection, run delete again")
        stopped = _stop_box_locked(layout, name, host_profile=host_profile, podman_bin=podman_bin)
        host_cfg = read_host_config(layout.host_config, layout.owner_home)
        unregistered = None
        if host_cfg.paseo is not None:
            unregistered = box_paseo.unregister_paseo_host(
                layout, name, host_cfg.paseo, paseo_bin=paseo_bin, host_profile=host_profile
            )
        for path in (layout.box_run_dir(name), layout.box_runtime(name)):
            box_rootfs.remove_tree(path, layout, host_profile=host_profile, podman_bin=podman_bin)

        with trash_lock(layout):
            layout.trash_dir.mkdir(mode=0o700, exist_ok=True)
            now = datetime.now(timezone.utc)
            base = f"{now:%Y%m%dT%H%M%SZ}-{name}"
            trash_id = base
            suffix = 2
            while os.path.lexists(layout.trash_entry_dir(trash_id)):
                trash_id = f"{base}-{suffix}"
                suffix += 1
            entry = layout.trash_entry_dir(trash_id)
            record = {
                "format": 1,
                "trash_id": trash_id,
                "name": name,
                "deleted_at": now.isoformat(),
                "expires_at": (now + timedelta(days=TRASH_RETENTION_DAYS)).isoformat(),
                "retention_days": TRASH_RETENTION_DAYS,
                "box_profile": metadata["box_profile"],
                "paseo_unregistered": unregistered,
                "preflight": preflight,
            }
            entry.mkdir(mode=0o700)
            try:
                atomic_write_json(layout.trash_meta(trash_id), record)
                layout.box_dir(name).rename(entry / "box")
            except BaseException:
                if (entry / "box").exists():
                    (entry / "box").rename(layout.box_dir(name))
                layout.trash_meta(trash_id).unlink(missing_ok=True)
                entry.rmdir()
                raise
    return {**record, "trash_path": str(entry), "stopped": stopped["stopped"]}


def _read_metadata(path):
    if path.is_symlink() or not path.is_file():
        raise BoxError(f"missing or unsafe metadata: {path}")
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as error:
        raise BoxError(f"cannot read {path}: {error}") from None
    if not isinstance(data, dict) or data.get("format") != 1:
        raise BoxError(f"unsupported metadata format: {path}")
    validate_box_name(data.get("name"))
    return data


def _read_record(layout, trash_id):
    entry = layout.trash_entry_dir(trash_id)
    if entry.is_symlink():
        raise BoxError(f"unsafe trash entry: {trash_id}")
    record = _read_metadata(layout.trash_meta(trash_id))
    if record.get("trash_id") != trash_id:
        raise BoxError(f"mismatched trash ID: {trash_id}")
    return record


def _records(layout):
    if layout.trash_dir.is_dir():
        for entry in sorted(layout.trash_dir.iterdir()):
            # Only the directory rename commits a delete or restore. A crash
            # on either side can leave an empty entry or just its receipt.
            if entry.is_dir() and os.path.lexists(entry / "box"):
                yield _read_record(layout, entry.name)


def list_trashed_boxes(layout, *, now=None):
    """List retained boxes. Expiry is informational until a separate cleanup."""
    result = []
    with trash_lock(layout):
        now = now or datetime.now(timezone.utc)
        for record in _records(layout):
            try:
                left = datetime.fromisoformat(record["expires_at"]) - now
                preflight = record["preflight"]
                result.append({
                    "trash_id": record["trash_id"],
                    "name": record["name"],
                    "deleted_at": record["deleted_at"],
                    "expires_at": record["expires_at"],
                    "expired": left <= timedelta(),
                    "remaining_days": max(0, math.ceil(left / timedelta(days=1))),
                    "box_profile": record["box_profile"],
                    "paseo_unregistered": record["paseo_unregistered"],
                    "preflight_clean": preflight["clean"],
                    "preflight_complete": preflight["complete"],
                })
            except (ValueError, TypeError, KeyError):
                raise BoxError(f"invalid trash record: {record['trash_id']}") from None
    return sorted(result, key=lambda item: item["deleted_at"], reverse=True)


def _resolve_record(layout, target):
    validate_trash_id(target)
    if os.path.lexists(layout.trash_entry_dir(target)):
        return _read_record(layout, target)
    matches = [record for record in _records(layout) if record["name"] == target]
    if not matches:
        raise BoxError(f"no trashed box matching {target!r}")
    if len(matches) > 1:
        ids = ", ".join(record["trash_id"] for record in matches)
        raise BoxError(f"ambiguous box name {target!r}, specify a trash ID: {ids}")
    return matches[0]


def _prepare_restore(layout, directory, metadata, box_profile, host_profile):
    allow_legacy_hooks = hook_links_format(metadata) == 1
    # These paths are under guest control. Never follow a guest symlink to a
    # host directory when removing the old PID or updating policy links.
    home = directory / "home"
    paseo_dir = home / ".paseo"
    if home.is_symlink() or not home.is_dir() or paseo_dir.is_symlink() or (
        os.path.lexists(paseo_dir) and not paseo_dir.is_dir()
    ):
        raise BoxError("unsafe box HOME or .paseo directory")
    updated = metadata.copy()
    updated["profiles_mount"] = True
    if box_profile is not None:
        updated["box_profile"] = str(expand_owner_path(box_profile, layout.owner_home))
    lock = directory / "box.lock"
    if lock.is_symlink():
        raise BoxError("unsafe box lock")
    lock.touch(mode=0o600)
    lock.chmod(0o600)
    pid = paseo_dir / "paseo.pid"
    if os.path.lexists(pid):
        if not pid.is_symlink() and pid.is_dir():
            raise BoxError("unsafe paseo.pid directory")
        pid.unlink()

    previous_managed = box_snapshot.managed_links(metadata)
    previous_guest = metadata.get("managed_guest_skill_links", {})

    snapshot = box_snapshot.sync_agent_policy_snapshot(layout, host_profile=host_profile)

    def save(managed, guest_links):
        if snapshot is not None or not metadata.get("managed_hook_links"):
            box_snapshot.record_links(updated, managed)
        if guest_links != previous_guest:
            updated["managed_guest_skill_links"] = guest_links
        if updated != metadata:
            atomic_write_json(directory / "box.json", updated)

    box_snapshot.sync_box_policy_links(
        home, previous_managed, *(snapshot or (None, False)),
        guest_profile=Path(updated["box_profile"]), hot_profiles=layout.hot_profiles(),
        previous_guest_links=previous_guest, allow_legacy_hooks=allow_legacy_hooks, save=save,
    )
    return updated["box_profile"]


def restore_box(
    layout,
    target,
    *,
    start=False,
    box_profile=None,
    network=True,
    fhs=True,
    guix_daemon=True,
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
    guix_bin=None,
):
    with ExitStack() as restoring:
        with trash_lock(layout):
            record = _resolve_record(layout, target)
            trash_id = record["trash_id"]
            name = record["name"]
            entry = layout.trash_entry_dir(trash_id)
            directory = entry / "box"
            if directory.is_symlink():
                raise BoxError(f"unsafe box directory for {trash_id}")
            metadata = _read_metadata(directory / "box.json")
            if metadata["name"] != name or not isinstance(metadata.get("box_profile"), str):
                raise BoxError(f"mismatched box metadata for {trash_id}")
            if os.path.lexists(layout.box_dir(name)):
                raise BoxError(f"box {name!r} already exists")
            layout.boxes_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
            # Finish preparing the box before it becomes visible to concurrent starts.
            with skills.source_lock(layout.sources_root, shared=True):
                profile = _prepare_restore(layout, directory, metadata, box_profile, host_profile)
                # Keep starts and deletes out while we replace generation links.
                restoring.enter_context(box_lock(layout, name, directory=directory))
                directory.rename(layout.box_dir(name))
            restored_at = datetime.now(timezone.utc).isoformat()
            layout.trash_meta(trash_id).unlink()
            entry.rmdir()

        roots_report = gc_roots.reregister_profile_gc_roots(
            layout.box_guix_profiles_dir(name), guix_bin=guix_bin,
        )

    start_result = None
    if start:
        try:
            start_result = start_box(
                layout, name, network=network, publish=publish, github_credentials=github_credentials,
                fhs=fhs, guix_daemon=guix_daemon,
                paseo=paseo, nested_podman=nested_podman, gpu=gpu, host_profile=host_profile,
                podman_bin=podman_bin, pylon_bin=pylon_bin, paseo_bin=paseo_bin,
                nft_bin=nft_bin, nsenter_bin=nsenter_bin,
            )
        except (BoxError, OSError, ValueError) as error:
            warnings = "".join(f"\nwarning: {msg}" for msg in gc_roots.profile_root_warnings(roots_report))
            raise BoxError(f"restored box {name!r}, but start failed: {error}{warnings}") from None
    return {
        "name": name,
        "trash_id": trash_id,
        "restored_at": restored_at,
        "box_profile": profile,
        "started": start,
        "start_result": start_result,
        "guix_profile_roots": roots_report,
    }
