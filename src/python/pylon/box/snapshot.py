"""Build shared read-only agent-policy snapshots and maintain per-box HOME links."""

import errno
import fcntl
import hashlib
import json
import os
import re
import shutil
import stat
import uuid
from pathlib import Path

from pylon.box.config import (
    BoxError, POLICY_MOUNT, atomic_write_text, read_host_config, resolve_policy_sources, resolve_tool,
)
from pylon.policy import box_policy, skills


OPENCODE_PLUGIN = "scripts/pylon-opencode.js"
OPENCODE_SLOT = ".config/opencode/plugins/pylon-"
# Antigravity has a single user hook file. Only the approved session-notes
# integration owns this slot. Never merge or replace a user's existing file.
ANTIGRAVITY_SLOT = ".gemini/config/hooks.json"
ANTIGRAVITY_CONFIG = "skills/session-notes/antigravity-hooks.json"


def hook_links(staging):
    """Find global adapters declared by reserved filenames in accepted skills."""
    links = []
    for directory in sorted((staging / "skills").iterdir()):
        if re.fullmatch(r"[\w-]+", directory.name, re.ASCII) and (directory / OPENCODE_PLUGIN).is_file():
            links.append(f"{OPENCODE_SLOT}{directory.name}.js")
    if (staging / ANTIGRAVITY_CONFIG).is_file():
        links.append(ANTIGRAVITY_SLOT)
    return links


def _stage_policy(checkout, source, revision, git, staging, *, git_timeout=None, git_env=None):
    """Only committed blobs may enter the shared mount, even on a clean checkout."""
    def read(*args):
        return box_policy.git(checkout, checkout.name, *args, git_bin=git,
                              timeout=git_timeout, env=git_env)

    paths = ["skills"]
    if source.role == "policy":
        paths.append("preferences.md")
    elif read("ls-tree", "-z", revision, "--", "boxes", "preferences.md"):
        raise BoxError(f"{source.name}: skills source cannot contain boxes or preferences.md")
    entries = box_policy.entries(read("ls-tree", "-rz", revision, "--", *paths), checkout.name)
    names = set()
    for _, _, _, path in entries:
        parts = path.split("/")
        if len(parts) == 3 and parts[0] == "skills" and parts[2] == "SKILL.md":
            names.add(parts[1])
    for name in sorted(names):
        if (staging / "skills" / name).exists():
            raise BoxError(f"duplicate global skill {name!r}")

    for mode, kind, oid, path in entries:
        parts = path.split("/")
        if any(part in ("", ".", "..", ".git") for part in parts):
            raise BoxError("unsafe path in agent-policy source")
        if path == "preferences.md":
            if mode == "120000":
                raise BoxError("preferences cannot be a symlink")
        elif len(parts) < 3:
            if mode == "120000":
                raise BoxError(f"skill directory cannot be a symlink: {path}")
            continue
        elif parts[0] != "skills" or parts[1] not in names or "__pycache__" in parts:
            continue
        if not source.allow_hooks and (
                path == ANTIGRAVITY_CONFIG
                or "/".join(parts[2:]) in ("scripts/pylon-codex.py", OPENCODE_PLUGIN)):
            continue
        if kind != "blob" or mode not in ("100644", "100755", "120000"):
            raise BoxError(f"unsupported agent-policy entry: {path}")

        dst = staging / path
        dst.parent.mkdir(parents=True, exist_ok=True)
        data = read("cat-file", "blob", oid)
        if mode == "120000":
            target = Path(os.fsdecode(data))
            if target.is_absolute():
                skill_dir = checkout / "skills" / parts[1]
                if not target.is_relative_to(skill_dir):
                    raise BoxError(f"skill symlink escapes skill directory: {path}")
                target = os.path.relpath(target, (checkout / path).parent)
            dst.symlink_to(target)
        else:
            dst.write_bytes(data)
            dst.chmod(0o755 if mode == "100755" and path != "preferences.md" else 0o644)

    # A scripts symlink could otherwise expose the same adapters under another name.
    if not source.allow_hooks:
        for name in names:
            skill = staging / "skills" / name
            if (skill / "scripts").is_symlink() and (
                    (skill / "scripts/pylon-codex.py").is_file() or (skill / OPENCODE_PLUGIN).is_file()):
                raise BoxError("disabled hook exposed by scripts symlink")


def configured_sources(layout, sources):
    if sources is not None:
        return skills.normalize_sources(sources)
    return resolve_policy_sources(read_host_config(layout.host_config, layout.owner_home))


def accepted_revisions(layout, *, host_profile=None, sources=None,
                       git_timeout=None, git_env=None):
    """Verify each installed source before using its files or granting access."""
    sources = configured_sources(layout, sources)
    if host_profile is None and layout.host_profile.exists():
        host_profile = layout.host_profile
    git = None
    revisions = {}
    missing = []
    for name, source in sources.items():
        checkout = layout.sources_root / name
        if not checkout.exists():
            missing.append(name)
            continue
        if git is None:
            git = resolve_tool("git", host_profile, allow_path=host_profile is None)
        try:
            skills.require_clean_main(checkout, git_bin=git,
                                      timeout=git_timeout, env=git_env)
            if skills.git(checkout, "remote", "get-url", "--all", "origin", git_bin=git,
                          timeout=git_timeout, env=git_env) != source.remote:
                raise BoxError(f"agent-policy source {name!r} origin does not match configured remote")
            revisions[name] = skills.git(checkout, "rev-parse", "HEAD", git_bin=git,
                                         timeout=git_timeout, env=git_env)
        except skills.Error as error:
            raise BoxError(f"invalid agent-policy source {name!r}: {error}") from None
    if missing and revisions:
        raise BoxError(f"missing configured agent-policy checkout(s): {', '.join(missing)}; "
                       "run 'pylon skills update' first")
    return git, revisions


def sync_agent_policy_snapshot(layout, *, sources=None, host_profile=None,
                               expected_revisions=None, git_timeout=None, git_env=None):
    """Build or reuse the shared read-only agent-policy snapshot from accepted checkouts.

    Returns (skill_names, has_preferences, hook_paths) or None if configured sources are all missing.
    """
    with skills.source_lock(layout.sources_root, shared=True):
        configured = configured_sources(layout, sources)
        git, revisions = accepted_revisions(layout, host_profile=host_profile, sources=configured,
                                            git_timeout=git_timeout, git_env=git_env)
        if expected_revisions is not None and revisions != expected_revisions:
            raise BoxError("agent-policy changed before snapshot; retry")
        return _publish_snapshot(layout, configured, revisions, git, git_timeout=git_timeout,
                                 git_env=git_env)


def _publish_box_roles(layout):
    """Expose only the host's role descriptions, outside versioned policy data."""
    path = layout.policy_snapshot_dir / "box-roles.toml"
    boxes = read_host_config(layout.host_config, layout.owner_home).boxes
    if not boxes or not boxes.roles:
        path.unlink(missing_ok=True)
        return
    # Valid box names are bare TOML keys. Printable strings need only quote
    # and backslash escaping, shared by JSON and TOML basic strings.
    lines = [f"{name} = {json.dumps(role, ensure_ascii=False)}\n" for name, role in boxes.roles]
    atomic_write_text(path, "[boxes.roles]\n" + "".join(lines))


def _publish_snapshot(layout, configured, revisions, git, *, git_timeout=None, git_env=None):
    layout.state_root.mkdir(mode=0o700, parents=True, exist_ok=True)
    layout.policy_snapshot_lock.touch(mode=0o600, exist_ok=True)
    with layout.policy_snapshot_lock.open("r+") as lock_file:
        fcntl.flock(lock_file, fcntl.LOCK_EX)
        try:
            _publish_box_roles(layout)
            if configured and not revisions:
                return None
            snapshot_dir = layout.policy_snapshot_dir
            versions_dir = snapshot_dir / "versions"
            versions_dir.mkdir(mode=0o755, parents=True, exist_ok=True)

            generation = uuid.uuid4().hex
            staging = layout.state_root / f".agent-policy-staging-{generation}"
            staging.mkdir(mode=0o755)
            try:
                (staging / "skills").mkdir(mode=0o755)
                for name in revisions:
                    checkout = layout.sources_root / name
                    try:
                        _stage_policy(checkout, configured[name], revisions[name], git, staging,
                                      git_timeout=git_timeout, git_env=git_env)
                    except box_policy.Error as error:
                        raise BoxError(f"cannot read committed agent policy for {checkout.name}") from error
                names = sorted(path.name for path in (staging / "skills").iterdir())
                has_preferences = (staging / "preferences.md").is_file()

                files = {}
                for path in sorted(staging.rglob("*")):
                    key = str(path.relative_to(staging))
                    if path.is_symlink():
                        skill = staging / "skills" / path.relative_to(staging).parts[1]
                        try:
                            resolved = path.resolve(strict=True)
                        except (RuntimeError, OSError):
                            raise BoxError(f"invalid skill symlink: {key}") from None
                        if not resolved.is_relative_to(skill.resolve()):
                            raise BoxError(f"skill symlink escapes skill directory: {key}")
                        target = os.path.relpath(resolved, path.parent)
                        path.unlink()
                        path.symlink_to(target)
                        files[key] = {"link": target}
                    elif path.is_file():
                        files[key] = {
                            "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                            "mode": path.stat().st_mode & 0o777,
                        }

                links = hook_links(staging)
                result = (names, has_preferences, links) if configured else ((), False, ())
                current_link = snapshot_dir / "current"
                if current_link.is_symlink():
                    current_manifest = current_link / "manifest.json"
                    if current_manifest.is_file():
                        try:
                            existing = json.loads(current_manifest.read_text(encoding="utf-8"))
                            if (existing.get("source_revisions") == revisions
                                    and existing.get("files") == files):
                                shutil.rmtree(staging)
                                return result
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
            return result
        finally:
            fcntl.flock(lock_file, fcntl.LOCK_UN)


def _split_safe_rel(rel):
    """Validate and split a relative path inside a box HOME."""
    parts = Path(rel).parts
    if not parts or Path(rel).is_absolute() or any(p in ("", ".", "..") for p in parts):
        raise BoxError(f"invalid box policy link path: {rel!r}")
    return parts


def _open_box_home_fd(home):
    try:
        return os.open(home, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    except OSError as error:
        raise BoxError(f"box HOME is not a real directory ({home}): {error}") from None


def _open_dir_chain(home_fd, dir_parts, *, create):
    """Walk or create directories under home_fd without following symlinks.

    Returns an open directory fd (caller closes), or None if create=False and
    a component does not exist yet.
    """
    cur_fd = os.dup(home_fd)
    walked = []
    try:
        for part in dir_parts:
            walked.append(part)
            try:
                nxt_fd = os.open(part, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=cur_fd)
            except FileNotFoundError:
                if not create:
                    os.close(cur_fd)
                    return None
                try:
                    os.mkdir(part, 0o700, dir_fd=cur_fd)
                except FileExistsError:
                    pass
                try:
                    nxt_fd = os.open(part, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=cur_fd)
                except OSError as error:
                    raise BoxError(
                        f"box HOME path component is not a real directory ({'/'.join(walked)}): {error}"
                    ) from None
            except OSError as error:
                if error.errno in (errno.ELOOP, errno.ENOTDIR):
                    raise BoxError(
                        f"box HOME path component is not a real directory ({'/'.join(walked)}): {error}"
                    ) from None
                raise BoxError(f"cannot access box HOME directory {'/'.join(walked)}: {error}") from None
            os.close(cur_fd)
            cur_fd = nxt_fd
        return cur_fd
    except BaseException:
        os.close(cur_fd)
        raise


PREFERENCE_LINKS = (
    ".codex/AGENTS.md",
    ".claude/CLAUDE.md",
    ".config/opencode/AGENTS.md",
    ".gemini/AGENTS.md",
    ".qoder/AGENTS.md",
)


def managed_links(metadata):
    """Earlier policy writers replace the skill list, but preserve unknown fields."""
    return sorted(metadata.get("managed_policy_links", []) + metadata.get("managed_hook_links", []))


def record_links(metadata, links):
    hooks = [p for p in links if p == ANTIGRAVITY_SLOT or p.startswith(OPENCODE_SLOT)]
    metadata["managed_policy_links"] = [p for p in links if p not in hooks]
    metadata["managed_hook_links"] = hooks


def _expected_policy_target(rel):
    """Return the snapshot target for a managed slot, or None for other paths."""
    if rel == ANTIGRAVITY_SLOT:
        return str(POLICY_MOUNT / "current" / ANTIGRAVITY_CONFIG)
    if rel.startswith(OPENCODE_SLOT) and rel.endswith(".js"):
        name = rel[len(OPENCODE_SLOT):-3]
        if re.fullmatch(r"[\w-]+", name, re.ASCII):
            return str(POLICY_MOUNT / "current/skills" / name / OPENCODE_PLUGIN)
    if rel in PREFERENCE_LINKS:
        return str(POLICY_MOUNT / "current/preferences.md")
    parts = Path(rel).parts
    if len(parts) == 3 and parts[0] in (".agents", ".claude", ".qoder") and parts[1] == "skills":
        name = parts[2]
        if name not in ("", ".", ".."):
            return str(POLICY_MOUNT / "current/skills" / name)
    return None


BUNDLED_SKILL_DIRS = (
    "share/pylon/skills",
    "share/lark-cli/skills",
    "share/browser-profile/skills",
)


def _guest_skill_links(guest_profile, policy_paths):
    links = {}
    profile = guest_profile.resolve()
    for subdir in BUNDLED_SKILL_DIRS:
        bundled = profile / subdir
        for skill in sorted(bundled.glob("*")):
            if not (skill / "SKILL.md").is_file():
                continue
            for root in (".agents", ".claude", ".qoder"):
                rel = f"{root}/skills/{skill.name}"
                if rel in policy_paths:
                    raise BoxError(f"duplicate skill {skill.name!r} in agent-policy and guest profile")
                if rel in links:
                    raise BoxError(f"duplicate skill {skill.name!r} in guest profile")
                links[rel] = str(skill)
    return links


def _remove_managed_link(home, home_fd, parts, target):
    """Only unlink in the host-only box directory, never under a racing guest."""
    rel = "/".join(parts)
    try:
        parent_fd = _open_dir_chain(home_fd, parts[:-1], create=False)
    except (BoxError, OSError) as error:
        raise BoxError(f"{rel}: {error}") from None
    if parent_fd is None:
        return
    name = parts[-1]
    try:
        held = home.parent / f".policy-link-{uuid.uuid4().hex}"
        try:
            before = os.lstat(name, dir_fd=parent_fd)
            if not stat.S_ISLNK(before.st_mode) or os.readlink(name, dir_fd=parent_fd) != target:
                return
            os.rename(name, held, src_dir_fd=parent_fd)
        except FileNotFoundError:
            return
        except OSError as error:
            raise BoxError(f"{rel}: cannot isolate managed link ({error.strerror or error})") from None

        try:
            moved = held.lstat()
            changed = not (os.path.samestat(before, moved) and stat.S_ISLNK(moved.st_mode)
                           and os.readlink(held) == target)
            if changed:
                # Restore without replacing another file saved at the original name.
                os.link(held, name, dst_dir_fd=parent_fd, follow_symlinks=False)
            held.unlink()
        except OSError as error:
            raise BoxError(f"{rel}: check {held.name} beside box.json before retrying "
                           f"({error.strerror})") from None
        if changed:
            raise BoxError(f"{rel}: changed during cleanup; preserved replacement")
    finally:
        os.close(parent_fd)


def sync_box_policy_links(home, previous_managed, skill_names, has_preferences, hook_paths=(), *,
                          guest_profile=None, previous_guest_links=None, save=None):
    """Sync policy links and, only when given a profile, its bundled skills."""
    previous_guest_links = previous_guest_links or {}
    previous = previous_guest_links.copy() if guest_profile is not None else {}
    desired = {}
    if skill_names is None:
        # Without a checkout, reserve the last snapshot's names but leave its links alone.
        policy_paths = set(previous_managed)
    else:
        policy_paths = {f"{root}/skills/{name}" for name in skill_names
                        for root in (".agents", ".claude", ".qoder")}
        policy_paths.update(hook_paths)
        if has_preferences:
            policy_paths.update(PREFERENCE_LINKS)
        previous.update((rel, _expected_policy_target(rel)) for rel in previous_managed)
        desired = {rel: _expected_policy_target(rel) for rel in sorted(policy_paths)}

    if guest_profile is None:
        # A running box may still use a different generation from the profile symlink.
        overlap = policy_paths.intersection(previous_guest_links)
        if overlap:
            raise BoxError(f"duplicate skill in agent-policy and guest profile: {min(overlap)}")
        guest_links = previous_guest_links
    else:
        guest_links = _guest_skill_links(guest_profile, policy_paths)
        desired.update(guest_links)
    # A profile switch retires the old target even when the skill name is unchanged.
    stale_rels = sorted(rel for rel, target in previous.items() if desired.get(rel) != target)
    if not desired and not stale_rels:
        if save is not None:
            save(sorted(policy_paths), guest_links)
        return sorted(policy_paths), guest_links
    desired_parts = {rel: _split_safe_rel(rel) for rel in desired}
    stale_parts = {rel: _split_safe_rel(rel) for rel in stale_rels}

    home_fd = _open_box_home_fd(home)
    try:
        # Phase 1: validate existing parent chains and detect link conflicts before mutating anything.
        for parts in stale_parts.values():
            fd = _open_dir_chain(home_fd, parts[:-1], create=False)
            if fd is not None:
                os.close(fd)

        conflicts = []
        for rel, target in desired.items():
            parts = desired_parts[rel]
            parent_fd = _open_dir_chain(home_fd, parts[:-1], create=False)
            if parent_fd is None:
                continue
            try:
                try:
                    st = os.lstat(parts[-1], dir_fd=parent_fd)
                except FileNotFoundError:
                    continue
                if stat.S_ISLNK(st.st_mode):
                    current = os.readlink(parts[-1], dir_fd=parent_fd)
                    if rel not in previous and current == target:
                        kind = "guest skill" if rel in guest_links else "policy"
                        conflicts.append(f"{rel}: unregistered {kind} symlink")
                    elif current != previous.get(rel):
                        conflicts.append(f"{rel}: symlink points elsewhere")
                else:
                    conflicts.append(f"{rel}: occupied by local file or directory")
            finally:
                os.close(parent_fd)
        if conflicts:
            raise BoxError("agent-policy link conflict in box HOME: " + "; ".join(conflicts))

        # Phase 2: remove stale managed links strictly within box HOME.
        for rel in stale_rels:
            if _expected_policy_target(rel) is None:
                continue
            _remove_managed_link(home, home_fd, stale_parts[rel], previous[rel])

        # Create or update desired links strictly via no-follow parent fds.
        # Roll back links created in this call on partial failure so retries do
        # not see them as unregistered local links.
        created = []
        try:
            for rel, target in desired.items():
                parts = desired_parts[rel]
                parent_fd = _open_dir_chain(home_fd, parts[:-1], create=True)
                try:
                    try:
                        st = os.lstat(parts[-1], dir_fd=parent_fd)
                    except FileNotFoundError:
                        os.symlink(target, parts[-1], dir_fd=parent_fd)
                        created.append((parts, target))
                        continue
                    if not stat.S_ISLNK(st.st_mode):
                        raise BoxError(f"agent-policy link conflict in box HOME: {rel}: occupied by local file or directory")
                    if previous.get(rel) != target:
                        raise BoxError(f"agent-policy link conflict in box HOME: {rel}: unexpected symlink")
                    if os.readlink(parts[-1], dir_fd=parent_fd) != target:
                        raise BoxError(f"agent-policy link conflict in box HOME: {rel}: symlink points elsewhere")
                finally:
                    os.close(parent_fd)
            # A failed metadata write must not strand newly created, unrecorded links.
            if save is not None:
                save(sorted(policy_paths), guest_links)
        except BaseException as error:
            failures = []
            for parts, target in reversed(created):
                try:
                    _remove_managed_link(home, home_fd, parts, target)
                except BoxError as failure:
                    failures.append(str(failure))
                except OSError as failure:
                    failures.append(f"{'/'.join(parts)} ({failure})")
            if failures:
                raise BoxError(f"{error}; rollback incomplete; check before retrying: "
                               + "; ".join(failures)) from error
            raise
    finally:
        os.close(home_fd)

    return sorted(policy_paths), guest_links
