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
    BoxError, POLICY_MOUNT, PROFILES_MOUNT, atomic_write_text, hook_links_format, read_host_config,
    resolve_policy_sources, resolve_tool,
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


SKILL_ROOTS = (".agents", ".claude", ".qoder")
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


def record_links(metadata, links, *, hooks_reconciled=True):
    hooks = [p for p in links if p == ANTIGRAVITY_SLOT or p.startswith(OPENCODE_SLOT)]
    metadata["managed_policy_links"] = [p for p in links if p not in hooks]
    if hooks_reconciled:
        metadata["managed_hook_links"] = hooks
        metadata["hook_links_format"] = 2


def _skill_paths(names):
    return {f"{root}/skills/{name}" for name in names for root in SKILL_ROOTS}


def _skill_slot(rel):
    parts = Path(rel).parts
    if len(parts) == 3 and parts[0] in SKILL_ROOTS and parts[1] == "skills" and parts[2] != "..":
        return parts[0], parts[2]
    return None


def _opencode_skill(rel):
    if rel.startswith(OPENCODE_SLOT) and rel.endswith(".js"):
        name = rel[len(OPENCODE_SLOT):-3]
        if re.fullmatch(r"[\w-]+", name, re.ASCII):
            return name
    return None


def _legacy_policy_target(rel):
    """Pre-upgrade hook links bypassed the skill selected in the box."""
    if rel == ANTIGRAVITY_SLOT:
        return str(POLICY_MOUNT / "current" / ANTIGRAVITY_CONFIG)
    name = _opencode_skill(rel)
    if name:
        return str(POLICY_MOUNT / "current/skills" / name / OPENCODE_PLUGIN)
    return None


def _expected_policy_target(rel):
    if rel in PREFERENCE_LINKS:
        return str(POLICY_MOUNT / "current/preferences.md")
    slot = _skill_slot(rel)
    if slot:
        return str(POLICY_MOUNT / "current/skills" / slot[1])
    if rel == ANTIGRAVITY_SLOT:
        return "../../.agents/skills/session-notes/antigravity-hooks.json"
    name = _opencode_skill(rel)
    if name:
        return f"../../../.agents/skills/{name}/{OPENCODE_PLUGIN}"
    return None


BUNDLED_SKILL_DIRS = (
    "share/lark-cli/skills",
)


def _bundled_skills(profile):
    for subdir in BUNDLED_SKILL_DIRS:
        for skill in sorted((profile / subdir).glob("*")):
            if (skill / "SKILL.md").is_file():
                yield subdir, skill.name


def _profile_skill_links(profiles, policy_paths):
    links = {}
    for name, path in profiles:
        profile = path.resolve()
        # Inspect one generation, but let hot links follow the next switch.
        target = PROFILES_MOUNT / name if name else profile
        source = "hot profiles" if name else "guest profile"
        for subdir, skill in _bundled_skills(profile):
            paths = _skill_paths([skill])
            if paths & policy_paths:
                raise BoxError(f"duplicate skill {skill!r} in agent-policy and {source}")
            if paths.intersection(links):
                raise BoxError(f"duplicate skill {skill!r} in {source}")
            for rel in sorted(paths):
                links[rel] = str(target / subdir / skill)
    return links


def _guest_skill_links(guest_profile, hot_profiles, policy_paths, previous_guest_links):
    """Return links to reconcile and links pinned until the next start."""
    hot = _profile_skill_links(hot_profiles or (), policy_paths)
    if guest_profile is not None:
        guest = _profile_skill_links([(None, guest_profile)], policy_paths)
        # During rollout the same package can still be in the old guest profile.
        return guest | hot, {}

    # A running box may use a different generation from the guest profile symlink.
    pinned = {}
    for rel, target in previous_guest_links.items():
        if hot_profiles is not None and (rel in hot or Path(target).is_relative_to(PROFILES_MOUNT)):
            continue
        if rel in policy_paths:
            raise BoxError(f"duplicate skill in agent-policy and guest profile: {rel}")
        pinned[rel] = target
    return hot, pinned


def summarize_local_overrides(paths):
    roots = {}
    hooks = []
    for rel in paths:
        slot = _skill_slot(rel)
        if slot:
            root, name = slot
            roots.setdefault(name, set()).add(root)
        else:
            hooks.append(rel)
    summary = []
    for name, found in sorted(roots.items()):
        if len(found) == len(SKILL_ROOTS):
            summary.append(name)
        else:
            summary.append(f"{name} ({', '.join(sorted(found))})")
    return ", ".join(summary + sorted(hooks))


def _read_slot(parent_fd, name):
    """Return None for an absent slot, an empty string for a non-link, or its link text."""
    try:
        if not stat.S_ISLNK(os.lstat(name, dir_fd=parent_fd).st_mode):
            return ""
        return os.readlink(name, dir_fd=parent_fd)
    except FileNotFoundError:
        return None


def _inspect_slot(home_fd, parts):
    parent_fd = _open_dir_chain(home_fd, parts[:-1], create=False)
    if parent_fd is None:
        return None
    try:
        return _read_slot(parent_fd, parts[-1])
    except OSError as error:
        raise BoxError(f"{'/'.join(parts)}: cannot inspect link ({error})") from None
    finally:
        os.close(parent_fd)


def _managed_target(rel, current, previous, *, allow_legacy_hooks):
    if not current or rel not in previous:
        return False
    return current == previous[rel] or (allow_legacy_hooks and current == _legacy_policy_target(rel))


def has_profiles_mount(rootfs, metadata=None):
    """A missing rootfs can also mean the box is running under another runtime directory."""
    mount = rootfs / str(PROFILES_MOUNT).lstrip("/")
    if metadata is not None and metadata.get("profiles_mount") is not True:
        return mount.is_dir()
    return not rootfs.is_dir() or mount.is_dir()


def active_guest_profile(layout, name, metadata):
    """Use the pinned generation first. Never guess a running box's guest profile."""
    running = layout.gcroots_dir / f"box-{name}-guest"
    if running.is_symlink() and running.is_dir():
        return running
    if metadata.get("profiles_mount") is True and not (layout.box_runtime(name) / "rootfs").is_dir():
        selected = Path(metadata["box_profile"])
        if selected.is_dir():
            return selected
    return None


def detect_local_overrides(layout, name, metadata):
    """Check known slots without following guest links, creating paths or publishing policy."""
    allow_legacy_hooks = hook_links_format(metadata) == 1
    previous = {rel: _expected_policy_target(rel) for rel in managed_links(metadata)}
    previous.update(metadata.get("managed_guest_skill_links", {}))
    paths = set(previous) - set(PREFERENCE_LINKS)
    # Once a slot is released, it no longer appears in box.json. Rediscover it
    # from the shared snapshot and the profiles visible to this box.
    snapshot = layout.policy_snapshot_dir / "current"
    if (snapshot / "skills").is_dir():
        paths.update(_skill_paths(p.name for p in (snapshot / "skills").iterdir()))
        paths.update(hook_links(snapshot))
    guest_profile = active_guest_profile(layout, name, metadata)
    profiles = [guest_profile] if guest_profile is not None else []
    if has_profiles_mount(layout.box_runtime(name) / "rootfs", metadata):
        profiles.extend(path for _, path in layout.hot_profiles())
    for profile in profiles:
        paths.update(_skill_paths(skill for _, skill in _bundled_skills(profile.resolve())))
    if not paths:
        return []

    overrides = []
    home_fd = _open_box_home_fd(layout.box_home(name))
    try:
        for rel in sorted(paths):
            current = _inspect_slot(home_fd, _split_safe_rel(rel))
            if current is not None and not _managed_target(
                    rel, current, previous, allow_legacy_hooks=allow_legacy_hooks):
                overrides.append(rel)
    finally:
        os.close(home_fd)
    return overrides


def _remove_managed_link(home, home_fd, parts, target):
    """Isolate the link in the host-only directory and report whether it was removed."""
    rel = "/".join(parts)
    try:
        parent_fd = _open_dir_chain(home_fd, parts[:-1], create=False)
    except (BoxError, OSError) as error:
        raise BoxError(f"{rel}: {error}") from None
    if parent_fd is None:
        return False
    name = parts[-1]
    try:
        held = home.parent / f".policy-link-{uuid.uuid4().hex}"
        try:
            before = os.lstat(name, dir_fd=parent_fd)
            if not stat.S_ISLNK(before.st_mode) or os.readlink(name, dir_fd=parent_fd) != target:
                return False
            os.rename(name, held, src_dir_fd=parent_fd)
        except FileNotFoundError:
            return False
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
        return True
    finally:
        os.close(parent_fd)


def sync_box_policy_links(home, previous_managed, skill_names, has_preferences, hook_paths=(), *,
                          guest_profile=None, hot_profiles=None, previous_guest_links=None,
                          allow_legacy_hooks=True, save=None):
    """Reconcile host links and release skill and hook slots occupied by the box."""
    previous_guest_links = previous_guest_links or {}
    previous = {}
    desired = {}
    if skill_names is None:
        # Without a checkout, reserve the last snapshot's names but leave its links alone.
        policy_paths = set(previous_managed)
    else:
        policy_paths = _skill_paths(skill_names)
        policy_paths.update(hook_paths)
        if has_preferences:
            policy_paths.update(PREFERENCE_LINKS)
        previous = {rel: _expected_policy_target(rel) for rel in previous_managed}
        desired = {rel: _expected_policy_target(rel) for rel in sorted(policy_paths)}

    guest_links, pinned = _guest_skill_links(guest_profile, hot_profiles, policy_paths, previous_guest_links)
    previous.update((rel, target) for rel, target in previous_guest_links.items() if rel not in pinned)
    desired.update(guest_links)
    if not desired and not previous:
        if save is not None:
            save(sorted(policy_paths), pinned)
        return sorted(policy_paths), pinned, []

    parts_by_rel = {rel: _split_safe_rel(rel) for rel in previous.keys() | desired.keys()}
    overrides = set()
    home_fd = _open_box_home_fd(home)
    try:
        # Check every parent and strict preference slot before changing HOME.
        stale = {}
        conflicts = []
        for rel in sorted(parts_by_rel):
            current = _inspect_slot(home_fd, parts_by_rel[rel])
            if current is None:
                continue
            if _managed_target(rel, current, previous, allow_legacy_hooks=allow_legacy_hooks):
                if current != desired.get(rel) and _expected_policy_target(rel) is not None:
                    stale[rel] = current
            elif rel in desired:
                if rel not in PREFERENCE_LINKS:
                    overrides.add(rel)
                elif not current:
                    conflicts.append(f"{rel}: occupied by local file or directory")
                elif current == desired[rel]:
                    conflicts.append(f"{rel}: unregistered policy symlink")
                else:
                    conflicts.append(f"{rel}: symlink points elsewhere")
        if conflicts:
            raise BoxError("agent-policy link conflict in box HOME: " + "; ".join(conflicts))

        # Until the metadata write succeeds, both sides of a migration must
        # be reversible, including a failure partway through stale cleanup.
        removed = []
        created = []
        try:
            for rel, target in stale.items():
                parts = parts_by_rel[rel]
                if _remove_managed_link(home, home_fd, parts, target):
                    removed.append((parts, target))

            for rel, target in desired.items():
                if rel in overrides:
                    continue
                parts = parts_by_rel[rel]
                parent_fd = _open_dir_chain(home_fd, parts[:-1], create=True)
                try:
                    name = parts[-1]
                    current = _read_slot(parent_fd, name)
                    if current is None:
                        try:
                            os.symlink(target, name, dir_fd=parent_fd)
                            created.append((parts, target))
                            continue
                        except FileExistsError:
                            # A guest saved a replacement during creation.
                            current = _read_slot(parent_fd, name)
                    if current == target and previous.get(rel) == target:
                        continue
                    if rel in PREFERENCE_LINKS:
                        raise BoxError(f"agent-policy link conflict in box HOME: {rel}: changed during sync")
                    overrides.add(rel)
                finally:
                    os.close(parent_fd)
            managed = sorted(policy_paths - overrides)
            guest_links = pinned | {rel: target for rel, target in guest_links.items() if rel not in overrides}
            if save is not None:
                save(managed, guest_links)
        except BaseException as error:
            failures = []
            for parts, target in reversed(created):
                try:
                    _remove_managed_link(home, home_fd, parts, target)
                except BoxError as failure:
                    failures.append(str(failure))
                except OSError as failure:
                    failures.append(f"{'/'.join(parts)} ({failure})")
            for parts, target in reversed(removed):
                try:
                    parent_fd = _open_dir_chain(home_fd, parts[:-1], create=True)
                    try:
                        os.symlink(target, parts[-1], dir_fd=parent_fd)
                    except FileExistsError:
                        pass  # Preserve a concurrent guest save.
                    finally:
                        os.close(parent_fd)
                except (BoxError, OSError) as failure:
                    failures.append(f"{'/'.join(parts)}: cannot restore link ({failure})")
            if failures:
                raise BoxError(f"{error}; rollback incomplete; check before retrying: "
                               + "; ".join(failures)) from error
            raise
    finally:
        os.close(home_fd)

    return managed, guest_links, sorted(overrides)
