"""Build shared read-only agent-policy snapshots and maintain per-box HOME links."""

import fcntl
import hashlib
import json
import os
import shutil
import uuid

from pylon.box.config import BoxError, POLICY_MOUNT
from pylon.policy import skills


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
        for rel in (".codex/AGENTS.md", ".claude/CLAUDE.md", ".config/opencode/AGENTS.md", ".gemini/AGENTS.md"):
            desired[rel] = pref_target

    for directory in (".agents/skills", ".claude/skills", ".codex", ".claude", ".config/opencode", ".gemini"):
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
