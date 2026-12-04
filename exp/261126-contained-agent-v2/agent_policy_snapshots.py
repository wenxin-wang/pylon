"""Fixed-selection agent policy publishing experiment; no source approval checks."""

from contextlib import contextmanager
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import uuid


# Keep persisted paths compatible with HOME links created by the earlier prototype.
MOUNT = Path("/run/box-instructions")


def copy_skill(source, target):
    """Keep internal links; refuse dependencies outside the selected skill."""
    source = source.resolve(strict=True)
    if not (source / "SKILL.md").is_file():
        raise ValueError(f"SKILL.md missing: {source}")

    def copy(directory, destination):
        destination.mkdir()
        for entry in sorted(directory.iterdir()):
            if entry.name in (".git", "__pycache__"):
                continue
            output = destination / entry.name
            if entry.is_symlink():
                resolved = entry.resolve(strict=True)
                if not resolved.is_relative_to(source):
                    raise ValueError(f"skill link leaves selected directory: {entry}")
                output.symlink_to(os.path.relpath(resolved, entry.parent))
            elif entry.is_dir():
                copy(entry, output)
            elif entry.is_file():
                shutil.copyfile(entry, output)
                output.chmod(entry.stat().st_mode & 0o777)
            else:
                raise ValueError(f"skill contains a special file: {entry}")
    copy(source, target)


def selected_skills(skills):
    selected = {}
    for name, source in skills:
        if not re.fullmatch(r"[a-z0-9][a-z0-9_-]*", name) or name in selected:
            raise ValueError(f"invalid or duplicate skill name: {name}")
        selected[name] = Path(source)
    return selected


def entries(names, preferences):
    links = {}
    for name in names:
        for directory in (".agents/skills", ".claude/skills"):
            links[f"{directory}/{name}"] = str(MOUNT / "current/skills" / name)
    if preferences:
        for path in (".codex/AGENTS.md", ".claude/CLAUDE.md"):
            links[path] = str(MOUNT / "current/preferences.md")
    return links


@contextmanager
def locked(path):
    # Refuse a missing control file; a retry must not silently invent a new lock.
    with path.open("r+") as stream:
        fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        yield


def build(policy, skills, preferences, revision):
    """Only complete snapshots become candidates for current."""
    generation = uuid.uuid4().hex
    versions = policy / "versions"
    # The stable agent policy directory is already mounted into running entries.
    # Build beside it so even enumeration cannot expose a half-copied snapshot.
    staging = policy.parent / f".instruction-building-{generation}"
    staging.mkdir()
    try:
        (staging / "skills").mkdir()
        for name, source in skills.items():
            copy_skill(source, staging / "skills" / name)
        if preferences is not None:
            if not preferences.is_file():
                raise ValueError("preferences must be a regular file")
            shutil.copyfile(preferences, staging / "preferences.md")
        files = {}
        for path in sorted(staging.rglob("*")):
            key = str(path.relative_to(staging))
            if path.is_symlink():
                if not path.resolve(strict=True).is_relative_to(staging):
                    raise ValueError(f"exported link leaves snapshot: {key}")
                files[key] = {"link": os.readlink(path)}
            elif path.is_file():
                files[key] = {"sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                              "mode": path.stat().st_mode & 0o777}
        # Revision is a caller-supplied provenance label, never approval evidence.
        (staging / "manifest.json").write_text(json.dumps({"format": 1,
            "generation": generation, "source_revision": revision, "files": files},
            sort_keys=True, indent=2) + "\n")
        staging.rename(versions / generation)
    except BaseException:
        shutil.rmtree(staging)
        raise
    return generation


def select(policy, generation):
    temporary = policy / f".current-{uuid.uuid4().hex}"
    try:
        temporary.symlink_to(f"versions/{generation}")
        os.replace(temporary, policy / "current")
    finally:
        temporary.unlink(missing_ok=True)


def initialize(state, skills, preferences, revision):
    policy = state / "instructions"
    (policy / "versions").mkdir(parents=True)
    (state / "instructions.lock").touch(mode=0o600)
    generation = build(policy, skills, preferences, revision)
    home = state / "home"
    for directory in (".agents/skills", ".claude/skills"):
        (home / directory).mkdir(mode=0o700)
    for path, target in entries(skills, preferences is not None).items():
        (home / path).symlink_to(target)
    select(policy, generation)


def metadata(state):
    if state.stat().st_uid != os.getuid() or state.stat().st_mode & 0o077:
        raise ValueError("expected this user's private fixture directory")
    data = json.loads((state / "fixture.json").read_text())
    if data["format"] != 3:
        raise ValueError("snapshot operations require a new init --agent-policy-snapshots state; existing data is preserved")
    return data


def current_generation(policy):
    target = os.readlink(policy / "current")
    if not re.fullmatch(r"versions/[0-9a-f]{32}", target):
        raise ValueError("unexpected current snapshot target")
    if not (policy / target).is_dir():
        raise ValueError("current snapshot is missing")
    return Path(target).name


def publish(state, skills, preferences, revision):
    data = metadata(state)
    selected = selected_skills(skills)
    if sorted(selected) != data["skills"] or (preferences is not None) != data["preferences"]:
        raise ValueError("this experiment fixes the export selection; adding or revoking exports is not implemented")
    with locked(state / "instructions.lock"):
        home = state / "home"
        for directory in (".agents", ".agents/skills", ".claude", ".claude/skills", ".codex"):
            path = home / directory
            if path.is_symlink() or not path.is_dir():
                raise ValueError(f"local directory conflicts with managed entry: {directory}")
        for path, target in entries(selected, preferences is not None).items():
            entry = home / path
            if not entry.is_symlink() or os.readlink(entry) != target:
                raise ValueError(f"local entry conflicts with managed link: {path}")
        current_generation(state / "instructions")
        generation = build(state / "instructions", selected, preferences, revision)
        select(state / "instructions", generation)
        return generation


def prune(state):
    metadata(state)
    # home_init.enter holds entry.lock throughout the process lifetime. Its users
    # must also wait for their child processes before leaving that entry.
    with locked(state / "entry.lock"), locked(state / "instructions.lock"):
        current = current_generation(state / "instructions")
        removed = []
        for path in sorted((state / "instructions/versions").iterdir()):
            if path.name == current:
                continue
            if not re.fullmatch(r"[0-9a-f]{32}", path.name) or path.is_symlink():
                raise ValueError(f"unexpected snapshot entry: {path.name}")
            shutil.rmtree(path)
            removed.append(path.name)
        for path in sorted(state.glob(".instruction-building-*")):
            if not re.fullmatch(r"\.instruction-building-[0-9a-f]{32}", path.name) or path.is_symlink():
                raise ValueError(f"unexpected staging entry: {path.name}")
            shutil.rmtree(path)
            removed.append(path.name)
        for path in sorted((state / "instructions").glob(".current-*")):
            if not re.fullmatch(r"\.current-[0-9a-f]{32}", path.name) or not path.is_symlink():
                raise ValueError(f"unexpected temporary current entry: {path.name}")
            path.unlink()
            removed.append(path.name)
        return removed
