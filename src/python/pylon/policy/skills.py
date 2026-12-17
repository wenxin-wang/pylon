"""Install global agent skills and the human's preferences for every tool.

Global skills come from one or more source repos. Each source has a checkout
that only tracks approved main updates, outside the working repos, so switching
branches in a working copy never changes what agents read. Each tool's skill
directory gets one symlink per skill, pointing into a checkout's skills/<name>.

The preferences come from the policy repo; each tool's global instruction
file is a symlink to its preferences.md.

A skill that needs hooks declares them in its hooks.json; they are merged
into Claude Code's user settings, every variant of them. Codex is not served
yet.

Skills used by one workshop only live in that repo's .claude/skills/, with
.agents/skills symlinked to it. Tools read the checked-out branch directly;
these skills are not installed globally.
"""

from contextlib import contextmanager
import fcntl
import json
import os
import re
import shutil
import subprocess
import tempfile
import time
from pathlib import Path

from pylon.policy import box_policy, source_approval

CHECKOUTS = Path.home() / ".local/share/agent-policies"
# Source name -> remote. The checkout is CHECKOUTS / name.
SOURCES = {"agent-policy": "https://github.com/wenxin-wang/agent-policy.git"}
POLICY = "agent-policy"
# Claude Code, Codex and Qoder CLI read personal skills from these directories.
TOOL_DIRS = [Path.home() / ".claude/skills", Path.home() / ".agents/skills",
             Path.home() / ".qoder/skills"]
# Claude Code, Codex, OpenCode, Google Antigravity and Qoder CLI load these
# global instruction files.
GLOBAL_FILES = [Path.home() / ".claude/CLAUDE.md", Path.home() / ".codex/AGENTS.md",
                Path.home() / ".config/opencode/AGENTS.md",
                Path.home() / ".gemini/AGENTS.md",
                Path.home() / ".qoder/AGENTS.md"]
# Claude Code reads user hooks from this file only. The human keeps variants
# of it as settings.json.* and links settings.json to one of them.
CLAUDE_SETTINGS = Path.home() / ".claude/settings.json"
# A settings file is copied here before its hooks change.
BACKUPS = Path.home() / ".local/state/pylon/settings-backup"
# A skill's hooks, in the shape of the settings' "hooks": event -> groups.
# Codex's hooks.json has the same shape under its "hooks" key.
HOOKS_FILE = "hooks.json"
# Hook commands run code through this tool dir, which both tools have, so a
# skill's hooks need not change when Codex is served too.
HOOK_DIR = TOOL_DIRS[1]
# A hook command that runs code from ~/.agents/skills/<name>/ belongs to that skill.
HOOK_OWNER = re.compile(r"~/\.agents/skills/([^/\s]+)/")


class Error(Exception):
    pass


def git(checkout, *args, git_bin="git"):
    result = subprocess.run([git_bin, "-C", str(checkout), *args],
                            capture_output=True, text=True)
    if result.returncode != 0:
        raise Error(f"git {' '.join(args)}: {result.stderr.strip()}")
    return result.stdout.strip()


def check_candidate(checkout, remote, before, after, approve, other_checkouts, source_name):
    try:
        approve(remote, before, after)
    except source_approval.Error as error:
        raise Error(f"{checkout}: source approval failed: {error}") from None
    try:
        found = [(source_name, box_policy.from_git(checkout, after, source=source_name))]
        for other in other_checkouts:
            if other.exists():
                require_clean_main(other)
                found.append((other.name, box_policy.from_git(
                    other, git(other, "rev-parse", "HEAD"), source=other.name)))
        box_policy.combine(found)
    except box_policy.Error as error:
        raise Error(f"box policy format check failed: {error}") from None


def require_clean_main(checkout, *, git_bin="git"):
    if git(checkout, "branch", "--show-current", git_bin=git_bin) != "main":
        raise Error(f"{checkout} is not on main; fix it by hand")
    if git(checkout, "status", "--porcelain", "--untracked-files=all", git_bin=git_bin):
        raise Error(f"{checkout} has local changes; fix it by hand")


def update_checkout(checkout, remote, *, approve=source_approval.check, other_checkouts=()):
    """Verify the fixed fetched commit before checking it out or fast-forwarding.

    Existing clean main is the locally trusted baseline. A new checkout needs
    approval evidence all the way back to branch creation (the zero commit).
    """
    checkout.parent.mkdir(parents=True, exist_ok=True)
    with (checkout.parent / f".{checkout.name}.update.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if not checkout.exists():
            with tempfile.TemporaryDirectory(prefix=f".{checkout.name}-", dir=checkout.parent) as tmp:
                staging = Path(tmp) / "source"
                result = subprocess.run(
                    ["git", "clone", "--no-checkout", "--single-branch", "--branch", "main",
                     remote, str(staging)], capture_output=True, text=True)
                if result.returncode != 0:
                    raise Error(f"git clone: {result.stderr.strip()}")
                after = git(staging, "rev-parse", "HEAD")
                check_candidate(staging, remote, "0" * len(after), after, approve,
                                other_checkouts, checkout.name)
                git(staging, "reset", "--hard", after)
                staging.rename(checkout)
            return
        require_clean_main(checkout)
        if git(checkout, "remote", "get-url", "--all", "origin") != remote:
            raise Error(f"{checkout}: origin differs from the configured source; fix it by hand")
        before = git(checkout, "rev-parse", "HEAD")
        git(checkout, "fetch", "--no-tags", "origin", "+refs/heads/main:refs/remotes/origin/main")
        after = git(checkout, "rev-parse", "refs/remotes/origin/main")
        # A force push may be approved by the human, but never silently resets
        # this checkout. A divergent source needs manual recovery.
        try:
            git(checkout, "merge-base", "--is-ancestor", before, after)
        except Error:
            raise Error(f"{checkout}: fetched main is not a fast-forward; "
                        "kept the installed version") from None
        check_candidate(checkout, remote, before, after, approve, other_checkouts, checkout.name)
        require_clean_main(checkout)
        if git(checkout, "rev-parse", "HEAD") != before:
            raise Error(f"{checkout}: main changed during approval; retry")
        git(checkout, "merge", "--ff-only", after)


@contextmanager
def sources_lock(root, *, write=False):
    """Keep the set of accepted revisions stable across snapshot and mount operations."""
    root.mkdir(parents=True, exist_ok=True)
    with (root / ".update.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX if write else fcntl.LOCK_SH)
        yield


def update_sources(root, sources):
    """Serialize source updates so duplicate box checks see other installed sources."""
    with sources_lock(root, write=True):
        checkouts = [root / name for name in sources]
        for name, remote in sources.items():
            checkout = root / name
            update_checkout(checkout, remote,
                            other_checkouts=[other for other in checkouts if other != checkout])


def skills_in(checkout):
    """Names of the skills on the checkout: skills/<name>/SKILL.md."""
    root = checkout / "skills"
    if not root.is_dir():
        return []
    return sorted(d.name for d in root.iterdir() if (d / "SKILL.md").is_file())


def ours(link, checkouts):
    """Whether link is a symlink into one of the checkouts' skills/."""
    if not link.is_symlink():
        return False
    target = Path(os.readlink(link))
    return any(target.parent == c / "skills" for c in checkouts)


def link_skills(checkouts, tool_dirs):
    """Link every skill into every tool dir; drop our links to removed skills.

    Returns the problems found. A name offered by two sources is linked from
    neither; a name already taken by something that is not ours is left alone.
    """
    problems = []
    sources = {}
    for checkout in checkouts:
        for name in skills_in(checkout):
            sources.setdefault(name, []).append(checkout)
    wanted = {}
    for name, found in sorted(sources.items()):
        if len(found) > 1:
            places = ", ".join(str(c) for c in found)
            problems.append(f"skill {name} is in several sources ({places}); skipped")
        else:
            wanted[name] = found[0] / "skills" / name
    for tool_dir in tool_dirs:
        tool_dir.mkdir(parents=True, exist_ok=True)
        for link in tool_dir.iterdir():
            if ours(link, checkouts) and link.name not in wanted:
                link.unlink()
        for name, target in wanted.items():
            link = tool_dir / name
            if ours(link, checkouts):
                link.unlink()
            elif link.exists() or link.is_symlink():
                problems.append(f"{link} exists and is not ours; skipped")
                continue
            link.symlink_to(target)
    return problems


def link_preferences(checkout, files):
    """Link every global instruction file to the checkout's preferences.md.

    Without preferences.md, our links are removed. Returns the problems found;
    a file that is not our link is left alone and reported.
    """
    problems = []
    target = checkout / "preferences.md"
    for link in files:
        if link.is_symlink() and Path(os.readlink(link)) == target:
            if not target.is_file():
                link.unlink()
            continue
        if not target.is_file():
            continue
        if link.exists() or link.is_symlink():
            problems.append(f"{link} exists and is not ours; skipped")
            continue
        link.parent.mkdir(parents=True, exist_ok=True)
        link.symlink_to(target)
    return problems


def remove_preferences(checkout, files):
    target = checkout / "preferences.md"
    for link in files:
        if link.is_symlink() and Path(os.readlink(link)) == target:
            link.unlink()


def remove_links(checkouts, tool_dirs):
    """Remove every skill link of ours; the checkouts are kept."""
    for tool_dir in tool_dirs:
        if not tool_dir.is_dir():
            continue
        for link in tool_dir.iterdir():
            if ours(link, checkouts):
                link.unlink()


def checkout_status(checkout):
    if checkout.exists():
        return f"{checkout}: {git(checkout, 'log', '-1', '--oneline')}"
    return f"{checkout}: missing"


def status(checkouts, tool_dirs):
    lines = [checkout_status(c) for c in checkouts]
    for tool_dir in tool_dirs:
        links = [p.name for p in sorted(tool_dir.iterdir())
                 if ours(p, checkouts)] if tool_dir.is_dir() else []
        lines.append(f"{tool_dir}: {' '.join(links) or '(none)'}")
    return lines


def preferences_status(checkout, files):
    lines = []
    target = checkout / "preferences.md"
    for link in files:
        if link.is_symlink() and Path(os.readlink(link)) == target:
            state = "linked"
        elif link.exists() or link.is_symlink():
            state = "not ours"
        else:
            state = "(none)"
        lines.append(f"{link}: {state}")
    return lines


def hook_owner(handler):
    """The skill whose code a hook handler runs, or None."""
    match = HOOK_OWNER.search(str(handler.get("command", "")))
    return match.group(1) if match else None


def skill_hooks(checkouts, skill_dir):
    """The hooks declared by each skill linked into skill_dir, and problems.

    A skill may only declare hooks that run its own code.
    """
    wanted, problems = {}, []
    if not skill_dir.is_dir():
        return wanted, problems
    for link in sorted(skill_dir.iterdir()):
        path = link / HOOKS_FILE
        if not ours(link, checkouts) or not path.is_file():
            continue
        try:
            hooks = json.loads(path.read_text())
            handlers = [h for groups in hooks.values() for g in groups
                        for h in g["hooks"]]
            valid = all(hook_owner(h) == link.name for h in handlers)
        except (ValueError, AttributeError, KeyError, TypeError):
            valid = False
        if valid:
            wanted[link.name] = hooks
        else:
            problems.append(f"{path} is not valid or runs code outside "
                            f"~/.agents/skills/{link.name}/; skipped")
    return wanted, problems


def merge_hooks(settings, wanted, mine):
    """settings with the hooks mine() claims dropped and wanted appended."""
    hooks = {}
    for event, groups in settings.get("hooks", {}).items():
        kept = []
        for group in groups:
            handlers = [h for h in group.get("hooks", []) if not mine(h)]
            if handlers or not group.get("hooks"):
                kept.append({**group, "hooks": handlers})
        if kept or not groups:
            hooks[event] = kept
    for declared in wanted.values():
        for event, groups in declared.items():
            hooks.setdefault(event, []).extend(groups)
    result = dict(settings)
    if hooks:
        result["hooks"] = hooks
    else:
        result.pop("hooks", None)
    return result


def settings_files(settings):
    """The real files behind settings and its variants, and problems.

    A file reached through a dangling link is reported, not created.
    """
    files, problems = [], []
    for path in [settings] + sorted(settings.parent.glob(settings.name + ".*")):
        if path.is_symlink() and not path.exists():
            problems.append(f"{path} is a dangling link; skipped")
            continue
        real = path.resolve()
        if real not in files:
            files.append(real)
    return files, problems


def write_settings(path, data, backup_dir):
    """Copy path into backup_dir, then replace it in one step."""
    if path.exists():
        backup = backup_dir / path.relative_to("/")
        if not backup.exists():
            backup_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
            backup.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(path, backup)
    tmp = path.with_name(f".{path.name}.pylon-tmp")
    try:
        # Created 0600: it holds the settings' env before it gets path's mode.
        tmp.unlink(missing_ok=True)
        fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
        with open(fd, "w") as f:
            f.write(json.dumps(data, indent=2, ensure_ascii=False) + "\n")
        if path.exists():
            shutil.copymode(path, tmp)
        os.replace(tmp, path)
    finally:
        if tmp.exists():
            tmp.unlink()


def sync_hooks(wanted, checkouts, skill_dir, settings, backups):
    """Make every settings file hold exactly the wanted skill hooks.

    A hook is ours when it runs code under ~/.agents/skills/<name>/ and <name>
    is our link or gone; other hooks and settings are left alone. Returns the
    problems found; a file that can't be read or written is skipped.
    """
    def mine(handler):
        name = hook_owner(handler)
        if name is None:
            return False
        entry = skill_dir / name
        return ours(entry, checkouts) or not (entry.exists() or entry.is_symlink())

    files, problems = settings_files(settings)
    backup_dir = backups / time.strftime("%Y%m%d-%H%M%S")
    for path in files:
        try:
            old = json.loads(path.read_text()) if path.exists() else {}
            new = merge_hooks(old, wanted, mine)
        except (ValueError, AttributeError, TypeError) as e:
            problems.append(f"{path}: cannot read its hooks ({e}); skipped")
            continue
        if new == old:
            continue
        try:
            write_settings(path, new, backup_dir)
        except OSError as e:
            snippet = json.dumps({"hooks": new.get("hooks", {})}, indent=2)
            problems.append(f"{path}: cannot write ({e}); its hooks should be:\n"
                            f"{snippet}")
    return problems


def hooks_status(checkouts, skill_dir, settings):
    lines = []
    files, _ = settings_files(settings)
    for path in files:
        try:
            data = json.loads(path.read_text()) if path.exists() else {}
            names = sorted({hook_owner(h) for groups in data.get("hooks", {}).values()
                            for g in groups for h in g.get("hooks", [])} - {None})
            state = " ".join(names) or "(none)"
        except (ValueError, AttributeError, TypeError, OSError):
            state = "cannot read"
        lines.append(f"{path}: hooks {state}")
    return lines
