"""Update the host pylon checkout and approved agent policy on a timer."""

from contextlib import contextmanager
from datetime import datetime
import fcntl
import math
import os
from pathlib import Path
import sys
import time

from pylon import box
from pylon.box.config import ensure_private_dir
from pylon.policy import skills

DEFAULT_INTERVAL = 300.0
PYLON_REMOTE = "https://github.com/wenxin-wang/pylon.git"


class Error(Exception):
    pass


def default_pylon_checkout(home=None):
    return (Path(home) if home is not None else Path.home()) / "src/pylon"


def default_lock_path(home=None):
    base = Path(home) if home is not None else Path.home()
    return box.Layout.state_base(base) / "pylon/auto-update.lock"


def _git(checkout, *args, git_bin="git"):
    try:
        return skills.git(checkout, *args, git_bin=git_bin)
    except skills.Error as error:
        raise Error(str(error)) from None


def update_pylon_checkout(checkout, remote=PYLON_REMOTE, *, git_bin="git"):
    """Fast-forward a clean pylon main checkout without touching profiles or services."""
    checkout = Path(checkout)
    if not checkout.is_dir():
        raise Error(f"pylon checkout not found: {checkout}")
    try:
        skills.require_clean_main(checkout, git_bin=git_bin)
    except skills.Error as error:
        raise Error(str(error)) from None
    origins = _git(checkout, "remote", "get-url", "--all", "origin", git_bin=git_bin).splitlines()
    if origins != [remote]:
        raise Error(f"{checkout}: origin differs from the configured source; fix it by hand")
    before = _git(checkout, "rev-parse", "HEAD", git_bin=git_bin)
    _git(checkout, "fetch", "--no-tags", "origin", "+refs/heads/main:refs/remotes/origin/main",
          git_bin=git_bin)
    after = _git(checkout, "rev-parse", "refs/remotes/origin/main", git_bin=git_bin)
    try:
        _git(checkout, "merge-base", "--is-ancestor", before, after, git_bin=git_bin)
    except Error:
        raise Error(f"{checkout}: fetched main is not a fast-forward; kept the current checkout") from None
    try:
        skills.require_clean_main(checkout, git_bin=git_bin)
    except skills.Error as error:
        raise Error(str(error)) from None
    if _git(checkout, "rev-parse", "HEAD", git_bin=git_bin) != before:
        raise Error(f"{checkout}: main changed during update; retry")
    if before != after:
        _git(checkout, "merge", "--ff-only", after, git_bin=git_bin)
    return {"before": before, "after": after, "changed": before != after}


def update_agent_policy():
    """Update installed agent-policy sources, host links/hooks and box links.

    Returns (messages, problems, sources_ok).  Host installation and box sync
    failures do not undo already accepted source updates.
    """
    checkouts = [skills.CHECKOUTS / name for name in skills.SOURCES]
    policy = skills.CHECKOUTS / skills.POLICY
    skill_dir = skills.HOOK_DIR
    hook_args = (checkouts, skill_dir, skills.CLAUDE_SETTINGS)
    messages = []
    problems = []
    sources_ok = False
    try:
        skills.update_sources(skills.CHECKOUTS, skills.SOURCES)
        sources_ok = True
        try:
            problems += skills.link_skills(checkouts, skills.TOOL_DIRS)
            problems += skills.link_preferences(policy, skills.GLOBAL_FILES)
            wanted, found = skills.skill_hooks(checkouts, skill_dir)
            problems += found
            problems += skills.sync_hooks(wanted, *hook_args, skills.BACKUPS)
        except (skills.Error, OSError, ValueError) as error:
            problems.append(f"host skills installation failed: {error}")
        # A skills-only installation needs no box runtime directory.
        state = box.Layout.state_base(Path.home()) / "pylon"
        if (state / "boxes").is_dir():
            try:
                layout = box.Layout.default()
                if layout.state_root != state:
                    raise box.BoxError("HOME does not match the box owner's state directory")
                for item in box.sync_policy(layout):
                    if item["status"] == "failed":
                        problems.append(f"{item['name']}: policy link sync failed: {item['error']}")
                    else:
                        messages.append(f"{item['name']}: policy links synced")
            except (box.BoxError, OSError, ValueError) as error:
                problems.append(f"box sync-policy failed: {error}")
    except (skills.Error, OSError) as error:
        problems.append(str(error))
    return messages, problems, sources_ok


def _head(checkout, git_bin="git"):
    if not Path(checkout).is_dir():
        return None
    try:
        return _git(checkout, "rev-parse", "HEAD", git_bin=git_bin)
    except (Error, OSError):
        return None


def update_once(*, pylon_checkout=None, pylon_remote=PYLON_REMOTE, git_bin="git"):
    checkout = Path(pylon_checkout) if pylon_checkout is not None else default_pylon_checkout()
    report = {
        "pylon": None,
        "agent_policy": None,
        "messages": [],
        "problems": [],
    }
    try:
        report["pylon"] = update_pylon_checkout(checkout, pylon_remote, git_bin=git_bin)
    except (Error, OSError) as error:
        report["pylon"] = {"error": str(error)}
        report["problems"].append(f"pylon: {error}")
    policy_checkout = skills.CHECKOUTS / skills.POLICY
    before = _head(policy_checkout, git_bin=git_bin)
    messages, problems, sources_ok = update_agent_policy()
    after = _head(policy_checkout, git_bin=git_bin)
    report["agent_policy"] = {
        "before": before,
        "after": after,
        "changed": before != after,
        "sources_ok": sources_ok,
    }
    report["messages"] = messages
    report["problems"] += [f"agent-policy: {problem}" for problem in problems]
    return report


def _short(commit):
    return commit[:7] if commit else "new"


def report_lines(report, *, include_unchanged=False):
    lines = []
    pylon = report["pylon"]
    if pylon and "error" not in pylon:
        if pylon["changed"]:
            lines.append(f"pylon: updated {_short(pylon['before'])}..{_short(pylon['after'])}")
        elif include_unchanged:
            lines.append(f"pylon: up to date ({_short(pylon['after'])})")

    policy = report["agent_policy"]
    if policy["changed"]:
        lines.append(
            f"agent-policy: updated {_short(policy['before'])}..{_short(policy['after'])}"
        )
    elif include_unchanged and policy["sources_ok"] and not report["problems"]:
        lines.append(f"agent-policy: up to date ({_short(policy['after'])})")
    if include_unchanged or policy["changed"]:
        lines += report["messages"]
    return lines, list(report["problems"])


@contextmanager
def update_lock(path):
    path = Path(path)
    try:
        ensure_private_dir(path.parent, os.getuid())
        fd = os.open(path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
    except box.BoxError as error:
        raise Error(str(error)) from None
    try:
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise Error(f"another auto-update is already running ({path})") from None
        os.fchmod(fd, 0o600)
        yield
    finally:
        os.close(fd)


def _log(lines, problems):
    stamp = datetime.now().astimezone().isoformat(timespec="seconds")
    for line in lines:
        print(f"{stamp} {line}", flush=True)
    for problem in problems:
        print(f"{stamp} {problem}", file=sys.stderr, flush=True)


def run_daemon(interval=DEFAULT_INTERVAL, *, pylon_checkout=None, pylon_remote=PYLON_REMOTE,
               sleep=None):
    if not isinstance(interval, (int, float)) or isinstance(interval, bool) \
            or not math.isfinite(interval) or interval <= 0:
        raise Error("interval must be a positive number of seconds")
    sleep = time.sleep if sleep is None else sleep
    while True:
        report = update_once(pylon_checkout=pylon_checkout, pylon_remote=pylon_remote)
        lines, problems = report_lines(report, include_unchanged=False)
        _log(lines, problems)
        sleep(interval)
