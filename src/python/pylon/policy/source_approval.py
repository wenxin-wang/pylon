"""Verify who changed a configured personal GitHub repository's main branch.

Commit authors are not approval evidence. Use the unfiltered, newest-first
repository activity stream, requiring an unbroken before/after chain from the
fetched commit back to the installed commit. gh owns authentication; credentials
and upstream error bodies are never included in our errors.
"""

import json
import re
import subprocess

OID = re.compile(r"(?:[0-9a-f]{40}|[0-9a-f]{64})")
REMOTE = re.compile(
    r"https://github\.com/([A-Za-z0-9-]+)/([A-Za-z0-9_.-]+)\.git")
ACTIVITY_TYPES = {
    "push", "force_push", "branch_creation", "branch_deletion",
    "pr_merge", "merge_queue_merge",
}


class Error(Exception):
    pass


def verify(activities, before, after, owner):
    """Check consecutive activities, never searching past a gap or bad actor.

    Changes newer than the fixed fetched commit are ignored. After finding that
    commit, every record must continue the chain, including force pushes and
    branch deletion/recreation. A missing/expired chain is a rejection.
    """
    if (not isinstance(before, str) or not OID.fullmatch(before)
            or not isinstance(after, str) or not OID.fullmatch(after)
            or len(before) != len(after) or after == "0" * len(after)):
        raise Error("invalid source commit")
    if before == after:
        return
    expected, started, seen = after, False, set()
    for activity in activities:
        if not isinstance(activity, dict) or activity.get("ref") != "refs/heads/main":
            raise Error("invalid main activity")
        old, new = activity.get("before"), activity.get("after")
        if (not isinstance(old, str) or not OID.fullmatch(old)
                or not isinstance(new, str) or not OID.fullmatch(new)
                or len(old) != len(after) or len(new) != len(after)):
            raise Error("invalid activity commits")
        if not started and new != after:
            continue
        started = True
        identity = activity.get("id")
        if type(identity) is not int or identity in seen:
            raise Error("invalid or repeated activity")
        seen.add(identity)
        if new != expected:
            raise Error("main activity chain has a gap")
        actor = activity.get("actor")
        if (not isinstance(actor, dict) or actor.get("type") != "User"
                or not isinstance(actor.get("login"), str)
                or actor["login"].casefold() != owner.casefold()):
            raise Error("main changed by someone other than the source owner")
        kind = activity.get("activity_type")
        if not isinstance(kind, str) or kind not in ACTIVITY_TYPES:
            raise Error("unknown main activity type")
        expected = old
        if expected == before:
            return
    raise Error("main activity does not cover the installed-to-fetched range")


def check(remote, before, after, *, env=None):
    """Read all cursor pages without actor, time or activity-type filters."""
    match = REMOTE.fullmatch(remote)
    if not match:
        raise Error("approval requires a configured https://github.com/OWNER/REPO.git source")
    owner, repo = match.groups()
    if before == after:
        verify((), before, after, owner)
        return
    endpoint = (f"repos/{owner}/{repo}/activity"
                "?ref=refs%2Fheads%2Fmain&direction=desc&per_page=100")
    try:
        result = subprocess.run(
            ["gh", "api", "--hostname", "github.com", "--method", "GET",
             "--paginate", "--slurp", "--header", "Accept: application/vnd.github+json",
             "--header", "X-GitHub-Api-Version: 2022-11-28", endpoint],
            capture_output=True, text=True, timeout=60, env=env)
    except (OSError, subprocess.TimeoutExpired, UnicodeDecodeError):
        raise Error("cannot read GitHub activity; check gh authentication and connectivity") from None
    if result.returncode:
        hint = ("check GitHub App permissions" if env is not None else
                "check gh login and access to the desktop keyring/session bus")
        raise Error(f"cannot read GitHub activity; {hint}, rate limit and connectivity")
    try:
        pages = json.loads(result.stdout)
        if not isinstance(pages, list) or not all(isinstance(p, list) for p in pages):
            raise ValueError
    except ValueError:
        raise Error("invalid GitHub activity response") from None
    verify((activity for page in pages for activity in page), before, after, owner)
