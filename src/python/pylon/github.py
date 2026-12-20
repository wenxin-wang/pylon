"""Owner-operated protection for personal public repositories on github.com."""

import base64
import json
import re
import subprocess
from urllib.parse import quote


class Error(Exception):
    pass


def api(path, method="GET", body=None, *, pages=False):
    """Keep authentication in gh. Do not echo command output on failure."""
    command = ["gh", "api", "--hostname", "github.com", "--method", method,
               "--header", "X-GitHub-Api-Version: 2026-03-10", path]
    if body is not None:
        command.extend(["--input", "-"])
    if pages:
        command.extend(["--paginate", "--slurp"])
    try:
        result = subprocess.run(command, input=json.dumps(body) if body is not None else None,
                                text=True, capture_output=True, timeout=90, check=True)
        data = json.loads(result.stdout)
    except (OSError, ValueError, subprocess.SubprocessError):
        raise Error(f"{method} {path} failed. Check gh login, permissions and GitHub state.") from None
    if pages and isinstance(data, list) and data and all(isinstance(p, list) for p in data):
        return [item for page in data for item in page]
    if not pages and isinstance(data, dict):
        return data
    raise Error(f"unexpected GitHub response for {path}")


def rulesets(owner_id):
    # The owner can bypass the update restriction only while merging a PR.
    # Put review requirements in a separate ruleset that nobody can bypass.
    common = {
        "target": "branch",
        "enforcement": "active",
        "conditions": {"ref_name": {"include": ["~DEFAULT_BRANCH"], "exclude": []}},
    }
    updates = {
        **common,
        "name": "pylon-owner-merge",
        "bypass_actors": [
            {"actor_type": "User", "actor_id": owner_id, "bypass_mode": "pull_request"},
        ],
        "rules": [
            {"type": "update", "parameters": {"update_allows_fetch_and_merge": False}},
            {"type": "deletion"},
            {"type": "non_fast_forward"},
        ],
    }
    review = {
        **common,
        "name": "pylon-owner-review",
        "bypass_actors": [],
        "rules": [
            {"type": "pull_request", "parameters": {
                "required_approving_review_count": 1,
                "require_code_owner_review": True,
                "dismiss_stale_reviews_on_push": True,
                # The owner may write the commits and ask the App to open the PR.
                "require_last_push_approval": False,
                "required_review_thread_resolution": False,
            }},
        ],
    }
    return updates, review


def verify_ruleset(actual, expected, *, fork):
    # GitHub adds IDs, links and optional defaults. It can hide bypass_actors
    # from read-only callers. Missing evidence must not count as an empty list.
    name = expected["name"]
    for key in ("target", "enforcement", "conditions", "bypass_actors", "name"):
        if actual.get(key) != expected[key]:
            raise Error(f"{name}: {key} differs or is unavailable. Inspect it as owner.")
    rules = {rule["type"]: rule for rule in actual["rules"]}
    if len(rules) != len(actual["rules"]) or rules.keys() != {r["type"] for r in expected["rules"]}:
        raise Error(f"{name}: unexpected, missing or duplicate rules")
    for rule in expected["rules"]:
        kind = rule["type"]
        current = rules[kind]
        # GitHub can return a bare update rule on a non-fork. There is no
        # upstream to sync in that case. Never infer this for a fork.
        if kind == "update" and fork is False and "parameters" not in current:
            continue
        params = current.get("parameters", {})
        if not isinstance(params, dict):
            raise Error(f"{name}: invalid {kind} parameters")
        for key, value in rule.get("parameters", {}).items():
            if type(params.get(key)) is not type(value) or params[key] != value:
                raise Error(f"{name}: {kind}.{key} differs or is unavailable")


def installed(repo, expected, *, fork):
    found = {}
    names = {item["name"] for item in expected}
    for item in api(f"{repo}/rulesets?per_page=100", pages=True):
        name = item["name"]
        if name not in names:
            print(f"  other ruleset left unchanged: {name!r}")
            continue
        if name in found:
            raise Error(f"duplicate ruleset {name}")
        found[name] = api(f"{repo}/rulesets/{item['id']}")
    for spec in expected:
        name = spec["name"]
        if name in found:
            verify_ruleset(found[name], spec, fork=fork)
    return found


def has_codeowners(repo, branch, login):
    # The contents API can follow a symlink, while GitHub ignores a symlink
    # used as CODEOWNERS. Check each tree entry at the same branch commit.
    head = api(f"{repo}/branches/{quote(branch, safe='')}")
    sha = head["commit"]["commit"]["tree"]["sha"]
    for name, kind in ((".github", "tree"), ("CODEOWNERS", "blob")):
        tree = api(f"{repo}/git/trees/{sha}")
        if tree["truncated"] is not False:
            raise Error("incomplete Git tree")
        entry = next((e for e in tree["tree"] if e["path"] == name), None)
        if not entry or entry["type"] != kind or entry["mode"] == "120000":
            return False
        sha = entry["sha"]
    blob = api(f"{repo}/git/blobs/{sha}")
    if blob["encoding"] != "base64":
        raise Error("cannot read CODEOWNERS")
    line = f"* @{login}".lower().encode()
    return base64.b64decode(blob["content"]).lower() in (line, line + b"\n", line + b"\r\n")


def prerequisites(repo, branch, owner):
    problems = []
    if not has_codeowners(repo, branch, owner["login"]):
        problems.append(f"merge a PR setting .github/CODEOWNERS to '* @{owner['login']}'")
    pulls = api(f"{repo}/pulls?state=open&base={quote(branch, safe='')}&per_page=100", pages=True)
    for pr in pulls:
        if pr["user"]["id"] == owner["id"]:
            problems.append(f"owner cannot approve own PR: {pr['html_url']}")
    return problems


def valid_name(name):
    if not re.fullmatch(r"[A-Za-z0-9_.-]{1,100}", name) or name in (".", ".."):
        raise Error("invalid repository name")


def identity():
    user = api("user")
    if user["type"] != "User" or type(user["id"]) is not int:
        raise Error("use the owner's personal gh login")
    return user


def install(repo, spec, *, fork):
    created = api(f"{repo}/rulesets", "POST", spec)
    # Never proceed to the next stage on just a successful POST.
    verify_ruleset(api(f"{repo}/rulesets/{created['id']}"), spec, fork=fork)


def check(full_name, *, apply=False):
    login, sep, name = full_name.partition("/")
    if not sep or not re.fullmatch(r"[A-Za-z0-9-]+", login):
        raise Error("expected OWNER/REPO")
    valid_name(name)
    repo = f"repos/{full_name}"
    info = api(repo)
    owner = info["owner"]
    if (info["full_name"].casefold() != full_name.casefold()
            or owner["type"] != "User" or info["visibility"] != "public"):
        raise Error("expected a personal public repository at this exact path")
    if apply:
        if (info["archived"] or identity()["id"] != owner["id"]
                or info["permissions"]["admin"] is not True):
            raise Error("protect requires the owner of an unarchived repository")
        if type(info.get("allow_auto_merge")) is not bool:
            raise Error("cannot inspect auto-merge setting")
    updates, review = rulesets(owner["id"])
    fork = info.get("fork")
    found = installed(repo, [updates, review], fork=fork)
    if apply:
        # Do not change settings on an empty repository. Read the current tree
        # again after restricting updates, before enabling mandatory review.
        api(f"{repo}/branches/{quote(info['default_branch'], safe='')}")
        if info["allow_auto_merge"]:
            api(repo, "PATCH", {"allow_auto_merge": False})
        if updates["name"] not in found:
            install(repo, updates, fork=fork)
        if api(repo).get("allow_auto_merge") is not False:
            raise Error("could not confirm auto-merge is disabled")

    problems = prerequisites(repo, info["default_branch"], owner)
    if apply:
        if not problems and review["name"] not in found:
            install(repo, review, fork=fork)
        return check(full_name)

    if info.get("allow_auto_merge") is not False:
        problems.append("auto-merge enabled or unavailable")
    for spec in (updates, review):
        if spec["name"] not in found:
            problems.append(f"missing {spec['name']}")
    return problems
