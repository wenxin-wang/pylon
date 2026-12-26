"""Update the host pylon checkout and approved agent policy on a timer."""

from contextlib import contextmanager
from datetime import datetime
import fcntl
from functools import partial
import math
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

from pylon import box
from pylon.box.config import ensure_private_dir, host_config_path, read_host_config, resolve_tool
from pylon.credentials.app import AppIssuer, AppSigner, GitHubAPI
from pylon.credentials.broker import CredentialError, Route
from pylon.policy import skills, source_approval

DEFAULT_INTERVAL = 300.0
GIT_TIMEOUT = 60.0
PYLON_REMOTE = "https://github.com/wenxin-wang/pylon.git"
GIT_ENV = skills.GIT_NONINTERACTIVE_ENV


class Error(Exception):
    pass


def default_pylon_checkout(home=None):
    base = Path(home) if home is not None else Path.home()
    return base / ".local/share/pylon/main"


def default_lock_path(home=None):
    base = Path(home) if home is not None else Path.home()
    return box.Layout.state_base(base) / "pylon/auto-update.lock"


def default_daemon_lock_path(home=None):
    base = Path(home) if home is not None else Path.home()
    return box.Layout.state_base(base) / "pylon/auto-update-daemon.lock"


def _git(checkout, *args, git_bin="git"):
    try:
        return skills.git(checkout, *args, git_bin=git_bin,
                          timeout=GIT_TIMEOUT, env=GIT_ENV)
    except skills.Error as error:
        raise Error(str(error)) from None


def _require_clean_main(checkout, git_bin):
    try:
        skills.require_clean_main(checkout, git_bin=git_bin,
                                  timeout=GIT_TIMEOUT, env=GIT_ENV)
    except skills.Error as error:
        raise Error(str(error)) from None


def _verify_managed_checkout(checkout, remote, git_bin):
    checkout = Path(checkout)
    try:
        skills.require_standalone_checkout(checkout, git_bin=git_bin,
                                           timeout=GIT_TIMEOUT, env=GIT_ENV)
    except skills.Error as error:
        raise Error(str(error)) from None
    origins = _git(checkout, "remote", "get-url", "--all", "origin",
                   git_bin=git_bin).splitlines()
    if origins != [remote]:
        raise Error(f"{checkout}: origin differs from the configured source; fix it by hand")
    try:
        skills.require_full_checkout(checkout, git_bin=git_bin,
                                     timeout=GIT_TIMEOUT, env=GIT_ENV)
        skills.require_clean_main(checkout, git_bin=git_bin,
                                  timeout=GIT_TIMEOUT, env=GIT_ENV)
        skills.reject_symbolic_remote_ref(checkout, git_bin=git_bin,
                                          timeout=GIT_TIMEOUT, env=GIT_ENV)
    except skills.Error as error:
        raise Error(str(error)) from None


def update_pylon_checkout(checkout, remote=PYLON_REMOTE, *, git_bin="git"):
    """Fast-forward a clean pylon main checkout without touching profiles or services."""
    checkout = Path(checkout)
    if checkout.is_symlink():
        raise Error(f"{checkout}: managed pylon checkout cannot be a symbolic link")
    if not checkout.exists():
        checkout.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(prefix=".pylon-main-", dir=checkout.parent) as tmp:
            staging = Path(tmp) / "checkout"
            run_env = skills.git_environment(GIT_ENV)
            try:
                skills.reject_remote_rewrites(remote, cwd=checkout.parent, git_bin=git_bin,
                                              timeout=GIT_TIMEOUT, env=GIT_ENV)
            except skills.Error as error:
                raise Error(str(error)) from None
            try:
                result = skills.run_process(
                    [git_bin, "clone", "--origin", "origin", "--single-branch",
                     "--branch", "main", remote, str(staging)], text=True,
                    timeout=GIT_TIMEOUT, env=run_env,
                )
            except subprocess.TimeoutExpired:
                raise Error("git clone: timed out") from None
            except UnicodeDecodeError:
                raise Error("git clone: output is not valid text") from None
            except OSError as error:
                raise Error(f"git clone: {error}") from None
            if result.returncode != 0:
                raise Error(f"git clone: {result.stderr.strip()}")
            _verify_managed_checkout(staging, remote, git_bin)
            _head = _git(staging, "rev-parse", "HEAD", git_bin=git_bin)
            if checkout.exists():
                raise Error(f"{checkout}: appeared during clone; retry")
            staging.rename(checkout)
            return {"before": None, "after": _head, "changed": True}
    _verify_managed_checkout(checkout, remote, git_bin)
    before = _git(checkout, "rev-parse", "HEAD", git_bin=git_bin)
    try:
        with skills.fetched_main(checkout, remote, git_bin=git_bin,
                                 timeout=GIT_TIMEOUT, env=GIT_ENV) as after:
            try:
                ancestor = skills.is_ancestor(checkout, before, after, git_bin=git_bin,
                                              timeout=GIT_TIMEOUT, env=GIT_ENV)
            except skills.Error as error:
                raise Error(f"{checkout}: cannot verify fast-forward: {error}") from None
            if not ancestor:
                raise Error(f"{checkout}: fetched main is not a fast-forward; "
                            "kept the current checkout") from None
            _require_clean_main(checkout, git_bin)
            if _git(checkout, "rev-parse", "HEAD", git_bin=git_bin) != before:
                raise Error(f"{checkout}: main changed during update; retry")
            if before != after:
                skills.fast_forward(checkout, before, after, git_bin=git_bin,
                                    timeout=GIT_TIMEOUT, env=GIT_ENV)
                if _git(checkout, "rev-parse", "HEAD", git_bin=git_bin) != after:
                    raise Error(f"{checkout}: fast-forward did not advance HEAD to {after}; "
                                "repair by hand")
            return {"before": before, "after": after, "changed": before != after}
    except skills.Error as error:
        raise Error(str(error)) from None

def sync_box_policy_links(layout, names=(), *, host_profile=None,
                          expected_revisions=None, git_timeout=None, git_env=None):
    messages = []
    problems = []
    for item in box.sync_policy(
        layout, names, host_profile=host_profile,
        expected_revisions=expected_revisions, git_timeout=git_timeout, git_env=git_env,
    ):
        if item["status"] == "failed":
            problems.append(f"{item['name']}: policy link sync failed: {item['error']}")
        else:
            messages.append(f"{item['name']}: policy links synced")
    return messages, problems


def _policy_tools():
    # A standalone skills installation may have no box profile or runtime.
    profile = box.Layout.state_base(Path.home()) / "pylon/profiles/box-host"
    try:
        profile.lstat()
    except FileNotFoundError:
        return "openssl", GIT_ENV
    # Pin one generation for signing, Git's credential helper and gh api.
    try:
        profile = Path(os.path.realpath(profile, strict=True))
    except OSError as error:
        raise skills.Error(f"cannot resolve box-host profile {profile}: {error.strerror}") from None
    if os.pathsep in str(profile):
        raise skills.Error("box-host profile path contains a PATH separator")
    try:
        openssl = resolve_tool("openssl", profile)
        resolve_tool("git", profile)
        resolve_tool("gh", profile)
    except box.BoxError as error:
        raise skills.Error(str(error)) from None
    return openssl, {**GIT_ENV, "PATH": str(profile / "bin")}


@contextmanager
def _policy_auth(app, problems, remote):
    """One short-lived credential for this source's clone/fetch and activity query."""
    match = source_approval.REMOTE.fullmatch(remote)
    if not match:
        raise skills.Error("GitHub App updates require an HTTPS GitHub source")
    route = Route("/".join(match.groups()), "policy-read", str(app.app_id),
                  (("contents", "read"),))
    openssl, git_env = _policy_tools()
    api = GitHubAPI()
    issue = AppIssuer(AppSigner(app.app_id, app.private_key, openssl=openssl), api=api)
    with tempfile.TemporaryDirectory(prefix="pylon-policy-") as home:
        try:
            credential = issue(route)
        except CredentialError as error:
            raise skills.Error(f"cannot obtain read-only GitHub App token: {error}") from None
        try:
            # Keep all personal gh/git configuration and credential stores out of
            # these children. Reset any checkout-local helpers before adding gh.
            keep = ("PATH", "SSL_CERT_FILE", "SSL_CERT_DIR", "GIT_SSL_CAINFO", "GIT_SSL_CAPATH",
                    "HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "NO_PROXY",
                    "http_proxy", "https_proxy", "all_proxy", "no_proxy")
            yield {
                **{key: os.environ[key] for key in keep if key in os.environ},
                **git_env, "HOME": home, "GH_CONFIG_DIR": home, "GH_PROMPT_DISABLED": "1",
                "GH_TOKEN": credential.token,
                "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull,
                "GIT_NO_REPLACE_OBJECTS": "1", "GIT_GRAFT_FILE": os.devnull,
                "GIT_CONFIG_COUNT": "4",
                "GIT_CONFIG_KEY_0": "credential.helper", "GIT_CONFIG_VALUE_0": "",
                "GIT_CONFIG_KEY_1": "credential.https://github.com.helper",
                "GIT_CONFIG_VALUE_1": "!gh auth git-credential",
                "GIT_CONFIG_KEY_2": "core.hooksPath", "GIT_CONFIG_VALUE_2": os.devnull,
                # A generic http.extraHeader reset loses to URL-specific headers.
                "GIT_CONFIG_KEY_3": f"http.{remote}.extraHeader", "GIT_CONFIG_VALUE_3": "",
            }
        finally:
            try:
                api.revoke(credential.token)
            except CredentialError as error:
                # The accepted checkout may already have advanced. Still distribute it.
                expiry = datetime.fromtimestamp(credential.expires_at).astimezone().isoformat()
                problems.append(f"GitHub App token revocation unconfirmed ({error}); "
                                f"expires at {expiry}")


def update_agent_policy(*, sanitize=False, require_app=False):
    """Update installed agent-policy sources, host links/hooks and box links.

    Returns (messages, problems, sources_ok).  Host installation and box sync
    failures do not undo already accepted source updates.  sanitize omits
    local hook configuration from errors intended for persistent logs.
    """
    checkouts = [skills.CHECKOUTS / name for name in skills.SOURCES]
    policy = skills.CHECKOUTS / skills.POLICY
    skill_dir = skills.HOOK_DIR
    hook_args = (checkouts, skill_dir, skills.CLAUDE_SETTINGS)
    messages = []
    problems = []
    sources_ok = False
    try:
        home = Path.home()
        try:
            app = read_host_config(host_config_path(home), home).github_app
        except (box.BoxError, OSError, ValueError) as error:
            # Only the fixed schema messages are safe in unattended logs.
            if isinstance(error, box.BoxError) and str(error).startswith("[github_app]"):
                raise skills.Error(f"invalid pylon host.toml: {error}") from None
            raise skills.Error("cannot read pylon host.toml; check path, permissions and syntax") from None
        if require_app and app is None:
            raise skills.Error("auto-update requires [github_app] in pylon host.toml")
        authenticate = partial(_policy_auth, app, problems) if app else None
        with skills.source_lock(skills.CHECKOUTS):
            approved = skills.update_sources(skills.CHECKOUTS, skills.SOURCES,
                                             timeout=GIT_TIMEOUT, env=GIT_ENV, lock=False,
                                             authenticate=authenticate)
            sources_ok = True
            try:
                with skills.host_install_lock():
                    for name, checkout in zip(skills.SOURCES, checkouts):
                        if name not in approved:
                            raise skills.Error(f"{checkout}: missing checkout")
                        skills.verify_checkout_identity(
                            checkout, approved[name], skills.SOURCES[name],
                            timeout=GIT_TIMEOUT, env=GIT_ENV,
                        )
                        skills.require_clean_main(
                            checkout, timeout=GIT_TIMEOUT, env=GIT_ENV, include_ignored=True,
                        )
                        skills.require_full_checkout(
                            checkout, timeout=GIT_TIMEOUT, env=GIT_ENV,
                        )
                    problems += skills.link_skills(checkouts, skills.TOOL_DIRS)
                    problems += skills.link_preferences(policy, skills.GLOBAL_FILES)
                    wanted, found = skills.skill_hooks(checkouts, skill_dir)
                    problems += found
                    problems += skills.sync_hooks(
                        wanted, *hook_args, skills.BACKUPS, include_details=not sanitize,
                    )
            except (skills.Error, OSError, ValueError) as error:
                problems.append(f"host skills installation failed: {error}")
        # A skills-only installation needs no box runtime directory.
        state = box.Layout.state_base(Path.home()) / "pylon"
        if (state / "boxes").is_dir():
            try:
                layout = box.Layout.default()
                if layout.state_root != state:
                    raise box.BoxError("HOME does not match the box owner's state directory")
                box_messages, box_problems = sync_box_policy_links(
                    layout, expected_revisions=approved,
                    git_timeout=GIT_TIMEOUT, git_env=GIT_ENV,
                )
                messages += box_messages
                problems += box_problems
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
    messages, problems, sources_ok = update_agent_policy(sanitize=True, require_app=True)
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
            if pylon["before"]:
                lines.append(f"pylon: updated {_short(pylon['before'])}..{_short(pylon['after'])}")
            else:
                lines.append(f"pylon: cloned {_short(pylon['after'])}")
        elif include_unchanged:
            lines.append(f"pylon: up to date ({_short(pylon['after'])})")

    policy = report["agent_policy"]
    if policy["changed"] and policy["sources_ok"]:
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


def run_cycle(*, pylon_checkout=None, pylon_remote=PYLON_REMOTE, lock_path=None):
    with update_lock(lock_path or default_lock_path()):
        return update_once(pylon_checkout=pylon_checkout, pylon_remote=pylon_remote)


def _log(lines, problems):
    stamp = datetime.now().astimezone().isoformat(timespec="seconds")
    for line in lines:
        print(f"{stamp} {line}", flush=True)
    for problem in problems:
        print(f"{stamp} {problem}", file=sys.stderr, flush=True)


def run_daemon(interval=DEFAULT_INTERVAL, *, pylon_checkout=None, pylon_remote=PYLON_REMOTE,
               sleep=None, monotonic=None, cycle=None, cycle_lock_path=None):
    if not isinstance(interval, (int, float)) or isinstance(interval, bool) \
            or not math.isfinite(interval) or interval <= 0:
        raise Error("interval must be a positive number of seconds")
    sleep = time.sleep if sleep is None else sleep
    monotonic = time.monotonic if monotonic is None else monotonic
    cycle = cycle or (
        lambda **kwargs: run_cycle(lock_path=cycle_lock_path, **kwargs)
    )
    next_run = monotonic()
    while True:
        try:
            report = cycle(pylon_checkout=pylon_checkout, pylon_remote=pylon_remote)
        except Exception as error:
            _log([], [f"auto-update cycle failed ({type(error).__name__}): {error}"])
        else:
            lines, problems = report_lines(report, include_unchanged=False)
            _log(lines, problems)
        next_run += interval
        now = monotonic()
        if next_run <= now:
            next_run += math.ceil((now - next_run) / interval) * interval
        delay = next_run - monotonic()
        if delay > 0:
            sleep(delay)
