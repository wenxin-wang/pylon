"""Install global agent skills and the human's preferences for every tool.

Global skills come from one or more source repos. Each source has a checkout
that only tracks approved main updates, outside the working repos, so switching
branches in a working copy never changes what agents read. Each tool's skill
directory gets one symlink per skill, pointing into a checkout's skills/<name>.

The preferences come from the policy repo; each tool's global instruction
file is a symlink to its preferences.md.

A skill that needs hooks declares them in its hooks.json; they are merged
into Claude Code's user settings, every variant of them. Boxed Codex and
OpenCode have separate entry points in the read-only policy snapshot.

Skills used by one workshop only live in that repo's .claude/skills/, with
.agents/skills symlinked to it. Tools read the checked-out branch directly;
these skills are not installed globally.
"""

from contextlib import contextmanager, nullcontext
from dataclasses import dataclass
import fcntl
import json
import os
import re
import shutil
import signal
import stat
import subprocess
import tempfile
import time
import uuid
from pathlib import Path

from pylon.policy import box_policy, source_approval
from pylon.process import run_process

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
# Host Claude Code runs the command through this tool directory.
HOOK_DIR = TOOL_DIRS[1]
# A hook command that runs code from ~/.agents/skills/<name>/ belongs to that skill.
HOOK_OWNER = re.compile(r"~/\.agents/skills/([^/\s]+)/")
GIT_NONINTERACTIVE_ENV = {
    "GIT_TERMINAL_PROMPT": "0", "GIT_ASKPASS": "", "GCM_INTERACTIVE": "never",
}
GIT_REPO_ENV_VARS = (
    "GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE",
    "GIT_PREFIX", "GIT_CEILING_DIRECTORIES", "GIT_DISCOVERY_ACROSS_FILESYSTEM",
    "GIT_QUARANTINE_PATH", "GIT_SHALLOW_FILE", "GIT_GRAFT_FILE",
    "GIT_REPLACE_REF_BASE",
)


@dataclass(frozen=True)
class PolicySource:
    name: str
    remote: str
    role: str = "policy"
    auth: str = "github_app"
    allow_hooks: bool = True


def normalize_sources(sources):
    return {name: PolicySource(name, value) if isinstance(value, str) else value
            for name, value in sources.items()}


@contextmanager
def public_git_env(remote):
    """Isolate network Git from personal configuration and credential stores."""
    keep = ("PATH", "SSL_CERT_FILE", "SSL_CERT_DIR", "GIT_SSL_CAINFO", "GIT_SSL_CAPATH",
            "HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "NO_PROXY",
            "http_proxy", "https_proxy", "all_proxy", "no_proxy")
    with tempfile.TemporaryDirectory(prefix="pylon-policy-") as home:
        yield {
            **{key: os.environ[key] for key in keep if key in os.environ},
            **GIT_NONINTERACTIVE_ENV, "HOME": home,
            "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull,
            "GIT_NO_REPLACE_OBJECTS": "1", "GIT_GRAFT_FILE": os.devnull,
            "GIT_CONFIG_COUNT": "4",
            "GIT_CONFIG_KEY_0": "credential.helper", "GIT_CONFIG_VALUE_0": "",
            "GIT_CONFIG_KEY_1": "credential.https://github.com.helper", "GIT_CONFIG_VALUE_1": "",
            "GIT_CONFIG_KEY_2": "core.hooksPath", "GIT_CONFIG_VALUE_2": os.devnull,
            "GIT_CONFIG_KEY_3": f"http.{remote}.extraHeader", "GIT_CONFIG_VALUE_3": "",
        }


def git_environment(extra=None, *, index_file=None):
    env = {key: value for key, value in os.environ.items()
           if key not in GIT_REPO_ENV_VARS}
    if extra:
        env.update(extra)
    env["GIT_NO_REPLACE_OBJECTS"] = "1"
    env["GIT_GRAFT_FILE"] = os.devnull
    if index_file is not None:
        env["GIT_INDEX_FILE"] = str(index_file)
    return env


class Error(Exception):
    pass


def _git_run(checkout, *args, git_bin, timeout, env, text, network_env=None):
    run_env = git_environment(env) if network_env is None else network_env
    try:
        result = run_process(
            [git_bin, "-C", str(checkout), *args],
            text=text, timeout=timeout, env=run_env,
        )
    except subprocess.TimeoutExpired:
        raise Error(f"git {' '.join(args)}: timed out") from None
    except UnicodeDecodeError:
        raise Error(f"git {' '.join(args)}: output is not valid text") from None
    except OSError as error:
        raise Error(f"git {' '.join(args)}: {error}") from None
    if result.returncode != 0:
        if network_env is not None:
            # Git and its credential helper can echo credentials on stderr.
            raise Error(f"git {args[0]} failed "
                        f"(exit {result.returncode}); check repository access and connectivity")
        stderr = result.stderr if text else result.stderr.decode("utf-8", "replace")
        raise Error(f"git {' '.join(args)}: {stderr.strip()}")
    return result.stdout


def git(checkout, *args, git_bin="git", timeout=None, env=None, network_env=None):
    return _git_run(checkout, *args, git_bin=git_bin, timeout=timeout, env=env,
                    text=True, network_env=network_env).strip()


def git_bytes(checkout, *args, git_bin="git", timeout=None, env=None):
    return _git_run(checkout, *args, git_bin=git_bin, timeout=timeout, env=env,
                    text=False)


def check_candidate(checkout, remote, before, after, approve, other_checkouts, source_name,
                    *, git_bin="git", timeout=None, env=None, local_boxes_root=None,
                    network_env=None):
    source = PolicySource(source_name, remote) if isinstance(remote, str) else remote
    try:
        if approve is not None:
            approve(source.remote, before, after)
        elif source.auth == "none":
            source_approval.check(source.remote, before, after, anonymous=True)
        else:
            source_approval.check(source.remote, before, after, env=network_env)
    except source_approval.Error as error:
        raise Error(f"{checkout}: source approval failed: {error}") from None
    if source.role == "skills":
        if git_bytes(checkout, "ls-tree", "-z", after, "--", "boxes", "preferences.md",
                     git_bin=git_bin, timeout=timeout, env=env):
            raise Error(f"{source_name}: skills source cannot contain boxes or preferences.md")
        return
    try:
        found = [(source_name, box_policy.from_git(
            checkout, after, source=source_name, git_bin=git_bin,
            timeout=timeout, env=env))]
        for other in other_checkouts:
            if other.exists():
                require_clean_main(other, git_bin=git_bin, timeout=timeout, env=env)
                head = git(other, "rev-parse", "HEAD",
                           git_bin=git_bin, timeout=timeout, env=env)
                found.append((other.name, box_policy.from_git(
                    other, head, source=other.name, git_bin=git_bin,
                    timeout=timeout, env=env)))
        if local_boxes_root is not None:
            found.append(("host-local", box_policy.from_optional_directory(
                local_boxes_root, source="host-local")))
        box_policy.combine(found)
    except box_policy.Error as error:
        raise Error(f"box policy format check failed: {error}") from None


def _git_path(checkout, name, *, git_bin, timeout, env):
    return Path(git(checkout, "rev-parse", "--path-format=absolute", "--git-path", name,
                    git_bin=git_bin, timeout=timeout, env=env))


def require_clean_main(checkout, *, git_bin="git", timeout=None, env=None,
                       include_ignored=False):
    for state in ("MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "BISECT_LOG",
                  "rebase-merge", "rebase-apply", "sequencer"):
        path = _git_path(checkout, state, git_bin=git_bin, timeout=timeout, env=env)
        if os.path.lexists(path):
            raise Error(f"{checkout} has an in-progress Git operation ({state}); "
                        "finish or abort it first")
    if git(checkout, "branch", "--show-current", git_bin=git_bin,
           timeout=timeout, env=env) != "main":
        raise Error(f"{checkout} is not on main; fix it by hand")
    args = ["status", "--porcelain", "--untracked-files=all"]
    if include_ignored:
        args.append("--ignored")
    if git(checkout, *args, git_bin=git_bin, timeout=timeout, env=env):
        raise Error(f"{checkout} has local changes; fix it by hand")


def require_full_checkout(checkout, *, git_bin="git", timeout=None, env=None):
    """Reject sparse or skip-worktree checkouts that hide missing files."""
    sparse = git(checkout, "config", "--bool", "--default=false", "--get",
                 "core.sparseCheckout", git_bin=git_bin, timeout=timeout, env=env)
    if sparse == "true":
        raise Error(f"{checkout} is a sparse checkout; sparse checkout is not supported")
    if sparse != "false":
        raise Error(f"{checkout}: invalid core.sparseCheckout value")
    data = git_bytes(checkout, "ls-files", "-v", "-z",
                     git_bin=git_bin, timeout=timeout, env=env)
    for entry in data.split(b"\0"):
        if entry and not entry.startswith(b"H "):
            raise Error(f"{checkout} has skip-worktree or assume-unchanged entries; "
                        "sparse checkout is not supported")


def verify_checkout_identity(checkout, expected_head, remote, *,
                             git_bin="git", timeout=None, env=None):
    checkout = Path(checkout)
    if not checkout.is_dir():
        raise Error(f"{checkout}: missing checkout")
    require_standalone_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
    origins = git(checkout, "remote", "get-url", "--all", "origin",
                  git_bin=git_bin, timeout=timeout, env=env).splitlines()
    if origins != [remote]:
        raise Error(f"{checkout}: origin differs from the configured source; fix it by hand")
    if git(checkout, "branch", "--show-current",
           git_bin=git_bin, timeout=timeout, env=env) != "main":
        raise Error(f"{checkout} is not on main; fix it by hand")
    head = git(checkout, "rev-parse", "HEAD", git_bin=git_bin, timeout=timeout, env=env)
    if head != expected_head:
        raise Error(f"{checkout}: HEAD changed before installation; retry")


def _git_succeeds(checkout, *args, git_bin="git", timeout=None, env=None):
    try:
        git(checkout, *args, git_bin=git_bin, timeout=timeout, env=env)
        return True
    except Error:
        return False


def _nul_paths(data):
    return {os.fsdecode(item) for item in data.split(b"\0") if item}


def _tree_paths(checkout, commit, *, git_bin, timeout, env):
    return _nul_paths(git_bytes(
        checkout, "ls-tree", "-r", "-z", "--name-only", commit,
        git_bin=git_bin, timeout=timeout, env=env,
    ))


def _worktree_paths(checkout, *, ignored, git_bin, timeout, env):
    args = ["ls-files", "--others", "-z", "--exclude-standard"]
    if ignored:
        args.append("--ignored")
    paths = _nul_paths(git_bytes(
        checkout, *args, git_bin=git_bin, timeout=timeout, env=env,
    ))
    return {path.rstrip("/") for path in paths if path.rstrip("/")}


def _local_conflict(checkout, paths, *, git_bin, timeout, env):
    local = (_worktree_paths(checkout, ignored=False, git_bin=git_bin,
                             timeout=timeout, env=env)
             | _worktree_paths(checkout, ignored=True, git_bin=git_bin,
                               timeout=timeout, env=env))
    for path in sorted(local):
        if any(path == other or path.startswith(other + "/")
               or other.startswith(path + "/") for other in paths):
            return path
    return None


def _main_ref(checkout, *, git_bin, timeout, env):
    return git(checkout, "symbolic-ref", "-q", "HEAD",
               git_bin=git_bin, timeout=timeout, env=env) == "refs/heads/main"


def symbolic_ref_target(checkout, ref, *, git_bin="git", timeout=None, env=None):
    try:
        result = run_process(
            [git_bin, "-C", str(checkout), "symbolic-ref", "-q", "--no-recurse", ref],
            text=True, timeout=timeout, env=git_environment(env),
        )
    except subprocess.TimeoutExpired:
        raise Error("git symbolic-ref: timed out") from None
    except UnicodeDecodeError:
        raise Error("git symbolic-ref: output is not valid text") from None
    except OSError as error:
        raise Error(f"git symbolic-ref: {error}") from None
    if result.returncode == 0:
        return result.stdout.strip()
    if result.returncode == 1:
        return None
    raise Error(f"git symbolic-ref: {result.stderr.strip()}")


def reject_symbolic_ref(checkout, ref, *, git_bin="git", timeout=None, env=None):
    target = symbolic_ref_target(checkout, ref, git_bin=git_bin, timeout=timeout, env=env)
    if target:
        raise Error(f"{checkout}: {ref} is a symbolic ref to {target}; fix it by hand")


def reject_symbolic_remote_ref(checkout, *, git_bin="git", timeout=None, env=None):
    reject_symbolic_ref(checkout, "refs/remotes/origin/main",
                        git_bin=git_bin, timeout=timeout, env=env)


def require_standalone_checkout(checkout, *, git_bin="git", timeout=None, env=None):
    checkout = Path(checkout)
    if checkout.is_symlink():
        raise Error(f"{checkout}: managed checkout cannot be a symbolic link")
    if not checkout.is_dir():
        raise Error(f"checkout not found: {checkout}")
    dot_git = checkout / ".git"
    if dot_git.is_symlink() or not dot_git.is_dir():
        raise Error(f"{checkout}: not a standalone managed Git checkout; fix it by hand")
    top = Path(git(checkout, "rev-parse", "--show-toplevel",
                   git_bin=git_bin, timeout=timeout, env=env)).resolve()
    if top != checkout.resolve():
        raise Error(f"{checkout}: not the Git checkout root ({top}); fix it by hand")
    git_dir = Path(git(checkout, "rev-parse", "--path-format=absolute", "--git-dir",
                       git_bin=git_bin, timeout=timeout, env=env)).resolve()
    common_dir = Path(git(checkout, "rev-parse", "--path-format=absolute",
                          "--git-common-dir", git_bin=git_bin,
                          timeout=timeout, env=env)).resolve()
    if git_dir != dot_git.resolve() or common_dir != dot_git.resolve():
        raise Error(f"{checkout}: Git directory is outside the managed checkout; "
                    "fix it by hand")


def _ref_exists(checkout, ref, *, git_bin, timeout, env):
    try:
        if symbolic_ref_target(checkout, ref, git_bin=git_bin,
                               timeout=timeout, env=env):
            return True
    except Error:
        return False
    try:
        result = run_process(
            [git_bin, "-C", str(checkout), "rev-parse", "--verify", "--quiet", ref],
            timeout=timeout, env=git_environment(env),
        )
    except (subprocess.TimeoutExpired, OSError):
        return False
    return result.returncode == 0


@contextmanager
def fetched_main(checkout, remote, *, git_bin="git", timeout=None, env=None, network_env=None):
    ref = f"refs/pylon-update/{os.getpid()}-{uuid.uuid4().hex}"
    created = False
    after = None
    active = None
    try:
        try:
            git(checkout, "fetch", "--refmap=", "--no-tags", "origin",
                f"+refs/heads/main:{ref}", git_bin=git_bin, timeout=timeout, env=env,
                network_env=network_env)
        except BaseException as error:
            detail = (f"temporary ref {ref} may remain after interrupted fetch; "
                      "check refs/pylon-update")
            remaining = _ref_exists(checkout, ref, git_bin=git_bin,
                                    timeout=timeout, env=env)
            if isinstance(error, (KeyboardInterrupt, SystemExit)):
                if remaining:
                    error.add_note(detail)
                raise
            if isinstance(error, Error):
                if remaining:
                    raise Error(f"{error}; {detail}") from error
                raise
            if remaining:
                try:
                    error.add_note(detail)
                except AttributeError:
                    pass
            raise
        created = True
        after = git(checkout, "rev-parse", ref, git_bin=git_bin, timeout=timeout, env=env)
        yield after
    except BaseException as error:
        active = error
        raise
    finally:
        if created:
            try:
                if after is None:
                    raise Error(f"temporary ref {ref} was not verified; "
                                f"left for inspection")
                target = symbolic_ref_target(checkout, ref, git_bin=git_bin,
                                             timeout=timeout, env=env)
                if target:
                    raise Error(f"temporary ref {ref} became a symbolic ref to {target}; "
                                "not removed")
                git(checkout, "update-ref", "--no-deref", "-d", ref, after,
                    git_bin=git_bin, timeout=timeout, env=env)
            except BaseException as cleanup_error:
                if isinstance(cleanup_error, (KeyboardInterrupt, SystemExit)):
                    cleanup_error.add_note(
                        f"temporary ref {ref} may remain; check refs/pylon-update",
                    )
                    if active is not None and active is not cleanup_error:
                        cleanup_error.add_note(f"while handling: {active}")
                    raise
                detail = f"cleanup failed to delete {ref}: {cleanup_error}"
                if active is not None:
                    if isinstance(active, (KeyboardInterrupt, SystemExit)):
                        active.add_note(detail)
                    else:
                        raise Error(f"{active}; {detail}") from active
                else:
                    raise Error(f"failed to delete temporary fetch ref {ref}: "
                                f"{cleanup_error}") from None

def reject_remote_rewrites(remote, *, cwd, git_bin="git", timeout=None, env=None):
    try:
        result = run_process(
            [git_bin, "-C", str(cwd), "config", "--null", "--get-regexp",
             r"^url\..*\.insteadof$"],
            timeout=timeout, env=git_environment(env),
        )
    except subprocess.TimeoutExpired:
        raise Error("git config: timed out") from None
    except OSError as error:
        raise Error(f"git config: {error}") from None
    if result.returncode == 1:
        return
    if result.returncode != 0:
        stderr = result.stderr.decode("utf-8", "replace").strip()
        raise Error(f"git config: {stderr}")
    for item in result.stdout.split(b"\0"):
        if not item or b"\n" not in item:
            continue
        _, value = item.split(b"\n", 1)
        prefix = os.fsdecode(value)
        if remote.startswith(prefix):
            raise Error(f"{remote}: configured Git URL rewrite affects this remote; "
                        "fix Git config by hand")


def is_ancestor(checkout, before, after, *, git_bin="git", timeout=None, env=None):
    try:
        result = run_process(
            [git_bin, "-C", str(checkout), "merge-base", "--is-ancestor", before, after],
            timeout=timeout, env=git_environment(env),
        )
    except subprocess.TimeoutExpired:
        raise Error("git merge-base: timed out") from None
    except OSError as error:
        raise Error(f"git merge-base: {error}") from None
    if result.returncode == 0:
        return True
    if result.returncode == 1:
        return False
    stderr = result.stderr.decode("utf-8", "replace").strip()
    raise Error(f"git merge-base: {stderr}")



def _fast_forward_complete(checkout, before, after, *, git_bin, timeout, env):
    def run(*args):
        return git(checkout, *args, git_bin=git_bin, timeout=timeout, env=env)

    try:
        require_full_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
        if not _main_ref(checkout, git_bin=git_bin, timeout=timeout, env=env):
            return False
        if run("rev-parse", "HEAD") != after or run("rev-parse", "refs/heads/main") != after:
            return False
        if run("write-tree") != run("rev-parse", f"{after}^{{tree}}"):
            return False
        if not _git_succeeds(checkout, "diff", "--quiet",
                             git_bin=git_bin, timeout=timeout, env=env):
            return False
        if run("status", "--porcelain", "--untracked-files=all"):
            return False
        before_paths = _tree_paths(checkout, before, git_bin=git_bin,
                                   timeout=timeout, env=env)
        after_paths = _tree_paths(checkout, after, git_bin=git_bin,
                                  timeout=timeout, env=env)
        if any(not os.path.lexists(checkout / rel) for rel in after_paths):
            return False
        for rel in before_paths - after_paths:
            parts = Path(rel).parts[:-1]
            if any("/".join(parts[:i]) in after_paths for i in range(1, len(parts) + 1)):
                continue
            target = checkout / rel
            try:
                info = target.lstat()
            except (FileNotFoundError, NotADirectoryError):
                continue
            if stat.S_ISDIR(info.st_mode) and any(p.startswith(rel + "/")
                                                   for p in after_paths):
                continue
            return False
        return True
    except Error:
        return False


def _create_lock_file(path, registry):
    try:
        fd = os.open(path, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600)
    except FileExistsError:
        raise Error(f"{path} exists; another Git operation is running; retry later") from None
    try:
        info = os.fstat(fd)
        entry = (path, (info.st_dev, info.st_ino))
        registry.append(entry)
        return entry
    except BaseException:
        try:
            info = os.fstat(fd)
            _cleanup_lock_file((path, (info.st_dev, info.st_ino)))
        except OSError:
            pass
        raise
    finally:
        os.close(fd)


def _cleanup_lock_file(entry):
    path, expected = entry
    try:
        info = path.lstat()
    except FileNotFoundError:
        return None
    except OSError as error:
        return f"{path}: {error}"
    if (not stat.S_ISREG(info.st_mode)
            or (info.st_dev, info.st_ino) != expected):
        return f"{path}: replaced by another process; not removed"
    try:
        path.unlink()
    except FileNotFoundError:
        return None
    except OSError as error:
        return f"{path}: {error}"
    return None


def _apply_patch(checkout, patch, temp_index, *, git_bin, timeout, env, check=False):
    run_env = git_environment(env, index_file=temp_index)
    args = [git_bin, "-C", str(checkout), "-c", "apply.ignoreWhitespace=no",
            "apply", "--index", "--binary", "--whitespace=nowarn"]
    if check:
        args.append("--check")
    args.append("-")
    try:
        result = run_process(
            args, input=patch, timeout=timeout, env=run_env,
        )
    except subprocess.TimeoutExpired:
        raise Error("git apply: timed out") from None
    except OSError as error:
        raise Error(f"git apply: {error}") from None
    if result.returncode != 0:
        stderr = result.stderr.decode("utf-8", "replace").strip()
        raise Error(f"git apply: {stderr}")


@contextmanager
def _defer_signals():
    try:
        previous = signal.pthread_sigmask(
            signal.SIG_BLOCK, {signal.SIGTERM, signal.SIGINT},
        )
    except (AttributeError, OSError, ValueError):
        yield
        return
    active = None
    try:
        yield
    except BaseException as error:
        active = error
        raise
    finally:
        try:
            signal.pthread_sigmask(signal.SIG_SETMASK, previous)
        except KeyboardInterrupt as interrupt:
            if active is not None:
                interrupt.add_note(f"interrupted while handling: {active}")
                for note in getattr(active, "__notes__", ()):
                    interrupt.add_note(note)
            raise


def fast_forward(checkout, before, after, *, git_bin="git", timeout=None, env=None):
    """Apply an already checked fast-forward without risking local data.

    The patch is applied with ``git apply --index`` using a temporary index
    while Git's HEAD/index locks block concurrent branch switches. Local files
    that would be overwritten make the apply refuse before they change. Failed
    or incomplete fast-forwards are left for manual recovery instead of being
    rolled back over concurrent changes.
    """
    checkout = Path(checkout)

    def run(*args, use_env=None):
        return git(checkout, *args, git_bin=git_bin, timeout=timeout,
                   env=env if use_env is None else use_env)

    if before == after:
        try:
            complete = _fast_forward_complete(
                checkout, before, after, git_bin=git_bin, timeout=timeout, env=env,
            )
        except Error as error:
            raise Error(f"{error}; checkout verification failed; repair by hand") from None
        if complete:
            return
        raise Error(f"{checkout}: checkout does not match {after}; repair by hand")
    if not _main_ref(checkout, git_bin=git_bin, timeout=timeout, env=env):
        raise Error(f"{checkout} is not on main; fix it by hand")
    if run("rev-parse", "HEAD") != before:
        raise Error(f"{checkout}: HEAD changed before fast-forward; retry")
    reject_symbolic_ref(checkout, "refs/heads/main",
                        git_bin=git_bin, timeout=timeout, env=env)
    require_full_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
    after_paths = _tree_paths(checkout, after, git_bin=git_bin,
                              timeout=timeout, env=env)
    conflict = _local_conflict(checkout, after_paths, git_bin=git_bin,
                               timeout=timeout, env=env)
    if conflict is not None:
        raise Error(f"{checkout}: local path {conflict!r} would be overwritten; "
                    "kept the current checkout")
    patch = git_bytes(checkout, "-c", "diff.noprefix=false",
                      "-c", "diff.interHunkContext=0",
                      "-c", "diff.ignoreSubmodules=none",
                      "-c", "diff.submodule=short", "diff", "--no-color",
                      "--no-ext-diff", "--no-textconv", "--no-renames", "--unified=3",
                      "--ignore-submodules=none", "--submodule=short",
                      "--src-prefix=a/", "--dst-prefix=b/", "--binary", "--full-index",
                      before, after, git_bin=git_bin, timeout=timeout, env=env)
    index_path = _git_path(checkout, "index", git_bin=git_bin, timeout=timeout, env=env)
    head_path = _git_path(checkout, "HEAD", git_bin=git_bin, timeout=timeout, env=env)
    index_lock = index_path.with_name(index_path.name + ".lock")
    head_lock = head_path.with_name(head_path.name + ".lock")
    locks = []
    temp_index = None
    temp_identity = None
    active_error = None
    with _defer_signals():
        try:
            _create_lock_file(index_lock, locks)
            if patch:
                fd, name = tempfile.mkstemp(prefix=".pylon-index-", dir=index_path.parent)
                os.close(fd)
                temp_index = Path(name)
                shutil.copy2(index_path, temp_index)
                info = temp_index.stat()
                temp_identity = (info.st_dev, info.st_ino)
                try:
                    _apply_patch(checkout, patch, temp_index, check=True,
                                 git_bin=git_bin, timeout=timeout, env=env)
                except Error as error:
                    raise Error(f"{error}; kept the current checkout") from None
            try:
                run("update-ref", "--no-deref", "refs/heads/main", after, before)
            except Error as error:
                try:
                    current_ref = run("rev-parse", "refs/heads/main")
                except Error:
                    current_ref = None
                if current_ref != after:
                    ref_lock = _git_path(checkout, "refs/heads/main",
                                         git_bin=git_bin, timeout=timeout, env=env)
                    raise Error(f"{error}; kept the current checkout; if a hook timed out, "
                                f"check for stale Git locks such as {ref_lock}.lock or "
                                f"{head_lock}") from None
            try:
                _create_lock_file(head_lock, locks)
            except Error as error:
                raise Error(f"{error}; main is at {after} but worktree was not updated; "
                            "repair by hand") from None
            if not _main_ref(checkout, git_bin=git_bin, timeout=timeout, env=env) \
                    or run("rev-parse", "HEAD") != after:
                raise Error(f"{checkout}: main is at {after} but HEAD moved to another branch; "
                            "worktree was not updated; repair by hand")
            if patch:
                try:
                    assert temp_index is not None
                    _apply_patch(checkout, patch, temp_index,
                                 git_bin=git_bin, timeout=timeout, env=env)
                    info = temp_index.stat()
                    temp_identity = (info.st_dev, info.st_ino)
                    temp_env = {**(env or {}), "GIT_INDEX_FILE": str(temp_index)}
                    index_tree = run("write-tree", use_env=temp_env)
                    info = temp_index.stat()
                    temp_identity = (info.st_dev, info.st_ino)
                    if index_tree != run("rev-parse", f"{after}^{{tree}}"):
                        raise Error("index tree does not match the target commit")
                    os.replace(temp_index, index_path)
                    temp_index = None
                    temp_identity = None
                except (Error, OSError) as error:
                    raise Error(f"{error}; main is at {after} but worktree/index was not "
                                "updated completely; repair by hand") from None
        except BaseException as error:
            active_error = error
            raise
        finally:
            cleanup_errors = []
            paths = []
            if temp_index is not None:
                paths.append((temp_index, temp_identity))
                paths.append((temp_index.with_name(temp_index.name + ".lock"), None))
            paths.extend(reversed(locks))
            for path, identity in paths:
                try:
                    if identity is None:
                        path.unlink(missing_ok=True)
                    else:
                        result = _cleanup_lock_file((path, identity))
                        if result:
                            cleanup_errors.append(result)
                except OSError as error:
                    cleanup_errors.append(f"{path}: {error}")
            if cleanup_errors:
                detail = "; ".join(cleanup_errors)
                if isinstance(active_error, (KeyboardInterrupt, SystemExit)):
                    active_error.add_note(f"cleanup failed: {detail}")
                elif active_error is not None:
                    prefix = str(active_error) or type(active_error).__name__
                    raise Error(f"{prefix}; cleanup failed: {detail}") from active_error
                else:
                    raise Error("failed to clean up update files: " + detail)
    try:
        complete = _fast_forward_complete(
            checkout, before, after, git_bin=git_bin, timeout=timeout, env=env,
        )
    except Error as error:
        raise Error(f"{error}; verification failed after main reached {after}; "
                    "repair by hand") from None
    if not complete:
        raise Error(f"{checkout}: fast-forward left an incomplete checkout at "
                    f"{after}; repair by hand")


def update_checkout(checkout, remote, *, approve=None, other_checkouts=(), local_boxes_root=None,
                    timeout=None, env=None, git_bin="git", network_env=None):
    """Verify the fixed fetched commit before checking it out or fast-forwarding.

    Existing clean main is the locally trusted baseline. A new checkout needs
    approval evidence all the way back to branch creation (the zero commit).
    """
    source = PolicySource(checkout.name, remote) if isinstance(remote, str) else remote
    remote = source.remote
    checkout.parent.mkdir(parents=True, exist_ok=True)
    network = public_git_env(remote) if source.auth == "none" else nullcontext(network_env)
    with network as network_env, (checkout.parent / f".{checkout.name}.update.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        checks = dict(git_bin=git_bin, timeout=timeout, env=env, network_env=network_env,
                      local_boxes_root=local_boxes_root)
        if checkout.is_symlink():
            raise Error(f"{checkout}: managed checkout cannot be a symbolic link")
        if not checkout.exists():
            with tempfile.TemporaryDirectory(prefix=f".{checkout.name}-", dir=checkout.parent) as tmp:
                staging = Path(tmp) / "source"
                reject_remote_rewrites(remote, cwd=checkout.parent, git_bin=git_bin,
                                       timeout=timeout, env=env)
                git(".", "clone", "--origin", "origin", "--no-checkout",
                    "--single-branch", "--branch", "main", remote, str(staging),
                    git_bin=git_bin, timeout=timeout, env=env, network_env=network_env)
                require_standalone_checkout(staging, git_bin=git_bin,
                                            timeout=timeout, env=env)
                origins = git(staging, "remote", "get-url", "--all", "origin",
                              git_bin=git_bin, timeout=timeout, env=env).splitlines()
                if origins != [remote]:
                    raise Error(f"{staging}: origin differs from the configured source")
                after = git(staging, "rev-parse", "HEAD", git_bin=git_bin,
                            timeout=timeout, env=env)
                check_candidate(staging, source, "0" * len(after), after, approve,
                                other_checkouts, checkout.name, **checks)
                git(staging, "reset", "--hard", after, git_bin=git_bin,
                    timeout=timeout, env=env)
                require_clean_main(staging, git_bin=git_bin, timeout=timeout, env=env,
                                   include_ignored=True)
                require_full_checkout(staging, git_bin=git_bin, timeout=timeout, env=env)
                staging.rename(checkout)
            return after
        require_standalone_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
        require_clean_main(checkout, git_bin=git_bin, timeout=timeout, env=env,
                           include_ignored=True)
        require_full_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
        if git(checkout, "remote", "get-url", "--all", "origin",
               git_bin=git_bin, timeout=timeout, env=env) != remote:
            raise Error(f"{checkout}: origin differs from the configured source; fix it by hand")
        before = git(checkout, "rev-parse", "HEAD", git_bin=git_bin,
                     timeout=timeout, env=env)
        reject_remote_rewrites(remote, cwd=checkout, git_bin=git_bin,
                               timeout=timeout, env=env)
        reject_symbolic_remote_ref(checkout, git_bin=git_bin,
                                   timeout=timeout, env=env)
        if network_env is not None:
            # A global insteadOf rule can disguise a stale mirror as the expected
            # origin. Check again with fetch's Git config, before giving it a token.
            config_env = {k: v for k, v in network_env.items() if k != "GH_TOKEN"}
            if git(checkout, "remote", "get-url", "--all", "origin", git_bin=git_bin,
                   timeout=timeout, network_env=config_env) != remote:
                raise Error(f"{checkout}: origin differs in the fetch environment")
        with fetched_main(checkout, remote, git_bin=git_bin,
                          timeout=timeout, env=env, network_env=network_env) as after:
            # A force push may be approved by the human, but never silently resets
            # this checkout. A divergent source needs manual recovery.
            try:
                ancestor = is_ancestor(checkout, before, after, git_bin=git_bin,
                                       timeout=timeout, env=env)
            except Error as error:
                raise Error(f"{checkout}: cannot verify fast-forward: {error}") from None
            if not ancestor:
                raise Error(f"{checkout}: fetched main is not a fast-forward; "
                            "kept the installed version") from None
            check_candidate(checkout, source, before, after, approve, other_checkouts,
                            checkout.name, **checks)
            require_clean_main(checkout, git_bin=git_bin, timeout=timeout, env=env,
                               include_ignored=True)
            require_full_checkout(checkout, git_bin=git_bin, timeout=timeout, env=env)
            if git(checkout, "rev-parse", "HEAD", git_bin=git_bin,
                   timeout=timeout, env=env) != before:
                raise Error(f"{checkout}: main changed during approval; retry")
            if before != after:
                fast_forward(checkout, before, after, git_bin=git_bin,
                             timeout=timeout, env=env)
            return after


@contextmanager
def source_lock(root, *, shared=False):
    """Keep accepted checkouts stable while distributing them to boxes."""
    root.mkdir(parents=True, exist_ok=True)
    with (root / ".update.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_SH if shared else fcntl.LOCK_EX)
        yield


def _ensure_private_state_dir(path):
    path.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid():
        raise Error(f"unsafe state directory {path}")
    if info.st_mode & 0o077:
        fd = os.open(path, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        try:
            if os.fstat(fd).st_uid != os.getuid():
                raise Error(f"unsafe state directory {path}")
            os.fchmod(fd, 0o700)
        finally:
            os.close(fd)


@contextmanager
def host_install_lock():
    """Serialize changes to host links and hook settings across commands."""
    path = BACKUPS.parent / "skills-install.lock"
    _ensure_private_state_dir(path.parent)
    fd = os.open(path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
    try:
        os.fchmod(fd, 0o600)
        fcntl.flock(fd, fcntl.LOCK_EX)
        yield
    finally:
        os.close(fd)


def update_sources(root, sources, *, timeout=None, env=None, lock=True, git_bin="git",
                   authenticate=None, local_boxes_root=None):
    """Serialize source updates so duplicate box checks see other installed sources."""
    if lock:
        with source_lock(root):
            return update_sources(root, sources, timeout=timeout, env=env, lock=False,
                                  git_bin=git_bin, authenticate=authenticate,
                                  local_boxes_root=local_boxes_root)
    configured = normalize_sources(sources)
    policies = [root / name for name, source in configured.items() if source.role == "policy"]
    if not policies and local_boxes_root is not None:
        try:
            local = box_policy.from_optional_directory(local_boxes_root, source="host-local")
            box_policy.combine([("host-local", local)])
        except box_policy.Error as error:
            raise Error(f"box policy format check failed: {error}") from None
    approved = {}
    for name, source in configured.items():
        checkout = root / name
        options = {"other_checkouts": [other for other in policies if other != checkout]}
        if local_boxes_root is not None:
            options["local_boxes_root"] = local_boxes_root
        if timeout is not None:
            options["timeout"] = timeout
        if env is not None:
            options["env"] = env
        if git_bin != "git":
            options["git_bin"] = git_bin
        use_app = source.auth == "github_app" and authenticate is not None
        with (authenticate(source.remote) if use_app else nullcontext()) as network_env:
            if network_env is not None:
                options["network_env"] = network_env
            approved[name] = update_checkout(checkout, sources[name], **options)
    return approved


def install_paths(configured):
    checkouts = [CHECKOUTS / name for name in configured]
    policy = next((CHECKOUTS / name for name, source in configured.items()
                   if source.role == "policy"), None)
    return checkouts, policy


def skills_in(checkout):
    """Names of the skills on the checkout: skills/<name>/SKILL.md."""
    root = checkout / "skills"
    if not root.is_dir():
        return []
    return sorted(d.name for d in root.iterdir() if (d / "SKILL.md").is_file())


def _managed_checkout(path, checkouts, checkouts_root):
    return path in checkouts or (checkouts_root is not None and path.parent == checkouts_root
                                 and path.name not in ("", ".."))


def _link_target(link):
    # Match direct targets, including dangling links, without following user symlinks.
    target = link.readlink()
    if target.is_absolute():
        return target
    return Path(os.path.abspath(link.parent / target))


def ours(link, checkouts, checkouts_root=None):
    """Match the installed path even when the source has since disappeared."""
    if not link.is_symlink():
        return False
    target = _link_target(link)
    return (target.name != ".." and target.parent.name == "skills"
            and _managed_checkout(target.parent.parent, checkouts, checkouts_root))


def link_skills(checkouts, tool_dirs, checkouts_root=None):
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
            if ours(link, checkouts, checkouts_root) and link.name not in wanted:
                link.unlink()
        for name, target in wanted.items():
            link = tool_dir / name
            if ours(link, checkouts, checkouts_root):
                if os.readlink(link) == str(target):
                    continue
                link.unlink()
            elif link.exists() or link.is_symlink():
                problems.append(f"{link} exists and is not ours; skipped")
                continue
            link.symlink_to(target)
    return problems


def _our_preferences(link, checkout, checkouts_root):
    if not link.is_symlink():
        return False
    target = _link_target(link)
    return (target.name == "preferences.md"
            and _managed_checkout(target.parent, (checkout,), checkouts_root))


def link_preferences(checkout, files, checkouts_root=None):
    """Retire previous sources' links and leave unrelated local files alone."""
    problems = []
    target = checkout / "preferences.md" if checkout else None
    for link in files:
        if _our_preferences(link, checkout, checkouts_root):
            if target and link.readlink() == target and target.is_file():
                continue
            link.unlink()
        if not target or not target.is_file():
            continue
        if link.exists() or link.is_symlink():
            problems.append(f"{link} exists and is not ours; skipped")
            continue
        link.parent.mkdir(parents=True, exist_ok=True)
        link.symlink_to(target)
    return problems


def remove_preferences(checkout, files, checkouts_root=None):
    for link in files:
        if _our_preferences(link, checkout, checkouts_root):
            link.unlink()


def remove_links(checkouts, tool_dirs, checkouts_root=None):
    """Remove every skill link of ours; the checkouts are kept."""
    for tool_dir in tool_dirs:
        if not tool_dir.is_dir():
            continue
        for link in tool_dir.iterdir():
            if ours(link, checkouts, checkouts_root):
                link.unlink()


def checkout_status(checkout):
    if checkout.exists():
        return f"{checkout}: {git(checkout, 'log', '-1', '--oneline')}"
    return f"{checkout}: missing"


def status(checkouts, tool_dirs, checkouts_root=None):
    lines = [checkout_status(c) for c in checkouts]
    for tool_dir in tool_dirs:
        links = [p.name for p in sorted(tool_dir.iterdir())
                 if ours(p, checkouts, checkouts_root)] if tool_dir.is_dir() else []
        lines.append(f"{tool_dir}: {' '.join(links) or '(none)'}")
    return lines


def preferences_status(checkout, files, checkouts_root=None):
    lines = []
    for link in files:
        if _our_preferences(link, checkout, checkouts_root):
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


def skill_hooks(checkouts, skill_dir, *, hook_checkouts=None, checkouts_root=None):
    """The hooks declared by each skill linked into skill_dir, and problems.

    A skill may only declare hooks that run its own code.
    """
    wanted, problems = {}, []
    if not skill_dir.is_dir():
        return wanted, problems
    allowed = checkouts if hook_checkouts is None else hook_checkouts
    for link in sorted(skill_dir.iterdir()):
        path = link / HOOKS_FILE
        if not ours(link, checkouts, checkouts_root):
            continue
        if _link_target(link).parent.parent not in allowed or not path.is_file():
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


def sync_hooks(wanted, checkouts, skill_dir, settings, backups, *, include_details=True,
               checkouts_root=None):
    """Make every settings file hold exactly the wanted skill hooks.

    A hook is ours when it runs code under ~/.agents/skills/<name>/ and <name>
    is our link or gone; other hooks and settings are left alone. Returns the
    problems found; a file that can't be read or written is skipped.
    include_details=False omits the suggested hooks JSON for logs that must
    not contain unrelated local hook commands.
    """
    def mine(handler):
        name = hook_owner(handler)
        if name is None:
            return False
        entry = skill_dir / name
        return ours(entry, checkouts, checkouts_root) or not (entry.exists() or entry.is_symlink())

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
            if include_details:
                snippet = json.dumps({"hooks": new.get("hooks", {})}, indent=2)
                problems.append(f"{path}: cannot write ({e}); its hooks should be:\n"
                                f"{snippet}")
            else:
                problems.append(f"{path}: cannot write ({e}); skipped")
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
