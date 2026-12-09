"""Manage role login snapshots and independent browser task profiles."""

# Adapted from public uraj 1e434fd433fb872225f2d20cca9df174ff278d77 (MIT).

import argparse
import fcntl
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import time
import uuid
from pathlib import Path

ROOT = Path(os.environ.get(
    "BROWSER_PROFILE_ROOT", str(Path.home() / ".local/state/agent-browser")
))
# Where `publish' writes snapshots and `create' reads them; defaults to ROOT.
# A sandbox that only forks tasks sees another identity's published snapshots
# here, read-only, and sets BROWSER_PROFILE_IDENTITY_HINT to refuse login.
PUBLISHED = os.environ.get("BROWSER_PROFILE_PUBLISHED")
IDENTITY_HINT = os.environ.get("BROWSER_PROFILE_IDENTITY_HINT")
VOLATILE = {
    "SingletonLock",
    "SingletonSocket",
    "SingletonCookie",
    "DevToolsActivePort",
}


def ensure_stopped(profile):
    """Refuse to copy or delete a profile while a local browser uses it."""
    target = str(profile.resolve())
    for proc in Path("/proc").glob("[0-9]*/cmdline"):
        try:
            args = proc.read_bytes().decode(errors="replace").split("\0")
        except FileNotFoundError:
            continue
        except PermissionError:
            raise RuntimeError(
                "Cannot inspect browser processes safely"
            ) from None
        for index, arg in enumerate(args):
            value = None
            if arg.startswith("--user-data-dir="):
                value = arg.split("=", 1)[1]
            elif arg == "--user-data-dir" and index + 1 < len(args):
                value = args[index + 1]
            if value and str(Path(value).resolve()) == target:
                raise RuntimeError(
                    f"Browser still uses {profile}; close it first"
                )


def clear_stale_lock(profile):
    """Drop the lock of a browser that ended with an earlier sandbox."""
    lock = profile / "SingletonLock"
    if not lock.is_symlink():
        return
    # Chromium checks a lock from its own host, but refuses another host's as
    # "in use".  Recreated sandboxes get a new hostname and a workspace has one
    # sandbox, so a lock naming another host cannot be a browser still running.
    if os.readlink(lock).rpartition("-")[0] == socket.gethostname():
        return
    ensure_stopped(profile)
    for name in VOLATILE:
        (profile / name).unlink(missing_ok=True)


def browser(profile, session, args):
    forbidden = (
        "--session",
        "--profile",
        "--cdp",
        "--auto-connect",
        "--args",
        "--config",
    )
    if any(arg.split("=", 1)[0] in forbidden for arg in args):
        raise RuntimeError(
            "Do not override the managed browser connection/profile"
        )
    env = os.environ.copy()
    for key in (
        "AGENT_BROWSER_PROFILE",
        "AGENT_BROWSER_SESSION",
        "AGENT_BROWSER_CDP",
    ):
        env.pop(key, None)
    clear_stale_lock(profile)
    subprocess.run(
        [
            "agent-browser",
            "--session",
            session,
            "--profile",
            str(profile),
            *args,
        ],
        env=env,
        check=True,
    )


def copy_profile(source, destination):
    shutil.copytree(
        source,
        destination,
        symlinks=True,
        ignore=lambda _directory, names: set(names) & VOLATILE,
    )


def published():
    return Path(PUBLISHED) if PUBLISHED else ROOT


def identity():
    path = ROOT / "identity"
    legacy = ROOT / "profile"
    if not path.exists() and legacy.exists():
        ensure_stopped(legacy)
        legacy.rename(path)
    path.mkdir(mode=0o700, exist_ok=True)
    return path


def task_path(name):
    if not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9_-]{0,63}", name):
        raise RuntimeError(
            "Task ID must be 1-64 letters, digits, underscores or hyphens"
        )
    path = ROOT / "tasks" / name
    if path.is_symlink():
        raise RuntimeError("Task directory must not be a symlink")
    return path


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="action", required=True)
    login = sub.add_parser("login")
    login.add_argument("url")
    run_login = sub.add_parser("identity")
    run_login.add_argument("command", nargs=argparse.REMAINDER)
    sub.add_parser("publish")
    sub.add_parser("create")
    dashboard = sub.add_parser(
        "dashboard", help="view and control this environment's browser sessions"
    )
    dashboard.add_argument("command", nargs=argparse.REMAINDER)
    for action in ("run", "finish"):
        task = sub.add_parser(action)
        task.add_argument("task")
        if action == "run":
            task.add_argument("command", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    # Older skill instructions may put dashboard after identity/run. It is
    # environment-wide even there, so use the same clean startup path.
    if args.action in ("identity", "run") and args.command[:1] == ["dashboard"]:
        args.action = "dashboard"
        args.command = args.command[1:]
    if args.action == "dashboard":
        # Keep the launcher's socket directory: host identities, contained
        # tasks and OpenClaw roles each discover their own running daemons.
        # This needs neither a profile nor the lifecycle lock.
        # Dashboard commands select only a session, without its --profile.
        # In 0.38.2 these inherited defaults force a launch command that drops
        # the existing profile. Running daemons already retain their settings.
        env = os.environ.copy()
        for key in (
            "AGENT_BROWSER_HEADED",
            "AGENT_BROWSER_EXECUTABLE_PATH",
            "AGENT_BROWSER_ARGS",
        ):
            env.pop(key, None)
        subprocess.run(
            ["agent-browser", "dashboard", *args.command], env=env, check=True
        )
        return
    os.umask(0o077)
    ROOT.mkdir(parents=True, exist_ok=True)
    # Serialize managed lifecycle operations; browser daemons outlive this lock.
    with (ROOT / "profile-manager.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if IDENTITY_HINT and args.action in ("login", "identity", "publish"):
            raise RuntimeError(IDENTITY_HINT)
        if args.action in ("login", "identity"):
            command = (
                ["open", args.url] if args.action == "login" else args.command
            )
            if not command:
                parser.error("a browser command is required")
            browser(identity(), "role-identity", command)
        elif args.action == "publish":
            source = identity()
            browser(source, "role-identity", ["close"])
            for attempt in range(50):
                try:
                    ensure_stopped(source)
                    break
                except RuntimeError:
                    if attempt == 49:
                        raise
                    time.sleep(0.1)
            snapshots = published() / "snapshots"
            snapshots.mkdir(parents=True, exist_ok=True)
            version = uuid.uuid4().hex
            destination = snapshots / version
            try:
                copy_profile(source, destination)
                pending = published() / "current.new"
                pending.unlink(missing_ok=True)
                pending.symlink_to(Path("snapshots") / version)
                pending.replace(published() / "current")
            except Exception:
                shutil.rmtree(destination, ignore_errors=True)
                raise
            print(json.dumps({"snapshot": version}))
        elif args.action == "create":
            # Pin one version: a host may publish without holding our lock.
            source = (published() / "current").resolve()
            # Public sites need no login snapshot.
            name = uuid.uuid4().hex
            destination = task_path(name)
            destination.parent.mkdir(exist_ok=True)
            result = {"task": name}
            try:
                if source.is_dir():
                    copy_profile(source, destination / "profile")
                else:
                    (destination / "profile").mkdir(parents=True)
                    result["logins"] = False
            except Exception:
                shutil.rmtree(destination, ignore_errors=True)
                raise
            print(json.dumps(result))
        else:
            path = task_path(args.task)
            profile = path / "profile"
            if not profile.is_dir():
                raise RuntimeError("Unknown task")
            if args.action == "run":
                if not args.command:
                    parser.error("a browser command is required")
                browser(profile, "task-" + args.task, args.command)
            else:
                browser(profile, "task-" + args.task, ["close"])
                ensure_stopped(profile)
                shutil.rmtree(path)


if __name__ == "__main__":
    try:
        main()
    except (RuntimeError, OSError, subprocess.CalledProcessError) as error:
        sys.exit(str(error))
