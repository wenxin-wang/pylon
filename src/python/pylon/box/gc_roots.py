"""Keep running profiles alive independently of the selected generation."""

import os
from pathlib import Path
import shutil
import subprocess

from pylon.box.config import BoxError, ensure_private_dir

REGISTER_ROOT = Path(__file__).resolve().parents[3] / "guix/pylon/register-root.scm"
SYSTEM_GUIX = Path("/run/current-system/profile/bin/guix")
STORE_PREFIX = "/gnu/store/"


def _register(guix, resolved, link):
    try:
        result = subprocess.run(
            [str(guix), "repl", "--", str(REGISTER_ROOT), str(resolved), str(link)],
            capture_output=True, text=True, close_fds=True,
        )
    except OSError as error:
        raise BoxError(f"cannot run guix to register {link}: {error}") from error
    if result.returncode:
        raise BoxError(f"failed to register GC root {link}: {result.stderr.strip()}")


def register_runtime_gc_root(root_link, target_profile, *, guix_bin=None):
    resolved = Path(target_profile).resolve(strict=True)
    ensure_private_dir(root_link.parent, os.getuid())
    staging = root_link.with_name(f".{root_link.name}.{os.getpid()}")
    if os.path.lexists(staging):
        raise BoxError(f"GC root staging path already exists: {staging}")
    try:
        if not str(resolved).startswith(STORE_PREFIX):
            staging.symlink_to(resolved)
            staging.replace(root_link)
            return resolved

        guix = guix_bin
        if guix is None:
            guix = SYSTEM_GUIX if os.access(SYSTEM_GUIX, os.X_OK) else shutil.which("guix")
        if not guix:
            raise BoxError("guix is required to register runtime GC roots")
        if not REGISTER_ROOT.is_file():
            raise BoxError(f"missing GC root registration script: {REGISTER_ROOT}")

        # Guix tracks the exact link path. Pin the new generation until the
        # permanent path has also been registered, even on first launch.
        _register(guix, resolved, staging)
        previous = root_link.readlink() if root_link.is_symlink() else None
        root_link.unlink(missing_ok=True)
        try:
            _register(guix, resolved, root_link)
        except BaseException:
            root_link.unlink(missing_ok=True)
            if previous is not None:
                root_link.symlink_to(previous)
            raise
        return resolved
    finally:
        staging.unlink(missing_ok=True)


def reregister_profile_gc_roots(profiles_dir, *, guix_bin=None):
    """Restore indirect roots at their permanent paths without rewriting aliases."""
    report = {"reregistered": [], "missing": [], "warnings": []}
    try:
        if profiles_dir.is_symlink() or not profiles_dir.is_dir():
            return report
        links = sorted(profiles_dir.iterdir())
    except OSError as error:
        report["warnings"].append(f"{profiles_dir}: {error}")
        return report

    for link in links:
        try:
            if not link.is_symlink() or not os.readlink(link).startswith(STORE_PREFIX):
                continue
            if not link.exists():
                report["missing"].append(link.name)
                continue
            target = link.resolve(strict=True)
            if not str(target).startswith(STORE_PREFIX):
                raise BoxError("profile link resolves outside the Guix store")
            register_runtime_gc_root(link, target, guix_bin=guix_bin)
            report["reregistered"].append(link.name)
        except (BoxError, OSError, RuntimeError) as error:
            report["warnings"].append(f"{link.name}: {error}")
    return report


def profile_root_warnings(report):
    if report["missing"]:
        yield "Guix profile generations collected while in trash: " + ", ".join(report["missing"])
    for warning in report["warnings"]:
        yield f"could not re-register Guix profile GC root {warning}"
