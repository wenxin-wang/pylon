"""Keep running profiles alive independently of the selected generation."""

import os
from pathlib import Path
import shutil
import subprocess

from pylon.box.config import BoxError, ensure_private_dir

REGISTER_ROOT = Path(__file__).resolve().parents[3] / "guix/pylon/register-root.scm"
SYSTEM_GUIX = Path("/run/current-system/profile/bin/guix")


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
    staging.unlink(missing_ok=True)
    try:
        if not str(resolved).startswith("/gnu/store/"):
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
