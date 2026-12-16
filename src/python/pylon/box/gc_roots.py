"""Keep running profiles alive independently of the selected generation."""

import os
from pathlib import Path
import shutil
import subprocess

from pylon.box.config import BoxError, ensure_private_dir

REGISTER_ROOT = Path(__file__).resolve().parents[3] / "guix/pylon/register-root.scm"
SYSTEM_GUIX = Path("/run/current-system/profile/bin/guix")


def register_runtime_gc_root(root_link, target_profile, *, guix_bin=None):
    resolved = Path(target_profile).resolve(strict=True)
    ensure_private_dir(root_link.parent, os.getuid())
    root_link.unlink(missing_ok=True)
    if not str(resolved).startswith("/gnu/store/"):
        root_link.symlink_to(resolved)
        return resolved

    guix = guix_bin
    if guix is None:
        guix = SYSTEM_GUIX if os.access(SYSTEM_GUIX, os.X_OK) else shutil.which("guix")
    if not guix:
        raise BoxError("guix is required to register runtime GC roots")
    if not REGISTER_ROOT.is_file():
        raise BoxError(f"missing GC root registration script: {REGISTER_ROOT}")
    try:
        result = subprocess.run(
            [str(guix), "repl", "--", str(REGISTER_ROOT), str(resolved), str(root_link)],
            capture_output=True, text=True,
        )
    except OSError as error:
        raise BoxError(f"cannot run guix to register {root_link}: {error}") from error
    if result.returncode:
        raise BoxError(f"failed to register GC root {root_link}: {result.stderr.strip()}")
    return resolved
