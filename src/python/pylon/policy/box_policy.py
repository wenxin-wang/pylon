"""Read the initial box policy format, without applying resource grants.

Source updates read blobs from the exact approved commit. Local checks use
directory descriptors and never follow links inside the source's boxes tree.
Both readers call the same field validation; neither executes source code.
"""

from dataclasses import dataclass
import os
from pathlib import Path
import re
import stat
import subprocess
import tomllib

BOX_NAME = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+)*")
REPOSITORY = re.compile(r"[A-Za-z0-9][A-Za-z0-9-]{0,38}/[A-Za-z0-9_.-]{1,100}")
OID = re.compile(r"(?:[0-9a-f]{40}|[0-9a-f]{64})")


class Error(Exception):
    pass


@dataclass(frozen=True)
class Policy:
    repositories: tuple[str, ...] = ()


def fail(source, path, field, reason):
    # Do not include source file contents or TOML parser error messages.
    raise Error(f"{source}: {path}: {field}: {reason}")


def box_name(filename, source):
    if not filename.endswith(".toml") or not BOX_NAME.fullmatch(filename[:-5]):
        fail(source, "boxes", "filename", "expected <lowercase-box-name>.toml")
    return filename[:-5]


def parse(data, *, source, path):
    try:
        document = tomllib.loads(data.decode("utf-8"))
    except UnicodeDecodeError:
        fail(source, path, "document", "expected UTF-8")
    except tomllib.TOMLDecodeError:
        fail(source, path, "document", "invalid TOML")
    if document.keys() - {"version", "github"}:
        fail(source, path, "document", "unknown field")
    if type(document.get("version")) is not int or document["version"] != 1:
        fail(source, path, "version", "expected integer 1")
    github = document.get("github", {})
    if not isinstance(github, dict):
        fail(source, path, "github", "expected a table")
    if github.keys() - {"repositories"}:
        fail(source, path, "github", "unknown field")
    repositories = github.get("repositories", [])
    if not isinstance(repositories, list):
        fail(source, path, "github.repositories", "expected an array")
    canonical = []
    for index, repository in enumerate(repositories):
        field = f"github.repositories[{index}]"
        if not isinstance(repository, str) or not REPOSITORY.fullmatch(repository):
            fail(source, path, field, "expected owner/repo without URL, path or wildcard")
        name = repository.split("/")[1].lower()
        if name in (".", "..") or name.endswith(".git"):
            fail(source, path, field, "invalid repository name or .git suffix")
        repository = repository.lower()
        if repository in canonical:
            fail(source, path, field, "duplicate repository after lowercase conversion")
        canonical.append(repository)
    return Policy(tuple(canonical))


def combine(sources):
    """Reject duplicate box declarations, including equal or empty grants."""
    policies, owners = {}, {}
    for source, found in sources:
        for name, policy in found.items():
            if name in policies:
                fail(source, f"boxes/{name}.toml", "source",
                     f"box also declared by {owners[name]}")
            policies[name], owners[name] = policy, source
    return policies


def git(checkout, source, *args, git_bin="git"):
    try:
        result = subprocess.run([git_bin, "-C", str(checkout), *args], capture_output=True)
    except OSError:
        fail(source, "boxes", "git", "cannot read committed policy")
    if result.returncode:
        fail(source, "boxes", "git", "cannot read committed policy")
    return result.stdout


def entries(data, source):
    found = []
    for entry in data.split(b"\0"):
        if not entry:
            continue
        try:
            metadata, filename = entry.split(b"\t", 1)
            mode, kind, oid = metadata.decode("ascii").split(" ")
            filename = filename.decode("utf-8")
        except (ValueError, UnicodeError):
            fail(source, "boxes", "git", "invalid tree entry or filename encoding")
        found.append((mode, kind, oid, filename))
    return found


def from_git(checkout, commit, *, source=None, only=None):
    """Read immutable objects; runtime callers may validate only their box's file."""
    source = str(checkout) if source is None else source
    if not isinstance(commit, str) or not OID.fullmatch(commit):
        fail(source, "boxes", "commit", "expected a full commit ID")
    root = entries(git(checkout, source, "ls-tree", "-z", commit, "--", "boxes"), source)
    if not root:
        return {}
    if len(root) != 1 or root[0][0:2] != ("040000", "tree"):
        fail(source, "boxes", "type", "expected a directory")
    policies = {}
    for mode, kind, oid, filename in entries(
            git(checkout, source, "ls-tree", "-z", root[0][2]), source):
        if only is not None and filename != f"{only}.toml":
            continue
        name = box_name(filename, source)
        if kind != "blob" or mode not in ("100644", "100755"):
            fail(source, f"boxes/{filename}", "type", "expected a regular file")
        policies[name] = parse(git(checkout, source, "cat-file", "blob", oid),
                               source=source, path=f"boxes/{filename}")
    return policies


def fingerprint(info):
    return (info.st_dev, info.st_ino, info.st_mode, info.st_size,
            info.st_mtime_ns, info.st_ctime_ns)


def from_directory(root, *, source=None):
    """Check a local source, refusing links, special files and observed changes."""
    root = Path(root)
    source = str(root) if source is None else source
    root_fd = boxes_fd = None
    path = "boxes"
    try:
        root_fd = os.open(root, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        root_info = fingerprint(os.fstat(root_fd))
        try:
            boxes_fd = os.open("boxes", os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW,
                               dir_fd=root_fd)
        except FileNotFoundError:
            return {}
        boxes_info = fingerprint(os.fstat(boxes_fd))
        names = sorted(os.listdir(boxes_fd))
        policies, files = {}, {}
        for filename in names:
            name = box_name(filename, source)
            path = f"boxes/{filename}"
            # NONBLOCK prevents a FIFO from hanging before fstat can reject it.
            fd = os.open(filename, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK,
                         dir_fd=boxes_fd)
            with os.fdopen(fd, "rb") as stream:
                before = os.fstat(stream.fileno())
                if not stat.S_ISREG(before.st_mode):
                    fail(source, path, "type", "expected a regular file")
                data = stream.read()
                files[filename] = fingerprint(before)
                if fingerprint(os.fstat(stream.fileno())) != files[filename]:
                    fail(source, path, "state", "file changed during check; retry")
            policies[name] = parse(data, source=source, path=path)
        for filename, info in files.items():
            path = f"boxes/{filename}"
            if fingerprint(os.stat(filename, dir_fd=boxes_fd, follow_symlinks=False)) != info:
                fail(source, path, "state", "file changed during check; retry")
        path = "boxes"
        if (fingerprint(os.stat("boxes", dir_fd=root_fd, follow_symlinks=False)) != boxes_info
                or fingerprint(os.stat(root, follow_symlinks=False)) != root_info):
            fail(source, path, "state", "directory changed during check; retry")
        return policies
    except (OSError, UnicodeError):
        fail(source, path, "filesystem", "cannot read regular policy files without links")
    finally:
        if boxes_fd is not None:
            os.close(boxes_fd)
        if root_fd is not None:
            os.close(root_fd)
