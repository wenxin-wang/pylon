"""Compare anonymous QEMU reads. Run from any directory with Python 3.11+ and Git."""

import datetime
import hashlib
import http.client
import json
import os
import re
import statistics
import subprocess
import tempfile
import time

REPOS = {"github.com": "qemu/qemu", "gitlab.com": "qemu-project/qemu"}
COMMIT = "ae35f033b874c627d81d51070187fbf55f0bf1a7"  # QEMU v9.2.0
LICENSE = "dc626520dcd53a22f727af3ee42c770e56c97a64fe3adb063799d8ab032fe551"


class InvalidSample(Exception):
    pass


def http_read(site, kind):
    repo = REPOS[site]
    host, path = site, "/" + repo
    if kind == "api":
        if site == "github.com":
            host, path = "api.github.com", "/repos/" + repo
        else:
            path = "/api/v4/projects/" + repo.replace("/", "%2F")
    elif kind == "file":
        if site == "github.com":
            host, path = "raw.githubusercontent.com", path + "/v9.2.0/COPYING.LIB"
        else:
            path += "/-/raw/v9.2.0/COPYING.LIB"

    start = time.monotonic()
    conn = http.client.HTTPSConnection(host, timeout=10)
    try:
        conn.request("GET", path, headers={"User-Agent": "forge-comparison"})
        response = conn.getresponse()
        if response.status != 200:
            raise InvalidSample(f"HTTP {response.status}")
        body = response.read()
        elapsed = time.monotonic() - start
    finally:
        conn.close()
    if kind == "api":
        key = "full_name" if site == "github.com" else "path_with_namespace"
        data = json.loads(body)
        if not isinstance(data, dict) or data.get(key) != repo:
            raise InvalidSample("unexpected repository")
    if kind == "file" and hashlib.sha256(body).hexdigest() != LICENSE:
        raise InvalidSample("different file")
    if kind == "html":
        title = body.lower().partition(b"<title>")[2].partition(b"</title>")[0]
        if b"qemu" not in title:
            raise InvalidSample("unexpected page")
    return elapsed, f"{len(body)} bytes"


def git_read(site, kind):
    url = f"https://{site}/{REPOS[site]}.git"
    with tempfile.TemporaryDirectory() as folder:
        env = {k: os.environ[k] for k in ("PATH", "SSL_CERT_FILE", "SSL_CERT_DIR") if k in os.environ}
        env.update(HOME=folder, GIT_CONFIG_NOSYSTEM="1", GIT_TERMINAL_PROMPT="0")

        def git(*args, timeout=18):
            return subprocess.run(
                ["git", *args], cwd=folder, env=env, timeout=timeout, check=True,
                capture_output=True, text=True,
            ).stdout.strip()

        if kind == "head":
            start = time.monotonic()
            head = git("ls-remote", url, "HEAD", timeout=12)
            elapsed = time.monotonic() - start
            if not re.fullmatch(r"[0-9a-f]{40}\tHEAD", head):
                raise InvalidSample("missing HEAD")
            return elapsed, head.split()[0]
        else:
            git("init", "-q")
            start = time.monotonic()
            git("fetch", "--quiet", "--no-tags", "--depth=1", "--filter=tree:0",
                url, "refs/tags/v9.2.0")
            elapsed = time.monotonic() - start
            if git("rev-parse", "FETCH_HEAD^{commit}") != COMMIT:
                raise InvalidSample("unexpected commit")
            types = git("cat-file", "--batch-all-objects", "--batch-check=%(objecttype)")
            if sorted(types.splitlines()) != ["commit", "tag"]:
                raise InvalidSample("expected only one commit and one tag")
            return elapsed, COMMIT


def compare(kinds, rounds):
    samples = {(kind, site): [] for kind in kinds for site in REPOS}
    for i in range(rounds):
        offset = i % len(kinds)
        for kind in kinds[offset:] + kinds[:offset]:
            read = git_read if kind in ("head", "fetch") else http_read
            for site in (reversed(REPOS) if i % 2 else REPOS):
                started = datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=8)))
                try:
                    seconds, detail = read(site, kind)
                    samples[kind, site].append(seconds)
                    result = f"{seconds:.3f}s {detail}"
                except InvalidSample as exc:
                    result = str(exc)
                except subprocess.CalledProcessError as exc:
                    result = f"Git exit {exc.returncode}"
                except (OSError, ValueError, http.client.HTTPException, subprocess.SubprocessError) as exc:
                    result = type(exc).__name__
                print(started.isoformat(timespec="seconds"), i + 1, kind, site, result, flush=True)
        if "head" in kinds:
            time.sleep(1)
    for (kind, site), times in samples.items():
        median = f"{statistics.median(times):.3f}s" if times else "n/a"
        print(kind, site, f"success={len(times)}/{rounds}", f"median={median}")


if __name__ == "__main__":
    compare(["head", "api", "html", "file"], 10)
    compare(["fetch"], 6)
