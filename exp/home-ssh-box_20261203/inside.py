"""Disposable box worker. JSON on stdio keeps every request in one live namespace."""

import json
import os
from pathlib import Path
import sqlite3
import subprocess
import sys


def request(message):
    home = Path.home()
    if message["action"] == "run":
        result = subprocess.run(message["argv"], text=True, capture_output=True,
                                stdin=subprocess.DEVNULL, timeout=message.get("timeout", 15))
        return {"returncode": result.returncode, "stdout": result.stdout,
                "stderr": result.stderr}
    if message["action"] == "inspect":
        return {"uid": os.getuid(), "gid": os.getgid(), "home": str(home),
                "namespaces": {name: os.readlink(f"/proc/self/ns/{name}")
                               for name in ("mnt", "pid", "user")},
                "visible": {path: Path(path).exists() for path in message["paths"]},
                "socket": os.environ["SSH_AUTH_SOCK"],
                "socket_inode": Path(os.environ["SSH_AUTH_SOCK"]).stat().st_ino}
    if message["action"] == "seed":
        # Synthetic trust data, NOT a claim that a real coding agent accepted it.
        settings = home / ".config/pylon-probe/settings.toml"
        settings.parent.mkdir(parents=True)
        settings.write_text('[trust]\nproject = "approved-fixture"\n')
        database = home / ".local/state/pylon-probe/state.sqlite3"
        database.parent.mkdir(parents=True)
        with sqlite3.connect(database) as connection:
            connection.execute("pragma journal_mode=wal")
            connection.execute("create table sessions (message text)")
            connection.execute("insert into sessions values ('persistent fixture')")
        Path("/tmp/generation-one").write_text("ephemeral")
        return {"seeded": True}
    if message["action"] == "read":
        with sqlite3.connect(home / ".local/state/pylon-probe/state.sqlite3") as connection:
            rows = connection.execute("select message from sessions").fetchall()
        return {"settings": (home / ".config/pylon-probe/settings.toml").read_text(),
                "rows": rows, "old_tmp": Path("/tmp/generation-one").exists()}
    raise ValueError("unknown action")


for line in sys.stdin:
    try:
        response = {"result": request(json.loads(line))}
    except Exception as error:
        response = {"error": f"{type(error).__name__}: {error}"}
    print(json.dumps(response), flush=True)
