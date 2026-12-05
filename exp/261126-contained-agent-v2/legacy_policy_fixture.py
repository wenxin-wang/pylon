"""Build synthetic persisted formats 2/3 without the production path resolver."""

import json
import os


def legacy_policy_fixture(state):
    data = json.loads((state / "fixture.json").read_text())
    old_name = "instructions"
    old_mount = f"/run/box-{old_name}"
    for directory in (".codex", ".claude", ".agents"):
        for entry in (state / "home" / directory).rglob("*"):
            if entry.is_symlink():
                target = os.readlink(entry)
                if target.startswith("/run/box-agent-policy/"):
                    entry.unlink()
                    entry.symlink_to(target.replace("/run/box-agent-policy", old_mount, 1))
    (state / "agent-policy").rename(state / old_name)
    lock = state / f"{old_name}.lock"
    if (state / "agent-policy.lock").exists():
        (state / "agent-policy.lock").rename(lock)
    data["format"] = {4: 2, 5: 3}[data["format"]]
    (state / "fixture.json").write_text(json.dumps(data) + "\n")
    return state / old_name, lock, ".instruction-building-"
