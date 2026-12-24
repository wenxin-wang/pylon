"""Offline Paseo smoke test for schedule-guard. Run with PYTHONPATH=src/python python3 <this file>."""

from datetime import datetime
import fcntl
from http.server import ThreadingHTTPServer
import os
from pathlib import Path
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time

from pylon.agent_connect.paseo import BEIJING

sys.path.insert(0, str(Path(__file__).resolve().parent / "agent_connect"))
from check_paseo import Model, running, sandbox  # noqa: E402


PYLON = str(Path(__file__).resolve().parents[3] / "bin/pylon")


def _active_agent_ids(paseo):
    return {row["id"] for row in paseo.cli("ls", "--global")}


def _wait_until(predicate, timeout=15.0):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if predicate():
            return
        time.sleep(0.2)
    raise AssertionError("condition not met before timeout")


def check(root, model):
    paseo = sandbox(root, model.server_port)
    state = root / "guard-state"
    flags = ["--paseo", str(paseo.path), "--state", str(state)]

    with running(paseo):
        schedule = paseo.cli(
            "schedule", "create",
            "--cwd", str(root / "daily"),
            "--name", "每日调研",
            "--provider", "codex",
            "--cron", f"0 {(datetime.now(BEIJING).hour + 2) % 24} * * *",
            "--timezone", "Asia/Shanghai",
            "guard-check",
        )["id"]

        def run_in_active_agent(*cmd_args):
            row, = [r for r in paseo.cli("ls", "--global") if r["status"] == "running"]
            env = dict(paseo.env, PASEO_AGENT_ID=row["id"], PASEO_WORKSPACE_ID=row["workspaceId"])
            subprocess.run([PYLON, "schedule-guard", *cmd_args, *flags], check=True, env=env)
            return row

        with subprocess.Popen(
            [PYLON, "schedule-guard", "serve", "--interval", "1", *flags],
            env=paseo.env,
        ) as guard:
            try:
                # 1. Registered and marked done -> stays archived.
                def ok_turn(history):
                    run_in_active_agent("register", "--note", "正常完成")
                    run_in_active_agent("done")
                    return "ok"

                model.reply = ok_turn
                paseo.cli("schedule", "run-once", schedule)
                time.sleep(2.5)
                assert not _active_agent_ids(paseo), "completed run should stay archived"
                print("PASS  登记并标记完成的定时任务保持自动归档")

                # 2. Registered and marked failed -> automatically reopened with title prefix.
                failed_agent = {}

                def fail_turn(history):
                    row = run_in_active_agent("register")
                    run_in_active_agent("fail", "--note", "微信未送达")
                    failed_agent["id"] = row["id"]
                    failed_agent["workspace"] = row["workspaceId"]
                    return "weixin failed"

                model.reply = fail_turn
                paseo.cli("schedule", "run-once", schedule)
                _wait_until(lambda: failed_agent["id"] in _active_agent_ids(paseo))
                workspaces = paseo.cli("workspace", "ls")
                reopened = next(w for w in workspaces if w["workspaceId"] == failed_agent["workspace"])
                assert reopened["name"].startswith("【失败·微信未送达】"), reopened
                print("PASS  主动标记失败的定时任务自动取消归档并带上失败标题")

                # 3. Human re-archives it -> service never reopens it again.
                paseo.cli("workspace", "archive", failed_agent["workspace"])
                time.sleep(2.5)
                assert failed_agent["id"] not in _active_agent_ids(paseo)
                print("PASS  人手动再次归档后不会重复弹回")

                # 4. Registered and left open (no done, no fail) -> automatically reopened.
                open_agent = {}

                def open_turn(history):
                    row = run_in_active_agent("register")
                    open_agent["id"] = row["id"]
                    open_agent["workspace"] = row["workspaceId"]
                    return "stopped early"

                model.reply = open_turn
                paseo.cli("schedule", "run-once", schedule)
                _wait_until(lambda: open_agent["id"] in _active_agent_ids(paseo))
                workspaces = paseo.cli("workspace", "ls")
                reopened = next(w for w in workspaces if w["workspaceId"] == open_agent["workspace"])
                assert reopened["name"].startswith("【未完成】"), reopened
                print("PASS  已登记但未标记完成的定时任务自动取消归档")
            finally:
                guard.terminate()
                guard.wait(timeout=10)


def main():
    net = os.readlink("/proc/self/ns/net")
    if len(sys.argv) == 1:
        os.execlp("unshare", "unshare", "-Urn", sys.executable, "-u", __file__, net)
    if net == sys.argv[1] or socket.if_nameindex() != [(1, "lo")]:
        raise SystemExit("Test network is not isolated")
    with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as sock:
        fcntl.ioctl(sock, 0x8914, struct.pack("16sh22x", b"lo", 1))
    os.umask(0o077)
    with tempfile.TemporaryDirectory(dir="/tmp") as tmp, ThreadingHTTPServer(("127.0.0.1", 0), Model) as model:
        model.histories = []
        threading.Thread(target=model.serve_forever, daemon=True).start()
        try:
            check(Path(tmp), model)
        finally:
            model.shutdown()


if __name__ == "__main__":
    main()
