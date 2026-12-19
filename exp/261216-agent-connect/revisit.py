"""Find or reopen a completed Paseo schedule run on one explicit box socket."""

import argparse
import base64
from dataclasses import dataclass
from datetime import date, datetime, timedelta, timezone
import json
import os
from pathlib import Path
import socket
import subprocess
import time
import uuid

from pylon.box.paseo import _ws_recv_frame, _ws_send_text
from pylon.box.config import BoxError


BEIJING = timezone(timedelta(hours=8))


class Unavailable(Exception):
    """The original conversation cannot be identified or safely reopened."""


def local_time(value):
    stamp = datetime.fromisoformat(value)
    if stamp.tzinfo is None:
        raise Unavailable("运行记录缺少时区。")
    return stamp.astimezone(BEIJING)


@dataclass(frozen=True)
class Run:
    schedule: str
    run: str
    workspace: str
    agent: str
    started: datetime
    ended: datetime
    directory: str

    def title(self, name):
        return f"{name} · {self.started.date()}"


class Paseo:
    def __init__(self, path, env=None):
        self.path = Path(path).absolute()
        self.env = env

    def cli(self, *args):
        if not self.path.is_socket():
            raise Unavailable("盒子的 Paseo 不在线。")
        try:
            result = subprocess.run(
                ["paseo", "--host", f"unix://{self.path}", *args, "--json"],
                capture_output=True, env=self.env, timeout=90,
            )
        except (subprocess.TimeoutExpired, OSError) as error:
            raise Unavailable("Paseo 未确认结果，请先查看原会话。") from error
        if result.returncode:
            raise Unavailable(f"Paseo {args[0]} 失败，请到原盒子检查。")
        return json.loads(result.stdout)

    def schedule_id(self, selector):
        matches = [row["id"] for row in self.cli("schedule", "ls", "--all")
                   if selector in (row["id"], row["name"])]
        if len(matches) != 1:
            raise Unavailable("没有唯一匹配的定时任务，请核对任务 ID。")
        return matches[0]

    def runs(self, schedule):
        info = self.cli("schedule", "inspect", schedule)
        target = info["target"]
        config = target["config"]
        if (info["id"] != schedule or target["type"] != "new-agent"
                or config.get("isolation", "local") != "local"
                or config.get("archiveOnFinish", True) is not True):
            raise Unavailable("只接续使用项目目录、完成后自动归档的独立定时会话。")
        return [
            Run(schedule, r["id"], r["workspaceId"], r["agentId"],
                local_time(r["startedAt"]), local_time(r["endedAt"]), config["cwd"])
            for r in info["runs"]
            if r["status"] == "succeeded" and r["workspaceId"] and r["agentId"]
        ]

    def recovery(self, action, workspace):
        try:
            return self._request(action, workspace)
        except (OSError, BoxError, ValueError) as error:
            raise Unavailable("无法确认工作区状态，请在 Paseo 查看。") from error

    def _request(self, action, workspace):
        # The 0.21.3 CLI has no workspace unarchive command. Use the app's RPC.
        request = uuid.uuid4().hex
        method = f"workspace.recovery.{action}"
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(10)
            conn.connect(str(self.path))
            key = base64.b64encode(os.urandom(16)).decode()
            conn.sendall((
                "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
                "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
                f"Sec-WebSocket-Key: {key}\r\n\r\n"
            ).encode())
            buf = bytearray()
            while b"\r\n\r\n" not in buf:
                chunk = conn.recv(4096)
                if not chunk or len(buf) > 16384:
                    raise Unavailable("无法连接 Paseo。")
                buf.extend(chunk)
            head, _, buf = buf.partition(b"\r\n\r\n")
            if b" 101 " not in head.splitlines()[0]:
                raise Unavailable("Paseo 拒绝连接。")
            _ws_send_text(conn, dict(type="hello", clientId=uuid.uuid4().hex,
                                     clientType="cli", protocolVersion=1, capabilities={}))
            _ws_recv_frame(conn, buf)
            _ws_send_text(conn, {"type": "session", "message": {
                "type": method + ".request", "requestId": request, "workspaceId": workspace,
            }})
            deadline = time.monotonic() + 10
            while time.monotonic() < deadline:
                opcode, raw = _ws_recv_frame(conn, buf)
                if opcode == 8:
                    break
                if opcode != 1:
                    continue
                message = json.loads(raw).get("message", {})
                if message.get("type") != method + ".response":
                    continue
                data = message["payload"]
                if data.get("requestId") == request:
                    return data
            raise Unavailable("Paseo 未确认恢复状态。")

    def agent(self, run):
        for row in self.cli("ls", "--global", "--all"):
            if row["id"] == run.agent and row["workspaceId"] == run.workspace:
                labels = row.get("labels", {})
                if (labels.get("paseo.schedule-id") == run.schedule
                        and labels.get("paseo.schedule-run") == run.run):
                    return row
        raise Unavailable("原会话已不在这个工作区，或运行记录不匹配。")

    def reopen(self, run):
        if run not in self.runs(run.schedule):
            raise Unavailable("调研记录已失效。")
        agent = self.agent(run)
        details = self.cli("inspect", run.agent)
        if (details["Id"] != run.agent or details["Cwd"] != run.directory
                or details["Worktree"] is not None):
            raise Unavailable("原项目目录不匹配。")
        state = self.recovery("inspect", run.workspace)["state"]
        if state["workspaceId"] != run.workspace:
            raise Unavailable("工作区不匹配。")
        if state.get("reason") == "workspace_not_archived" and not agent["archivedAt"]:
            return
        if state.get("kind") != "recoverable" or state.get("action") != "unarchive":
            raise Unavailable("原会话无法直接恢复，请到 Paseo 查看。")
        # Paseo archives before recording the end of the run. A later archive
        # may be the human putting a finished conversation away again.
        archived = agent["archivedAt"]
        if not archived or not run.started <= local_time(archived) <= run.ended:
            raise Unavailable("会话后来又归档了，请到 Paseo 手动恢复。")
        reply = self.recovery("restore", run.workspace)
        if (reply.get("accepted") is not True or reply.get("workspaceId") != run.workspace
                or self.agent(run)["archivedAt"]):
            raise Unavailable("Paseo 未确认原会话恢复。")


def find(runs, day, run_id=None):
    matches = [r for r in runs if r.started.date() == day and (not run_id or r.run == run_id)]
    if not matches:
        raise Unavailable("当天没有找到对应的成功记录。")
    if len(matches) > 1:
        options = "\n".join(f"{r.started:%H:%M:%S}  --run {r.run}" for r in matches)
        raise Unavailable(f"当天有多次运行，请指定一次（北京时间）。\n{options}")
    return matches[0]


def main():
    parser = argparse.ArgumentParser(description="按北京时间查找 Paseo 调研。默认只查。")
    parser.add_argument("--socket", required=True, type=Path)
    parser.add_argument("schedule", help="Paseo 定时任务 ID 或完整名称")
    parser.add_argument("day", type=date.fromisoformat)
    parser.add_argument("--run", help="某一次运行的完整 ID")
    parser.add_argument("--restore", action="store_true", help="让原工作区重新出现在活动列表里")
    args = parser.parse_args()
    paseo = Paseo(args.socket)
    try:
        schedule = paseo.schedule_id(args.schedule)
        run = find(paseo.runs(schedule), args.day, args.run)
        if args.restore:
            paseo.reopen(run)
        print(f"{run.started:%Y-%m-%d %H:%M:%S}  workspace={run.workspace}  agent={run.agent}")
    except Unavailable as error:
        parser.exit(1, f"{error}\n")


if __name__ == "__main__":
    main()
