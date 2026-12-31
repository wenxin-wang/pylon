"""Talk only to the current box's Paseo. Use one connection through check and send."""

import base64
from contextlib import contextmanager
from dataclasses import dataclass
from datetime import datetime, timedelta, timezone
import json
import os
from pathlib import Path
import socket
import time
import uuid

from pylon.box.config import BoxError
from pylon.box.paseo import _ws_recv_frame, _ws_send_text


BEIJING = timezone(timedelta(hours=8))
ANSWER_TIMEOUT = 600


class Unavailable(Exception):
    """A safe, actionable explanation. Do not expose daemon errors to chat."""


class RequestError(Unavailable):
    """Paseo replied with an RPC error on an otherwise live connection."""


def local_time(stamp):
    value = datetime.fromisoformat(stamp)
    if value.tzinfo is None:
        raise Unavailable("运行时间缺少时区。")
    return value.astimezone(BEIJING)


@dataclass(frozen=True)
class Target:
    server: str
    workspace: str
    agent: str
    directory: str
    schedule: str | None
    run: str | None


def find(runs, day, run_id=None):
    matches = [r for r in runs if r["status"] == "succeeded" and r["agentId"]
               and r["workspaceId"] and local_time(r["startedAt"]).date() == day
               and (not run_id or run_id == r["id"])]
    if not matches:
        raise Unavailable("当天没有找到对应的成功记录。")
    if len(matches) > 1:
        options = "\n".join(f'{local_time(r["startedAt"]):%H:%M:%S}  --run {r["id"]}' for r in matches)
        raise Unavailable(f"当天有多次运行，请指定一次（北京时间）。\n{options}")
    return matches[0]


@contextmanager
def connect(path):
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(10)
            conn.connect(str(path))
            yield Paseo(conn)
    except (OSError, BoxError, ValueError, KeyError, TypeError, AttributeError) as error:
        raise Unavailable("无法确认 Paseo 状态，请到原会话查看。") from error


class Paseo:
    def __init__(self, conn):
        self.conn = conn
        self.buf = bytearray()
        deadline = time.monotonic() + 10
        key = base64.b64encode(os.urandom(16)).decode()
        conn.sendall((
            "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
            "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
            f"Sec-WebSocket-Key: {key}\r\n\r\n"
        ).encode())
        while b"\r\n\r\n" not in self.buf:
            chunk = conn.recv(4096)
            if not chunk or len(self.buf) > 16384 or time.monotonic() >= deadline:
                raise Unavailable("无法连接 Paseo。")
            self.buf.extend(chunk)
        head, _, self.buf = self.buf.partition(b"\r\n\r\n")
        if b" 101 " not in head.split(b"\r\n", 1)[0]:
            raise Unavailable("Paseo 拒绝连接。")
        # Paseo only exposes non-legacy providers (e.g. antigravity) to clients
        # that advertise all_providers in hello (when appVersion is omitted).
        _ws_send_text(conn, dict(type="hello", clientId=uuid.uuid4().hex,
                                 clientType="cli", protocolVersion=1,
                                 capabilities={"all_providers": True}))
        kind, data = self.receive(deadline)
        if kind != "status" or data.get("status") != "server_info" or not data.get("serverId"):
            raise Unavailable("无法确认 Paseo 身份。")
        self.server = data["serverId"]

    def receive(self, deadline):
        while (remaining := deadline - time.monotonic()) > 0:
            self.conn.settimeout(remaining)
            opcode, raw = _ws_recv_frame(self.conn, self.buf)
            if opcode == 8:
                raise Unavailable("Paseo 连接已断开，请到原会话查看。")
            if opcode == 9:
                mask = os.urandom(4)
                pong = bytes(b ^ mask[i % 4] for i, b in enumerate(raw))
                self.conn.sendall(bytes([0x8A, 0x80 | len(raw)]) + mask + pong)
            if opcode == 1:
                msg = json.loads(raw).get("message", {})
                return msg.get("type"), msg.get("payload", {})
        raise Unavailable("等待超时，请到 Paseo 查看。")

    def request(self, method, **fields):
        request = uuid.uuid4().hex
        self.conn.settimeout(10)
        _ws_send_text(self.conn, {"type": "session", "message": {
            "type": method, "requestId": request, **fields,
        }})
        return request

    def call(self, method, **fields):
        request = self.request(method, **fields)
        response = (method.removesuffix("request") + "response"
                    if method.endswith("request") else method + "/response")
        deadline = time.monotonic() + 15
        while True:
            kind, data = self.receive(deadline)
            if data.get("requestId") == request:
                if kind != response or data.get("error"):
                    raise RequestError("Paseo 无法完成请求，请到原会话查看。")
                return data

    def schedule(self, sid):
        record = self.call("schedule/inspect", scheduleId=sid)["schedule"]
        if not record or record["id"] != sid:
            raise Unavailable("找不到原任务。")
        return record

    def lookup(self, selector, day, run_id):
        schedules = self.call("schedule/list")["schedules"]
        ids = [s["id"] for s in schedules if selector in (s["id"], s["name"])]
        if len(ids) != 1:
            raise Unavailable("没有唯一匹配的定时任务，请核对任务 ID。")
        record = self.schedule(ids[0])
        if record["target"]["type"] != "new-agent":
            raise Unavailable("请选择每次新建会话的任务。")
        run = find(record["runs"], day, run_id)
        return Target(self.server, run["workspaceId"], run["agentId"],
                      record["target"]["config"]["cwd"], ids[0], run["id"])

    def identify(self, agent, workspace):
        if not agent or not workspace:
            raise Unavailable("请从 Paseo 会话内发送。")
        data = self.call("fetch_agent_request", agentId=agent)
        row = data["agent"]
        if not row or row["id"] != agent or row["workspaceId"] != workspace:
            raise Unavailable("原会话已不存在或工作区不匹配。")
        labels = row.get("labels") or {}
        target = Target(self.server, workspace, agent, row["cwd"],
                        labels.get("paseo.schedule-id"), labels.get("paseo.schedule-run"))
        return target, row, data.get("project") or {}

    def origin(self):
        target, row, _ = self.identify(os.getenv("PASEO_AGENT_ID"), os.getenv("PASEO_WORKSPACE_ID"))
        if row.get("archivedAt"):
            raise Unavailable("会话已归档。")
        return target

    def scheduled_run(self, target):
        record = self.schedule(target.schedule)
        run = next((r for r in record["runs"] if r["id"] == target.run), None)
        if not run or run["agentId"] != target.agent or run["workspaceId"] != target.workspace:
            raise Unavailable("原运行记录已失效。")
        return record, run

    def notice_name(self, target, name):
        if not target.schedule:
            return name
        record, run = self.scheduled_run(target)
        title = f'{name} · {local_time(run["startedAt"]).date()}'
        if len(title) > 64:
            raise Unavailable("定时任务自称过长，请为日期预留 13 个字。")
        if record["target"]["type"] == "new-agent" and run["status"] == "running":
            result = self.call("workspace.title.set.request", workspaceId=target.workspace, title=title)
            if result["workspaceId"] != target.workspace or not result.get("accepted"):
                raise Unavailable("无法为本次调研设置工作区名。")
        return title

    def prepare(self, target):
        if target.server != self.server:
            raise Unavailable("盒子的 Paseo 身份已改变。")
        # A schedule can publish while running. Paseo archives its workspace
        # just before marking the run complete. Never race that cleanup.
        deadline = time.monotonic() + 90
        if target.schedule:
            while True:
                record, run = self.scheduled_run(target)
                if run["status"] != "running":
                    break
                if time.monotonic() >= deadline:
                    raise Unavailable("定时任务还没结束，请稍后再问。")
                time.sleep(1)

        current, row, project = self.identify(target.agent, target.workspace)
        if current != target or not Path(target.directory).is_dir():
            raise Unavailable("原会话或工作目录已改变。")
        recovery = self.call("workspace.recovery.inspect.request", workspaceId=target.workspace)["state"]
        if recovery["workspaceId"] != target.workspace:
            raise Unavailable("工作区不匹配。")
        archived = row.get("archivedAt")
        if recovery.get("reason") == "workspace_not_archived":
            # Sending to the original agent also unarchives it. Keep that
            # implicit recovery limited to ordinary sessions.
            if not archived or (target.schedule is None and target.run is None):
                return
            raise Unavailable("定时任务会话已归档，请到 Paseo 手动恢复。")
        if (not archived or not target.schedule or recovery.get("action") != "unarchive"
                or recovery["kind"] != "recoverable"):
            raise Unavailable("无法直接取消归档，请到 Paseo 查看。")
        config = record["target"].get("config", {})
        if (record["target"]["type"] != "new-agent" or config.get("isolation", "local") != "local"
                or config.get("archiveOnFinish", True) is not True or config.get("cwd") != target.directory
                or project.get("checkout", {}).get("isPaseoOwnedWorktree") is not False
                or run["status"] != "succeeded"
                or not local_time(run["startedAt"]) <= local_time(archived) <= local_time(run["endedAt"])):
            raise Unavailable("非自动归档或会话后来又归档了，请到 Paseo 手动恢复。")
        result = self.call("workspace.recovery.restore.request", workspaceId=target.workspace)
        current, row, _ = self.identify(target.agent, target.workspace)
        if (result.get("accepted") is not True or result["workspaceId"] != target.workspace
                or current != target or row.get("archivedAt")):
            raise Unavailable("Paseo 未确认原会话恢复。")

    def ask(self, target, question, *, channel="weixin"):
        self.prepare(target)
        agent = target.agent
        subscription = self.call("agent.timeline.set_subscription.request", agentIds=[agent])
        if subscription["agentIds"] != [agent]:
            raise Unavailable("无法跟踪原会话。")
        mid = str(uuid.uuid4())
        prefix = "【飞书追问】" if channel == "feishu" else "【微信追问】"
        prompt = prefix + question
        request = self.request("send_agent_message_request", agentId=agent, text=prompt,
                               messageId=mid, activeTurnBehavior="queue")
        # Events can arrive before the acknowledgement. Require both.
        deadline = time.monotonic() + ANSWER_TIMEOUT
        accepted = False
        turn = Turn(mid, prompt)
        while not accepted or not turn.finished:
            kind, data = self.receive(deadline)
            if data.get("requestId") == request:
                if (kind != "send_agent_message_response" or data.get("accepted") is not True
                        or data["agentId"] != agent or data.get("messageId") != mid
                        or data.get("activeTurnBehavior") != "queue"):
                    raise Unavailable("无法确认追问是否已投递，请去 Paseo 查看。")
                accepted = True
            if kind == "agent_stream" and data.get("agentId") == agent:
                turn.observe(data["event"])
        # A failed history write can drop a delta while Paseo still emits
        # turn_completed. Require a clean finish before quoting any text.
        current, row, _ = self.identify(agent, target.workspace)
        if (current != target or row.get("status") != "idle" or row.get("lastError")
                or row.get("activeTurn") or row.get("archivedAt")):
            raise Unavailable("无法确认回答完整，请到 Paseo 查看。")
        return turn.answer


def projected_prompt(item):
    # Paseo's agent-messages/envelope projects peer messages, notifications,
    # heartbeats and change updates into the timeline as completed tool calls.
    return item.get("type") == "tool_call" and (
        "agentMessage" in item or item.get("callId", "").startswith(
            ("paseo-agent-message:", "paseo-system:", "paseo-change-request:")
        )
    )


class Turn:
    """Forward only the last assistant text from one unambiguous, completed turn."""

    def __init__(self, mid, prompt):
        self.mid = mid
        self.prompt = prompt
        self.turn = None
        self.fragments = {}
        self.candidate = None
        self.answer = None
        self.finished = False
        self.other_prompts = set()

    def observe(self, event):
        kind = event["type"]
        item = event.get("item", {})
        tid = event.get("turnId")
        user = item.get("type") == "user_message"
        if kind == "timeline" and (user or projected_prompt(item)):
            if self.turn and (not tid or tid == self.turn):
                raise Unavailable("这轮还有其他提问，请去 Paseo 查看。")
            if user and self.mid in (item.get("clientMessageId"), item.get("messageId")):
                if (not tid or self.turn or tid in self.other_prompts or None in self.other_prompts
                        or item["text"] != self.prompt
                        or item.get("clientMessageId", self.mid) != self.mid):
                    raise Unavailable("无法区分这次追问，请去 Paseo 查看。")
                self.turn = tid
            else:
                self.other_prompts.add(tid)
            return
        if not self.turn or tid != self.turn:
            return
        if kind in ("turn_failed", "turn_canceled"):
            raise Unavailable("本轮未完成，请去 Paseo 查看。")
        if kind == "timeline":
            if item.get("type") == "assistant_message":
                # Paseo coalesces deltas for a short interval, not for the
                # whole turn. Boundaries may fall on whitespace or negation.
                message = item.get("messageId")
                if self.fragments and (not message or None in self.fragments):
                    raise Unavailable("无法区分多段回答，请到 Paseo 查看。")
                self.candidate = self.fragments.setdefault(message or None, [])
                self.candidate.append(item["text"])
            elif item.get("type") in ("tool_call", "reasoning"):
                # Pre-tool progress alone is not an answer. A later delta
                # with the same ID can still finish the interrupted sentence.
                self.candidate = None
        if kind == "turn_completed":
            self.answer = "".join(self.candidate or ()).strip()
            if not self.answer:
                raise Unavailable("本轮没有文字回答，请去 Paseo 查看。")
            self.finished = True
