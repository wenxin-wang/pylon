"""Offline smoke test. Run with PYTHONPATH=src/python python3 <this file>."""

from contextlib import contextmanager
from datetime import datetime
import fcntl
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import signal
import sqlite3
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import uuid

import asyncio
import queue
from types import SimpleNamespace
from unittest.mock import patch

from pylon.agent_connect import host
from pylon.agent_connect.paseo import BEIJING, Unavailable

PYLON = str(Path(__file__).resolve().parents[4] / "bin/pylon")


class Sandbox:
    def __init__(self, path, env):
        self.path = path
        self.env = env

    def cli(self, *args):
        result = subprocess.run(["paseo", "--host", f"unix://{self.path}", *args, "--json"],
                                env=self.env, text=True, capture_output=True, timeout=40)
        if result.returncode:
            raise Unavailable(result.stdout + result.stderr)
        return json.loads(result.stdout)



class Model(BaseHTTPRequestHandler):
    """A local Responses endpoint to observe what the real Codex CLI resends."""

    def log_message(self, *args):
        pass

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        history = json.dumps(body["input"], ensure_ascii=False)
        self.server.histories.append(history)
        answer = self.server.reply(history)
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()

        def emit(kind, **fields):
            event = "response." + kind
            data = json.dumps(dict(type=event, **fields))
            self.wfile.write(f"event: {event}\ndata: {data}\n\n".encode())

        uid = uuid.uuid4().hex
        response = dict(id="resp_" + uid, object="response", created_at=int(time.time()),
                        model=body["model"], status="in_progress", output=[])
        msg = dict(id="msg_" + uid, type="message", role="assistant", status="in_progress", content=[])
        emit("created", response=response)
        emit("output_item.added", output_index=0, item=msg)
        # Cross Paseo's stream coalescing window so a last-delta-only
        # implementation cannot pass this check.
        for part in (answer[:1], answer[1:]):
            emit("output_text.delta", output_index=0, item_id=msg["id"], content_index=0, delta=part)
            time.sleep(.2)
        msg.update(status="completed", content=[dict(type="output_text", text=answer, annotations=[])])
        emit("output_item.done", output_index=0, item=msg)
        response.update(status="completed", output=[msg])
        emit("completed", response=response)


def sandbox(root, port):
    for name in (".codex", ".paseo", "daily"):
        (root / name).mkdir()
    (root / ".codex/config.toml").write_text(f'''model = "gpt-5.4"
model_provider = "loopback"
[model_providers.loopback]
name = "Local test"
base_url = "http://127.0.0.1:{port}/v1"
wire_api = "responses"
requires_openai_auth = false
''')
    path = root / "box.sock"
    uri = f"unix://{path}"
    (root / ".paseo/config.json").write_text(json.dumps({
        "version": 1, "daemon": {"listen": uri, "relay": {"enabled": False}, "tools": {"enabled": False}},
        "features": {"dictation": {"enabled": False}, "voiceMode": {"enabled": False}},
    }))
    env = dict(HOME=str(root), PATH=os.environ["PATH"], USER="test", PASEO_LISTEN=uri,
               PASEO_HOME=str(root / ".paseo"), PASEO_RELAY_ENABLED="false",
               CODEX_HOME=str(root / ".codex"))
    return Sandbox(path, env)


@contextmanager
def running(paseo):
    with subprocess.Popen(["paseo", "daemon", "run"], cwd=paseo.path.parent, env=paseo.env,
                          stdout=subprocess.DEVNULL, stderr=subprocess.STDOUT,
                          start_new_session=True) as daemon:
        try:
            for _ in range(150):
                if daemon.poll() is not None:
                    raise RuntimeError("Test daemon exited")
                if paseo.path.is_socket():
                    try:
                        paseo.cli("ls")
                        break
                    except Unavailable:
                        pass
                time.sleep(.2)
            else:
                raise RuntimeError("Test daemon did not start")
            yield
        finally:
            if daemon.poll() is None:
                os.killpg(daemon.pid, signal.SIGTERM)
                try:
                    daemon.wait(timeout=15)
                except subprocess.TimeoutExpired:
                    os.killpg(daemon.pid, signal.SIGKILL)


class Phone:
    owner = "owner"
    binding = "synthetic"

    def __init__(self):
        self.incoming = queue.Queue()
        self.outgoing = queue.Queue()
        self.counter = 2**60
        self.cursor = ""

    def poll(self, cursor):
        assert cursor == self.cursor, (cursor, self.cursor)
        try:
            messages = self.incoming.get(timeout=.1)
        except queue.Empty:
            return cursor, []
        self.cursor = str(int(cursor or "0") + 1)
        return self.cursor, messages

    def send(self, text, context):
        self.counter += 1
        self.outgoing.put((str(self.counter), text))
        return str(self.counter)

    def quote(self, mid, quoted, question):
        msg = {"from_user_id": self.owner, "message_type": 1, "context_token": "context",
               "message_id": mid, "item_list": [{"type": 1, "text_item": {"text": question},
                                                 "ref_msg": {"message_item": {"msg_id": quoted}}}]}
        self.incoming.put([msg, msg])

    def ask(self, mid, quoted, question):
        self.quote(mid, quoted, question)
        return self.outgoing.get(timeout=25)


@contextmanager
def gateway(root, phone, paseo):
    args = SimpleNamespace(config=root/"host/config.toml", box=["daily"], sockets=root/"sockets")
    path = args.sockets / "daily/connect.sock"
    flags = ["--socket", str(path), "--paseo", str(paseo.path)]
    loop = asyncio.new_event_loop()
    thread = threading.Thread(target=loop.run_forever)
    thread.start()
    layout = SimpleNamespace(agent_connect_dir=args.sockets)
    with (patch.object(host.Weixin, "from_config", return_value=phone),
          patch.object(host.Layout, "default", return_value=layout),
          patch.object(host, "load_box_policy", return_value=(SimpleNamespace(weixin=True), {}))):
        service = asyncio.run_coroutine_threadsafe(host.serve(args), loop)
        try:
            for _ in range(100):
                if service.done():
                    service.result()
                if path.is_socket():
                    break
                time.sleep(.05)
            assert path.is_socket()
            with subprocess.Popen([PYLON, "agent-connect", "listen", *flags], env=paseo.env) as guest:
                try:
                    yield flags
                finally:
                    guest.terminate()
        finally:
            async def stop():
                for task in asyncio.all_tasks():
                    if task is not asyncio.current_task():
                        task.cancel()
                await asyncio.sleep(.2)
                await loop.shutdown_default_executor()
            asyncio.run_coroutine_threadsafe(stop(), loop).result(timeout=10)
            loop.call_soon_threadsafe(loop.stop)
            thread.join()
            loop.close()


def check(root, model):
    paseo = sandbox(root, model.server_port)
    phone = Phone()
    with running(paseo), gateway(root, phone, paseo) as flags:
        schedule = paseo.cli("schedule", "create", "--cwd", str(root / "daily"),
                             "--name", "每日调研", "--provider", "codex", "--cron",
                             f"0 {(datetime.now(BEIJING).hour + 2) % 24} * * *",
                             "--timezone", "Asia/Shanghai", "research-143")["id"]
        def publish(history):
            # Stand in for the model invoking the tool inside its active turn.
            row, = [r for r in paseo.cli("ls", "--global") if r["status"] == "running"]
            env = dict(paseo.env, PASEO_AGENT_ID=row["id"], PASEO_WORKSPACE_ID=row["workspaceId"])
            subprocess.run([PYLON, "agent-connect", "send", *flags, "--name", "每日调研"],
                           input="调研摘要", text=True, check=True, env=env)
            return "调研摘要"

        model.reply = publish
        for _ in range(2):
            paseo.cli("schedule", "run-once", schedule)
        a, b = [phone.outgoing.get(timeout=3) for _ in range(2)]
        assert a[0] != b[0]
        first, second = sorted(paseo.cli("schedule", "inspect", schedule)["runs"],
                               key=lambda r: r["startedAt"])
        day = datetime.fromisoformat(first["startedAt"]).astimezone(BEIJING).date()
        title = "每日调研 · " + str(datetime.fromisoformat(second["startedAt"]).astimezone(BEIJING).date())
        assert a[1] == f"【每日调研 · {day}】\n调研摘要" and b[1] == f"【{title}】\n调研摘要"
        assert not paseo.cli("ls", "--global")
        print("PASS  两次任务运行期间分别调用发送工具，同文通知各有 ID，完成后独立归档")

    with running(paseo), gateway(root, phone, paseo):
        cmd = [PYLON, "agent-connect", "revisit", "--paseo", str(paseo.path), "每日调研",
               str(day), "--run", first["id"]]
        assert first["agentId"] in subprocess.check_output(cmd, env=paseo.env, text=True)
        assert not paseo.cli("ls", "--global")
        assert first["agentId"] in subprocess.check_output([*cmd, "--restore"], env=paseo.env, text=True)
        assert {a["id"] for a in paseo.cli("ls", "--global")} == {first["agentId"]}
        assert len(model.histories) == 2
        print("PASS  重启后按日期和运行 ID 找回，未触发模型或打开另一份")
        model.reply = lambda history: "调研补充"
        directory = root / "daily"
        missing = root / "moved"
        directory.rename(missing)
        try:
            assert "目录" in phone.ask(9, b[0], "展开讲讲")[1]
            assert not directory.exists() and len(model.histories) == 2
        finally:
            missing.rename(directory)
        receipt, text = phone.ask(10, b[0], "展开讲讲")
        assert text == f"【{title}】\n↪ 你问「展开讲讲」\n调研补充", text
        assert all(t in model.histories[-1] for t in ("research-143", "调研摘要", "展开讲讲"))
        print("PASS  缺失目录拒绝恢复，恢复目录后追问接续了指定的原会话")

    with running(paseo), gateway(root, phone, paseo) as flags:
        arrived = threading.Event()
        def respond(history):
            if "请举例" in history:
                return "例子"
            arrived.set()
            time.sleep(1)
            return "桌面回答"
        model.reply = respond
        agent = second["agentId"]
        paseo.cli("send", agent, "--behavior", "queue", "--no-wait", "桌面问题")
        assert arrived.wait(10)
        _, text = phone.ask(11, receipt, "请举例")
        assert text == f"【{title}】\n↪ 你问「请举例」\n例子", text
        assert len(model.histories) == 5
        assert all(t in model.histories[-1] for t in ("展开讲讲", "调研补充", "桌面问题", "请举例"))
        assert len(paseo.cli("logs", first["agentId"])["items"]) == 2
        assert len(paseo.cli("logs", agent)["items"]) == 8
        print("PASS  再次重启，引用旧回答排在桌面问题之后，只回传对应答案，重复收件只执行一次")
        paseo.cli("workspace", "archive", second["workspaceId"])
        assert "后来又归档" in phone.ask(12, receipt, "继续")[1]
        assert len(model.histories) == 5
        print("PASS  人手动再归档后，旧引用不会重新打开会话")

        def early(history):
            if "立即追问" in history:
                return "原任务结束后的回答"
            summary = publish(history)
            receipt, _ = phone.outgoing.get(timeout=5)
            phone.quote(13, receipt, "立即追问")
            # Keep the schedule running until the real guest has been sent
            # the question. No model request should interrupt this turn.
            with sqlite3.connect(root / "host/weixin.sqlite3") as db:
                for _ in range(80):
                    if db.execute("SELECT 1 FROM inbox WHERE mid='13' AND status='working'").fetchone():
                        time.sleep(1)
                        return summary
                    time.sleep(.05)
            raise RuntimeError("quote was not dispatched while the task was active")

        model.reply = early
        paseo.cli("schedule", "run-once", schedule)
        _, text = phone.outgoing.get(timeout=20)
        assert "原任务结束后的回答" in text, text
        assert len(model.histories) == 7
        assert "调研摘要" in model.histories[-1]
        print("PASS  收到通知立即引用，等待原任务结束和自动归档后再恢复追问")

        paseo.cli("archive", first["agentId"])
        assert "手动恢复" in phone.ask(14, a[0], "继续")[1]
        assert len(model.histories) == 7
        print("PASS  调研会话单独再归档后，引用通知仍需手动恢复")

        ordinary = root / "ordinary"
        ordinary.mkdir()
        model.reply = publish
        original = paseo.cli("run", "--new-workspace", "local", "--cwd", str(ordinary),
                             "--provider", "codex", "original-agent")["agentId"]
        notice, _ = phone.outgoing.get(timeout=3)
        workspace = next(r["workspaceId"] for r in paseo.cli("ls", "--global") if r["id"] == original)
        model.reply = lambda history: "第一轮回答"
        reply, text = phone.ask(15, notice, "第一问")
        assert "第一轮回答" in text, text
        paseo.cli("run", "--workspace", workspace, "--provider", "codex", "other-agent")
        paseo.cli("archive", original)
        assert original not in {r["id"] for r in paseo.cli("ls", "--global")}
        model.reply = lambda history: "第二轮回答"
        _, text = phone.ask(16, reply, "第二问")
        assert "第二轮回答" in text, text
        assert all(t in model.histories[-1] for t in ("original-agent", "第一问", "第一轮回答", "第二问"))
        assert "other-agent" not in model.histories[-1]
        assert original in {r["id"] for r in paseo.cli("ls", "--global")}
        print("PASS  引用回答只接续单独归档的原普通会话，保留上下文")

        count = len(model.histories)
        paseo.cli("workspace", "archive", workspace)
        assert "无法直接取消归档" in phone.ask(17, notice, "重试")[1]
        assert len(model.histories) == count
        print("PASS  整个普通工作区归档后，引用通知不会恢复工作区")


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
