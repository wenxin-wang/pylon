"""Offline smoke test. Run with PYTHONPATH=src/python python3 <this file>."""

from contextlib import contextmanager
from datetime import datetime
import fcntl
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import uuid

from quotes import Inbox, Notice, format_answer
from revisit import BEIJING, Paseo, Unavailable, find, local_time


class Model(BaseHTTPRequestHandler):
    """A local Responses endpoint to observe what the real Codex CLI resends."""

    def log_message(self, *args):
        pass

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        history = json.dumps(body["input"], ensure_ascii=False)
        self.server.histories.append(history)
        answer = "调研摘要" if "微信追问" not in history else "调研补充"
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
        emit("output_text.delta", output_index=0, item_id=msg["id"], content_index=0, delta=answer)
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
    return Paseo(path, env)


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


def refuses(call, reason):
    try:
        call()
    except Unavailable as error:
        assert reason in str(error), error
    else:
        raise AssertionError(f"expected refusal: {reason}")


def check(root, model):
    paseo = sandbox(root, model.server_port)
    assert str(local_time("2026-12-18T16:01:00Z").date()) == "2026-12-19"
    with running(paseo):
        hour = (datetime.now(BEIJING).hour + 2) % 24
        schedule = paseo.cli("schedule", "create", "--cwd", str(root / "daily"),
                             "--name", "每日调研", "--provider", "codex", "--cron", f"0 {hour} * * *",
                             "--timezone", "Asia/Shanghai", "research-143")["id"]
        paseo.cli("schedule", "run-once", schedule)
        first, = paseo.runs(schedule)
        day = first.started.date()
        assert find(paseo.runs(schedule), day) == first
        paseo.cli("schedule", "run-once", schedule)
        second, = [r for r in paseo.runs(schedule) if r != first]
        assert first.workspace != second.workspace and first.agent != second.agent
        for run in (first, second):
            assert paseo.agent(run)["archivedAt"]
            paseo.cli("workspace", "rename", run.workspace, run.title("每日调研"))
        print("PASS  两次运行独立归档，工作区标题带日期")

    with running(paseo):
        runs = paseo.runs(schedule)
        if first.started.date() == second.started.date():
            refuses(lambda: find(runs, day), "多次")
        assert find(runs, day, first.run) == first
        state = paseo.recovery("inspect", first.workspace)["state"]
        assert state["workspaceName"] == first.title("每日调研")
        cmd = [sys.executable, str(Path(__file__).with_name("revisit.py")),
               "--socket", str(paseo.path), "每日调研", str(day), "--run", first.run]
        env = dict(paseo.env, PYTHONPATH=os.environ["PYTHONPATH"])
        assert first.agent in subprocess.check_output(cmd, env=env, text=True)
        assert not paseo.cli("ls", "--global")
        assert first.agent in subprocess.check_output([*cmd, "--restore"], env=env, text=True)
        assert {a["id"] for a in paseo.cli("ls", "--global")} == {first.agent}
        assert len(model.histories) == 2
        print("PASS  重启后按日期和运行 ID 找回，未触发模型或打开另一份")
        check_quotes(paseo, first, second, model)


def check_quotes(paseo, first, second, model):
    long_question = "甲\n乙  " + "丁" * 41
    assert format_answer("简报", long_question, "答") == (
        "【简报】\n↪ 你问「甲 乙 " + "丁" * 36 + "…」\n答"
    )

    def question(mid, reference, text="展开讲讲"):
        return {"message_id": mid, "from_user_id": "owner", "item_list": [{
            "type": 1, "text_item": {"text": text},
            "ref_msg": {"message_item": {"msg_id": str(reference)}},
        }]}

    inbox = Inbox("owner", {"research": paseo})
    # Identical reports, and two IDs that would collide if read as floats.
    a = 2**60
    b = a + 1
    inbox.remember(a, Notice("research", first, first.title("每日调研")))
    notice = Notice("research", second, second.title("每日调研"))
    inbox.remember(b, notice)
    msg = question(10, b)
    assert inbox.receive(dict(msg, from_user_id="stranger")) is None
    refuses(lambda: inbox.receive(question(11, 999)), "不可用")
    conflict = question(12, a)
    conflict["item_list"][0]["ref_msg"]["svr_id"] = str(b)
    refuses(lambda: inbox.receive(conflict), "请引用")
    plain = question(13, a)
    del plain["item_list"][0]["ref_msg"]
    refuses(lambda: inbox.receive(plain), "请引用")
    assert paseo.agent(second)["archivedAt"] and len(model.histories) == 2
    print("PASS  非绑定者、无引用、未知或冲突的引用均未触发恢复和模型调用")

    directory = Path(second.directory)
    missing = directory.with_name("moved")
    directory.rename(missing)
    try:
        refuses(lambda: inbox.receive(question(14, b)), "无法直接恢复")
        assert not directory.exists() and len(model.histories) == 2
    finally:
        missing.rename(directory)
    print("PASS  项目目录缺失时，不重建目录或新开会话")

    target, reply = inbox.receive(msg)
    assert target == notice
    assert reply["text_item"]["text"] == f"【{notice.name}】\n↪ 你问「展开讲讲」\n调研补充"
    assert inbox.receive(msg) is None
    assert len(model.histories) == 3
    assert all(t in model.histories[-1] for t in ("research-143", "调研摘要", "展开讲讲"))
    inbox.remember(20, target)
    again, followup = inbox.receive(question(21, 20, "举个例子"))
    assert again == target and "↪ 你问「举个例子」" in followup["text_item"]["text"]
    assert len(model.histories) == 4
    assert all(t in model.histories[-1] for t in ("展开讲讲", "调研补充", "举个例子"))
    assert len(paseo.cli("logs", first.agent)["items"]) == 2
    assert len(paseo.cli("logs", second.agent)["items"]) == 6
    assert {a["id"] for a in paseo.cli("ls", "--global")} == {first.agent, second.agent}
    print("PASS  引用归档通知、再引用回答，只有第二个原会话多了两轮，重复投递只处理一次")

    paseo.cli("workspace", "archive", second.workspace)
    refuses(lambda: inbox.receive(question(30, b)), "后来又归档")
    assert paseo.agent(second)["archivedAt"] and len(model.histories) == 4
    print("PASS  手动再归档后，旧引用不会重新打开会话")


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
