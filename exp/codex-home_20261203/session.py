"""Run the real Codex app-server against a local, deterministic Responses fixture.

This exercises Codex's config, hook, compaction and session persistence code, not
model reasoning or provider authentication. All files are in the disposable HOME.
"""

import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import queue
import subprocess
import sys
import threading
import time
import uuid


class Client:
    def __init__(self, binary, directory, endpoint, *, project=None):
        self.project = Path(project) if project is not None else Path.home() / "project"
        self.sequence = 0
        self.incoming = queue.Queue()
        self.log = (directory / "rpc.jsonl").open("w")
        self.stderr = (directory / "stderr.log").open("w")
        self.process = subprocess.Popen(
            [binary, "-c", f'model_providers.fixture.base_url="{endpoint}"', "app-server"],
            cwd=self.project, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=self.stderr, text=True)
        self.reader = threading.Thread(target=self.read, daemon=True)
        self.reader.start()

    def read(self):
        try:
            for line in self.process.stdout:
                self.incoming.put(json.loads(line))
        finally:
            self.incoming.put(None)

    def send(self, message):
        self.log.write(json.dumps({"send": message}) + "\n")
        self.log.flush()
        self.process.stdin.write(json.dumps(message) + "\n")
        self.process.stdin.flush()

    def until(self, predicate):
        deadline = time.monotonic() + 10
        while True:
            message = self.incoming.get(timeout=max(0.01, deadline - time.monotonic()))
            if message is None:
                raise RuntimeError("Codex exited; see stderr.log")
            self.log.write(json.dumps({"receive": message}) + "\n")
            self.log.flush()
            if predicate(message):
                return message
            if "id" in message and "method" in message:
                raise RuntimeError(f"unexpected server request: {message}")

    def call(self, method, params, *, expect_error=False):
        self.sequence += 1
        request_id = self.sequence
        self.send({"id": request_id, "method": method, "params": params})
        result = self.until(lambda message: message.get("id") == request_id)
        if expect_error:
            if "error" not in result:
                raise AssertionError(f"{method} unexpectedly succeeded")
            return result["error"]
        if "error" in result:
            raise RuntimeError(f"{method}: {result['error']}")
        return result["result"]

    def write(self, path, value):
        return self.call("config/value/write", {"keyPath": path, "value": value,
                                                "mergeStrategy": "replace"})

    def hooks(self):
        result = self.call("hooks/list", {"cwds": [str(self.project)]})
        entry = result["data"][0]
        if entry["errors"]:
            raise RuntimeError(entry["errors"])
        return entry["hooks"]

    def start(self):
        return self.call("thread/start", {"cwd": str(self.project),
                                         "approvalPolicy": "never", "sandbox": "read-only"})

    def turn(self, thread, text):
        result = self.call("turn/start", {"threadId": thread,
            "input": [{"type": "text", "text": text, "text_elements": []}]})
        turn_id = result["turn"]["id"]
        completed = self.until(lambda m: m.get("method") == "turn/completed"
            and m["params"]["threadId"] == thread and m["params"]["turn"]["id"] == turn_id)
        if completed["params"]["turn"]["status"] != "completed":
            raise RuntimeError(completed)

    def close(self):
        self.process.stdin.close()
        try:
            self.process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            self.process.terminate()
            self.process.wait(timeout=5)
        self.reader.join(timeout=1)
        self.process.stdout.close()
        self.stderr.close()
        self.log.close()
        if self.process.returncode != 0:
            raise RuntimeError(f"Codex exited {self.process.returncode}")


def page(marker):
    (Path.home() / "project/llm-wiki/persistence-probe.md").write_text(
        f"---\ndescription: {marker}\ncategory: probe\n---\n\nDisposable fixture.\n")


def developer_text(request):
    return "\n".join(part.get("text", "") for item in request.get("input", [])
                     if item.get("role") == "developer" for part in item.get("content", []))


def run(binary, phase, prior_thread=None):
    directory = Path.home() / "probe-logs" / phase
    directory.mkdir(parents=True)
    requests = []

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *args):
            pass

        def do_POST(self):
            body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            requests.append(body)
            with (directory / "requests.jsonl").open("a") as log:
                log.write(json.dumps({"path": self.path, "body": body,
                    "authorization_present": "Authorization" in self.headers}) + "\n")
            message = {"type": "message", "id": f"msg_{len(requests)}", "role": "assistant",
                       "status": "completed", "content": [{"type": "output_text",
                       "text": "Deterministic fixture reply.", "annotations": []}]}
            events = [
                {"type": "response.created", "response": {"id": f"resp_{len(requests)}"}},
                {"type": "response.output_item.done", "output_index": 0, "item": message},
                {"type": "response.completed", "response": {"id": f"resp_{len(requests)}",
                 "status": "completed", "output": [message], "usage": {"input_tokens": 10,
                 "output_tokens": 5, "total_tokens": 15}}}]
            wire = "".join(f"event: {item['type']}\ndata: {json.dumps(item)}\n\n" for item in events)
            self.send_response(200)
            self.send_header("Content-Type", "text/event-stream")
            self.send_header("Content-Length", str(len(wire.encode())))
            self.end_headers()
            self.wfile.write(wire.encode())

    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    client = None
    checks = []

    def check(name, passed):
        checks.append({"name": name, "passed": bool(passed)})
        (directory / "checks.json").write_text(json.dumps(checks, indent=2) + "\n")
        if not passed:
            raise AssertionError(name)

    def turn(thread_id, marker, present=True):
        before = len(requests)
        client.turn(thread_id, "pylon-user-" + uuid.uuid4().hex)
        new = requests[before:]
        check("real Codex sends one completed fixture turn", len(new) == 1)
        text = developer_text(new[0])
        check(f"{marker} {'present in' if present else 'absent from'} developer context",
              (marker in text) == present)
        check("persistent user model setting selects fixture model", new[0]["model"] == "pylon-fixture")

    try:
        client = Client(binary, directory, f"http://127.0.0.1:{server.server_port}/v1")
        client.call("initialize", {"clientInfo": {"name": "pylon_probe", "version": "1"},
                                   "capabilities": {"experimentalApi": True}})
        client.send({"method": "initialized"})
        config_path = Path.home() / ".codex/config.toml"
        project_path = Path.home() / "project"
        marker = f"pylon-{phase}-{uuid.uuid4().hex}"
        page(marker)
        if phase in ("first", "other"):
            check("fresh HOME does not load untrusted project hook", client.hooks() == [])
            result = client.start()
            turn(result["thread"]["id"], marker, False)
            if phase == "other":
                check("other box has no persisted project trust", "trust_level" not in config_path.read_text())
                error = client.call("thread/resume", {"threadId": prior_thread}, expect_error=True)
                check("other box cannot resume A's saved session", error["code"] == -32600
                      and prior_thread in error["message"])
                return {"checks": checks}
            client.write("projects." + json.dumps(str(project_path)) + ".trust_level", "trusted")
            hook = client.hooks()[0]
            check("project trust alone leaves hook untrusted", hook["trustStatus"] == "untrusted")
            result = client.start()
            turn(result["thread"]["id"], marker, False)
            client.write("hooks.state." + json.dumps(hook["key"]),
                         {"enabled": True, "trusted_hash": hook["currentHash"]})
            check("Codex accepts persisted trust for the exact hook", client.hooks()[0]["trustStatus"] == "trusted")
        else:
            prior = json.loads((Path.home() / "probe-state.json").read_text())
            hook = client.hooks()[0]
            check("rebuilt box loads persisted hook trust without bypass", hook["trustStatus"] == "trusted"
                  and hook["currentHash"] == prior["hook_hash"])
            check("rebuilt box keeps Codex-written config bytes", hashlib.sha256(config_path.read_bytes()).hexdigest()
                  == prior["config_hash"])

        result = client.start()
        thread_id = result["thread"]["id"]
        turn(thread_id, marker)
        check("actual wiki index reaches developer context", "llm-wiki index:" in developer_text(requests[-1]))
        if phase == "first":
            fresh_marker = "pylon-after-compact-" + uuid.uuid4().hex
            page(fresh_marker)
            before = len(requests)
            client.call("thread/compact/start", {"threadId": thread_id})
            client.until(lambda m: m.get("method") == "turn/completed" and m["params"]["threadId"] == thread_id)
            check("Codex performs real client compaction using fixture response", len(requests) == before + 1)
            turn(thread_id, fresh_marker)
            check("compact hook delivers a freshly generated index", fresh_marker != marker
                  and marker not in developer_text(requests[-1]))
            (Path.home() / "probe-state.json").write_text(json.dumps({"thread_id": thread_id,
                "hook_hash": hook["currentHash"], "config_hash": hashlib.sha256(config_path.read_bytes()).hexdigest()}))
            Path("/tmp/pylon-generation-one").write_text("ephemeral rootfs data")
        else:
            check("rebuild starts a distinct new Codex session", thread_id != prior["thread_id"])
            check("rebuild discards generation-one tmp", not Path("/tmp/pylon-generation-one").exists())
            resumed_marker = "pylon-resumed-" + uuid.uuid4().hex
            page(resumed_marker)
            result = client.call("thread/resume", {"threadId": prior["thread_id"], "cwd": str(project_path)})
            check("Codex resumes the original persisted session", result["thread"]["id"] == prior["thread_id"])
            turn(prior["thread_id"], resumed_marker)
            config = project_path / ".codex/config.toml"
            config.write_text(config.read_text().replace("; fi'", "; fi; :'"))
            changed = client.hooks()[0]
            check("changed hook requires trust again", changed["trustStatus"] == "modified"
                  and changed["currentHash"] != hook["currentHash"])
            result = client.start()
            turn(result["thread"]["id"], resumed_marker, False)
        return {"checks": checks, "thread_id": thread_id}
    finally:
        try:
            if client:
                client.close()
        finally:
            server.shutdown()
            server.server_close()
            thread.join(timeout=1)


if __name__ == "__main__":
    print(json.dumps(run(*sys.argv[1:])))
