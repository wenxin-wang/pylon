"""Run the packaged clients against a loopback model before a version bump."""

import argparse
import http.server
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import threading

POLICY = Path("/run/box-agent-policy/current")
RULE = "demo is a workshop. Follow the global `workshop` skill."
TASK = "Reply OK for the workshop delivery check."
PREFS = "Global preferences for the workshop check."
# Large enough to trigger a preview with Codex's default handler limit.
ENTRY = "---\nname: workshop\ndescription: Test entry\n---\n" + "Workshop entry.\n" * 768


class Endpoint(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.server.requests.append(request)
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()

        def send(event):
            self.wfile.write(f"data: {json.dumps(event)}\n\n".encode())

        if "messages" in request:
            for delta, stop in [({"role": "assistant", "content": "OK"}, None), ({}, "stop")]:
                send(dict(id="chatcmpl-1", object="chat.completion.chunk", created=1,
                          model="deepseek-flash", choices=[dict(index=0, delta=delta, finish_reason=stop)]))
            self.wfile.write(b"data: [DONE]\n\n")
        else:
            item = dict(type="message", id="msg_1", role="assistant", status="completed",
                        content=[dict(type="output_text", text="OK", annotations=[])])
            response = dict(id="resp_1", object="response", model="gpt-5.4", created_at=1)
            send(dict(type="response.created", response=dict(response, status="in_progress", output=[])))
            send(dict(type="response.output_item.done", item=item, output_index=0))
            send(dict(type="response.completed", response=dict(response, status="completed", output=[item])))


def check(server, client, binary, case):
    with tempfile.TemporaryDirectory() as tmp:
        home = Path(tmp)
        workshop = home / ".agents/skills/workshop"
        workshop.parent.mkdir(parents=True)
        workshop.symlink_to(POLICY / "skills/workshop")
        repo = home / "repo"
        subprocess.run(["git", "init", "-q", repo], check=True)
        rule = RULE if case != "plain" else "This project mentions workshop only."
        (repo / "AGENTS.md").write_text(rule + "\n")
        url = f"http://127.0.0.1:{server.server_port}/v1"
        if client == "codex":
            config = home / ".codex"
            config.mkdir()
            (config / "config.toml").write_text(
                'model = "gpt-5.4"\nmodel_provider = "local"\n'
                '[model_providers.local]\nname = "Local"\nwire_api = "responses"\n'
                f'base_url = "{url}"\n[projects."{repo}"]\ntrust_level = "trusted"\n')
            command = [binary, "exec", "--sandbox", "read-only"]
        else:
            config = home / ".config/opencode"
            plugins = config / "plugins"
            plugins.mkdir(parents=True)
            (plugins / "pylon-workshop.js").symlink_to(
                "../../../.agents/skills/workshop/scripts/pylon-opencode.js")
            (config / "opencode.json").write_text(json.dumps({
                "model": "deepseek/deepseek-flash",
                "provider": {"deepseek": {"options": {"baseURL": url, "apiKey": "fixture"}}},
            }))
            command = [binary, "--standalone", "run", "--title", "Check"]
        if case == "fallback":
            (config / "AGENTS.md").write_text(PREFS)  # no managed preference header
        else:
            (config / "AGENTS.md").symlink_to(POLICY / "preferences.md")

        server.requests.clear()
        result = subprocess.run([*command, TASK], cwd=repo, capture_output=True,
                                stdin=subprocess.DEVNULL, text=True, timeout=45,
                                env=dict(os.environ, HOME=tmp))
        if result.returncode:
            sys.stderr.write(result.stderr)
            result.check_returncode()
        for request in server.requests:
            parts = []
            for message in request.get("messages", request.get("input", [])):
                content = message.get("content", "")
                parts.extend([content] if isinstance(content, str) else [p.get("text", "") for p in content])
            text = "\n".join(parts)
            if TASK in text:
                break
        else:
            raise RuntimeError(f"{client} {case}: no task request")
        if rule not in text or PREFS not in text:
            raise RuntimeError(f"{client} {case}: first task request missing preferences or project rules")
        if case == "plain":
            if "Workshop entry." in text:
                raise RuntimeError(f"{client} injected the entry in a plain project")
        elif text.count(ENTRY) != 1:
            raise RuntimeError(f"{client} {case}: expected one complete workshop entry")
        elif client == "opencode":
            before = text.index(PREFS) < text.index(ENTRY) < text.index(str(repo / "AGENTS.md"))
            if not (before if case == "enabled" else text.index(ENTRY) > text.index(rule)):
                raise RuntimeError(f"opencode {case}: unexpected position")
        print(f"{client} {case}: OK", flush=True)


def check_clients(codex, opencode):
    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), Endpoint) as server:
        server.requests = []
        threading.Thread(target=server.serve_forever, daemon=True).start()
        for client, binary in [("codex", codex), ("opencode", opencode)]:
            print(f"Checking {binary}", flush=True)
            for case in ("enabled", "plain"):
                check(server, client, binary, case)
        check(server, "opencode", opencode, "fallback")


def main():
    from pylon.box.rootfs import codex_hooks

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workshop", type=Path, default=POLICY / "skills/workshop",
                        help="trusted workshop skill directory with both box hooks")
    args = parser.parse_args()
    # Pin the selected clients before changing cwd or mounts. Never fall
    # through to a different installation inside the test environment.
    clients = []
    for name in ("codex", "opencode"):
        path = shutil.which(name)
        if not path:
            parser.error(f"{name} is not on PATH")
        clients.append(Path(path).absolute())
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        work = root / "work"
        work.mkdir()
        current = root / "policy/current"
        skill = current / "skills/workshop"
        shutil.copytree(args.workshop / "scripts", skill / "scripts", symlinks=True)
        (skill / "SKILL.md").write_text(ENTRY)
        (current / "preferences.md").write_text(PREFS)
        (root / "codex").mkdir()
        (root / "codex/hooks.json").write_text(json.dumps(codex_hooks(current)))
        # Both clients and the local endpoint share only a loopback network.
        subprocess.run([
            "bwrap", "--die-with-parent", "--unshare-net", "--ro-bind", "/", "/",
            "--dev", "/dev", "--proc", "/proc", "--ro-bind", current.parent, POLICY.parent,
            "--ro-bind", root / "codex", "/etc/codex", "--bind", work, work, "--chdir", work,
            "--", sys.executable, "-I", Path(__file__).resolve(), "--isolated", *clients,
        ], check=True, env={"PATH": os.environ["PATH"], "LANG": "C.UTF-8", "HOME": work, "TMPDIR": work,
                           "OPENCODE_DISABLE_MODELS_FETCH": "true", "OPENCODE_DISABLE_AUTOUPDATE": "true"})


if __name__ == "__main__":
    if sys.argv[1:2] == ["--isolated"]:
        check_clients(*sys.argv[2:])
    else:
        main()
