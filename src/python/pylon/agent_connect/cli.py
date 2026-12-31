"""User commands. Chat text travels on stdin, not in process arguments."""

import asyncio
from datetime import date
import fcntl
import os
from pathlib import Path
import sqlite3
import subprocess
import sys
import tempfile

from . import bridge, host
from .feishu import Feishu, FeishuError
from .paseo import Unavailable, connect
from .weixin import Weixin, WeixinError


def configure(commands):
    parser = commands.add_parser("agent-connect", help="send Weixin or Feishu notices and follow up in Paseo")
    parser.set_defaults(run=run)
    actions = parser.add_subparsers(dest="action", required=True)
    login = actions.add_parser("login", help="scan a new Weixin binding in a trusted host terminal")
    probe = actions.add_parser("probe-feishu", help="wait for one Feishu message and print chat_id and owner_open_id")
    serve = actions.add_parser("serve", help="run one host receiver in the foreground")
    login.add_argument("--config", type=Path, required=True, help="private cc-connect TOML")
    probe.add_argument("--config", type=Path, required=True, help="private Feishu TOML with app_id and secret")
    serve.add_argument("--config", type=Path, required=True, help="private Weixin or Feishu TOML")
    serve.add_argument("--box", action="append", required=True, help="allow a box (repeatable)")

    revisit = actions.add_parser("revisit", help="find a scheduled run by Beijing date")
    revisit.add_argument("schedule", help="full schedule name or ID")
    revisit.add_argument("date", type=date.fromisoformat)
    revisit.add_argument("--run", dest="run_id", help="exact run ID")
    revisit.add_argument("--restore", action="store_true", help="reopen an eligible archived workspace")
    send = actions.add_parser("send", help="send a text notice from this Paseo session via stdin")
    send.add_argument("--name", required=True)
    listen = actions.add_parser("listen", help="run the box receiver in the foreground")
    for action in (send, listen, revisit):
        action.add_argument("--paseo", type=Path, default=Path("/run/box/paseo.sock"))
    for action in (send, listen):
        action.add_argument("--socket", type=Path, default=Path("/run/agent-connect/connect.sock"))
        action.add_argument("--state", type=Path, default=Path.home() / ".local/state/agent-connect")


def display(lines):
    # cc-connect 1.5.5 prints two columns per module. Only render QR rows,
    # never its URL, account, or diagnostics. Pack two rows per terminal line.
    top = None
    for line in lines:
        row = line.rstrip(b"\r\n").decode("utf-8", "replace")
        if row.startswith("URL: "):
            print("\033[2J\033[H\033[30;47m", end="", flush=True)
            top = None
        elif row and set(row) <= {" ", "█"}:
            row = row[::2]
            if top is None:
                top = row
            else:
                print("".join(" ▀▄█"[(a == "█") + 2 * (b == "█")] for a, b in zip(top, row)),
                      flush=True)
                top = None


def login(path):
    if not sys.stdout.isatty():
        raise Unavailable("请在受信任的交互终端扫码。")
    path = path.absolute()
    bridge.private_directory(path.parent)
    if os.path.lexists(path) or (path.parent / "weixin.sqlite3").exists():
        raise Unavailable("请用新目录扫码，已有绑定不会被覆盖。")
    with tempfile.TemporaryDirectory(dir=path.parent) as tmp:
        config = Path(tmp) / "config.toml"
        config.write_text('[[projects]]\nname="agent-connect"\n[projects.agent]\n'
                          'type="codex"\n[projects.agent.options]\nwork_dir="."\n')
        command = ["cc-connect", "weixin", "new", "--config", str(config),
                   "--project", "agent-connect", "--set-allow-from-empty"]
        with subprocess.Popen(command, cwd=tmp, env={**os.environ, "HOME": tmp},
                              stdout=subprocess.PIPE, stderr=subprocess.DEVNULL) as child:
            print("\033[?1049h", end="", flush=True)
            try:
                display(child.stdout)
                if child.wait():
                    raise Unavailable("扫码未完成，请检查网络和 cc-connect。")
            finally:
                print("\033[0m\033[2J\033[H\033[?1049l", end="", flush=True)
                if child.poll() is None:
                    child.terminate()
        Weixin.from_config(config)
        os.link(config, path)
    print("已绑定。启动接收程序后，请先给机器人发一条消息。")


async def probe_feishu(path):
    path = path.absolute()
    bridge.private_directory(path.parent)
    with (path.parent / "receiver.lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise Unavailable("该目录已有运行中的收件服务，请先停止后再探测，避免分流真实消息。") from None
        client = Feishu.from_config(path, require_target=False)
        found = []

        def on_connected():
            print("已连接飞书，请在目标话题群里发送任意一条消息以获取 chat_id 和 owner_open_id…",
                  file=sys.stderr, flush=True)

        def on_event(payload):
            msg = client.parse_event(payload, filter_target=False)
            if msg is None:
                return False
            found.append(msg)
            return True

        await client.listen_once(on_event, stop_after_event=True, on_connected=on_connected)
    if not found:
        raise Unavailable("飞书长连接在收到消息前已断开。")
    msg = found[0]
    print(f'chat_id = "{msg.chat_id}"')
    print(f'owner_open_id = "{msg.owner_open_id}"')


def run(args):
    os.umask(0o077)
    try:
        if args.action == "login":
            login(args.config)
        elif args.action == "probe-feishu":
            asyncio.run(probe_feishu(args.config))
        elif args.action == "serve":
            asyncio.run(host.serve(args))
        elif args.action == "listen":
            bridge.listen(args)
        elif args.action == "send":
            text = sys.stdin.read(bridge.FRAME_LIMIT + 1)
            if len(text) > bridge.FRAME_LIMIT:
                raise Unavailable("通知输入过长，未发送。请缩短内容。")
            channel = bridge.send(args, text)
            label = "飞书" if channel == "feishu" else "微信"
            print(f"{label}已接受通知。")
        elif args.action == "revisit":
            with connect(args.paseo) as client:
                target = client.lookup(args.schedule, args.date, args.run_id)
                if args.restore:
                    client.prepare(target)
                print(f"run={target.run} workspace={target.workspace} agent={target.agent}")
    except KeyboardInterrupt:
        return 130
    except (Unavailable, WeixinError, FeishuError) as error:
        print(error, file=sys.stderr)
        return 1
    except (OSError, sqlite3.Error, ValueError, RecursionError):
        print("无法确认操作结果，请检查程序、目录、锁和连接。请勿自动重发。", file=sys.stderr)
        return 1
    return 0
