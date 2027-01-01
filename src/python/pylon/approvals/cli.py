"""CLI entry points for host approval service and box handoff requests."""

import asyncio
import json
import os
from pathlib import Path
import sys

from pylon.approvals import client, host
from pylon.approvals.protocol import (
    ApprovalError,
    DECISION_SOCKET_NAME,
    DEFAULT_REQUEST_SOCKET,
    MAX_PROMPT_CHARS,
    default_lease_seconds,
    format_beijing,
    validate_lease_seconds,
    validate_project,
)
from pylon.box.config import BoxError, Layout


def configure(commands):
    parser = commands.add_parser("approvals", help="cross-box handoff approval service and client")
    parser.set_defaults(run=run)
    actions = parser.add_subparsers(dest="action", required=True)

    serve = actions.add_parser("serve", help="run the foreground host approval service")
    serve.add_argument("--box", action="append", help="serve only named box(es) (repeatable)")
    serve.add_argument("--host-label", help="override the host display label shown on approval cards")
    serve.add_argument("--ttl", type=int, help="override request expiry in seconds")

    host_list = actions.add_parser("list", help="list approval requests on the host decision socket")
    host_list.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_list.add_argument("--status", default="all", help="filter by status or 'all'")
    host_list.add_argument("--limit", type=int, default=50)
    host_list.add_argument("--json", action="store_true")

    host_show = actions.add_parser("show", help="show full details and prompt for one request on the host")
    host_show.add_argument("request_id")
    host_show.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_show.add_argument("--json", action="store_true")

    for name in ("approve", "reject"):
        dec = actions.add_parser(name, help=f"{name} a pending request via the host decision socket")
        dec.add_argument("request_id")
        dec.add_argument("--note", help="optional decision note")
        if name == "approve":
            dec.add_argument(
                "--lease",
                type=int,
                help="bidirectional link lease duration in seconds (default 1800 ordinary / 300 privileged; 0 for one-way or send-once-and-close)",
            )
            dec.add_argument(
                "--one-way",
                action="store_true",
                help="approve without opening/extending a bidirectional lease (equivalent to --lease 0; closes link on renewal)",
            )
        dec.add_argument("--socket", type=Path, help="explicit decision.sock path")
        dec.add_argument("--json", action="store_true")

    host_links = actions.add_parser("links", help="list bidirectional cross-box links on the host")
    host_links.add_argument("--status", default="all", help="filter by active, expired, closed, or all")
    host_links.add_argument("--limit", type=int, default=50)
    host_links.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_links.add_argument("--json", action="store_true")

    host_link_show = actions.add_parser("link-show", help="show details and delivery audit for one link on the host")
    host_link_show.add_argument("link_id")
    host_link_show.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_link_show.add_argument("--json", action="store_true")

    host_link_renew = actions.add_parser("link-renew", help="proactively renew a cross-box link lease on the host")
    host_link_renew.add_argument("link_id")
    host_link_renew.add_argument("--lease", type=int, help="lease duration in seconds (default 1800 ordinary / 300 privileged)")
    host_link_renew.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_link_renew.add_argument("--json", action="store_true")

    host_link_close = actions.add_parser("link-close", help="close a cross-box link from the host")
    host_link_close.add_argument("link_id")
    host_link_close.add_argument("--socket", type=Path, help="explicit decision.sock path")
    host_link_close.add_argument("--json", action="store_true")

    req = actions.add_parser("request", help="submit a cross-box handoff request from inside a box")
    req.add_argument("--to", dest="target_box", required=True, help="target box name")
    req.add_argument("--title", required=True, help="short single-line title")
    req.add_argument("--summary", help="optional short summary shown on approval card")
    req.add_argument(
        "--project",
        help="target project name to match in target box Paseo (defaults to current git repo when --cwd is omitted)",
    )
    req.add_argument(
        "--cwd",
        help=(
            "explicit working directory inside the target box; disables automatic project "
            "matching (including '~'). Omit --cwd by default—including when handing off host "
            "work to privileged (the host already falls back to '~' if no matching project "
            "exists)—and put host paths in the brief. Never pass source-box-only or host SSH "
            "paths (falls back to target home if missing)"
        ),
    )
    req.add_argument("--prompt", help="handoff brief text (or pass --prompt-file / stdin)")
    req.add_argument("--prompt-file", type=Path, help="read handoff brief from UTF-8 file")
    req.add_argument(
        "--one-way",
        action="store_true",
        help="submit a one-way handoff without attaching PASEO_AGENT_ID for a bidirectional link",
    )
    req.add_argument("--wait", action="store_true", help="wait for approval decision")
    req.add_argument("--timeout", type=float, default=1800.0, help="seconds to wait with --wait")
    req.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    req.add_argument("--json", action="store_true")

    status = actions.add_parser("status", help="inspect one request submitted by this box")
    status.add_argument("request_id")
    status.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    status.add_argument("--json", action="store_true")

    box_ls = actions.add_parser("ls", help="list requests submitted by this box")
    box_ls.add_argument("--status", default="all")
    box_ls.add_argument("--limit", type=int, default=20)
    box_ls.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    box_ls.add_argument("--json", action="store_true")

    box_send = actions.add_parser("send", help="send an explicit message along an existing cross-box link")
    box_send.add_argument("link_id")
    box_send.add_argument("--prompt", help="message text (or pass --prompt-file / stdin)")
    box_send.add_argument("--prompt-file", type=Path, help="read message text from UTF-8 file")
    box_send.add_argument("--wait", action="store_true", help="wait for human decision if lease renewal is required")
    box_send.add_argument("--timeout", type=float, default=1800.0, help="seconds to wait with --wait")
    box_send.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    box_send.add_argument("--json", action="store_true")

    box_links = actions.add_parser("ls-links", help="list cross-box links involving this box")
    box_links.add_argument("--status", default="all", help="filter by active, expired, closed, or all")
    box_links.add_argument("--limit", type=int, default=20)
    box_links.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    box_links.add_argument("--json", action="store_true")

    box_close = actions.add_parser("close", help="close a cross-box link involving this box")
    box_close.add_argument("link_id")
    box_close.add_argument("--socket", type=Path, default=DEFAULT_REQUEST_SOCKET)
    box_close.add_argument("--json", action="store_true")


def _read_prompt(args):
    sources = sum((args.prompt is not None, args.prompt_file is not None))
    if sources > 1:
        raise ApprovalError("specify at most one of --prompt or --prompt-file", code="invalid_request")
    if args.prompt is not None:
        return args.prompt
    if args.prompt_file is not None:
        try:
            raw = args.prompt_file.read_text(encoding="utf-8")
        except (OSError, UnicodeDecodeError) as error:
            raise ApprovalError(f"cannot read prompt file: {error}", code="invalid_request") from None
        if len(raw) > MAX_PROMPT_CHARS + 1024:
            raise ApprovalError(f"prompt exceeds {MAX_PROMPT_CHARS} characters", code="invalid_request")
        return raw
    if not sys.stdin.isatty():
        raw = sys.stdin.read(MAX_PROMPT_CHARS + 2)
        if len(raw) > MAX_PROMPT_CHARS:
            raise ApprovalError(f"prompt exceeds {MAX_PROMPT_CHARS} characters", code="invalid_request")
        return raw
    raise ApprovalError("provide handoff brief via --prompt, --prompt-file, or stdin", code="invalid_request")


def _read_small_text(path, limit=4096):
    with open(path, "rb") as stream:
        raw = stream.read(limit + 1)
    if len(raw) > limit:
        return None
    return raw.decode("utf-8").strip()


def infer_git_project_name(start_dir=None):
    """Infer the repository project name from a checkout or git worktree without running git."""
    try:
        current = Path(start_dir if start_dir is not None else os.getcwd()).resolve()
    except OSError:
        return None
    for candidate_dir in (current, *current.parents):
        dot_git = candidate_dir / ".git"
        try:
            if dot_git.is_dir() and (dot_git / "HEAD").is_file():
                name = candidate_dir.name
            elif dot_git.is_file():
                line = _read_small_text(dot_git)
                if not line or not line.lower().startswith("gitdir:"):
                    return None
                raw_gitdir = line.split(":", 1)[1].strip()
                if not raw_gitdir:
                    return None
                gitdir = Path(raw_gitdir)
                if not gitdir.is_absolute():
                    gitdir = (candidate_dir / gitdir).resolve()
                else:
                    gitdir = gitdir.resolve()
                commondir_file = gitdir / "commondir"
                if commondir_file.is_file():
                    raw_common = _read_small_text(commondir_file)
                    if not raw_common:
                        return None
                    common = Path(raw_common)
                    if not common.is_absolute():
                        common = (gitdir / common).resolve()
                    else:
                        common = common.resolve()
                    if common.name == ".git":
                        name = common.parent.name
                    else:
                        name = common.name[:-4] if common.name.endswith(".git") else common.name
                else:
                    name = candidate_dir.name
            else:
                continue
        except (OSError, UnicodeDecodeError):
            return None
        try:
            return validate_project(name)
        except ApprovalError:
            return None
    return None


def _print_record(record, *, show_full=False):
    route = (
        f"{record['source_box']} -> {record['target_box']}"
        if record.get("target_box") else record["source_box"]
    )
    kind = record.get("kind") or "handoff"
    kind_suffix = f" [{kind}]" if kind != "handoff" else ""
    print(f"{record['id']}\t{record['status']}\t{route}{kind_suffix}\t{record['title']}")
    print(f"  host: {record['host_label']}")
    if record.get("source_agent_id"):
        title = f" ({record['source_agent_title']})" if record.get("source_agent_title") else ""
        print(f"  source_agent: {record['source_agent_id']}{title}")
    if record.get("link_id"):
        print(f"  link_id: {record['link_id']}")
    if kind in ("handoff", "link_renew") and record.get("status") == "pending":
        if kind == "link_renew" or record.get("source_agent_id"):
            default_lease = default_lease_seconds(record.get("target_box"))
            print(f"  default_lease: {default_lease}s ({default_lease // 60}m)")
    elif record.get("lease_seconds") is not None:
        print(f"  lease_seconds: {record['lease_seconds']}")
    effective_cwd = record.get("effective_cwd")
    if record.get("project"):
        fallback = record.get("cwd") or "~"
        if effective_cwd:
            if record.get("cwd") and effective_cwd == record["cwd"]:
                print(f"  project: {record['project']} (fell back to default cwd: {effective_cwd})")
            else:
                print(f"  project: {record['project']} (effective cwd: {effective_cwd})")
        else:
            print(f"  project: {record['project']} (fallback cwd: {fallback})")
    elif record.get("cwd"):
        if effective_cwd and effective_cwd != record["cwd"]:
            print(f"  cwd: {record['cwd']} (not found in target box; fell back to {effective_cwd})")
        else:
            print(f"  cwd: {record['cwd']}")
    print(f"  expires: {format_beijing(record['expires_at'])}")
    if record.get("result_workspace_id") or record.get("result_agent_id"):
        label = "delivered" if kind == "link_renew" else "created"
        print(
            f"  {label}: workspace={record.get('result_workspace_id')} "
            f"agent={record.get('result_agent_id')}"
        )
    if record.get("link"):
        link = record["link"]
        print(
            f"  link: {link['effective_status']} "
            f"(lease expires {format_beijing(link['lease_expires_at'])})"
        )
    if record.get("error"):
        print(f"  error: {record['error']}")
    if show_full:
        print(f"  summary (untrusted): {record.get('summary') or ''}")
        if record.get("external_url"):
            print(f"  external_url: {record['external_url']}")
        if record.get("prompt"):
            print("  --- untrusted prompt ---")
            print(record["prompt"])


def _print_link(link, *, show_messages=False):
    route = f"{link['source_box']} <-> {link['target_box']}"
    print(f"{link['id']}\t{link['effective_status']}\t{route}\t{link['title']}")
    print(f"  host: {link['host_label']}")
    print(f"  source: {link['source_box']} agent={link['source_agent_id']}")
    print(f"  target: {link['target_box']} agent={link['target_agent_id']} workspace={link['target_workspace_id']}")
    print(f"  lease_expires: {format_beijing(link['lease_expires_at'])}")
    if link.get("privileged_return_open"):
        print("  privileged_return: open until closed")
    print(f"  messages: {link.get('message_count', 0)}")
    if link.get("last_message_at"):
        print(f"  last_message: {format_beijing(link['last_message_at'])}")
    if link.get("closed_at"):
        print(f"  closed: {format_beijing(link['closed_at'])} by {link.get('closed_by')}")
    if show_messages and link.get("recent_messages"):
        print("  recent_messages:")
        for msg in link["recent_messages"]:
            err = f" error={msg['error']}" if msg.get("error") else ""
            via = f" via={msg['via_request_id']}" if msg.get("via_request_id") else ""
            print(
                f"    {msg['id']}\t{msg['status']}\t{msg['sender_box']} -> {msg['recipient_box']}\t"
                f"{msg['text_bytes']}B\t{format_beijing(msg['created_at'])}{via}{err}"
            )


def _decision_socket(args):
    if getattr(args, "socket", None) is not None:
        return args.socket
    return Layout.default().approvals_host_dir / DECISION_SOCKET_NAME


def run(args):
    os.umask(0o077)
    try:
        if args.action == "serve":
            layout = Layout.default()
            asyncio.run(host.serve(
                layout,
                boxes=args.box,
                host_label=args.host_label,
                ttl_seconds=args.ttl,
            ))
            return 0
        if args.action == "list":
            res = client.list_host_requests(
                _decision_socket(args),
                status=args.status,
                limit=args.limit,
            )
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
                return 0
            items = res["requests"]
            if not items:
                print("no approval requests")
                return 0
            for item in items:
                _print_record(item)
            return 0
        if args.action == "show":
            res = client.get_host_request(_decision_socket(args), args.request_id)
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            else:
                _print_record(res["request"], show_full=True)
            return 0
        if args.action in ("approve", "reject"):
            lease_seconds = None
            if args.action == "approve":
                if args.one_way and args.lease is not None:
                    raise ApprovalError("specify at most one of --lease or --one-way", code="invalid_request")
                if args.one_way:
                    lease_seconds = 0
                elif args.lease is not None:
                    lease_seconds = validate_lease_seconds(args.lease)
            res = client.decide_host_request(
                _decision_socket(args),
                args.request_id,
                args.action,
                note=args.note,
                lease_seconds=lease_seconds,
            )
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            else:
                _print_record(res["request"])
            return 1 if res["request"]["status"] in ("failed", "uncertain") else 0
        if args.action == "links":
            res = client.list_host_links(
                _decision_socket(args),
                status=args.status,
                limit=args.limit,
            )
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
                return 0
            items = res["links"]
            if not items:
                print("no cross-box links")
                return 0
            for item in items:
                _print_link(item)
            return 0
        if args.action == "link-show":
            res = client.get_host_link(_decision_socket(args), args.link_id)
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            else:
                _print_link(res["link"], show_messages=True)
            return 0
        if args.action == "link-renew":
            lease_seconds = validate_lease_seconds(args.lease) if args.lease is not None else None
            res = client.renew_host_link(
                _decision_socket(args),
                args.link_id,
                lease_seconds=lease_seconds,
            )
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            else:
                _print_link(res["link"])
            return 0
        if args.action == "link-close":
            res = client.close_host_link(_decision_socket(args), args.link_id)
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            else:
                _print_link(res["link"])
            return 0
        if args.action == "request":
            if args.cwd is not None and args.project is not None:
                raise ApprovalError(
                    "specify at most one of --cwd or --project",
                    code="invalid_request",
                )
            project = args.project
            if args.cwd is None and project is None:
                project = infer_git_project_name()
            prompt = _read_prompt(args)
            source_agent_id = None if args.one_way else (os.environ.get("PASEO_AGENT_ID") or None)
            record = client.submit_handoff(
                args.target_box,
                title=args.title,
                prompt=prompt,
                summary=args.summary,
                cwd=args.cwd,
                project=project,
                source_agent_id=source_agent_id,
                sock_path=args.socket,
            )
            if args.wait:
                record = client.wait_box_request(
                    record["id"],
                    sock_path=args.socket,
                    wait_timeout=args.timeout,
                )
            if args.json:
                print(json.dumps(record, indent=2, ensure_ascii=False))
            else:
                _print_record(record)
            if args.wait and record["status"] != "approved":
                return 1
            return 0
        if args.action == "send":
            text = _read_prompt(args)
            sender_agent_id = os.environ.get("PASEO_AGENT_ID") or None
            res = client.send_link_message(
                args.link_id,
                text=text,
                sender_agent_id=sender_agent_id,
                sock_path=args.socket,
            )
            if res.get("renewal_required") and args.wait:
                decided = client.wait_box_request(
                    res["request"]["id"],
                    sock_path=args.socket,
                    wait_timeout=args.timeout,
                )
                updated_link = res.get("link")
                try:
                    updated_link = client.get_box_link(args.link_id, sock_path=args.socket)
                except ApprovalError:
                    pass
                res = dict(
                    res,
                    request=decided,
                    link=updated_link,
                    delivered=(decided["status"] == "approved"),
                )
            if args.json:
                print(json.dumps(res, indent=2, ensure_ascii=False))
            elif res.get("delivered"):
                delivery = res.get("delivery") or {}
                status_note = delivery.get("delivery_status") or delivery.get("disposition") or "queued"
                print(f"delivered on link {args.link_id} ({status_note})")
                if res.get("link"):
                    _print_link(res["link"])
            elif res.get("renewal_required") and args.wait and res["request"]["status"] != "pending":
                print(
                    f"renewal request {res['request']['id']} on link {args.link_id} "
                    f"ended with status: {res['request']['status']}"
                )
                _print_record(res["request"])
            else:
                print(f"lease expired on link {args.link_id}; submitted renewal approval request:")
                _print_record(res["request"])
            if res.get("renewal_required") and args.wait and res["request"]["status"] != "approved":
                return 1
            return 0
        if args.action == "ls-links":
            items = client.list_box_links(
                status=args.status,
                limit=args.limit,
                sock_path=args.socket,
            )
            if args.json:
                print(json.dumps(items, indent=2, ensure_ascii=False))
                return 0
            if not items:
                print("no cross-box links")
                return 0
            for item in items:
                _print_link(item)
            return 0
        if args.action == "close":
            link = client.close_box_link(args.link_id, sock_path=args.socket)
            if args.json:
                print(json.dumps(link, indent=2, ensure_ascii=False))
            else:
                _print_link(link)
            return 0
        if args.action == "status":
            record = client.get_box_request(args.request_id, sock_path=args.socket)
            if args.json:
                print(json.dumps(record, indent=2, ensure_ascii=False))
            else:
                _print_record(record)
            return 0
        if args.action == "ls":
            items = client.list_box_requests(
                status=args.status,
                limit=args.limit,
                sock_path=args.socket,
            )
            if args.json:
                print(json.dumps(items, indent=2, ensure_ascii=False))
                return 0
            if not items:
                print("no approval requests")
                return 0
            for item in items:
                _print_record(item)
            return 0
    except KeyboardInterrupt:
        return 130
    except (ApprovalError, BoxError, OSError, ValueError) as error:
        print(f"approvals {args.action} failed: {error}", file=sys.stderr)
        return 1
    return 0
