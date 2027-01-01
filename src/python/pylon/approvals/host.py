"""Host approval server: per-box request sockets + host Paseo decision socket."""

import asyncio
from contextlib import suppress
from datetime import timedelta
import os
import secrets
import signal
import socket
import sys
import time

from pylon.approvals.executor import (
    HANDOFF_WS_TIMEOUT,
    HandoffExecutionError,
    execute_handoff,
    send_box_agent_message,
    verify_box_agent,
)
from pylon.approvals.protocol import (
    ApprovalError,
    DECISION_SOCKET_NAME,
    DEFAULT_MAX_PENDING_PER_BOX,
    DEFAULT_TTL_SECONDS,
    MAX_FRAME_BYTES,
    MAX_SUMMARY_CHARS,
    MAX_TITLE_CHARS,
    REQUEST_SOCKET_NAME,
    decode_message,
    default_lease_seconds,
    encode_message,
    format_iso,
    format_link_message,
    is_privileged_return,
    parse_iso,
    summarize_request,
    utc_now,
    validate_box_identifier,
    validate_decision,
    validate_handoff_payload,
    validate_lease_seconds,
    validate_link_send_payload,
    validate_ttl_seconds,
)
from pylon.approvals.store import ApprovalStore
from pylon.box.config import BoxError, ensure_private_dir, read_host_config
from pylon.policy.box_policy import valid_box_name

RECONCILE_INTERVAL = 5.0
BOX_READ_TIMEOUT = 5.0
DECISION_READ_TIMEOUT = 15.0
WRITE_TIMEOUT = 5.0
MAX_CONNS_PER_BOX = 8
MAX_TOTAL_BOX_CONNS = 64
MAX_SUBSCRIBERS = 32
MAX_SUBSCRIBER_QUEUE = 128


def resolve_host_label(host_cfg=None, *, explicit=None):
    if explicit:
        return explicit
    if host_cfg is not None and host_cfg.approvals is not None and host_cfg.approvals.host_label:
        return host_cfg.approvals.host_label
    base = socket.gethostname() or "host"
    suffix = host_cfg.paseo.label_suffix if (host_cfg is not None and host_cfg.paseo is not None) else None
    return f"{base}{suffix or ''}"


def _prepare_socket_path(sock_path, uid):
    ensure_private_dir(sock_path.parent, uid)
    if sock_path.is_symlink():
        raise ApprovalError(f"refusing to replace symlink at {sock_path}", code="unsafe_socket")
    if sock_path.exists():
        sock_path.unlink()


def _bind_unix_socket(sock_path, uid):
    """Bind via /proc/self/fd so 63-char box names never exceed Linux's 107-byte AF_UNIX path limit."""
    _prepare_socket_path(sock_path, uid)
    dir_fd = os.open(sock_path.parent, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        short_path = f"/proc/self/fd/{dir_fd}/{sock_path.name}"
        listener.bind(short_path)
        listener.listen(64)
        os.chmod(short_path, 0o600)
        listener.setblocking(False)
        return listener
    except BaseException:
        listener.close()
        raise
    finally:
        os.close(dir_fd)


async def _read_line(reader, *, timeout):
    try:
        line = await asyncio.wait_for(reader.readline(), timeout=timeout)
    except asyncio.TimeoutError:
        raise ApprovalError("client timed out", code="timeout") from None
    except ValueError:
        raise ApprovalError("message exceeds maximum frame size", code="frame_too_large") from None
    if not line:
        return None
    if not line.endswith(b"\n") and len(line) >= MAX_FRAME_BYTES:
        raise ApprovalError("message exceeds maximum frame size", code="frame_too_large")
    return decode_message(line)


def _encode_bounded_list_reply(base_fields, records):
    """Encode a summary list reply guaranteed to stay within MAX_FRAME_BYTES."""
    summaries = [summarize_request(rec) for rec in records]
    kept = []
    truncated = False
    for item in summaries:
        candidate = {**base_fields, "requests": [*kept, item], "truncated": False}
        try:
            encode_message(candidate)
        except ApprovalError:
            truncated = True
            break
        kept.append(item)
    return encode_message({**base_fields, "requests": kept, "truncated": truncated})


def _encode_bounded_links_reply(base_fields, links):
    """Encode a link list reply guaranteed to stay within MAX_FRAME_BYTES."""
    kept = []
    truncated = False
    for item in links:
        candidate = {**base_fields, "links": [*kept, item], "truncated": False}
        try:
            encode_message(candidate)
        except ApprovalError:
            truncated = True
            break
        kept.append(item)
    return encode_message({**base_fields, "links": kept, "truncated": truncated})


class ApprovalService:
    """Manage per-box request sockets, the host decision socket, and handoff execution."""

    def __init__(
        self,
        layout,
        *,
        boxes=None,
        host_label=None,
        ttl_seconds=None,
        max_pending_per_box=None,
        executor=execute_handoff,
        agent_verifier=verify_box_agent,
        message_sender=send_box_agent_message,
    ):
        self.layout = layout
        self.host_cfg = read_host_config(layout.host_config, layout.owner_home)
        approvals_cfg = self.host_cfg.approvals
        self.approvals_cfg = approvals_cfg
        self.host_label = resolve_host_label(self.host_cfg, explicit=host_label)
        self.ttl_seconds = (
            validate_ttl_seconds(ttl_seconds) if ttl_seconds is not None
            else (approvals_cfg.ttl_seconds if approvals_cfg is not None else DEFAULT_TTL_SECONDS)
        )
        self.max_pending_per_box = (
            max_pending_per_box if max_pending_per_box is not None
            else (
                approvals_cfg.max_pending_per_box
                if approvals_cfg is not None else DEFAULT_MAX_PENDING_PER_BOX
            )
        )
        self.pinned_boxes = (
            tuple(dict.fromkeys(validate_box_identifier(name) for name in boxes))
            if boxes else None
        )
        self.executor = executor
        self.agent_verifier = agent_verifier
        self.message_sender = message_sender
        self.store = ApprovalStore(
            layout.approvals_state_dir,
            uid=layout.uid,
            max_pending_per_box=self.max_pending_per_box,
        )
        self._decision_server = None
        self._decision_socket = layout.approvals_host_dir / DECISION_SOCKET_NAME
        self._box_servers = {}
        self._subscribers = set()
        self._reconcile_task = None
        self._active_box_conns = {}
        self._total_box_conns = 0

    def _discover_boxes(self):
        if self.pinned_boxes is not None:
            return set(self.pinned_boxes)
        boxes_dir = self.layout.boxes_dir
        if not boxes_dir.is_dir():
            return set()
        found = set()
        for entry in boxes_dir.iterdir():
            if not entry.is_dir() or entry.is_symlink():
                continue
            if valid_box_name(entry.name) and (entry / "box.json").is_file():
                found.add(entry.name)
        return found

    def _known_target_box(self, target_box):
        if self.pinned_boxes is not None:
            return target_box in self.pinned_boxes or self.layout.box_meta(target_box).is_file()
        return self.layout.box_meta(target_box).is_file()

    def _box_served(self, box_name):
        return box_name in self._box_servers

    def _broadcast_payload(self, payload, *, link_capable_only=False):
        for queue, supports_link_renew in list(self._subscribers):
            if link_capable_only and not supports_link_renew:
                continue
            if queue.full():
                with suppress(asyncio.QueueEmpty):
                    queue.get_nowait()
            with suppress(asyncio.QueueFull):
                queue.put_nowait(payload)

    def _broadcast(self, event_name, record):
        self._broadcast_payload(
            {"event": event_name, "request": summarize_request(record)},
            link_capable_only=(record.get("kind") == "link_renew"),
        )

    def _broadcast_link(self, event_name, link):
        self._broadcast_payload({"event": event_name, "link": link}, link_capable_only=True)

    def _link_endpoints_for_sender(self, link, sender_box):
        if sender_box == link["source_box"]:
            return (
                link["source_agent_id"],
                link["source_workspace_id"],
                link["source_agent_title"],
                link["target_box"],
                link["target_agent_id"],
                link["target_workspace_id"],
            )
        if sender_box == link["target_box"]:
            return (
                link["target_agent_id"],
                link["target_workspace_id"],
                link["title"],
                link["source_box"],
                link["source_agent_id"],
                link["source_workspace_id"],
            )
        raise ApprovalError(f"cross-box link not found: {link['id']}", code="not_found")

    def _auto_close_dead_session(self, link_id, *, reason):
        closed_link, rejected_pending = self.store.close_link(
            link_id,
            closed_by="peer_archived",
        )
        self._broadcast_link("link.updated", closed_link)
        for req in rejected_pending:
            self._broadcast("request.updated", req)
        raise ApprovalError(
            f"cross-box link {link_id} was closed because {reason}",
            code="session_closed",
        )

    async def _verify_endpoint_alive(
        self,
        box_name,
        agent_id,
        *,
        link_id=None,
        role="session",
        timeout=10.0,
    ):
        try:
            return await asyncio.to_thread(
                self.agent_verifier,
                self.layout,
                box_name,
                agent_id,
                timeout=timeout,
            )
        except ApprovalError as error:
            if error.code in ("session_not_found", "session_archived"):
                if link_id is not None:
                    self._auto_close_dead_session(link_id, reason=str(error))
                raise ApprovalError(str(error), code="invalid_source_agent") from None
            if error.code in ("target_unavailable", "target_timeout"):
                code = "source_unavailable" if role == "source" else "peer_unavailable"
                raise ApprovalError(
                    f"box {box_name!r} Paseo is unavailable ({error})",
                    code=code,
                ) from None
            raise

    @staticmethod
    def _remaining_timeout(deadline, *, cap=None, code="peer_unavailable"):
        remaining = deadline - time.monotonic()
        if remaining <= 0.1:
            raise ApprovalError(
                "cross-box link operation timed out before completing; check peer session status",
                code=code,
            )
        return min(remaining, cap) if cap is not None else remaining

    async def _send_link_message(self, sender_box, payload):
        fields = validate_link_send_payload(payload)
        link_id = fields["link_id"]
        text = fields["text"]
        sender_agent_id = fields["sender_agent_id"]
        deadline = time.monotonic() + HANDOFF_WS_TIMEOUT

        link = self.store.get_link(link_id, box=sender_box)
        if link["status"] != "active":
            raise ApprovalError(f"cross-box link {link_id} is closed", code="link_closed")

        (
            sender_bound_agent,
            sender_workspace_id,
            sender_title,
            recipient_box,
            recipient_bound_agent,
            _recipient_workspace_id,
        ) = self._link_endpoints_for_sender(link, sender_box)

        if sender_agent_id != sender_bound_agent:
            raise ApprovalError(
                f"current session {sender_agent_id!r} is not bound to cross-box link {link_id}",
                code="agent_mismatch",
            )

        verified_sender = await self._verify_endpoint_alive(
            sender_box,
            sender_bound_agent,
            link_id=link_id,
            role="source",
            timeout=self._remaining_timeout(deadline, cap=10.0, code="source_unavailable"),
        )

        msg_id = f"msg_{secrets.token_hex(8)}"
        text_bytes = len(text.encode("utf-8"))
        # Atomically re-check link status and lease after async verify, persisting 'sending' before delivery.
        fresh_link = self.store.begin_link_message(
            message_id=msg_id,
            link_id=link_id,
            sender_box=sender_box,
            recipient_box=recipient_box,
            text_bytes=text_bytes,
            require_active_lease=True,
            allow_privileged_return=True,
        )

        if fresh_link is not None:
            formatted = format_link_message(
                fresh_link,
                sender_box=sender_box,
                recipient_box=recipient_box,
                sender_agent_id=sender_bound_agent,
                text=text,
            )
            try:
                delivery = await asyncio.to_thread(
                    self.message_sender,
                    self.layout,
                    recipient_box,
                    recipient_bound_agent,
                    formatted,
                    message_id=f"pylon-link-{msg_id}",
                    timeout=self._remaining_timeout(deadline, code="peer_unavailable"),
                )
            except HandoffExecutionError as error:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="uncertain" if error.outcome_unknown else "failed",
                    error=str(error),
                )
                raise
            except ApprovalError as error:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="failed",
                    error=str(error),
                )
                if error.code in ("session_not_found", "session_archived"):
                    self._auto_close_dead_session(link_id, reason=str(error))
                if error.code in ("target_unavailable", "target_timeout"):
                    raise ApprovalError(
                        f"recipient box {recipient_box!r} Paseo is unavailable; box will not be auto-started ({error})",
                        code="peer_unavailable",
                    ) from None
                raise
            except Exception as error:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="failed",
                    error=str(error),
                )
                raise

            updated_link = self.store.finish_link_message(
                message_id=msg_id,
                link_id=link_id,
                status="delivered",
            )
            self._broadcast_link("link.updated", updated_link)
            return {
                "ok": True,
                "delivered": True,
                "renewal_required": False,
                "link": updated_link,
                "delivery": delivery,
            }

        # Lease expired and sender is not exempt: verify recipient is alive before creating renewal card.
        await self._verify_endpoint_alive(
            recipient_box,
            recipient_bound_agent,
            link_id=link_id,
            role="recipient",
            timeout=self._remaining_timeout(deadline, cap=10.0, code="peer_unavailable"),
        )
        renew_title = f"续期跨盒连接：{link['title']}"[:MAX_TITLE_CHARS]
        renew_summary = text.splitlines()[0].strip()[:MAX_SUMMARY_CHARS]
        renew_req = self.store.create_link_renew(
            host_label=self.host_label,
            link_id=link_id,
            sender_box=sender_box,
            recipient_box=recipient_box,
            title=renew_title,
            summary=renew_summary,
            prompt=text,
            sender_agent_id=sender_bound_agent,
            sender_workspace_id=verified_sender.get("workspace_id") or sender_workspace_id,
            sender_agent_title=verified_sender.get("title") or sender_title,
            ttl_seconds=self.ttl_seconds,
        )
        self._broadcast("request.created", renew_req)
        return {
            "ok": True,
            "delivered": False,
            "renewal_required": True,
            "request": renew_req,
            "link": self.store.get_link(link_id, box=sender_box),
        }

    async def start(self):
        ensure_private_dir(self.layout.runtime_base, self.layout.uid)
        ensure_private_dir(self.layout.approvals_dir, self.layout.uid)
        ensure_private_dir(self.layout.approvals_host_dir, self.layout.uid)
        ensure_private_dir(self.layout.approvals_boxes_dir, self.layout.uid)

        self.store.open()
        try:
            decision_listener = _bind_unix_socket(self._decision_socket, self.layout.uid)
            try:
                self._decision_server = await asyncio.start_unix_server(
                    self._handle_decision_client,
                    sock=decision_listener,
                    limit=MAX_FRAME_BYTES,
                )
            except BaseException:
                decision_listener.close()
                raise
            await self.reconcile_boxes()
            self._reconcile_task = asyncio.create_task(self._reconcile_loop())
        except BaseException:
            await self.close()
            raise

    async def close(self):
        if self._reconcile_task is not None:
            self._reconcile_task.cancel()
            with suppress(asyncio.CancelledError):
                await self._reconcile_task
            self._reconcile_task = None

        for queue, _supports_link_renew in list(self._subscribers):
            with suppress(asyncio.QueueFull):
                queue.put_nowait(None)

        for name in list(self._box_servers):
            await self._stop_box_listener(name)

        if self._decision_server is not None:
            self._decision_server.close()
            await self._decision_server.wait_closed()
            self._decision_server = None
        self._decision_socket.unlink(missing_ok=True)
        self.store.close()

    async def _start_box_listener(self, name):
        box_dir = ensure_private_dir(self.layout.approvals_boxes_dir / name, self.layout.uid)
        sock_path = box_dir / REQUEST_SOCKET_NAME
        listener = _bind_unix_socket(sock_path, self.layout.uid)

        async def handle(reader, writer, *, bound_box=name):
            await self._handle_box_client(bound_box, reader, writer)

        try:
            server = await asyncio.start_unix_server(
                handle,
                sock=listener,
                limit=MAX_FRAME_BYTES,
            )
        except BaseException:
            listener.close()
            raise
        self._box_servers[name] = (server, sock_path)

    async def _stop_box_listener(self, name):
        entry = self._box_servers.pop(name, None)
        if entry is None:
            return
        server, sock_path = entry
        server.close()
        await server.wait_closed()
        sock_path.unlink(missing_ok=True)

    async def reconcile_boxes(self):
        desired = self._discover_boxes()
        for name in sorted(desired - set(self._box_servers)):
            try:
                await self._start_box_listener(name)
            except (ApprovalError, BoxError, OSError) as error:
                print(f"approvals: failed to bind request socket for {name}: {error}", file=sys.stderr, flush=True)
        for name in sorted(set(self._box_servers) - desired):
            await self._stop_box_listener(name)

    async def _reconcile_loop(self):
        while True:
            await asyncio.sleep(RECONCILE_INTERVAL)
            try:
                expired = self.store.expire_pending()
                for record in expired:
                    self._broadcast("request.updated", record)
                if self.pinned_boxes is None:
                    await self.reconcile_boxes()
            except Exception as error:
                print(f"approvals: background reconcile error: {error}", file=sys.stderr, flush=True)

    async def _close_writer(self, writer, *, force_abort=False):
        transport = getattr(writer, "transport", None)
        if force_abort:
            if transport is not None:
                transport.abort()
            else:
                writer.close()
            return
        writer.close()
        try:
            await asyncio.wait_for(writer.wait_closed(), timeout=WRITE_TIMEOUT)
        except (OSError, asyncio.TimeoutError):
            if transport is not None:
                transport.abort()

    async def _write_and_close(self, writer, raw_bytes):
        aborted = False
        try:
            writer.write(raw_bytes)
            await asyncio.wait_for(writer.drain(), timeout=WRITE_TIMEOUT)
        except (OSError, asyncio.TimeoutError):
            aborted = True
        finally:
            await self._close_writer(writer, force_abort=aborted)

    async def _handle_box_client(self, source_box, reader, writer):
        per_box = self._active_box_conns.get(source_box, 0)
        if per_box >= MAX_CONNS_PER_BOX or self._total_box_conns >= MAX_TOTAL_BOX_CONNS:
            await self._write_and_close(
                writer,
                encode_message({
                    "ok": False,
                    "code": "too_many_connections",
                    "error": "too many concurrent approval connections",
                }),
            )
            return
        self._active_box_conns[source_box] = per_box + 1
        self._total_box_conns += 1
        raw_reply = None
        try:
            try:
                req = await _read_line(reader, timeout=BOX_READ_TIMEOUT)
                if req is not None:
                    op = req.get("op")
                    if op == "handoff.create":
                        fields = validate_handoff_payload(
                            req.get("payload"),
                            source_box=source_box,
                            owner_home=self.layout.owner_home,
                        )
                        if not self._known_target_box(fields["target_box"]):
                            raise ApprovalError(
                                f"unknown target box {fields['target_box']!r}",
                                code="unknown_target_box",
                            )
                        source_agent_id = None
                        source_workspace_id = None
                        source_agent_title = None
                        if fields["source_agent_id"] is not None:
                            verified_src = await self._verify_endpoint_alive(
                                source_box,
                                fields["source_agent_id"],
                                role="source",
                            )
                            source_agent_id = verified_src["agent_id"]
                            source_workspace_id = verified_src.get("workspace_id")
                            source_agent_title = verified_src.get("title")
                        record = self.store.create_handoff(
                            host_label=self.host_label,
                            source_box=source_box,
                            target_box=fields["target_box"],
                            title=fields["title"],
                            summary=fields["summary"],
                            cwd=fields["cwd"],
                            project=fields["project"],
                            prompt=fields["prompt"],
                            source_agent_id=source_agent_id,
                            source_workspace_id=source_workspace_id,
                            source_agent_title=source_agent_title,
                            ttl_seconds=self.ttl_seconds,
                        )
                        self._broadcast("request.created", record)
                        raw_reply = encode_message({"ok": True, "request": record})
                    elif op == "handoff.get":
                        record = self.store.get(req.get("request_id"), source_box=source_box)
                        reply_obj = {"ok": True, "request": record}
                        if record.get("link_id"):
                            with suppress(ApprovalError):
                                reply_obj["link"] = self.store.get_link(
                                    record["link_id"],
                                    box=source_box,
                                )
                        raw_reply = encode_message(reply_obj)
                    elif op == "handoff.list":
                        status = req.get("status")
                        limit = req.get("limit", 20)
                        items = self.store.list_requests(source_box=source_box, status=status, limit=limit)
                        raw_reply = _encode_bounded_list_reply({"ok": True}, items)
                    elif op == "link.send":
                        reply_obj = await self._send_link_message(source_box, req.get("payload"))
                        raw_reply = encode_message(reply_obj)
                    elif op == "link.get":
                        link = self.store.get_link(req.get("link_id"), box=source_box)
                        raw_reply = encode_message({"ok": True, "link": link})
                    elif op == "link.list":
                        status = req.get("status")
                        limit = req.get("limit", 20)
                        items = self.store.list_links(box=source_box, status=status, limit=limit)
                        raw_reply = _encode_bounded_links_reply({"ok": True}, items)
                    elif op == "link.close":
                        link, rejected_pending = self.store.close_link(
                            req.get("link_id"),
                            closed_by=source_box,
                            box=source_box,
                        )
                        self._broadcast_link("link.updated", link)
                        for pending_req in rejected_pending:
                            self._broadcast("request.updated", pending_req)
                        raw_reply = encode_message({"ok": True, "link": link})
                    else:
                        raise ApprovalError(f"unsupported box operation: {op!r}", code="unsupported_op")
            except ApprovalError as error:
                raw_reply = encode_message({"ok": False, "code": error.code, "error": str(error)})
            except Exception as error:
                raw_reply = encode_message({"ok": False, "code": "internal_error", "error": str(error)})

            if raw_reply is not None:
                await self._write_and_close(writer, raw_reply)
            else:
                await self._close_writer(writer)
        finally:
            self._total_box_conns -= 1
            remaining = self._active_box_conns.get(source_box, 1) - 1
            if remaining <= 0:
                self._active_box_conns.pop(source_box, None)
            else:
                self._active_box_conns[source_box] = remaining

    async def _handle_decision_client(self, reader, writer):
        raw_reply = None
        handed_to_stream = False
        try:
            req = await _read_line(reader, timeout=DECISION_READ_TIMEOUT)
            if req is not None:
                op = req.get("op")
                if op == "subscribe":
                    handed_to_stream = True
                    await self._stream_events(
                        writer,
                        supports_link_renew=(req.get("supports_link_renew") is True),
                    )
                    return
                if op == "list":
                    status = req.get("status")
                    limit = req.get("limit", 50)
                    include_link_renew = req.get("supports_link_renew") is True
                    items = self.store.list_requests(
                        status=status,
                        limit=limit,
                        include_link_renew=include_link_renew,
                    )
                    raw_reply = _encode_bounded_list_reply(
                        {"ok": True, "host_label": self.host_label},
                        items,
                    )
                elif op == "get":
                    record = self.store.get(req.get("request_id"))
                    reply_obj = {
                        "ok": True,
                        "host_label": self.host_label,
                        "request": record,
                    }
                    if record.get("link_id"):
                        with suppress(ApprovalError):
                            reply_obj["link"] = self.store.get_link(record["link_id"])
                    raw_reply = encode_message(reply_obj)
                elif op == "decide":
                    record = await self._decide(
                        req.get("request_id"),
                        req.get("decision"),
                        req.get("note"),
                        ack_project=(req.get("ack_project") is True),
                        ack_link=(req.get("ack_link") is True),
                        lease_seconds=validate_lease_seconds(req.get("lease_seconds")),
                    )
                    reply_obj = {
                        "ok": True,
                        "host_label": self.host_label,
                        "request": record,
                    }
                    if record.get("link"):
                        reply_obj["link"] = record["link"]
                    raw_reply = encode_message(reply_obj)
                elif op == "link.list":
                    status = req.get("status")
                    limit = req.get("limit", 50)
                    items = self.store.list_links(status=status, limit=limit)
                    raw_reply = _encode_bounded_links_reply(
                        {"ok": True, "host_label": self.host_label},
                        items,
                    )
                elif op == "link.get":
                    link = self.store.get_link(req.get("link_id"), include_messages=True)
                    raw_reply = encode_message({
                        "ok": True,
                        "host_label": self.host_label,
                        "link": link,
                    })
                elif op == "link.renew":
                    link_id = req.get("link_id")
                    existing_link = self.store.get_link(link_id)
                    requested_lease = validate_lease_seconds(req.get("lease_seconds"))
                    if requested_lease == 0:
                        raise ApprovalError(
                            "lease_seconds must be at least 60 when renewing a link",
                            code="invalid_request",
                        )
                    effective_lease = (
                        default_lease_seconds(existing_link["target_box"])
                        if requested_lease is None else requested_lease
                    )
                    updated_link = self.store.renew_link(link_id, lease_seconds=effective_lease)
                    self._broadcast_link("link.updated", updated_link)
                    raw_reply = encode_message({
                        "ok": True,
                        "host_label": self.host_label,
                        "link": updated_link,
                    })
                elif op == "link.close":
                    updated_link, rejected_pending = self.store.close_link(
                        req.get("link_id"),
                        closed_by="host",
                    )
                    self._broadcast_link("link.updated", updated_link)
                    for pending_req in rejected_pending:
                        self._broadcast("request.updated", pending_req)
                    raw_reply = encode_message({
                        "ok": True,
                        "host_label": self.host_label,
                        "link": updated_link,
                    })
                else:
                    raise ApprovalError(f"unsupported decision operation: {op!r}", code="unsupported_op")
        except ApprovalError as error:
            raw_reply = encode_message({"ok": False, "code": error.code, "error": str(error)})
        except Exception as error:
            raw_reply = encode_message({"ok": False, "code": "internal_error", "error": str(error)})
        finally:
            if not handed_to_stream:
                if raw_reply is not None:
                    await self._write_and_close(writer, raw_reply)
                else:
                    await self._close_writer(writer)

    async def _stream_events(self, writer, *, supports_link_renew=False):
        if len(self._subscribers) >= MAX_SUBSCRIBERS:
            await self._write_and_close(
                writer,
                encode_message({
                    "ok": False,
                    "code": "too_many_subscribers",
                    "error": "too many event subscribers",
                }),
            )
            return
        queue = asyncio.Queue(maxsize=MAX_SUBSCRIBER_QUEUE)
        entry = (queue, bool(supports_link_renew))
        self._subscribers.add(entry)
        try:
            writer.write(encode_message({
                "event": "ready",
                "host_label": self.host_label,
            }))
            await writer.drain()
            while True:
                event = await queue.get()
                if event is None:
                    break
                try:
                    raw = encode_message(event)
                except ApprovalError:
                    continue
                writer.write(raw)
                await writer.drain()
        except (OSError, asyncio.CancelledError):
            pass
        finally:
            self._subscribers.discard(entry)
            writer.close()
            with suppress(OSError):
                await writer.wait_closed()

    async def _decide(
        self,
        request_id,
        decision,
        note=None,
        *,
        ack_project=False,
        ack_link=False,
        lease_seconds=None,
    ):
        action, cleaned_note = validate_decision(decision, note)
        if action == "reject":
            record = self.store.reject(request_id, note=cleaned_note)
            self._broadcast("request.updated", record)
            return record

        existing = self.store.get(request_id)
        if existing["status"] == "pending":
            if existing["kind"] == "link_renew" and not ack_link:
                raise ApprovalError(
                    "approval client does not support cross-box link renewals; upgrade the "
                    "pylon-approvals plugin or approve with the updated host CLI",
                    code="client_upgrade_required",
                )
            if existing["kind"] == "handoff" and not ack_project and existing.get("project"):
                raise ApprovalError(
                    "approval client does not display target project; upgrade the pylon-approvals "
                    "plugin or approve with the updated host CLI",
                    code="client_upgrade_required",
                )

        if existing["kind"] == "link_renew":
            effective_lease = (
                default_lease_seconds(existing["target_box"])
                if lease_seconds is None else lease_seconds
            )
            executing = self.store.begin_approve(
                request_id,
                note=cleaned_note,
                lease_seconds=effective_lease,
            )
            self._broadcast("request.updated", executing)
            return await self._execute_link_renew(executing, effective_lease=effective_lease)

        if existing["status"] == "pending" and ack_link:
            if lease_seconds is not None and lease_seconds > 0:
                if not existing.get("source_agent_id"):
                    raise ApprovalError(
                        "cannot open a bidirectional link because this handoff request did not bind a "
                        "source session (--one-way); approve with --one-way or omit --lease",
                        code="link_unavailable",
                    )
                if not self._box_served(existing["source_box"]):
                    raise ApprovalError(
                        f"source box {existing['source_box']!r} does not have an active request socket "
                        "on this approval service; approve with --one-way or restore the source box listener",
                        code="link_unavailable",
                    )
                if not self._box_served(existing["target_box"]):
                    raise ApprovalError(
                        f"target box {existing['target_box']!r} does not have an active request socket "
                        "on this approval service; approve with --one-way or include/restore the target box listener",
                        code="target_box_not_served",
                    )
                try:
                    await self._verify_endpoint_alive(
                        existing["source_box"],
                        existing["source_agent_id"],
                        role="source",
                        timeout=5.0,
                    )
                except ApprovalError as error:
                    raise ApprovalError(
                        f"cannot open a bidirectional link because source session is no longer available ({error}); "
                        "approve with --one-way or omit --lease",
                        code="link_unavailable",
                    ) from None
                effective_lease = lease_seconds
            elif lease_seconds == 0:
                effective_lease = 0
            elif (
                existing.get("source_agent_id")
                and self._box_served(existing["source_box"])
                and self._box_served(existing["target_box"])
            ):
                try:
                    await self._verify_endpoint_alive(
                        existing["source_box"],
                        existing["source_agent_id"],
                        role="source",
                        timeout=5.0,
                    )
                except ApprovalError:
                    effective_lease = 0
                else:
                    effective_lease = default_lease_seconds(existing["target_box"])
            else:
                effective_lease = 0
        else:
            effective_lease = 0

        executing = self.store.begin_approve(
            request_id,
            note=cleaned_note,
            lease_seconds=effective_lease,
        )
        self._broadcast("request.updated", executing)

        planned_link_id = None
        planned_lease_expires_at = None
        if existing.get("source_agent_id") and effective_lease > 0:
            planned_link_id = request_id
            planned_lease_expires_at = format_iso(
                parse_iso(executing["decided_at"]) + timedelta(seconds=effective_lease)
            )

        try:
            if planned_link_id is not None:
                result = await asyncio.to_thread(
                    self.executor,
                    self.layout,
                    executing,
                    approvals_cfg=self.approvals_cfg,
                    link_id=planned_link_id,
                    lease_expires_at=planned_lease_expires_at,
                )
            else:
                result = await asyncio.to_thread(
                    self.executor,
                    self.layout,
                    executing,
                    approvals_cfg=self.approvals_cfg,
                )
        except HandoffExecutionError as error:
            failed = self.store.fail_approve(
                request_id,
                error=str(error),
                workspace_id=error.workspace_id,
                agent_id=error.agent_id,
                uncertain=bool(error.outcome_unknown or error.workspace_id or error.agent_id),
            )
            self._broadcast("request.updated", failed)
            return failed
        except Exception as error:
            failed = self.store.fail_approve(request_id, error=str(error))
            self._broadcast("request.updated", failed)
            return failed

        approved = self.store.finish_approve(
            request_id,
            workspace_id=result["workspace_id"],
            agent_id=result["agent_id"],
            effective_cwd=result.get("effective_cwd"),
            link_lease_expires_at=planned_lease_expires_at,
        )
        if approved.get("link"):
            self._broadcast_link("link.created", approved["link"])
        self._broadcast("request.updated", approved)
        return approved

    async def _execute_link_renew(self, executing, *, effective_lease):
        request_id = executing["id"]
        link_id = executing["link_id"]
        sender_box = executing["source_box"]
        text = executing["prompt"]
        text_bytes = len(text.encode("utf-8"))
        msg_id = f"msg_{secrets.token_hex(8)}"
        close_after = effective_lease == 0
        deadline = time.monotonic() + HANDOFF_WS_TIMEOUT
        persisted_sending = False

        try:
            link = self.store.get_link(link_id)
            if link["status"] != "active":
                raise ApprovalError(f"cross-box link {link_id} is closed", code="link_closed")
            (
                sender_bound_agent,
                _sender_ws,
                _sender_title,
                recipient_box,
                recipient_bound_agent,
                recipient_workspace_id,
            ) = self._link_endpoints_for_sender(link, sender_box)
            await self._verify_endpoint_alive(
                sender_box,
                sender_bound_agent,
                link_id=link_id,
                role="source",
                timeout=self._remaining_timeout(deadline, cap=10.0, code="source_unavailable"),
            )
            # Re-verify link is still open right before delivery and persist 'sending' audit row.
            fresh_link = self.store.begin_link_message(
                message_id=msg_id,
                link_id=link_id,
                sender_box=sender_box,
                recipient_box=recipient_box,
                text_bytes=text_bytes,
                via_request_id=request_id,
                require_active_lease=False,
            )
            persisted_sending = True
            formatted = format_link_message(
                fresh_link,
                sender_box=sender_box,
                recipient_box=recipient_box,
                sender_agent_id=sender_bound_agent,
                text=text,
            )
            delivery = await asyncio.to_thread(
                self.message_sender,
                self.layout,
                recipient_box,
                recipient_bound_agent,
                formatted,
                message_id=f"pylon-link-{msg_id}",
                timeout=self._remaining_timeout(deadline, code="peer_unavailable"),
            )
        except HandoffExecutionError as error:
            if persisted_sending:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="uncertain" if error.outcome_unknown else "failed",
                    error=str(error),
                )
            else:
                self.store.record_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    sender_box=sender_box,
                    recipient_box=executing["target_box"],
                    status="uncertain" if error.outcome_unknown else "failed",
                    text_bytes=text_bytes,
                    via_request_id=request_id,
                    error=str(error),
                )
            if close_after and error.outcome_unknown:
                with suppress(ApprovalError):
                    closed_link, rejected_pending = self.store.close_link(
                        link_id,
                        closed_by="send_once",
                    )
                    self._broadcast_link("link.updated", closed_link)
                    for req in rejected_pending:
                        self._broadcast("request.updated", req)
            failed = self.store.fail_approve(
                request_id,
                error=str(error),
                workspace_id=error.workspace_id,
                agent_id=error.agent_id,
                uncertain=bool(error.outcome_unknown),
            )
            self._broadcast("request.updated", failed)
            return failed
        except ApprovalError as error:
            if error.code in ("session_not_found", "session_archived"):
                with suppress(ApprovalError):
                    closed_link, rejected_pending = self.store.close_link(
                        link_id,
                        closed_by="peer_archived",
                    )
                    self._broadcast_link("link.updated", closed_link)
                    for req in rejected_pending:
                        self._broadcast("request.updated", req)
            if persisted_sending:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="failed",
                    error=str(error),
                )
            else:
                self.store.record_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    sender_box=sender_box,
                    recipient_box=executing["target_box"],
                    status="failed",
                    text_bytes=text_bytes,
                    via_request_id=request_id,
                    error=str(error),
                )
            failed = self.store.fail_approve(request_id, error=str(error))
            self._broadcast("request.updated", failed)
            return failed
        except Exception as error:
            if persisted_sending:
                self.store.finish_link_message(
                    message_id=msg_id,
                    link_id=link_id,
                    status="failed",
                    error=str(error),
                )
            failed = self.store.fail_approve(request_id, error=str(error))
            self._broadcast("request.updated", failed)
            return failed

        new_lease_expires_at = (
            None
            if close_after
            else format_iso(parse_iso(executing["decided_at"]) + timedelta(seconds=effective_lease))
        )
        approved, updated_link, rejected_others = self.store.finish_link_renew_approve(
            request_id,
            workspace_id=delivery.get("workspace_id") or recipient_workspace_id,
            agent_id=delivery.get("agent_id") or recipient_bound_agent,
            message_id=msg_id,
            sender_box=sender_box,
            recipient_box=recipient_box,
            text_bytes=text_bytes,
            new_lease_expires_at=new_lease_expires_at,
            close_link=close_after,
        )
        if updated_link is not None:
            self._broadcast_link("link.updated", updated_link)
        for other in rejected_others:
            self._broadcast("request.updated", other)
        self._broadcast("request.updated", approved)
        return approved


async def serve(layout, *, boxes=None, host_label=None, ttl_seconds=None):
    service = ApprovalService(
        layout,
        boxes=boxes,
        host_label=host_label,
        ttl_seconds=ttl_seconds,
    )
    stop_event = asyncio.Event()
    loop = asyncio.get_running_loop()
    for sig in (signal.SIGINT, signal.SIGTERM):
        with suppress(NotImplementedError):
            loop.add_signal_handler(sig, stop_event.set)
    await service.start()
    print(
        f"pylon approvals service ready (host={service.host_label}, "
        f"decision={service._decision_socket}, boxes={len(service._box_servers)})",
        flush=True,
    )
    try:
        await stop_event.wait()
    finally:
        await service.close()
