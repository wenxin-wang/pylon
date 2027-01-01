"""Host approval server: per-box request sockets + host Paseo decision socket."""

import asyncio
from contextlib import suppress
import os
import signal
import socket
import sys

from pylon.approvals.executor import HandoffExecutionError, execute_handoff
from pylon.approvals.protocol import (
    ApprovalError,
    DECISION_SOCKET_NAME,
    DEFAULT_MAX_PENDING_PER_BOX,
    DEFAULT_TTL_SECONDS,
    MAX_FRAME_BYTES,
    REQUEST_SOCKET_NAME,
    decode_message,
    encode_message,
    summarize_request,
    validate_box_identifier,
    validate_decision,
    validate_handoff_payload,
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

    def _broadcast(self, event_name, record):
        payload = {"event": event_name, "request": summarize_request(record)}
        for queue in list(self._subscribers):
            if queue.full():
                with suppress(asyncio.QueueEmpty):
                    queue.get_nowait()
            with suppress(asyncio.QueueFull):
                queue.put_nowait(payload)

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

        for queue in list(self._subscribers):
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
                        record = self.store.create_handoff(
                            host_label=self.host_label,
                            source_box=source_box,
                            target_box=fields["target_box"],
                            title=fields["title"],
                            summary=fields["summary"],
                            cwd=fields["cwd"],
                            project=fields["project"],
                            prompt=fields["prompt"],
                            ttl_seconds=self.ttl_seconds,
                        )
                        self._broadcast("request.created", record)
                        raw_reply = encode_message({"ok": True, "request": record})
                    elif op == "handoff.get":
                        record = self.store.get(req.get("request_id"), source_box=source_box)
                        raw_reply = encode_message({"ok": True, "request": record})
                    elif op == "handoff.list":
                        status = req.get("status")
                        limit = req.get("limit", 20)
                        items = self.store.list_requests(source_box=source_box, status=status, limit=limit)
                        raw_reply = _encode_bounded_list_reply({"ok": True}, items)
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
                    await self._stream_events(writer)
                    return
                if op == "list":
                    status = req.get("status")
                    limit = req.get("limit", 50)
                    items = self.store.list_requests(status=status, limit=limit)
                    raw_reply = _encode_bounded_list_reply(
                        {"ok": True, "host_label": self.host_label},
                        items,
                    )
                elif op == "get":
                    record = self.store.get(req.get("request_id"))
                    raw_reply = encode_message({
                        "ok": True,
                        "host_label": self.host_label,
                        "request": record,
                    })
                elif op == "decide":
                    record = await self._decide(
                        req.get("request_id"),
                        req.get("decision"),
                        req.get("note"),
                        ack_project=(req.get("ack_project") is True),
                    )
                    raw_reply = encode_message({
                        "ok": True,
                        "host_label": self.host_label,
                        "request": record,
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

    async def _stream_events(self, writer):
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
        self._subscribers.add(queue)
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
            self._subscribers.discard(queue)
            writer.close()
            with suppress(OSError):
                await writer.wait_closed()

    async def _decide(self, request_id, decision, note=None, *, ack_project=False):
        action, cleaned_note = validate_decision(decision, note)
        if action == "reject":
            record = self.store.reject(request_id, note=cleaned_note)
            self._broadcast("request.updated", record)
            return record

        if not ack_project:
            existing = self.store.get(request_id)
            if existing["status"] == "pending" and existing.get("project"):
                raise ApprovalError(
                    "approval client does not display target project; upgrade the pylon-approvals "
                    "plugin or approve with the updated host CLI",
                    code="client_upgrade_required",
                )

        executing = self.store.begin_approve(request_id, note=cleaned_note)
        self._broadcast("request.updated", executing)
        try:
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
        )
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
