"""Unix-socket clients for box request submission and host decision operations."""

import socket
import time

from pylon.approvals.protocol import (
    ApprovalError,
    CLIENT_TIMEOUT,
    DEFAULT_REQUEST_SOCKET,
    MAX_FRAME_BYTES,
    TERMINAL_STATUSES,
    decode_message,
    encode_message,
)


def _rpc(sock_path, payload, *, timeout=CLIENT_TIMEOUT):
    raw = encode_message(payload)
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(timeout)
            conn.connect(str(sock_path))
            conn.sendall(raw)
            conn.shutdown(socket.SHUT_WR)
            buf = bytearray()
            while True:
                chunk = conn.recv(4096)
                if not chunk:
                    break
                buf.extend(chunk)
                if len(buf) > MAX_FRAME_BYTES:
                    raise ApprovalError("response exceeds maximum frame size", code="frame_too_large")
                if b"\n" in chunk:
                    break
    except FileNotFoundError:
        raise ApprovalError(
            f"approval socket not found at {sock_path}; is pylon approvals service running?",
            code="service_unavailable",
        ) from None
    except OSError as error:
        raise ApprovalError(
            f"cannot reach approval socket {sock_path}: {error}",
            code="service_unavailable",
        ) from None
    if not buf:
        raise ApprovalError("empty response from approval service", code="protocol_error")
    line = bytes(buf.split(b"\n", 1)[0])
    reply = decode_message(line)
    if not reply.get("ok"):
        raise ApprovalError(
            reply.get("error") or "approval request failed",
            code=reply.get("code") or "approval_error",
        )
    return reply


def submit_handoff(
    target_box,
    *,
    title,
    prompt,
    summary=None,
    cwd=None,
    project=None,
    source_agent_id=None,
    sock_path=DEFAULT_REQUEST_SOCKET,
    timeout=CLIENT_TIMEOUT,
):
    payload = {
        "target_box": target_box,
        "title": title,
        "prompt": prompt,
    }
    if summary is not None:
        payload["summary"] = summary
    if cwd is not None:
        payload["cwd"] = cwd
    if project is not None:
        payload["project"] = project
    if source_agent_id is not None:
        payload["source_agent_id"] = source_agent_id
    reply = _rpc(sock_path, {"op": "handoff.create", "payload": payload}, timeout=timeout)
    return reply["request"]


def send_link_message(
    link_id,
    *,
    text,
    sender_agent_id=None,
    sock_path=DEFAULT_REQUEST_SOCKET,
    timeout=25.0,
):
    payload = {
        "link_id": link_id,
        "text": text,
    }
    if sender_agent_id is not None:
        payload["sender_agent_id"] = sender_agent_id
    return _rpc(sock_path, {"op": "link.send", "payload": payload}, timeout=timeout)


def get_box_link(link_id, *, sock_path=DEFAULT_REQUEST_SOCKET, timeout=CLIENT_TIMEOUT):
    reply = _rpc(sock_path, {"op": "link.get", "link_id": link_id}, timeout=timeout)
    return reply["link"]


def list_box_links(*, status=None, limit=20, sock_path=DEFAULT_REQUEST_SOCKET, timeout=CLIENT_TIMEOUT):
    req = {"op": "link.list", "limit": limit}
    if status is not None:
        req["status"] = status
    reply = _rpc(sock_path, req, timeout=timeout)
    return reply["links"]


def close_box_link(link_id, *, sock_path=DEFAULT_REQUEST_SOCKET, timeout=CLIENT_TIMEOUT):
    reply = _rpc(sock_path, {"op": "link.close", "link_id": link_id}, timeout=timeout)
    return reply["link"]


def get_box_request(request_id, *, sock_path=DEFAULT_REQUEST_SOCKET, timeout=CLIENT_TIMEOUT):
    reply = _rpc(sock_path, {"op": "handoff.get", "request_id": request_id}, timeout=timeout)
    return reply["request"]


def list_box_requests(*, status=None, limit=20, sock_path=DEFAULT_REQUEST_SOCKET, timeout=CLIENT_TIMEOUT):
    req = {"op": "handoff.list", "limit": limit}
    if status is not None:
        req["status"] = status
    reply = _rpc(sock_path, req, timeout=timeout)
    return reply["requests"]


def wait_box_request(
    request_id,
    *,
    sock_path=DEFAULT_REQUEST_SOCKET,
    wait_timeout=1800.0,
    poll_interval=1.0,
):
    deadline = time.monotonic() + wait_timeout
    while True:
        record = get_box_request(request_id, sock_path=sock_path)
        if record["status"] in TERMINAL_STATUSES:
            return record
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise ApprovalError(
                f"timed out waiting for approval decision on {request_id} (still {record['status']})",
                code="wait_timeout",
            )
        time.sleep(min(poll_interval, remaining))


def list_host_requests(
    decision_sock,
    *,
    status=None,
    limit=50,
    supports_link_renew=True,
    timeout=CLIENT_TIMEOUT,
):
    req = {"op": "list", "limit": limit}
    if status is not None:
        req["status"] = status
    if supports_link_renew:
        req["supports_link_renew"] = True
    return _rpc(decision_sock, req, timeout=timeout)


def get_host_request(decision_sock, request_id, *, timeout=CLIENT_TIMEOUT):
    return _rpc(decision_sock, {"op": "get", "request_id": request_id}, timeout=timeout)


def decide_host_request(
    decision_sock,
    request_id,
    decision,
    *,
    note=None,
    ack_project=True,
    ack_link=True,
    lease_seconds=None,
    timeout=25.0,
):
    req = {"op": "decide", "request_id": request_id, "decision": decision}
    if ack_project:
        req["ack_project"] = True
    if ack_link:
        req["ack_link"] = True
    if lease_seconds is not None:
        req["lease_seconds"] = lease_seconds
    if note is not None:
        req["note"] = note
    return _rpc(decision_sock, req, timeout=timeout)


def list_host_links(decision_sock, *, status=None, limit=50, timeout=CLIENT_TIMEOUT):
    req = {"op": "link.list", "limit": limit}
    if status is not None:
        req["status"] = status
    return _rpc(decision_sock, req, timeout=timeout)


def get_host_link(decision_sock, link_id, *, timeout=CLIENT_TIMEOUT):
    return _rpc(decision_sock, {"op": "link.get", "link_id": link_id}, timeout=timeout)


def renew_host_link(decision_sock, link_id, *, lease_seconds=None, timeout=CLIENT_TIMEOUT):
    req = {"op": "link.renew", "link_id": link_id}
    if lease_seconds is not None:
        req["lease_seconds"] = lease_seconds
    return _rpc(decision_sock, req, timeout=timeout)


def close_host_link(decision_sock, link_id, *, timeout=CLIENT_TIMEOUT):
    return _rpc(decision_sock, {"op": "link.close", "link_id": link_id}, timeout=timeout)
