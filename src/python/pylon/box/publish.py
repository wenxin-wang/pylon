"""Per-box on-demand TCP service publishing (localhost and LAN) via netns SCM_RIGHTS dialer."""

import array
import asyncio
from collections import deque
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field
import errno
import ipaddress
import json
import os
from pathlib import Path
import signal
import socket
import struct
import subprocess
import threading

from pylon.box.config import (
    BoxError,
    DEFAULT_PUBLISH_PORT_RANGE,
    PUBLISH_MOUNT,
    PUBLISH_SOCKET_NAME,
    is_rfc1918_ipv4,
    validate_lan_address,
    validate_publish_port_range,
)

MAX_MESSAGE = 16384
MAX_RESPONSE = 256 * 1024
CLIENT_TIMEOUT = 10.0
DIALER_TIMEOUT = 5.0
DIALER_MAX_WORKERS = 32
DIALER_MAX_STALE_IDS = 1024
DEFAULT_MAX_FORWARDS = 32
DEFAULT_MAX_CONNECTIONS = 256
DEFAULT_MAX_CONTROL_CONNECTIONS = 32
RELAY_CHUNK = 65536
SCOPES = ("lan", "localhost")
UNPUBLISH_SCOPES = ("lan", "localhost", "all")
SCHEMES = ("http", "https")
DEFAULT_SOCKET = PUBLISH_MOUNT / PUBLISH_SOCKET_NAME


def validate_guest_port(value):
    if not isinstance(value, int) or isinstance(value, bool) or not (1 <= value <= 65535):
        raise BoxError(f"invalid guest port {value!r}: expected integer 1-65535")
    return value


def validate_scope(value, *, allow_all=False):
    allowed = UNPUBLISH_SCOPES if allow_all else SCOPES
    if not isinstance(value, str) or value not in allowed:
        raise BoxError(f"invalid scope {value!r}: expected one of {', '.join(allowed)}")
    return value


def validate_scheme(value):
    if not isinstance(value, str) or value not in SCHEMES:
        raise BoxError(f"invalid URL scheme {value!r}: expected 'http' or 'https'")
    return value


def validate_url_path(value):
    if value is None or value == "":
        return ""
    if not isinstance(value, str):
        raise BoxError("path must be a string")
    if len(value) > 2048:
        raise BoxError("path is too long")
    if any(ord(ch) <= 32 or ord(ch) == 127 for ch in value):
        raise BoxError("path must not contain whitespace or control characters")
    if not value.startswith(("/", "?", "#")):
        raise BoxError("path must start with '/', '?' or '#'")
    if value.startswith("//"):
        raise BoxError("path must not start with '//'")
    return value


def format_url(scheme, bind_address, host_port, path=""):
    return f"{scheme}://{bind_address}:{host_port}{path}"


def detect_lan_ipv4():
    """Detect the host's primary RFC 1918 LAN IPv4 address using the routing table."""
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        sock.connect(("1.1.1.1", 80))
        candidate = sock.getsockname()[0]
    except OSError:
        raise BoxError(
            "cannot auto-detect host LAN IPv4 address; set [network].lan_address in host.toml"
        ) from None
    finally:
        sock.close()

    try:
        addr = ipaddress.ip_address(candidate)
    except ValueError:
        raise BoxError(f"detected invalid host LAN IPv4 address: {candidate!r}") from None
    if not is_rfc1918_ipv4(addr):
        raise BoxError(
            f"auto-detected address {candidate!r} is not an RFC 1918 private LAN IPv4 address; "
            "set [network].lan_address explicitly in host.toml"
        )
    return str(addr)


def resolve_bind_address(scope, lan_address="auto", *, lan_detector=detect_lan_ipv4):
    if scope == "localhost":
        return "127.0.0.1"
    if lan_address == "auto":
        return lan_detector()
    return validate_lan_address(lan_address, allow_auto=False)


def bind_tcp_listener(bind_address, guest_port, port_range=DEFAULT_PUBLISH_PORT_RANGE):
    """Atomically bind a free TCP listener on bind_address without shadowing existing listeners."""
    low, high = validate_publish_port_range(port_range)
    candidates = []
    if 1024 <= guest_port <= 65535:
        candidates.append(guest_port)
    for port in range(low, high + 1):
        if port != guest_port:
            candidates.append(port)

    last_error = None
    for candidate in candidates:
        sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        try:
            # Intentionally do NOT set SO_REUSEADDR or SO_REUSEPORT so we never shadow
            # an existing 0.0.0.0:<port> host service or another box's published port.
            sock.bind((bind_address, candidate))
            sock.listen(128)
            sock.setblocking(False)
            return sock, sock.getsockname()[1]
        except OSError as error:
            sock.close()
            last_error = error
            if error.errno in (errno.EADDRINUSE, errno.EACCES):
                continue
            raise BoxError(f"failed to bind {bind_address}:{candidate}: {error}") from None

    raise BoxError(
        f"no free host port available on {bind_address} in range {low}-{high}"
        + (f" ({last_error})" if last_error else "")
    )


def _close_fds(fds):
    for fd in fds:
        try:
            os.close(fd)
        except OSError:
            pass


def run_dialer(fd):
    """Run inside the box netns: concurrently dial guest loopback TCP ports and pass fds via SCM_RIGHTS."""
    ctrl = socket.socket(fileno=fd)
    send_lock = threading.Lock()
    executor = ThreadPoolExecutor(max_workers=DIALER_MAX_WORKERS)

    def handle_one(req_id, guest_port):
        conn = None
        last_err = None
        for host, timeout in (("127.0.0.1", 1.5), ("::1", 0.75)):
            try:
                conn = socket.create_connection((host, guest_port), timeout=timeout)
                break
            except OSError as error:
                last_err = error
        try:
            if conn is not None:
                header = struct.pack("!IB", req_id, 0)
                with send_lock:
                    ctrl.sendmsg(
                        [header],
                        [(socket.SOL_SOCKET, socket.SCM_RIGHTS, array.array("i", [conn.fileno()]))],
                    )
            else:
                detail = str(last_err or "connection failed").encode("utf-8", errors="replace")[:200]
                header = struct.pack("!IB", req_id, 1)
                with send_lock:
                    ctrl.sendmsg([header + detail])
        except OSError:
            pass
        finally:
            if conn is not None:
                try:
                    conn.close()
                except OSError:
                    pass

    try:
        ctrl.setblocking(True)
        while True:
            data = ctrl.recv(64)
            if not data:
                return 0
            if len(data) != 6:
                return 1
            req_id, guest_port = struct.unpack("!IH", data)
            executor.submit(handle_one, req_id, guest_port)
    except (BrokenPipeError, ConnectionResetError, KeyboardInterrupt, OSError):
        return 0
    finally:
        try:
            ctrl.close()
        except OSError:
            pass
        executor.shutdown(wait=False, cancel_futures=True)


def _terminate_proc(proc):
    if proc is None:
        return
    try:
        if proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=3.0)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait(timeout=2.0)
    except OSError:
        pass


class NetnsDialer:
    """Host-side handle to the nsenter netns dialer subprocess over SOCK_SEQPACKET."""

    def __init__(self, pid, nsenter_bin, dialer_cmd, *, proc_root=Path("/proc"), timeout=DIALER_TIMEOUT):
        self._pid = pid
        self._nsenter_bin = nsenter_bin
        self._dialer_cmd = tuple(map(str, dialer_cmd))
        self._proc_root = Path(proc_root)
        self._timeout = float(timeout)
        self._state_lock = threading.Lock()
        self._send_lock = threading.Lock()
        self._closed = False
        self._next_req_id = 0
        self._pending = {}  # req_id -> (threading.Event, list)
        self._timed_out_order = deque()
        self._timed_out_set = set()
        self._sock = None
        self._proc = None
        self._reader_thread = None
        with self._state_lock:
            self._spawn_locked()

    def _spawn_locked(self):
        user_ns = self._proc_root / str(self._pid) / "ns/user"
        net_ns = self._proc_root / str(self._pid) / "ns/net"
        if not user_ns.exists() or not net_ns.exists():
            raise BoxError(f"namespace files not found for pid {self._pid}")

        parent_sock, child_sock = socket.socketpair(socket.AF_UNIX, socket.SOCK_SEQPACKET)
        os.set_inheritable(child_sock.fileno(), True)
        try:
            proc = subprocess.Popen(
                [
                    str(self._nsenter_bin),
                    "--preserve-credentials",
                    f"--user={user_ns}",
                    f"--net={net_ns}",
                    "--",
                    *self._dialer_cmd,
                    "--fd",
                    str(child_sock.fileno()),
                ],
                stdin=subprocess.DEVNULL,
                pass_fds=(child_sock.fileno(),),
            )
        except BaseException:
            parent_sock.close()
            child_sock.close()
            raise
        child_sock.close()
        parent_sock.setblocking(True)
        self._sock = parent_sock
        self._proc = proc
        self._timed_out_order.clear()
        self._timed_out_set.clear()
        reader = threading.Thread(
            target=self._reader_loop,
            args=(parent_sock, proc),
            name=f"pylon-dialer-reader-{self._pid}",
            daemon=True,
        )
        self._reader_thread = reader
        reader.start()

    def _fail_channel(self, sock, proc, reason, *, wait_proc=False):
        with self._state_lock:
            is_current = self._sock is sock
            if is_current:
                self._sock = None
                self._proc = None
                pending = list(self._pending.values())
                self._pending.clear()
                self._timed_out_order.clear()
                self._timed_out_set.clear()
            else:
                pending = []
        try:
            sock.close()
        except OSError:
            pass
        for event, result_box in pending:
            if not result_box:
                result_box.append(("err", reason))
            event.set()
        if is_current and proc is not None:
            if wait_proc:
                _terminate_proc(proc)
            else:
                threading.Thread(target=_terminate_proc, args=(proc,), daemon=True).start()

    def _reader_loop(self, sock, proc):
        recv_flags = getattr(socket, "MSG_CMSG_CLOEXEC", 0)
        ctrunc_flag = getattr(socket, "MSG_CTRUNC", 0)
        itemsize = array.array("i").itemsize
        while True:
            fds = array.array("i")
            try:
                msg, ancdata, flags, _addr = sock.recvmsg(
                    256, socket.CMSG_SPACE(itemsize), recv_flags
                )
            except OSError as error:
                self._fail_channel(sock, proc, f"netns dialer recv failed: {error}")
                return

            for cmsg_level, cmsg_type, cmsg_data in ancdata:
                if cmsg_level == socket.SOL_SOCKET and cmsg_type == socket.SCM_RIGHTS:
                    fds.frombytes(cmsg_data[: len(cmsg_data) - (len(cmsg_data) % itemsize)])
            for fd in fds:
                try:
                    os.set_inheritable(fd, False)
                except OSError:
                    pass

            if not msg:
                _close_fds(fds)
                self._fail_channel(sock, proc, "netns dialer closed unexpectedly")
                return

            if len(msg) < 5 or (flags & ctrunc_flag):
                _close_fds(fds)
                self._fail_channel(sock, proc, "malformed response from netns dialer")
                return

            req_id, status = struct.unpack("!IB", msg[:5])
            if status not in (0, 1) or (status == 0 and len(fds) != 1):
                _close_fds(fds)
                self._fail_channel(sock, proc, "protocol error from netns dialer")
                return

            fds_to_close = None
            unexpected_id = False
            with self._state_lock:
                waiter = self._pending.pop(req_id, None)
                if waiter is not None:
                    event, result_box = waiter
                    if status == 0:
                        result_box.append(("ok", fds[0]))
                    else:
                        fds_to_close = fds
                        detail = (
                            msg[5:].decode("utf-8", errors="replace")
                            if len(msg) > 5
                            else "connect failed"
                        )
                        result_box.append(("err", detail))
                    event.set()
                elif req_id in self._timed_out_set:
                    self._timed_out_set.discard(req_id)
                    fds_to_close = fds
                else:
                    fds_to_close = fds
                    unexpected_id = True

            if fds_to_close:
                _close_fds(fds_to_close)
            if unexpected_id:
                self._fail_channel(sock, proc, f"unexpected dialer response id {req_id}")
                return

    def dial(self, guest_port):
        with self._state_lock:
            if self._closed:
                raise OSError("dialer is closed")
            if self._sock is None:
                try:
                    self._spawn_locked()
                except BoxError as error:
                    raise OSError(str(error)) from None
            self._next_req_id = (self._next_req_id + 1) & 0xFFFFFFFF
            if self._next_req_id == 0:
                self._next_req_id = 1
            req_id = self._next_req_id
            event = threading.Event()
            result_box = []
            self._pending[req_id] = (event, result_box)
            sock = self._sock
            proc = self._proc

        try:
            with self._send_lock:
                sock.send(struct.pack("!IH", req_id, guest_port))
        except OSError as error:
            with self._state_lock:
                self._pending.pop(req_id, None)
            self._fail_channel(sock, proc, f"netns dialer send failed: {error}")
            raise OSError(f"netns dialer send failed: {error}") from None

        if not event.wait(timeout=self._timeout):
            too_many_stale = False
            late_fd = None
            with self._state_lock:
                removed = self._pending.pop(req_id, None)
                if removed is None:
                    # Reader resolved req_id concurrently; close any delivered fd to prevent leaks.
                    if result_box and result_box[0][0] == "ok":
                        late_fd = result_box[0][1]
                elif self._sock is sock:
                    self._timed_out_order.append(req_id)
                    self._timed_out_set.add(req_id)
                    while len(self._timed_out_order) > DIALER_MAX_STALE_IDS:
                        oldest = self._timed_out_order.popleft()
                        self._timed_out_set.discard(oldest)
                    if len(self._timed_out_set) >= DIALER_MAX_WORKERS:
                        too_many_stale = True
            if late_fd is not None:
                _close_fds([late_fd])
            if too_many_stale:
                self._fail_channel(sock, proc, "netns dialer unresponsive")
            raise TimeoutError(f"timed out dialing box port {guest_port}")

        if not result_box:
            raise OSError("netns dialer closed unexpectedly")
        kind, payload = result_box[0]
        if kind == "ok":
            fd = payload
            os.set_inheritable(fd, False)
            conn = socket.socket(fileno=fd)
            conn.setblocking(False)
            return conn
        raise OSError(payload)

    def close(self):
        with self._state_lock:
            if self._closed:
                return
            self._closed = True
            sock = self._sock
            proc = self._proc
            reader = self._reader_thread
            self._sock = None
            self._proc = None
            self._reader_thread = None
            pending = list(self._pending.values())
            self._pending.clear()
            self._timed_out_order.clear()
            self._timed_out_set.clear()
        if sock is not None:
            try:
                sock.close()
            except OSError:
                pass
        for event, result_box in pending:
            if not result_box:
                result_box.append(("err", "dialer is closed"))
            event.set()
        _terminate_proc(proc)
        if reader is not None and reader.is_alive():
            reader.join(timeout=2.0)


@dataclass
class ActiveForward:
    guest_port: int
    host_port: int
    bind_address: str
    scope: str
    scheme: str
    path: str
    server: asyncio.AbstractServer
    tasks: set = field(default_factory=set)
    closed: bool = False

    def summary(self, box_name, *, scheme=None, path=None):
        eff_scheme = self.scheme if scheme is None else scheme
        eff_path = self.path if path is None else path
        return {
            "box": box_name,
            "guest_port": self.guest_port,
            "host_port": self.host_port,
            "bind_address": self.bind_address,
            "scope": self.scope,
            "scheme": eff_scheme,
            "path": eff_path,
            "url": format_url(eff_scheme, self.bind_address, self.host_port, eff_path),
        }


async def _pump(reader, writer):
    try:
        while True:
            data = await reader.read(RELAY_CHUNK)
            if not data:
                break
            writer.write(data)
            await writer.drain()
        if writer.can_write_eof():
            try:
                writer.write_eof()
            except OSError:
                pass
    except (ConnectionError, asyncio.CancelledError):
        raise
    except OSError:
        pass


async def _close_writer(writer, *, abort=False, timeout=1.0):
    if writer is None:
        return
    if abort:
        transport = writer.transport
        if transport is not None:
            transport.abort()
        else:
            writer.close()
        try:
            await asyncio.wait_for(writer.wait_closed(), timeout=0.5)
        except (OSError, asyncio.TimeoutError, asyncio.CancelledError):
            pass
        return
    try:
        writer.close()
        await asyncio.wait_for(writer.wait_closed(), timeout=timeout)
    except (OSError, asyncio.TimeoutError, asyncio.CancelledError):
        transport = writer.transport
        if transport is not None:
            transport.abort()


class PublishServer:
    """Async per-box control socket and TCP port-forwarding relay."""

    def __init__(
        self,
        box_name,
        socket_path,
        dialer,
        *,
        lan_address="auto",
        port_range=DEFAULT_PUBLISH_PORT_RANGE,
        lan_detector=detect_lan_ipv4,
        max_forwards=DEFAULT_MAX_FORWARDS,
        max_connections=DEFAULT_MAX_CONNECTIONS,
        max_control_connections=DEFAULT_MAX_CONTROL_CONNECTIONS,
    ):
        self.box_name = box_name
        self.socket_path = Path(socket_path)
        self.dialer = dialer
        self.lan_address = validate_lan_address(lan_address, allow_auto=True)
        self.port_range = validate_publish_port_range(port_range)
        self.lan_detector = lan_detector
        for name, limit in (
            ("max_forwards", max_forwards),
            ("max_connections", max_connections),
            ("max_control_connections", max_control_connections),
        ):
            if not isinstance(limit, int) or isinstance(limit, bool) or limit <= 0:
                raise BoxError(f"{name} must be a positive integer")
        self.max_forwards = max_forwards
        self.max_connections = max_connections
        self.max_control_connections = max_control_connections
        self._forwards = {}  # (guest_port, scope) -> ActiveForward
        self._closing_forwards = {}  # id(forward) -> ActiveForward
        self._control_tasks = set()
        self._closing = False
        self._active_connections = 0
        self._control_server = None
        self._socket_inode = None
        self._op_lock = asyncio.Lock()

    async def start(self):
        self._closing = False
        self.socket_path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        os.chmod(self.socket_path.parent, 0o700)
        self.socket_path.unlink(missing_ok=True)
        self._control_server = await asyncio.start_unix_server(
            self._handle_control, path=str(self.socket_path), limit=MAX_MESSAGE
        )
        os.chmod(self.socket_path, 0o600)
        self._socket_inode = self.socket_path.lstat().st_ino

    async def close(self):
        self._closing = True
        if self._control_server is not None:
            self._control_server.close()
        if self._socket_inode is not None:
            try:
                if self.socket_path.lstat().st_ino == self._socket_inode:
                    self.socket_path.unlink(missing_ok=True)
            except FileNotFoundError:
                pass
            self._socket_inode = None
        control_tasks = list(self._control_tasks)
        for task in control_tasks:
            task.cancel()
        if control_tasks:
            await asyncio.gather(*control_tasks, return_exceptions=True)
        if self._control_server is not None:
            await self._control_server.wait_closed()
            self._control_server = None
        async with self._op_lock:
            forwards = list(self._forwards.values()) + list(self._closing_forwards.values())
            self._forwards.clear()
            self._closing_forwards.clear()
        for forward in forwards:
            await self._close_forward(forward)
        self.dialer.close()

    async def _close_forward(self, forward):
        forward.closed = True
        forward.server.close()
        tasks = list(forward.tasks)
        for task in tasks:
            task.cancel()
        if tasks:
            await asyncio.gather(*tasks, return_exceptions=True)
        await forward.server.wait_closed()

    async def _dial(self, guest_port):
        # Cancelling to_thread can discard its result even after the worker returns.
        # Serialize only the socket handoff with cancellation, never the dial itself.
        lock = threading.Lock()
        cancelled = False
        guest_sock = None

        def dial():
            nonlocal guest_sock
            sock = self.dialer.dial(guest_port)
            with lock:
                if cancelled:
                    sock.close()
                else:
                    guest_sock = sock

        try:
            await asyncio.to_thread(dial)
        except asyncio.CancelledError:
            with lock:
                cancelled = True
                if guest_sock is not None:
                    guest_sock.close()
            raise
        return guest_sock

    async def _handle_tcp_client(self, forward, client_reader, client_writer):
        if forward.closed or self._closing or self._active_connections >= self.max_connections:
            await _close_writer(
                client_writer, abort=forward.closed or self._closing, timeout=0.5
            )
            return
        self._active_connections += 1
        task = asyncio.current_task()
        forward.tasks.add(task)
        guest_writer = None
        aborted = False
        try:
            guest_sock = await self._dial(forward.guest_port)
            try:
                guest_reader, guest_writer = await asyncio.open_connection(sock=guest_sock)
            except BaseException:
                guest_sock.close()
                raise
            t1 = asyncio.create_task(_pump(client_reader, guest_writer))
            t2 = asyncio.create_task(_pump(guest_reader, client_writer))
            try:
                await asyncio.gather(t1, t2)
            finally:
                for sub in (t1, t2):
                    if not sub.done():
                        sub.cancel()
                await asyncio.gather(t1, t2, return_exceptions=True)
        except (OSError, asyncio.CancelledError):
            aborted = True
        except BaseException:
            aborted = True
            raise
        finally:
            try:
                for writer in (guest_writer, client_writer):
                    await _close_writer(
                        writer, abort=aborted or forward.closed or self._closing
                    )
            finally:
                forward.tasks.discard(task)
                self._active_connections -= 1

    async def _handle_control(self, reader, writer):
        if self._closing or len(self._control_tasks) >= self.max_control_connections:
            await _close_writer(writer, abort=True)
            return
        task = asyncio.current_task()
        self._control_tasks.add(task)
        aborted = False
        try:
            try:
                raw = await asyncio.wait_for(reader.readline(), timeout=CLIENT_TIMEOUT)
            except ValueError:
                response = {"ok": False, "error": "invalid_request"}
            else:
                if not raw or len(raw) > MAX_MESSAGE or not raw.endswith(b"\n"):
                    response = {"ok": False, "error": "invalid_request"}
                else:
                    try:
                        message = json.loads(raw.decode("utf-8"))
                    except (UnicodeError, ValueError):
                        response = {"ok": False, "error": "invalid_json"}
                    else:
                        response = await self.handle_message(message)
            writer.write((json.dumps(response, sort_keys=True) + "\n").encode("utf-8"))
            await asyncio.wait_for(writer.drain(), timeout=CLIENT_TIMEOUT)
        except (OSError, asyncio.TimeoutError, asyncio.CancelledError):
            aborted = True
        except BaseException:
            aborted = True
            raise
        finally:
            try:
                await _close_writer(writer, abort=aborted or self._closing)
            finally:
                self._control_tasks.discard(task)

    async def handle_message(self, message):
        if not isinstance(message, dict):
            return {"ok": False, "error": "request must be a JSON object"}
        action = message.get("action")
        try:
            if action == "publish":
                unknown = set(message) - {"action", "port", "scope", "scheme", "path"}
                if unknown:
                    raise BoxError(f"unknown fields: {', '.join(sorted(unknown))}")
                guest_port = validate_guest_port(message.get("port"))
                scope = validate_scope(message.get("scope", "lan"))
                scheme = validate_scheme(message.get("scheme", "http"))
                path = validate_url_path(message.get("path", ""))
                return await self._publish(guest_port, scope, scheme, path)
            if action == "unpublish":
                unknown = set(message) - {"action", "port", "scope"}
                if unknown:
                    raise BoxError(f"unknown fields: {', '.join(sorted(unknown))}")
                guest_port = validate_guest_port(message.get("port"))
                scope = validate_scope(message.get("scope", "all"), allow_all=True)
                return await self._unpublish(guest_port, scope)
            if action == "list":
                unknown = set(message) - {"action"}
                if unknown:
                    raise BoxError(f"unknown fields: {', '.join(sorted(unknown))}")
                return await self._list()
            raise BoxError(f"unknown action {action!r}")
        except BoxError as error:
            return {"ok": False, "error": str(error)}

    async def _publish(self, guest_port, scope, scheme, path):
        async with self._op_lock:
            if self._closing:
                raise BoxError("publish service is closing")
            key = (guest_port, scope)
            existing = self._forwards.get(key)
            if existing is not None:
                existing.scheme = scheme
                existing.path = path
                return {"ok": True, "reused": True, **existing.summary(self.box_name)}

            if len(self._forwards) >= self.max_forwards:
                raise BoxError(
                    f"maximum published ports limit ({self.max_forwards}) reached for box {self.box_name!r}"
                )

            bind_address = resolve_bind_address(
                scope, self.lan_address, lan_detector=self.lan_detector
            )
            sock, host_port = bind_tcp_listener(bind_address, guest_port, self.port_range)
            server = None
            forward = None
            try:
                holder = {}

                async def on_client(reader, writer):
                    await self._handle_tcp_client(holder["forward"], reader, writer)

                server = await asyncio.start_server(on_client, sock=sock, start_serving=False)
                forward = ActiveForward(
                    guest_port=guest_port,
                    host_port=host_port,
                    bind_address=bind_address,
                    scope=scope,
                    scheme=scheme,
                    path=path,
                    server=server,
                )
                holder["forward"] = forward
                self._forwards[key] = forward
                await server.start_serving()
            except BaseException:
                if forward is not None and self._forwards.get(key) is forward:
                    self._forwards.pop(key, None)
                if forward is not None:
                    await self._close_forward(forward)
                elif server is not None:
                    server.close()
                    await server.wait_closed()
                else:
                    sock.close()
                raise

            return {"ok": True, "reused": False, **forward.summary(self.box_name)}

    async def _unpublish(self, guest_port, scope):
        scopes = SCOPES if scope == "all" else (scope,)
        removed = []
        async with self._op_lock:
            to_close = []
            for item_scope in scopes:
                forward = self._forwards.pop((guest_port, item_scope), None)
                if forward is not None:
                    removed.append(forward.summary(self.box_name))
                    to_close.append(forward)
                    self._closing_forwards[id(forward)] = forward
            for forward in to_close:
                await self._close_forward(forward)
                self._closing_forwards.pop(id(forward), None)
        return {"ok": True, "box": self.box_name, "removed": removed}

    async def _list(self):
        async with self._op_lock:
            entries = [
                forward.summary(self.box_name)
                for _key, forward in sorted(self._forwards.items())
            ]
        return {"ok": True, "box": self.box_name, "forwards": entries}


def serve_forever(
    box_name,
    socket_path,
    pid,
    nsenter_bin,
    dialer_cmd,
    *,
    lan_address="auto",
    port_range=DEFAULT_PUBLISH_PORT_RANGE,
    proc_root=Path("/proc"),
):
    """Run the per-box publish server in the foreground until SIGTERM/SIGINT or container exit."""
    validated_lan = validate_lan_address(lan_address, allow_auto=True)
    validated_range = validate_publish_port_range(port_range)
    proc_root_path = Path(proc_root)
    net_ns = proc_root_path / str(pid) / "ns/net"

    pidfd = None
    if hasattr(os, "pidfd_open"):
        try:
            pidfd = os.pidfd_open(pid, 0)
        except ProcessLookupError:
            raise BoxError(f"box container process {pid} is not running") from None
        except OSError:
            pidfd = None
        if pidfd is not None and not net_ns.exists():
            os.close(pidfd)
            raise BoxError(f"namespace files not found for pid {pid}")

    dialer = None
    try:
        dialer = NetnsDialer(pid, nsenter_bin, dialer_cmd, proc_root=proc_root_path)
        server = PublishServer(
            box_name,
            socket_path,
            dialer,
            lan_address=validated_lan,
            port_range=validated_range,
        )

        async def runner():
            nonlocal pidfd
            stop_event = asyncio.Event()
            loop = asyncio.get_running_loop()
            for sig in (signal.SIGTERM, signal.SIGINT):
                loop.add_signal_handler(sig, stop_event.set)
            if pidfd is not None:
                loop.add_reader(pidfd, stop_event.set)
            try:
                await server.start()
                print(f"publish service ready for box {box_name}", flush=True)
                await stop_event.wait()
            finally:
                if pidfd is not None:
                    loop.remove_reader(pidfd)
                    os.close(pidfd)
                    pidfd = None
                await server.close()

        asyncio.run(runner())
    except BaseException:
        if pidfd is not None:
            try:
                os.close(pidfd)
            except OSError:
                pass
        if dialer is not None:
            dialer.close()
        raise
    return 0


def _send_request(socket_path, payload):
    sock_path = Path(socket_path)
    if not sock_path.exists():
        raise BoxError(f"publish service socket not found: {sock_path}")
    raw = (json.dumps(payload, sort_keys=True) + "\n").encode("utf-8")
    if len(raw) > MAX_MESSAGE:
        raise BoxError("publish request exceeds maximum size")
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
        conn.settimeout(CLIENT_TIMEOUT)
        try:
            conn.connect(str(sock_path))
            conn.sendall(raw)
            buf = bytearray()
            while len(buf) <= MAX_RESPONSE:
                chunk = conn.recv(4096)
                if not chunk:
                    break
                buf.extend(chunk)
                if b"\n" in chunk:
                    break
        except OSError as error:
            raise BoxError(f"failed to communicate with publish service at {sock_path}: {error}") from None
    if len(buf) > MAX_RESPONSE or b"\n" not in buf:
        raise BoxError("incomplete or oversized response from publish service")
    line, _, _ = buf.partition(b"\n")
    try:
        response = json.loads(line.decode("utf-8"))
    except (UnicodeError, ValueError):
        raise BoxError("invalid response from publish service") from None
    if not isinstance(response, dict):
        raise BoxError("invalid response from publish service")
    if not response.get("ok"):
        raise BoxError(str(response.get("error") or "publish request failed"))
    return response


def publish_port(port, *, socket_path=DEFAULT_SOCKET, scope="lan", scheme="http", path=""):
    validate_guest_port(port)
    validate_scope(scope)
    validate_scheme(scheme)
    validate_url_path(path)
    return _send_request(
        socket_path,
        {
            "action": "publish",
            "port": port,
            "scope": scope,
            "scheme": scheme,
            "path": path,
        },
    )


def unpublish_port(port, *, socket_path=DEFAULT_SOCKET, scope="all"):
    validate_guest_port(port)
    validate_scope(scope, allow_all=True)
    return _send_request(
        socket_path,
        {
            "action": "unpublish",
            "port": port,
            "scope": scope,
        },
    )


def list_ports(*, socket_path=DEFAULT_SOCKET):
    return _send_request(socket_path, {"action": "list"})
