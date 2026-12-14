"""Per-box on-demand TCP service publishing (localhost and LAN) via netns SCM_RIGHTS dialer."""

import array
import asyncio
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

from pylon.box.config import BoxError, DEFAULT_PUBLISH_PORT_RANGE, PUBLISH_MOUNT, PUBLISH_SOCKET_NAME

MAX_MESSAGE = 16384
CLIENT_TIMEOUT = 10.0
DIALER_TIMEOUT = 5.0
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
    """Detect the host's primary non-loopback IPv4 address using the routing table."""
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
    if (
        addr.version != 4
        or addr.is_loopback
        or addr.is_unspecified
        or addr.is_multicast
        or addr.is_reserved
    ):
        raise BoxError(
            f"auto-detected address {candidate!r} is not a usable LAN IPv4 address; "
            "set [network].lan_address in host.toml"
        )
    return str(addr)


def resolve_bind_address(scope, lan_address="auto", *, lan_detector=detect_lan_ipv4):
    if scope == "localhost":
        return "127.0.0.1"
    if lan_address == "auto":
        return lan_detector()
    try:
        parsed = ipaddress.ip_address(lan_address)
    except ValueError:
        raise BoxError(f"invalid lan_address {lan_address!r}") from None
    if (
        parsed.version != 4
        or parsed.is_loopback
        or parsed.is_unspecified
        or parsed.is_multicast
        or parsed.is_reserved
    ):
        raise BoxError(f"disallowed lan_address {lan_address!r}")
    return str(parsed)


def bind_tcp_listener(bind_address, guest_port, port_range=DEFAULT_PUBLISH_PORT_RANGE):
    """Atomically bind a free TCP listener on bind_address without shadowing existing listeners."""
    low, high = port_range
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


def run_dialer(fd):
    """Run inside the box netns: dial guest loopback TCP ports and pass fds via SCM_RIGHTS."""
    ctrl = socket.socket(fileno=fd)
    try:
        ctrl.setblocking(True)
        while True:
            buf = bytearray()
            while len(buf) < 2:
                chunk = ctrl.recv(2 - len(buf))
                if not chunk:
                    return 0
                buf.extend(chunk)
            (guest_port,) = struct.unpack("!H", buf)
            conn = None
            last_err = None
            for host, timeout in (("127.0.0.1", 2.0), ("::1", 1.0)):
                try:
                    conn = socket.create_connection((host, guest_port), timeout=timeout)
                    break
                except OSError as error:
                    last_err = error
            if conn is not None:
                try:
                    ctrl.sendmsg(
                        [b"\x00"],
                        [(socket.SOL_SOCKET, socket.SCM_RIGHTS, array.array("i", [conn.fileno()]))],
                    )
                finally:
                    conn.close()
            else:
                detail = str(last_err or "connection failed").encode("utf-8", errors="replace")[:200]
                ctrl.sendmsg([b"\x01" + detail])
    except (BrokenPipeError, ConnectionResetError, KeyboardInterrupt):
        return 0
    finally:
        ctrl.close()


class NetnsDialer:
    """Host-side handle to the nsenter netns dialer subprocess."""

    def __init__(self, pid, nsenter_bin, dialer_cmd, *, proc_root=Path("/proc")):
        self._lock = threading.Lock()
        self._closed = False
        user_ns = Path(proc_root) / str(pid) / "ns/user"
        net_ns = Path(proc_root) / str(pid) / "ns/net"
        if not user_ns.exists() or not net_ns.exists():
            raise BoxError(f"namespace files not found for pid {pid}")

        parent_sock, child_sock = socket.socketpair(socket.AF_UNIX, socket.SOCK_STREAM)
        os.set_inheritable(child_sock.fileno(), True)
        try:
            self._proc = subprocess.Popen(
                [
                    str(nsenter_bin),
                    f"--user={user_ns}",
                    f"--net={net_ns}",
                    "--",
                    *map(str, dialer_cmd),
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
        parent_sock.settimeout(DIALER_TIMEOUT)
        self._sock = parent_sock

    def dial(self, guest_port):
        with self._lock:
            if self._closed:
                raise OSError("dialer is closed")
            self._sock.sendall(struct.pack("!H", guest_port))
            fds = array.array("i")
            msg, ancdata, _flags, _addr = self._sock.recvmsg(
                256, socket.CMSG_SPACE(fds.itemsize)
            )
            for cmsg_level, cmsg_type, cmsg_data in ancdata:
                if cmsg_level == socket.SOL_SOCKET and cmsg_type == socket.SCM_RIGHTS:
                    fds.frombytes(cmsg_data[: len(cmsg_data) - (len(cmsg_data) % fds.itemsize)])
            if not msg:
                raise OSError("netns dialer closed unexpectedly")
            if msg[0] == 0 and len(fds) == 1:
                sock = socket.socket(fileno=fds[0])
                sock.setblocking(False)
                return sock
            for fd in fds:
                try:
                    os.close(fd)
                except OSError:
                    pass
            detail = msg[1:].decode("utf-8", errors="replace") if len(msg) > 1 else "connect failed"
            raise OSError(detail)

    def close(self):
        with self._lock:
            if self._closed:
                return
            self._closed = True
            try:
                self._sock.close()
            except OSError:
                pass
        if self._proc.poll() is None:
            self._proc.terminate()
            try:
                self._proc.wait(timeout=3.0)
            except subprocess.TimeoutExpired:
                self._proc.kill()
                self._proc.wait(timeout=2.0)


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
    ):
        self.box_name = box_name
        self.socket_path = Path(socket_path)
        self.dialer = dialer
        self.lan_address = lan_address
        self.port_range = port_range
        self.lan_detector = lan_detector
        self._forwards = {}  # (guest_port, scope) -> ActiveForward
        self._control_server = None
        self._op_lock = asyncio.Lock()

    async def start(self):
        self.socket_path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        os.chmod(self.socket_path.parent, 0o700)
        self.socket_path.unlink(missing_ok=True)
        self._control_server = await asyncio.start_unix_server(
            self._handle_control, path=str(self.socket_path)
        )
        os.chmod(self.socket_path, 0o600)

    async def close(self):
        if self._control_server is not None:
            self._control_server.close()
            await self._control_server.wait_closed()
            self._control_server = None
        self.socket_path.unlink(missing_ok=True)
        async with self._op_lock:
            forwards = list(self._forwards.values())
            self._forwards.clear()
        for forward in forwards:
            await self._close_forward(forward)
        self.dialer.close()

    async def _close_forward(self, forward):
        forward.server.close()
        tasks = list(forward.tasks)
        for task in tasks:
            task.cancel()
        if tasks:
            await asyncio.gather(*tasks, return_exceptions=True)
        await forward.server.wait_closed()

    async def _handle_tcp_client(self, forward, client_reader, client_writer):
        task = asyncio.current_task()
        forward.tasks.add(task)
        guest_writer = None
        try:
            try:
                guest_sock = await asyncio.to_thread(self.dialer.dial, forward.guest_port)
            except OSError:
                return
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
            pass
        finally:
            forward.tasks.discard(task)
            for writer in (guest_writer, client_writer):
                if writer is not None:
                    try:
                        writer.close()
                        await writer.wait_closed()
                    except (OSError, asyncio.CancelledError):
                        pass

    async def _handle_control(self, reader, writer):
        try:
            raw = await asyncio.wait_for(reader.readline(), timeout=CLIENT_TIMEOUT)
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
            await writer.drain()
        except (OSError, asyncio.TimeoutError):
            pass
        finally:
            try:
                writer.close()
                await writer.wait_closed()
            except OSError:
                pass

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
            key = (guest_port, scope)
            existing = self._forwards.get(key)
            if existing is not None:
                existing.scheme = scheme
                existing.path = path
                return {"ok": True, "reused": True, **existing.summary(self.box_name)}

            bind_address = resolve_bind_address(
                scope, self.lan_address, lan_detector=self.lan_detector
            )
            sock, host_port = bind_tcp_listener(bind_address, guest_port, self.port_range)
            try:
                holder = {}

                async def on_client(reader, writer):
                    await self._handle_tcp_client(holder["forward"], reader, writer)

                server = await asyncio.start_server(on_client, sock=sock)
            except BaseException:
                sock.close()
                raise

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
            return {"ok": True, "reused": False, **forward.summary(self.box_name)}

    async def _unpublish(self, guest_port, scope):
        scopes = SCOPES if scope == "all" else (scope,)
        removed = []
        to_close = []
        async with self._op_lock:
            for item_scope in scopes:
                forward = self._forwards.pop((guest_port, item_scope), None)
                if forward is not None:
                    removed.append(forward.summary(self.box_name))
                    to_close.append(forward)
        for forward in to_close:
            await self._close_forward(forward)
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
    """Run the per-box publish server in the foreground until SIGTERM/SIGINT."""
    dialer = NetnsDialer(pid, nsenter_bin, dialer_cmd, proc_root=proc_root)
    server = PublishServer(
        box_name,
        socket_path,
        dialer,
        lan_address=lan_address,
        port_range=port_range,
    )

    async def runner():
        stop_event = asyncio.Event()
        loop = asyncio.get_running_loop()
        for sig in (signal.SIGTERM, signal.SIGINT):
            loop.add_signal_handler(sig, stop_event.set)
        await server.start()
        print(f"publish service ready for box {box_name}", flush=True)
        try:
            await stop_event.wait()
        finally:
            await server.close()

    try:
        asyncio.run(runner())
    except BaseException:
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
            while len(buf) < MAX_MESSAGE:
                chunk = conn.recv(4096)
                if not chunk:
                    break
                buf.extend(chunk)
                if b"\n" in chunk:
                    break
        except OSError as error:
            raise BoxError(f"failed to communicate with publish service at {sock_path}: {error}") from None
    try:
        response = json.loads(buf.decode("utf-8"))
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
