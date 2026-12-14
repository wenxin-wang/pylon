"""Minimal stdlib-only D-Bus client for reading unlocked Secret Service items.

Used on the host during box initialization and explicit auth sync when a tool
(such as Google Antigravity CLI) stores its OAuth credentials in the desktop
Secret Service keyring rather than a plain file.
"""

import os
from pathlib import Path
import socket
import stat
import struct
from urllib.parse import unquote


class SecretServiceError(RuntimeError):
    """Raised when Secret Service communication fails unexpectedly."""


class SecretServiceLockedError(SecretServiceError):
    """Raised when a matching Secret Service item exists but is locked."""


def _pad(offset, alignment):
    return (alignment - (offset % alignment)) % alignment


class _DBusWriter:
    def __init__(self):
        self.buf = bytearray()

    def align(self, alignment):
        self.buf.extend(b"\x00" * _pad(len(self.buf), alignment))

    def u8(self, value):
        self.buf.append(value)

    def u32(self, value):
        self.align(4)
        self.buf.extend(struct.pack("<I", value))

    def string(self, value):
        encoded = value.encode("utf-8")
        self.u32(len(encoded))
        self.buf.extend(encoded)
        self.buf.append(0)

    def objpath(self, value):
        self.string(value)

    def signature(self, value):
        encoded = value.encode("ascii")
        self.u8(len(encoded))
        self.buf.extend(encoded)
        self.buf.append(0)

    def variant(self, sig, write_value):
        self.signature(sig)
        write_value(self)

    def array(self, elem_alignment, write_elements):
        self.align(4)
        len_pos = len(self.buf)
        self.buf.extend(b"\x00\x00\x00\x00")
        self.align(elem_alignment)
        start = len(self.buf)
        write_elements(self)
        end = len(self.buf)
        struct.pack_into("<I", self.buf, len_pos, end - start)


class _DBusReader:
    def __init__(self, data, *, endian="<", pos=0):
        self.data = data
        self.endian = endian
        self.pos = pos

    def align(self, alignment):
        self.pos += _pad(self.pos, alignment)

    def u8(self):
        value = self.data[self.pos]
        self.pos += 1
        return value

    def u32(self):
        self.align(4)
        value = struct.unpack_from(f"{self.endian}I", self.data, self.pos)[0]
        self.pos += 4
        return value

    def string(self):
        length = self.u32()
        end = self.pos + length
        text = self.data[self.pos:end].decode("utf-8")
        self.pos = end + 1
        return text

    def signature(self):
        length = self.u8()
        end = self.pos + length
        text = self.data[self.pos:end].decode("ascii")
        self.pos = end + 1
        return text

    def bytes_array(self):
        length = self.u32()
        end = self.pos + length
        raw = self.data[self.pos:end]
        self.pos = end
        return raw


def _parse_unix_bus_addresses(address):
    targets = []
    for entry in address.split(";"):
        entry = entry.strip()
        if not entry.startswith("unix:"):
            continue
        params = {}
        for part in entry[len("unix:"):].split(","):
            if "=" in part:
                key, value = part.split("=", 1)
                params[key] = unquote(value)
        if "path" in params:
            targets.append(params["path"])
        elif "abstract" in params:
            targets.append("\x00" + params["abstract"])
    return targets


def _resolve_bus_targets(address=None):
    raw = address if address is not None else os.environ.get("DBUS_SESSION_BUS_ADDRESS", "")
    targets = _parse_unix_bus_addresses(raw) if raw else []
    if not targets and address is None:
        default_bus = Path(f"/run/user/{os.getuid()}/bus")
        try:
            if stat.S_ISSOCK(default_bus.stat().st_mode):
                targets.append(str(default_bus))
        except OSError:
            pass
    return targets


class _DBusConnection:
    def __init__(self, target, *, timeout=5.0):
        self.sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.sock.settimeout(timeout)
        self.sock.connect(target)
        self.serial = 0
        uid_hex = str(os.getuid()).encode("ascii").hex()
        self.sock.sendall(f"\x00AUTH EXTERNAL {uid_hex}\r\n".encode("ascii"))
        response = self._readline()
        if not response.startswith(b"OK "):
            self.close()
            raise SecretServiceError("D-Bus EXTERNAL authentication failed")
        self.sock.sendall(b"BEGIN\r\n")
        self.call("org.freedesktop.DBus", "/org/freedesktop/DBus", "org.freedesktop.DBus", "Hello")

    def close(self):
        try:
            self.sock.close()
        except OSError:
            pass

    def __enter__(self):
        return self

    def __exit__(self, exc_type, exc, tb):
        self.close()

    def _readline(self):
        buf = bytearray()
        while not buf.endswith(b"\r\n"):
            chunk = self.sock.recv(1)
            if not chunk:
                break
            buf.extend(chunk)
        return bytes(buf)

    def _read_exact(self, count):
        buf = bytearray()
        while len(buf) < count:
            chunk = self.sock.recv(count - len(buf))
            if not chunk:
                raise SecretServiceError("D-Bus connection closed unexpectedly")
            buf.extend(chunk)
        return bytes(buf)

    def call(self, destination, path, interface, member, signature="", write_body=None):
        self.serial += 1
        serial = self.serial
        body = _DBusWriter()
        if write_body is not None:
            write_body(body)

        header = _DBusWriter()
        header.u8(ord("l"))
        header.u8(1)  # METHOD_CALL
        header.u8(0)
        header.u8(1)  # Protocol version 1
        header.u32(len(body.buf))
        header.u32(serial)

        fields = [
            (1, "o", path),
            (2, "s", interface),
            (3, "s", member),
            (6, "s", destination),
        ]
        if signature:
            fields.append((8, "g", signature))

        def write_fields(writer):
            for code, fsig, val in fields:
                writer.align(8)
                writer.u8(code)
                if fsig == "g":
                    writer.variant("g", lambda w, v=val: w.signature(v))
                elif fsig == "o":
                    writer.variant("o", lambda w, v=val: w.objpath(v))
                else:
                    writer.variant("s", lambda w, v=val: w.string(v))

        header.array(8, write_fields)
        header.align(8)
        self.sock.sendall(bytes(header.buf) + bytes(body.buf))

        while True:
            fixed = self._read_exact(16)
            endian_byte = fixed[0]
            if endian_byte == ord("l"):
                endian = "<"
            elif endian_byte == ord("B"):
                endian = ">"
            else:
                raise SecretServiceError("invalid D-Bus message endianness")
            _, msg_type, _, _, body_len, _, fields_len = struct.unpack(f"{endian}BBBBIII", fixed)
            fields_pad = _pad(16 + fields_len, 8)
            fields_bytes = self._read_exact(fields_len + fields_pad)
            body_bytes = self._read_exact(body_len)

            reader = _DBusReader(fields_bytes, endian=endian)
            reply_serial = None
            error_name = None
            while reader.pos < fields_len:
                reader.align(8)
                code = reader.u8()
                vsig = reader.signature()
                if vsig in ("s", "o"):
                    val = reader.string()
                elif vsig == "g":
                    val = reader.signature()
                elif vsig == "u":
                    val = reader.u32()
                elif vsig == "y":
                    val = reader.u8()
                else:
                    raise SecretServiceError(f"unsupported D-Bus header signature {vsig!r}")
                if code == 5:
                    reply_serial = val
                elif code == 4:
                    error_name = val

            if reply_serial == serial:
                if msg_type == 3:  # ERROR
                    raise SecretServiceError(error_name or "org.freedesktop.DBus.Error.Failed")
                return endian, body_bytes


def lookup_secret(attributes, *, address=None, timeout=5.0):
    """Look up an unlocked Secret Service item matching attributes.

    Returns the secret bytes if found, None if the session bus or Secret Service
    is unavailable or no item matches, and raises SecretServiceLockedError if a
    matching item is locked.
    """
    targets = _resolve_bus_targets(address=address)
    if not targets:
        return None

    bus = None
    for target in targets:
        try:
            bus = _DBusConnection(target, timeout=timeout)
            break
        except (OSError, SecretServiceError):
            bus = None
    if bus is None:
        return None

    session_path = None
    with bus:
        try:
            try:
                endian, body = bus.call(
                    "org.freedesktop.secrets",
                    "/org/freedesktop/secrets",
                    "org.freedesktop.Secret.Service",
                    "OpenSession",
                    "sv",
                    lambda w: (w.string("plain"), w.variant("s", lambda x: x.string(""))),
                )
            except SecretServiceError as error:
                if str(error) in (
                    "org.freedesktop.DBus.Error.ServiceUnknown",
                    "org.freedesktop.DBus.Error.NameHasNoOwner",
                    "org.freedesktop.DBus.Error.Spawn.ServiceNotFound",
                ):
                    return None
                raise

            reader = _DBusReader(body, endian=endian)
            out_sig = reader.signature()
            if out_sig == "s":
                reader.string()
            elif out_sig == "ay":
                reader.bytes_array()
            else:
                raise SecretServiceError(f"unexpected OpenSession output signature {out_sig!r}")
            session_path = reader.string()

            def write_search(writer):
                def write_entries(dict_writer):
                    for key, value in attributes.items():
                        dict_writer.align(8)
                        dict_writer.string(key)
                        dict_writer.string(value)

                writer.array(8, write_entries)

            endian, body = bus.call(
                "org.freedesktop.secrets",
                "/org/freedesktop/secrets",
                "org.freedesktop.Secret.Service",
                "SearchItems",
                "a{ss}",
                write_search,
            )
            reader = _DBusReader(body, endian=endian)
            unlocked_len = reader.u32()
            unlocked_end = reader.pos + unlocked_len
            unlocked = []
            while reader.pos < unlocked_end:
                unlocked.append(reader.string())

            locked_len = reader.u32()
            locked_end = reader.pos + locked_len
            locked = []
            while reader.pos < locked_end:
                locked.append(reader.string())

            if not unlocked:
                if locked:
                    raise SecretServiceLockedError(
                        "host Secret Service keyring is locked; unlock it or sign in inside the box"
                    )
                return None

            endian, body = bus.call(
                "org.freedesktop.secrets",
                unlocked[0],
                "org.freedesktop.Secret.Item",
                "GetSecret",
                "o",
                lambda w: w.objpath(session_path),
            )
            reader = _DBusReader(body, endian=endian)
            reader.align(8)
            reader.string()       # session object path
            reader.bytes_array()  # parameters
            secret = reader.bytes_array()
            reader.string()       # content_type
            return bytes(secret)
        finally:
            if session_path is not None:
                try:
                    bus.call(
                        "org.freedesktop.secrets",
                        session_path,
                        "org.freedesktop.Secret.Session",
                        "Close",
                    )
                except (OSError, SecretServiceError):
                    pass
