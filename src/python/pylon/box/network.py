"""Per-box network namespace egress isolation using nftables."""

import ipaddress
from pathlib import Path
import socket
import subprocess

from pylon.box.config import (
    BoxError,
    container_name,
    podman_base_cmd,
    podman_env,
    resolve_tool,
)

NFT_TABLE_NAME = "pylon_box_egress"
PASTA_DNS_ADDR = "169.254.1.1"

# Non-public IPv4 ranges blocked from box-initiated egress (RFC 6890 + pasta host map).
DEFAULT_BLOCKED_V4 = (
    "0.0.0.0/8",
    "10.0.0.0/8",
    "100.64.0.0/10",
    "127.0.0.0/8",
    "169.254.0.0/16",
    "172.16.0.0/12",
    "192.0.0.0/24",
    "192.0.2.0/24",
    "192.168.0.0/16",
    "198.18.0.0/15",
    "198.51.100.0/24",
    "203.0.113.0/24",
    "224.0.0.0/4",
    "240.0.0.0/4",
)

# Non-public IPv6 ranges blocked from box-initiated egress (including transition/NAT64 bypasses).
DEFAULT_BLOCKED_V6 = (
    "::/128",
    "::1/128",
    "::ffff:0:0/96",
    "64:ff9b::/96",
    "64:ff9b:1::/48",
    "100::/64",
    "2001:db8::/32",
    "2002::/16",
    "fc00::/7",
    "fe80::/10",
    "ff00::/8",
)

_RTF_UP = 0x0001
_RTF_GATEWAY = 0x0002
_RTF_REJECT = 0x00200000
_RTF_LOCAL = 0x80000000


def resolve_network_tools(layout, *, host_profile=None, nft_bin=None, nsenter_bin=None):
    """Resolve nft and nsenter binaries from host_profile (or PATH if no profile)."""
    profile = Path(host_profile) if host_profile else (
        layout.host_profile if layout.host_profile.exists() else None
    )
    nft = (
        Path(nft_bin)
        if nft_bin is not None
        else resolve_tool("nft", profile, allow_path=profile is None, subdirs=("sbin", "bin"))
    )
    nsenter = (
        Path(nsenter_bin)
        if nsenter_bin is not None
        else resolve_tool("nsenter", profile, allow_path=profile is None, subdirs=("bin", "sbin"))
    )
    return nft, nsenter


def inspect_container_network(layout, name, *, podman_bin=None, host_profile=None):
    """Return (pid, network_mode) for a running box container."""
    cmd = podman_base_cmd(layout, name, podman_bin=podman_bin, host_profile=host_profile)
    env = podman_env(layout, host_profile=host_profile)
    try:
        result = subprocess.run(
            [
                *cmd,
                "container",
                "inspect",
                "--format",
                "{{.State.Pid}}\t{{.HostConfig.NetworkMode}}",
                container_name(name),
            ],
            env=env,
            capture_output=True,
            text=True,
            timeout=15,
        )
    except subprocess.TimeoutExpired:
        raise BoxError(f"timed out inspecting network for box {name!r}") from None
    if result.returncode != 0:
        detail = result.stderr.strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to inspect network for box {name!r}: {detail}")
    parts = result.stdout.strip().split("\t", 1)
    if len(parts) != 2 or not parts[0].isdigit() or int(parts[0]) <= 0:
        raise BoxError(f"box {name!r} has no running container PID (inspect returned {result.stdout.strip()!r})")
    return int(parts[0]), parts[1].strip()


def discover_on_link_prefixes(pid, *, proc_root=Path("/proc")):
    """Discover non-loopback on-link IPv4/IPv6 prefixes from the container's netns procfs."""
    v4_prefixes = []
    v6_prefixes = []

    route_v4 = Path(proc_root) / str(pid) / "net/route"
    try:
        v4_lines = route_v4.read_text(encoding="utf-8").splitlines()
    except FileNotFoundError:
        v4_lines = []
    except OSError as error:
        raise BoxError(f"failed to read IPv4 routes from {route_v4}: {error}") from None

    for line in v4_lines[1:]:
        parts = line.split()
        if len(parts) < 8:
            continue
        iface, dest_hex, _gw_hex, flags_hex = parts[0], parts[1], parts[2], parts[3]
        mask_hex = parts[7]
        if iface == "lo":
            continue
        try:
            flags = int(flags_hex, 16)
            dest_int = socket.ntohl(int(dest_hex, 16))
            mask_int = socket.ntohl(int(mask_hex, 16))
        except ValueError:
            continue
        if not (flags & _RTF_UP) or (flags & _RTF_GATEWAY) or mask_int == 0:
            continue
        try:
            network = ipaddress.IPv4Network(
                f"{ipaddress.IPv4Address(dest_int & mask_int)}/{ipaddress.IPv4Address(mask_int)}",
                strict=False,
            )
        except ValueError:
            continue
        if 0 < network.prefixlen < 32 and not network.is_multicast:
            v4_prefixes.append(network)

    route_v6 = Path(proc_root) / str(pid) / "net/ipv6_route"
    try:
        v6_lines = route_v6.read_text(encoding="utf-8").splitlines()
    except FileNotFoundError:
        v6_lines = []
    except OSError as error:
        raise BoxError(f"failed to read IPv6 routes from {route_v6}: {error}") from None

    for line in v6_lines:
        parts = line.split()
        if len(parts) < 10:
            continue
        dest_hex, prefix_hex, flags_hex, iface = parts[0], parts[1], parts[8], parts[9]
        if iface == "lo":
            continue
        try:
            flags = int(flags_hex, 16)
            prefix_len = int(prefix_hex, 16)
            dest_bytes = bytes.fromhex(dest_hex)
        except ValueError:
            continue
        if len(dest_bytes) != 16:
            continue
        if not (flags & _RTF_UP) or (flags & (_RTF_GATEWAY | _RTF_REJECT | _RTF_LOCAL)):
            continue
        if not (0 < prefix_len < 128):
            continue
        network = ipaddress.IPv6Network((ipaddress.IPv6Address(dest_bytes), prefix_len), strict=False)
        if not network.is_multicast:
            v6_prefixes.append(network)

    return (
        list(ipaddress.collapse_addresses(v4_prefixes)),
        list(ipaddress.collapse_addresses(v6_prefixes)),
    )


def render_nftables_ruleset(*, allow_egress=(), extra_blocked_v4=(), extra_blocked_v6=()):
    """Render an atomic, idempotent nftables ruleset blocking non-public box egress."""
    v4_nets = list(ipaddress.collapse_addresses([
        *(ipaddress.IPv4Network(cidr) for cidr in DEFAULT_BLOCKED_V4),
        *(ipaddress.IPv4Network(cidr) for cidr in extra_blocked_v4),
    ]))
    v6_nets = list(ipaddress.collapse_addresses([
        *(ipaddress.IPv6Network(cidr) for cidr in DEFAULT_BLOCKED_V6),
        *(ipaddress.IPv6Network(cidr) for cidr in extra_blocked_v6),
    ]))

    allow_lines = []
    for rule in allow_egress:
        family = "ip" if rule.version == 4 else "ip6"
        allow_lines.append(f"        {family} daddr {rule.address} {rule.protocol} dport {rule.port} accept")

    def chain_body(*, include_lo):
        lines = []
        if include_lo:
            lines.append('        oifname "lo" accept')
        lines.extend([
            "        ct state established,related ct direction reply accept",
            f"        ip daddr {PASTA_DNS_ADDR} udp dport 53 accept",
            f"        ip daddr {PASTA_DNS_ADDR} tcp dport 53 accept",
            # nft may run without /etc/protocols to resolve the name ipv6-icmp.
            f"        meta l4proto {socket.IPPROTO_ICMPV6} icmpv6 type "
            "{ nd-router-solicit, nd-neighbor-solicit, nd-neighbor-advert } accept",
            *allow_lines,
            "        ip daddr @blocked_v4 meta l4proto tcp reject with tcp reset",
            "        ip daddr @blocked_v4 reject with icmp type admin-prohibited",
            "        ip6 daddr @blocked_v6 meta l4proto tcp reject with tcp reset",
            "        ip6 daddr @blocked_v6 reject with icmpv6 type admin-prohibited",
        ])
        return "\n".join(lines)

    v4_elems = ",\n            ".join(str(net) for net in v4_nets)
    v6_elems = ",\n            ".join(str(net) for net in v6_nets)
    return (
        f"table inet {NFT_TABLE_NAME}\n"
        f"delete table inet {NFT_TABLE_NAME}\n"
        f"table inet {NFT_TABLE_NAME} {{\n"
        "    set blocked_v4 {\n"
        "        type ipv4_addr\n"
        "        flags interval\n"
        "        elements = {\n"
        f"            {v4_elems}\n"
        "        }\n"
        "    }\n"
        "    set blocked_v6 {\n"
        "        type ipv6_addr\n"
        "        flags interval\n"
        "        elements = {\n"
        f"            {v6_elems}\n"
        "        }\n"
        "    }\n"
        "    chain output {\n"
        "        type filter hook output priority 0; policy accept;\n"
        f"{chain_body(include_lo=True)}\n"
        "    }\n"
        "    chain forward {\n"
        "        type filter hook forward priority 0; policy accept;\n"
        f"{chain_body(include_lo=False)}\n"
        "    }\n"
        "}\n"
    )


def apply_box_egress_rules(
    layout,
    name,
    *,
    allow_egress=(),
    podman_bin=None,
    host_profile=None,
    nft_bin=None,
    nsenter_bin=None,
    proc_root=Path("/proc"),
):
    """Apply nftables egress isolation inside a running box's network namespace."""
    nft, nsenter = resolve_network_tools(
        layout, host_profile=host_profile, nft_bin=nft_bin, nsenter_bin=nsenter_bin
    )
    pid, net_mode = inspect_container_network(
        layout, name, podman_bin=podman_bin, host_profile=host_profile
    )
    if net_mode == "none":
        raise BoxError(f"box {name!r} has networking disabled (--network=none)")

    user_ns = Path(proc_root) / str(pid) / "ns/user"
    net_ns = Path(proc_root) / str(pid) / "ns/net"
    if not user_ns.exists() or not net_ns.exists():
        raise BoxError(f"namespace files not found for box {name!r} (pid {pid})")

    extra_v4, extra_v6 = discover_on_link_prefixes(pid, proc_root=proc_root)
    default_v4 = [ipaddress.IPv4Network(c) for c in DEFAULT_BLOCKED_V4]
    default_v6 = [ipaddress.IPv6Network(c) for c in DEFAULT_BLOCKED_V6]
    added_v4 = [n for n in extra_v4 if not any(n.subnet_of(d) for d in default_v4)]
    added_v6 = [n for n in extra_v6 if not any(n.subnet_of(d) for d in default_v6)]

    ruleset = render_nftables_ruleset(
        allow_egress=allow_egress,
        extra_blocked_v4=added_v4,
        extra_blocked_v6=added_v6,
    )
    try:
        result = subprocess.run(
            [
                str(nsenter),
                f"--user={user_ns}",
                f"--net={net_ns}",
                "--",
                str(nft),
                "-f",
                "-",
            ],
            input=ruleset,
            capture_output=True,
            text=True,
            timeout=15,
        )
    except subprocess.TimeoutExpired:
        raise BoxError(f"timed out applying nftables rules for box {name!r}") from None
    if result.returncode != 0:
        detail = result.stderr.strip() or f"exit code {result.returncode}"
        raise BoxError(f"failed to apply nftables rules for box {name!r}: {detail}")

    return {
        "table": NFT_TABLE_NAME,
        "pid": pid,
        "allow_egress": [rule.format_spec() for rule in allow_egress],
        "extra_blocked_v4": [str(net) for net in added_v4],
        "extra_blocked_v6": [str(net) for net in added_v6],
    }


def check_box_egress_rules(
    layout,
    name,
    *,
    podman_bin=None,
    host_profile=None,
    nft_bin=None,
    nsenter_bin=None,
    proc_root=Path("/proc"),
):
    """Inspect whether nftables isolation is active in a running box."""
    try:
        pid, net_mode = inspect_container_network(
            layout, name, podman_bin=podman_bin, host_profile=host_profile
        )
        if net_mode == "none":
            return "none"
        nft, nsenter = resolve_network_tools(
            layout, host_profile=host_profile, nft_bin=nft_bin, nsenter_bin=nsenter_bin
        )
        user_ns = Path(proc_root) / str(pid) / "ns/user"
        net_ns = Path(proc_root) / str(pid) / "ns/net"
        if not user_ns.exists() or not net_ns.exists():
            return "unknown"
        result = subprocess.run(
            [
                str(nsenter),
                f"--user={user_ns}",
                f"--net={net_ns}",
                "--",
                str(nft),
                "list",
                "tables",
                "inet",
            ],
            capture_output=True,
            text=True,
            timeout=10,
        )
        if result.returncode != 0:
            return "unknown"
        expected = f"table inet {NFT_TABLE_NAME}"
        if any(line.strip() == expected for line in result.stdout.splitlines()):
            return "active"
        return "inactive"
    except (BoxError, OSError, subprocess.SubprocessError):
        return "unknown"
