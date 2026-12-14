"""Unit tests for pylon.box.network and [network] host configuration."""

import ipaddress
import json
import os
from pathlib import Path
import shutil
import socket
import tempfile
import textwrap
import unittest

from pylon import box
from pylon.box import config, network


def _ipv4_proc_hex(addr):
    return f"{socket.htonl(int(ipaddress.IPv4Address(addr))):08X}"


def _ipv6_proc_hex(addr):
    return ipaddress.IPv6Address(addr).packed.hex()


def _make_fake_podman(path, state_file, log_file):
    script = textwrap.dedent(f"""\
        #!/usr/bin/env python3
        import json, os, sys
        from pathlib import Path

        state_path = Path({str(state_file)!r})
        log_path = Path({str(log_file)!r})
        argv = sys.argv[1:]
        with log_path.open("a") as f:
            f.write(json.dumps(argv) + "\\n")

        i = 0
        while i < len(argv) and argv[i].startswith("--"):
            i += 2
        rest = argv[i:]
        state = json.loads(state_path.read_text()) if state_path.exists() else {{}}

        if rest[:2] == ["container", "inspect"]:
            name = rest[-1]
            if name not in state:
                sys.exit(1)
            fmt = rest[rest.index("--format") + 1] if "--format" in rest else ""
            entry = state[name]
            if "{{{{.State.Pid}}}}" in fmt:
                print(f"{{entry['pid']}}\\t{{entry['network']}}")
            else:
                print(entry["status"])
            sys.exit(0)
        elif rest and rest[0] == "run":
            name = rest[rest.index("--name") + 1]
            net = "pasta"
            for arg in rest:
                if arg.startswith("--network="):
                    net = arg.split("=", 1)[1]
            state[name] = {{"status": "running", "pid": os.getppid(), "network": net}}
            state_path.write_text(json.dumps(state))
            print("fake-container-id")
            sys.exit(0)
        elif rest and rest[0] == "rm":
            name = rest[-1]
            state.pop(name, None)
            state_path.write_text(json.dumps(state))
            sys.exit(0)
        elif rest and rest[0] == "unshare":
            sys.exit(0)
        sys.exit(1)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


def _make_fake_nsenter(path, log_file):
    script = textwrap.dedent(f"""\
        #!/usr/bin/env python3
        import json, subprocess, sys
        from pathlib import Path

        log_path = Path({str(log_file)!r})
        argv = sys.argv[1:]
        sep = argv.index("--")
        ns_args = argv[:sep]
        cmd = argv[sep + 1:]
        with log_path.open("a") as f:
            f.write(json.dumps({{"ns_args": ns_args, "cmd": cmd}}) + "\\n")
        res = subprocess.run(cmd)
        sys.exit(res.returncode)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


def _make_fake_nft(path, ruleset_file, *, fail=False, active=True):
    script = textwrap.dedent(f"""\
        #!/usr/bin/env python3
        import sys
        from pathlib import Path

        out = Path({str(ruleset_file)!r})
        args = sys.argv[1:]
        if args == ["-f", "-"]:
            data = sys.stdin.read()
            out.write_text(data, encoding="utf-8")
            if {fail!r}:
                print("simulated nft failure", file=sys.stderr)
                sys.exit(1)
            sys.exit(0)
        if args[:2] == ["list", "table"]:
            sys.exit(0 if {active!r} else 1)
        sys.exit(1)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


class NetworkIsolationTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pylon-net-test-"))
        self.owner_home = self.tmp / "home/alice"
        self.owner_home.mkdir(parents=True)
        self.layout = config.Layout(
            state_root=self.tmp / "state/pylon",
            runtime_root=self.tmp / "runtime/pylon/boxes",
            host_config=self.tmp / "config/pylon/host.toml",
            sources_root=self.tmp / "share/agent-policies",
            session_notes_dir=self.tmp / "state/agents",
            owner_home=self.owner_home,
            owner_name="alice",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        bin_dir = self.layout.guest_profile / "bin"
        bin_dir.mkdir(parents=True)
        for name in ("bash", "sh", "env", "sleep", "python3"):
            target = bin_dir / name
            target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            target.chmod(0o755)

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

    def test_parse_egress_rule_valid_and_invalid(self):
        r1 = config.parse_egress_rule("192.168.10.8:4000")
        self.assertEqual(r1, config.EgressRule("192.168.10.8", 4, 4000, "tcp"))
        self.assertEqual(r1.format_spec(), "192.168.10.8:4000")

        r2 = config.parse_egress_rule("192.168.1.5:53/udp")
        self.assertEqual(r2, config.EgressRule("192.168.1.5", 4, 53, "udp"))
        self.assertEqual(r2.format_spec(), "192.168.1.5:53/udp")

        r3 = config.parse_egress_rule("[fd00:0000::1]:443/tcp")
        self.assertEqual(r3, config.EgressRule("fd00::1", 6, 443, "tcp"))
        self.assertEqual(r3.format_spec(), "[fd00::1]:443")

        r4 = config.parse_egress_rule("[2001:db8::2]:8080/udp")
        self.assertEqual(r4, config.EgressRule("2001:db8::2", 6, 8080, "udp"))
        self.assertEqual(r4.format_spec(), "[2001:db8::2]:8080/udp")

        invalid_entries = [
            "",
            " 192.168.10.8:4000",
            "relay.local:4000",
            "192.168.10.0/24:4000",
            "127.0.0.1:8080",
            "[::1]:8080",
            "0.0.0.0:80",
            "[::]:80",
            "224.0.0.1:5353/udp",
            "255.255.255.255:67/udp",
            "[::ffff:192.168.10.8]:4000",
            "[fe80::1%eth0]:4000",
            "192.168.10.8:0",
            "192.168.10.8:65536",
            "192.168.10.8:080",
            "192.168.10.8:4000/icmp",
            "192.168.10.8:4000/TCP",
            "fd00::1:4000",
            "[192.168.10.8]:4000",
            12345,
        ]
        for bad in invalid_entries:
            with self.subTest(bad=bad):
                with self.assertRaises(config.BoxError):
                    config.parse_egress_rule(bad)

    def test_read_host_config_network_section(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[network]\nallow_egress = ["192.168.10.8:4000", "192.168.10.8:4000/tcp", "[fd00::1]:3000/udp"]\n',
            encoding="utf-8",
        )
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertIsNotNone(cfg.network)
        self.assertEqual(
            cfg.network.allow_egress,
            (
                config.EgressRule("192.168.10.8", 4, 4000, "tcp"),
                config.EgressRule("fd00::1", 6, 3000, "udp"),
            ),
        )

        # Empty [network] table is valid.
        self.layout.host_config.write_text("[network]\n", encoding="utf-8")
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertEqual(cfg.network.allow_egress, ())

        # Unknown keys or non-list allow_egress are rejected.
        self.layout.host_config.write_text("[network]\nextra = true\n", encoding="utf-8")
        with self.assertRaises(config.BoxError):
            config.read_host_config(self.layout.host_config, self.owner_home)

        self.layout.host_config.write_text('[network]\nallow_egress = "192.168.10.8:4000"\n', encoding="utf-8")
        with self.assertRaises(config.BoxError):
            config.read_host_config(self.layout.host_config, self.owner_home)

    def test_discover_on_link_prefixes(self):
        proc_root = self.tmp / "proc"
        net_dir = proc_root / "4242/net"
        net_dir.mkdir(parents=True)
        # Include default route (gateway), private on-link, public on-link, and lo.
        (net_dir / "route").write_text(
            "Iface\tDestination\tGateway\tFlags\tRefCnt\tUse\tMetric\tMask\tMTU\tWindow\tIRTT\n"
            f"eth0\t{_ipv4_proc_hex('0.0.0.0')}\t{_ipv4_proc_hex('172.20.0.1')}\t0003\t0\t0\t100\t{_ipv4_proc_hex('0.0.0.0')}\t0\t0\t0\n"
            f"eth0\t{_ipv4_proc_hex('172.20.0.0')}\t00000000\t0001\t0\t0\t100\t{_ipv4_proc_hex('255.255.255.0')}\t0\t0\t0\n"
            f"eth0\t{_ipv4_proc_hex('198.51.100.0')}\t00000000\t0001\t0\t0\t100\t{_ipv4_proc_hex('255.255.255.0')}\t0\t0\t0\n"
            f"eth0\t{_ipv4_proc_hex('203.0.114.0')}\t00000000\t0001\t0\t0\t100\t{_ipv4_proc_hex('255.255.255.0')}\t0\t0\t0\n"
            f"lo\t{_ipv4_proc_hex('127.0.0.0')}\t00000000\t0001\t0\t0\t0\t{_ipv4_proc_hex('255.0.0.0')}\t0\t0\t0\n",
            encoding="utf-8",
        )
        # Include global on-link /64 (RFC 9637 doc range), /128 host local, default gateway, fe80::/64, multicast, and lo.
        zeros = "0" * 32
        (net_dir / "ipv6_route").write_text(
            f"{_ipv6_proc_hex('3fff:1234::15b')} 80 {zeros} 00 {zeros} 00000258 00000001 00000000 00000001 eth0\n"
            f"{_ipv6_proc_hex('3fff:1234::')} 40 {zeros} 00 {zeros} 00000258 00000001 00000000 00000001 eth0\n"
            f"{_ipv6_proc_hex('fe80::')} 40 {zeros} 00 {zeros} 00000100 00000001 00000000 00000001 eth0\n"
            f"{zeros} 00 {zeros} 00 {_ipv6_proc_hex('fe80::1')} 00000258 00000001 00000000 00000003 eth0\n"
            f"{_ipv6_proc_hex('3fff:1234::15b')} 80 {zeros} 00 {zeros} 00000000 00000004 00000000 80200001 eth0\n"
            f"{_ipv6_proc_hex('ff00::')} 08 {zeros} 00 {zeros} 00000100 00000002 00000000 00000001 eth0\n"
            f"{_ipv6_proc_hex('2001:db8:1::')} 40 {zeros} 00 {zeros} 00000100 00000001 00000000 00000001 lo\n",
            encoding="utf-8",
        )

        v4, v6 = network.discover_on_link_prefixes(4242, proc_root=proc_root)
        self.assertEqual(
            [str(n) for n in v4],
            ["172.20.0.0/24", "198.51.100.0/24", "203.0.114.0/24"],
        )
        self.assertEqual(
            [str(n) for n in v6],
            ["3fff:1234::/64", "fe80::/64"],
        )

    def test_render_nftables_ruleset_ordering_and_collapsing(self):
        rules = (
            config.EgressRule("192.168.10.8", 4, 4000, "tcp"),
            config.EgressRule("fd00::1", 6, 3000, "udp"),
        )
        # Pass overlapping ranges (172.20.0.0/24 inside 172.16.0.0/12; fe80::/64 inside fe80::/10)
        # plus non-overlapping global prefixes.
        script = network.render_nftables_ruleset(
            allow_egress=rules,
            extra_blocked_v4=["172.20.0.0/24", "203.0.114.0/24"],
            extra_blocked_v6=["fe80::/64", "3fff:1234::/64"],
        )
        # Atomic idempotent replace header.
        self.assertTrue(
            script.startswith(
                f"table inet {network.NFT_TABLE_NAME}\n"
                f"delete table inet {network.NFT_TABLE_NAME}\n"
            )
        )
        # Overlapping subnets must be collapsed so nft interval sets stay valid.
        self.assertNotIn("172.20.0.0/24", script)
        self.assertIn("172.16.0.0/12", script)
        self.assertIn("203.0.114.0/24", script)
        self.assertNotIn("fe80::/64", script)
        self.assertIn("fe80::/10", script)
        self.assertIn("3fff:1234::/64", script)
        self.assertIn("::ffff:0.0.0.0/96", script)

        # In output chain: lo -> established -> pasta DNS -> NDP -> allow_egress -> reject.
        output_section = script.split("chain output {", 1)[1].split("chain forward {", 1)[0]
        idx_lo = output_section.index('oifname "lo" accept')
        idx_ct = output_section.index("ct state established,related accept")
        idx_dns = output_section.index("ip daddr 169.254.1.1 udp dport 53 accept")
        idx_ndp = output_section.index("nd-neighbor-solicit")
        idx_allow4 = output_section.index("ip daddr 192.168.10.8 tcp dport 4000 accept")
        idx_allow6 = output_section.index("ip6 daddr fd00::1 udp dport 3000 accept")
        idx_rej4_tcp = output_section.index("ip daddr @blocked_v4 meta l4proto tcp reject with tcp reset")
        idx_rej6_tcp = output_section.index("ip6 daddr @blocked_v6 meta l4proto tcp reject with tcp reset")
        self.assertLess(idx_lo, idx_ct)
        self.assertLess(idx_ct, idx_dns)
        self.assertLess(idx_dns, idx_ndp)
        self.assertLess(idx_ndp, idx_allow4)
        self.assertLess(idx_allow4, idx_allow6)
        self.assertLess(idx_allow6, idx_rej4_tcp)
        self.assertLess(idx_rej4_tcp, idx_rej6_tcp)

        # Forward chain also filters private ranges and honors allow_egress.
        forward_section = script.split("chain forward {", 1)[1]
        self.assertNotIn('oifname "lo"', forward_section)
        self.assertIn("ip daddr 192.168.10.8 tcp dport 4000 accept", forward_section)
        self.assertIn("ip daddr @blocked_v4 meta l4proto tcp reject with tcp reset", forward_section)

    def test_apply_and_check_network_rules_and_fail_closed(self):
        state_file = self.tmp / "podman-state.json"
        podman_log = self.tmp / "podman-log.jsonl"
        ns_log = self.tmp / "nsenter-log.jsonl"
        ruleset_out = self.tmp / "applied.nft"
        fake_podman = _make_fake_podman(self.tmp / "fake-podman", state_file, podman_log)
        fake_nsenter = _make_fake_nsenter(self.tmp / "fake-nsenter", ns_log)
        fake_nft = _make_fake_nft(self.tmp / "fake-nft", ruleset_out)

        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[network]\nallow_egress = ["192.168.10.8:4000"]\n',
            encoding="utf-8",
        )
        box.create_box(self.layout, "net-box", codex_auth_mode="login")

        # Start applies nftables rules with allow_egress from host.toml.
        started = box.start_box(
            self.layout,
            "net-box",
            github_credentials=False,
            paseo=False,
            nested_podman=False,
            gpu=False,
            podman_bin=fake_podman,
            nft_bin=fake_nft,
            nsenter_bin=fake_nsenter,
        )
        self.assertTrue(started["network_isolated"])
        self.assertEqual(started["allow_egress"], ["192.168.10.8:4000"])
        self.assertIn("ip daddr 192.168.10.8 tcp dport 4000 accept", ruleset_out.read_text(encoding="utf-8"))

        st = box.box_status(
            self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
        )
        self.assertEqual(st["network_isolation"], "active")

        # Updating host.toml and calling apply_network refreshes rules without restart.
        self.layout.host_config.write_text(
            '[network]\nallow_egress = ["192.168.10.9:3000"]\n',
            encoding="utf-8",
        )
        refreshed = box.apply_network(
            self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
        )
        self.assertEqual(refreshed["allow_egress"], ["192.168.10.9:3000"])
        applied_text = ruleset_out.read_text(encoding="utf-8")
        self.assertIn("ip daddr 192.168.10.9 tcp dport 3000 accept", applied_text)
        self.assertNotIn("192.168.10.8", applied_text)

        box.stop_box(self.layout, "net-box", podman_bin=fake_podman)

        # apply_network on stopped box fails cleanly.
        with self.assertRaises(box.BoxError):
            box.apply_network(
                self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
            )

        # Fail-closed: if nft fails during start_box, container is torn down.
        failing_nft = _make_fake_nft(self.tmp / "failing-nft", ruleset_out, fail=True)
        with self.assertRaises(box.BoxError):
            box.start_box(
                self.layout,
                "net-box",
                github_credentials=False,
                paseo=False,
                nested_podman=False,
                gpu=False,
                podman_bin=fake_podman,
                nft_bin=failing_nft,
                nsenter_bin=fake_nsenter,
            )
        self.assertEqual(
            config.container_state(self.layout, "net-box", podman_bin=fake_podman),
            "absent",
        )

        # --network=none skips nftables and reports status "none".
        started_none = box.start_box(
            self.layout,
            "net-box",
            network=False,
            github_credentials=False,
            paseo=False,
            nested_podman=False,
            gpu=False,
            podman_bin=fake_podman,
        )
        self.assertFalse(started_none["network_isolated"])
        st_none = box.box_status(
            self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
        )
        self.assertEqual(st_none["network_isolation"], "none")
        with self.assertRaises(box.BoxError):
            box.apply_network(
                self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
            )


if __name__ == "__main__":
    unittest.main()
