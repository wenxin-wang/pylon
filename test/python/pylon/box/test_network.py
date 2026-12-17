"""Unit tests for pylon.box.network and [network] host configuration."""

import ipaddress
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import textwrap
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, network, rootfs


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
                sys.exit("Error: no such container")
            fmt = rest[rest.index("--format") + 1] if "--format" in rest else ""
            entry = state[name]
            if "{{{{.State.Status}}}}" in fmt:
                print(f"{{entry['status']}}\\t{{entry['pid']}}\\t0")
            elif "{{{{.State.Pid}}}}" in fmt:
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


def _make_fake_nsenter(path, log_file, *, fail=False):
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
        if {fail!r}:
            print("simulated nsenter failure", file=sys.stderr)
            sys.exit(1)
        res = subprocess.run(cmd)
        sys.exit(res.returncode)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


def _make_fake_nft(path, ruleset_file, *, fail=False, active=True, list_fail=False, marker_check=None):
    script = textwrap.dedent(f"""\
        #!/usr/bin/env python3
        import sys
        from pathlib import Path

        out = Path({str(ruleset_file)!r})
        marker = Path({str(marker_check)!r}) if {marker_check is not None!r} else None
        args = sys.argv[1:]
        if args == ["-f", "-"]:
            if marker is not None and marker.exists():
                print("network-ready marker existed before nft applied", file=sys.stderr)
                sys.exit(2)
            data = sys.stdin.read()
            out.write_text(data, encoding="utf-8")
            if {fail!r}:
                print("simulated nft failure", file=sys.stderr)
                sys.exit(1)
            sys.exit(0)
        if args == ["list", "tables", "inet"]:
            if {list_fail!r}:
                print("simulated nft list failure", file=sys.stderr)
                sys.exit(1)
            if {active!r}:
                print("table inet {network.NFT_TABLE_NAME}")
            sys.exit(0)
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
            "192.168.10.8:²",
            "192.168.10.8:８０",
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
        self.assertIn("64:ff9b::/96", script)
        self.assertIn("64:ff9b:1::/48", script)
        self.assertIn("2002::/16", script)

        # In output chain: lo -> established reply -> pasta DNS -> NDP -> allow_egress -> reject.
        output_section = script.split("chain output {", 1)[1].split("chain forward {", 1)[0]
        self.assertNotIn("ct state established,related accept", output_section)
        idx_lo = output_section.index('oifname "lo" accept')
        idx_ct = output_section.index("ct state established,related ct direction reply accept")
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

        # Forward chain also restricts conntrack accept to reply direction and honors allow_egress.
        forward_section = script.split("chain forward {", 1)[1]
        self.assertNotIn('oifname "lo"', forward_section)
        self.assertNotIn("ct state established,related accept", forward_section)
        self.assertIn("ct state established,related ct direction reply accept", forward_section)
        self.assertIn("ip daddr 192.168.10.8 tcp dport 4000 accept", forward_section)
        self.assertIn("ip daddr @blocked_v4 meta l4proto tcp reject with tcp reset", forward_section)

    def test_apply_and_check_network_rules_and_fail_closed(self):
        state_file = self.tmp / "podman-state.json"
        podman_log = self.tmp / "podman-log.jsonl"
        ns_log = self.tmp / "nsenter-log.jsonl"
        ruleset_out = self.tmp / "applied.nft"
        fake_podman = _make_fake_podman(self.tmp / "fake-podman", state_file, podman_log)
        fake_nsenter = _make_fake_nsenter(self.tmp / "fake-nsenter", ns_log)
        marker_path = self.layout.box_run_dir("net-box") / config.NETWORK_READY_NAME
        fake_nft = _make_fake_nft(self.tmp / "fake-nft", ruleset_out, marker_check=marker_path)

        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[network]\nallow_egress = ["192.168.10.8:4000"]\n',
            encoding="utf-8",
        )
        box.create_box(self.layout, "net-box", codex_auth_mode="login", host_home=self.owner_home)

        # Seed a stale marker to verify start_box clears it before running nft and creates it after.
        self.layout.paseo_sockets_dir.mkdir(mode=0o700, parents=True)
        marker_path.parent.mkdir(mode=0o700)
        marker_path.write_text("stale\n", encoding="utf-8")

        # Start applies nftables rules with allow_egress from host.toml.
        started = box.start_box(
            self.layout,
            "net-box",
            publish=False,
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
        self.assertTrue(marker_path.is_file())
        init_script = (self.layout.box_runtime("net-box") / "rootfs/etc/pylon-box-init.py").read_text(
            encoding="utf-8"
        )
        self.assertIn(str(config.BOX_RUN_MOUNT / config.NETWORK_READY_NAME), init_script)
        self.assertIn("wait_for_network_ready()", init_script)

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
            self.layout, "net-box", podman_bin=fake_podman,
            nft_bin=_make_fake_nft(self.tmp / "fake-nft-refresh", ruleset_out),
            nsenter_bin=fake_nsenter,
        )
        self.assertEqual(refreshed["allow_egress"], ["192.168.10.9:3000"])
        applied_text = ruleset_out.read_text(encoding="utf-8")
        self.assertIn("ip daddr 192.168.10.9 tcp dport 3000 accept", applied_text)
        self.assertNotIn("192.168.10.8", applied_text)

        box.stop_box(self.layout, "net-box", podman_bin=fake_podman)
        self.assertFalse(marker_path.exists())

        # apply_network on stopped box fails cleanly.
        with self.assertRaises(box.BoxError):
            box.apply_network(
                self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
            )

        # Fail-closed: if nft fails during start_box, container is torn down and marker stays absent.
        failing_nft = _make_fake_nft(self.tmp / "failing-nft", ruleset_out, fail=True, marker_check=marker_path)
        with self.assertRaises(box.BoxError):
            box.start_box(
                self.layout,
                "net-box",
                publish=False,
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
        self.assertFalse(marker_path.exists())

        # --network=none skips nftables, does not wait for marker, and reports status "none".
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
        self.assertFalse(marker_path.exists())
        init_script_none = (self.layout.box_runtime("net-box") / "rootfs/etc/pylon-box-init.py").read_text(
            encoding="utf-8"
        )
        self.assertIn("NETWORK_READY = None", init_script_none)
        st_none = box.box_status(
            self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
        )
        self.assertEqual(st_none["network_isolation"], "none")
        with self.assertRaises(box.BoxError):
            box.apply_network(
                self.layout, "net-box", podman_bin=fake_podman, nft_bin=fake_nft, nsenter_bin=fake_nsenter
            )

    def test_check_box_egress_rules_states(self):
        state_file = self.tmp / "podman-state.json"
        podman_log = self.tmp / "podman-log.jsonl"
        ns_log = self.tmp / "nsenter-log.jsonl"
        ruleset_out = self.tmp / "applied.nft"
        fake_podman = _make_fake_podman(self.tmp / "fake-podman", state_file, podman_log)
        fake_nsenter = _make_fake_nsenter(self.tmp / "fake-nsenter", ns_log)
        failing_nsenter = _make_fake_nsenter(self.tmp / "failing-nsenter", ns_log, fail=True)
        nft_active = _make_fake_nft(self.tmp / "nft-active", ruleset_out, active=True)
        nft_inactive = _make_fake_nft(self.tmp / "nft-inactive", ruleset_out, active=False)
        nft_error = _make_fake_nft(self.tmp / "nft-error", ruleset_out, list_fail=True)

        box.create_box(self.layout, "check-box", codex_auth_mode="login", host_home=self.owner_home)
        box.start_box(
            self.layout,
            "check-box",
            github_credentials=False,
            paseo=False,
            nested_podman=False,
            gpu=False,
            podman_bin=fake_podman,
            nft_bin=nft_active,
            nsenter_bin=fake_nsenter,
        )

        self.assertEqual(
            network.check_box_egress_rules(
                self.layout, "check-box", podman_bin=fake_podman, nft_bin=nft_active, nsenter_bin=fake_nsenter
            ),
            "active",
        )
        self.assertEqual(
            network.check_box_egress_rules(
                self.layout, "check-box", podman_bin=fake_podman, nft_bin=nft_inactive, nsenter_bin=fake_nsenter
            ),
            "inactive",
        )
        self.assertEqual(
            network.check_box_egress_rules(
                self.layout, "check-box", podman_bin=fake_podman, nft_bin=nft_error, nsenter_bin=fake_nsenter
            ),
            "unknown",
        )
        self.assertEqual(
            network.check_box_egress_rules(
                self.layout, "check-box", podman_bin=fake_podman, nft_bin=nft_active, nsenter_bin=failing_nsenter
            ),
            "unknown",
        )

    def test_network_subprocess_timeouts_raise_box_error(self):
        fake_podman = self.tmp / "fake-podman"
        fake_podman.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        fake_podman.chmod(0o755)
        fake_nft = self.tmp / "fake-nft"
        fake_nft.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        fake_nft.chmod(0o755)
        fake_nsenter = self.tmp / "fake-nsenter"
        fake_nsenter.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        fake_nsenter.chmod(0o755)

        with mock.patch("pylon.box.network.subprocess.run", side_effect=subprocess.TimeoutExpired(["podman"], 15)):
            with self.assertRaisesRegex(config.BoxError, "timed out inspecting network"):
                network.inspect_container_network(self.layout, "net-box", podman_bin=fake_podman)

        proc_root = self.tmp / "proc-timeout"
        (proc_root / "1234/ns").mkdir(parents=True)
        (proc_root / "1234/ns/user").touch()
        (proc_root / "1234/ns/net").touch()
        with mock.patch("pylon.box.network.inspect_container_network", return_value=(1234, "pasta")), \
             mock.patch("pylon.box.network.subprocess.run", side_effect=subprocess.TimeoutExpired(["nsenter"], 15)):
            with self.assertRaisesRegex(config.BoxError, "timed out applying nftables rules"):
                network.apply_box_egress_rules(
                    self.layout,
                    "net-box",
                    podman_bin=fake_podman,
                    nft_bin=fake_nft,
                    nsenter_bin=fake_nsenter,
                    proc_root=proc_root,
                )

    def test_render_box_init_script_network_gate(self):
        with_net = rootfs.render_box_init_script(
            uid=1000,
            gid=1000,
            owner_home=Path("/home/alice"),
            nested_podman=False,
            wait_for_network=True,
            sleep_bin="/bin/sleep",
        )
        self.assertIn("Path('/run/box/.network-ready')", with_net)
        self.assertIn("def wait_for_network_ready():", with_net)

        without_net = rootfs.render_box_init_script(
            uid=1000,
            gid=1000,
            owner_home=Path("/home/alice"),
            nested_podman=False,
            wait_for_network=False,
            sleep_bin="/bin/sleep",
        )
        self.assertNotIn("/run/box/.network-ready", without_net)
        self.assertIn("NETWORK_READY = None", without_net)


if __name__ == "__main__":
    unittest.main()
