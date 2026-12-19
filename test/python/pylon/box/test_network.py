"""Unit tests for pylon.box.network and [network] host configuration."""

from dataclasses import replace
import ipaddress
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import textwrap
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, network, rootfs
from pylon.policy import skills

from .test_box import _make_git_repo, _run_git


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
            box.EgressRule("192.168.10.8", 4, 4000, "tcp"),
            box.EgressRule("fd00::1", 6, 3000, "udp"),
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
        idx_ndp = output_section.index("meta l4proto 58 icmpv6 type")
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

        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        policies = repo / "boxes"
        policies.mkdir()
        default = policies / "_default.toml"
        own = policies / "net-box.toml"

        def commit_policy():
            _run_git(repo, "add", "-A")
            _run_git(repo, "commit", "-m", "update egress")

        default.write_text('version = 1\n[network]\nallow_egress = ["[fd00::1]:53/udp"]\n')
        own.write_text('version = 1\n[network]\nallow_egress = ["192.168.10.8:4000"]\n')
        (policies / "other.toml").write_text('version = 1\n[network]\nallow_egress = ["169.254.1.2:22"]\n')
        commit_policy()
        box.create_box(self.layout, "net-box", codex_auth_mode="login", host_home=self.owner_home)

        # Seed a stale marker to verify start_box clears it before running nft and creates it after.
        self.layout.paseo_sockets_dir.mkdir(mode=0o700, parents=True)
        marker_path.parent.mkdir(mode=0o700)
        marker_path.write_text("stale\n", encoding="utf-8")

        # Only the default and this box's grants reach nftables.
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
        self.assertEqual(started["allow_egress"], ["[fd00::1]:53/udp", "192.168.10.8:4000"])
        self.assertIn("ip6 daddr fd00::1 udp dport 53 accept", ruleset_out.read_text())
        self.assertNotIn("169.254.1.2 tcp dport 22", ruleset_out.read_text())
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

        def refresh():
            return box.apply_network(
                self.layout, "net-box", podman_bin=fake_podman,
                nft_bin=_make_fake_nft(self.tmp / "fake-nft-refresh", ruleset_out),
                nsenter_bin=fake_nsenter,
            )["allow_egress"]

        # Neither uncommitted changes nor invalid policy may replace active rules.
        before = ruleset_out.read_text()
        own.write_text('version = 1\n[network]\nallow_egress = ["invalid"]\n')
        with self.assertRaisesRegex(box.BoxError, "invalid agent-policy source"):
            refresh()
        commit_policy()
        with self.assertRaisesRegex(box.BoxError, "invalid box policy"):
            refresh()
        self.assertEqual(ruleset_out.read_text(), before)

        own.unlink()
        default.write_text('version = 1\n[network]\nallow_egress = ["192.168.10.9:3000"]\n')
        commit_policy()
        self.assertEqual(refresh(), ["192.168.10.9:3000"])
        applied_text = ruleset_out.read_text()
        self.assertIn("ip daddr 192.168.10.9 tcp dport 3000 accept", applied_text)
        self.assertNotIn("192.168.10.8", applied_text)
        self.assertNotIn("fd00::1", applied_text)
        default.unlink()
        commit_policy()
        self.assertEqual(refresh(), [])
        self.assertNotIn("192.168.10.9", ruleset_out.read_text())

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

    def test_privileged_requires_explicit_empty_creation_and_skips_reflection(self):
        from pylon.box import lifecycle, paseo

        for name, args in [("privileged", {}), ("other", {"privileged": True}),
                           ("privileged", {"privileged": True, "repos": ["some-repo"]})]:
            with self.subTest(name=name, args=args), self.assertRaisesRegex(box.BoxError, "privileged"):
                box.create_box(self.layout, name, **args)
            self.assertFalse(self.layout.box_dir(name).exists())

        cfg = config.HostConfig(reflection=config.HostReflection("codex", "auto", self.owner_home),
                                paseo=config.HostPaseo(host="localhost:6768"))
        with mock.patch.object(paseo, "ensure_reflection_schedule") as schedule, \
                mock.patch.object(paseo, "register_paseo_host") as register:
            lifecycle._configure_box_paseo(self.layout, "privileged", cfg, self.tmp / "paseo.sock",
                                          paseo_bin=None, host_profile=None, guest_profile=None)
            schedule.assert_not_called()
            register.assert_called_once()

    def _prepare_privileged(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "boxes").mkdir()
        policy = repo / "boxes/privileged.toml"

        def grant(enabled):
            policy.write_text('version = 1\n' + ('[ssh]\nhost = true\n' if enabled else ""))
            _run_git(repo, "add", "-A")
            _run_git(repo, "commit", "-m", "change host login")

        grant(True)
        box.create_box(self.layout, "privileged", privileged=True, codex_auth_mode="login",
                       host_home=self.owner_home)
        (self.layout.guest_profile / "bin/ssh").symlink_to("bash")
        podman = _make_fake_podman(self.tmp / "podman", self.tmp / "state.json", self.tmp / "calls")
        tools = dict(podman_bin=podman, nft_bin=_make_fake_nft(self.tmp / "nft", self.tmp / "rules"),
                     nsenter_bin=_make_fake_nsenter(self.tmp / "nsenter", self.tmp / "nslog"))
        return grant, tools, dict(tools, publish=False, github_credentials=False, paseo=False,
                                  nested_podman=False, gpu=False)

    def test_privileged_legacy_restore_never_gets_host_ssh(self):
        name = "privileged"
        grant, tools, start = self._prepare_privileged()
        with mock.patch("pylon.box.host_ssh.launch") as launch:
            record = box.delete_box(self.layout, name, podman_bin=tools["podman_bin"], preflight={})
            meta = self.layout.trash_entry_dir(record["trash_id"]) / "box/box.json"
            old = json.loads(meta.read_text())
            del old["privileged"]
            meta.write_text(json.dumps(old))
            with self.assertRaisesRegex(box.BoxError, "fresh box"):
                box.restore_box(self.layout, record["trash_id"], start=True, network=False, **start)
            grant(False)
            started = box.start_box(self.layout, name, network=False, **start)
            self.assertFalse(started["host_ssh"])
            self.assertNotIn("SSH_AUTH_SOCK", (self.tmp / "calls").read_text())
            launch.assert_not_called()

    def test_host_ssh_runtime_mismatch_with_no_container(self):
        name = "privileged"
        _, tools, start = self._prepare_privileged()
        podman = tools["podman_bin"]
        original = self.layout.box_runtime(name)
        original.mkdir(parents=True, exist_ok=True)
        metadata = config.load_meta(self.layout, name)
        metadata["host_ssh_runtime"] = str(original.resolve())
        config.atomic_write_json(self.layout.box_meta(name), metadata)
        other = replace(self.layout, runtime_root=self.tmp / "other/boxes")
        for operation, kwargs in (
            (box.stop_box, {"podman_bin": podman}),
            (box.start_box, dict(start, network=False)),
            (box.rebuild_box, dict(start, box_profile=self.tmp / "next")),
            (box.box_status, {"podman_bin": podman}),
            (box.delete_box, {"podman_bin": podman, "preflight": {}}),
        ):
            with self.subTest(operation=operation.__name__), self.assertRaisesRegex(box.BoxError, "PYLON_RUNTIME_DIR"):
                operation(other, name, **kwargs)
            self.assertEqual(config.load_meta(self.layout, name), metadata)
        # After reboot there may be no old runtime left to clean up.
        shutil.rmtree(original)
        box.stop_box(other, name, podman_bin=podman)
        self.assertNotIn("host_ssh_runtime", config.load_meta(other, name))

    def test_ssh_rejects_untrusted_runtime_ancestor(self):
        from pylon.box import host_ssh

        parent = self.tmp / "untrusted"
        (parent / "private").mkdir(parents=True, mode=0o700)
        parent.chmod(0o777)
        with self.assertRaisesRegex(box.BoxError, "PYLON_RUNTIME_DIR"):
            host_ssh._check_runtime(parent / "private", os.getuid())

    def _serve_host_ssh(self):
        # Emulate only Shepherd's accept + exec. Run the packaged command
        # line, process registration and OpenSSH (-i) on real Unix sockets.
        endpoint = self.tmp / "shepherd"
        endpoint.mkdir(mode=0o700)
        path = endpoint / "host.sock"
        self.enterContext(mock.patch("pylon.box.host_ssh.socket_dir", return_value=endpoint))
        server = self.enterContext(socket.socket(socket.AF_UNIX))
        server.bind(str(path))
        path.chmod(0o600)
        server.listen()
        server.settimeout(0.1)
        done = threading.Event()
        children = []
        env = {"PYLON_RUNTIME_DIR": str(self.layout.runtime_base), "HOME": str(self.owner_home),
               "PATH": os.environ["PATH"]}
        cli = Path(__file__).resolve().parents[4] / "bin/pylon"

        def accept():
            while not done.is_set():
                try:
                    conn, _ = server.accept()
                except TimeoutError:
                    continue
                with conn:
                    children.append(subprocess.Popen(
                        [sys.executable, "-I", cli, "box", "ssh-session"], env=env,
                        stdin=conn, stdout=conn, stderr=conn, start_new_session=True,
                    ))

        thread = threading.Thread(target=accept)
        thread.start()

        def stop():
            done.set()
            thread.join()
            for child in children:
                if child.poll() is None:
                    child.kill()
                child.wait()

        self.addCleanup(stop)
        return path

    @unittest.skipUnless(os.getuid() and all(shutil.which(cmd) for cmd in ("ssh-agent", "ssh-keygen", "ssh-add")),
                         "requires OpenSSH tools and a non-root user")
    @mock.patch("pylon.box.host_ssh._check_runtime", return_value=None)
    def test_privileged_ssh_stop_rebuild_and_delete(self, _check_runtime):
        # A handshake can exchange banners under /tmp. Actual authorization
        # requires a secure runtime directory (tested separately).
        sbin = Path(shutil.which("ssh-keygen")).resolve().parents[1] / "sbin"
        self.enterContext(mock.patch.dict(os.environ, PATH=os.environ["PATH"] + os.pathsep + str(sbin)))
        if not shutil.which("sshd"):
            self.skipTest("OpenSSH server unavailable")
        name = "privileged"
        grant, tools, start = self._prepare_privileged()
        runtime = self.layout.box_runtime(name)
        private = runtime / "ssh-private"
        login = runtime / "ssh-login"
        agent = runtime / "ssh/agent.sock"
        with mock.patch("pylon.box.host_ssh.socket_dir", return_value=self.tmp / "absent"):
            with self.assertRaisesRegex(box.BoxError, "missing host SSH socket"):
                box.start_box(self.layout, name, network=False, **start)
        endpoint = self._serve_host_ssh()
        endpoint.chmod(0o666)
        with self.assertRaisesRegex(box.BoxError, "unsafe host SSH socket"):
            box.start_box(self.layout, name, network=False, **start)
        endpoint.chmod(0o600)
        fail = _make_fake_nft(self.tmp / "fail", self.tmp / "rules", fail=True)
        with self.assertRaises(box.BoxError):
            box.start_box(self.layout, name, **dict(start, nft_bin=fail))
        self.assertFalse(private.exists())
        self.assertFalse(agent.exists())
        self.assertFalse((runtime / "ssh.pid").exists())

        # Interrupted initialization cannot leave a live registry half-written.
        staging = runtime / "ssh-private.init"
        staging.mkdir()
        previous = os.umask(0o002)
        try:
            started = box.start_box(self.layout, name, network=False, **start)
        finally:
            os.umask(previous)
        try:
            self.assertEqual((private / "authorized_keys").stat().st_mode & 0o777, 0o600)
            self.assertTrue(started["host_ssh"])
            # An SSH banner from another runtime cannot attest to this run.
            from pylon.box import host_ssh
            wrong = self.tmp / "wrong/ssh-private"
            wrong.mkdir(parents=True)
            (wrong / "pending").touch()
            (wrong / "sessions.json").write_text("[]")
            with self.assertRaisesRegex(box.BoxError, "different runtime"):
                host_ssh.enable(self.layout, wrong.parent)
            calls = (self.tmp / "calls").read_text()
            self.assertIn("--network=none", calls)
            self.assertNotIn("--map-host-loopback", calls)
            self.assertIn("SSH_AUTH_SOCK=/run/box-agent/agent.sock", calls)
            for dst in ("box-agent", "box-ssh", "box-sshd"):
                self.assertIn(f"destination=/run/{dst},readonly=true", calls)
            self.assertNotIn(str(private), calls)
            self.assertFalse((private / "login").exists())
            self.assertEqual((private / "host").stat().st_mode & 0o077, 0)
            self.assertEqual({p.name for p in agent.parent.iterdir()}, {"agent.sock"})
            self.assertEqual({p.name for p in login.iterdir()},
                             {"config", "known_hosts", "login.pub", "connect.py"})
            self.assertTrue(endpoint.is_socket())
            self.assertEqual(endpoint.stat().st_mode & 0o777, 0o600)
            client = (login / "config").read_text()
            self.assertIn("StrictHostKeyChecking yes", client)
            self.assertIn("ProxyUseFdpass yes", client)
            self.assertIn("IdentitiesOnly yes", client)
            self.assertIn("IdentityFile /run/box-ssh/login.pub", client)
            keys = [(login / f).read_bytes() for f in ("login.pub", "known_hosts")]
            self.assertTrue((private / "authorized_keys").read_bytes() == b"restrict " + keys[0])
            self.assertFalse(staging.exists())
            # Stop closes even clients that have not completed authentication.
            with socket.socket(socket.AF_UNIX) as conn:
                conn.settimeout(5)
                conn.connect(str(endpoint))
                self.assertEqual(conn.recv(4, socket.MSG_WAITALL), b"SSH-")
                box.stop_box(self.layout, name, podman_bin=tools["podman_bin"])
                while conn.recv(4096):
                    pass
            for path in (private, login, agent.parent, runtime / "ssh.pid"):
                self.assertFalse(path.exists())
            self.assertTrue(endpoint.is_socket())
            with socket.socket(socket.AF_UNIX) as refused:
                refused.settimeout(5)
                refused.connect(str(endpoint))
                self.assertEqual(refused.recv(1), b"")

            box.start_box(self.layout, name, **start)
            for previous, filename in zip(keys, ("login.pub", "known_hosts")):
                self.assertTrue(previous != (login / filename).read_bytes())
            # A policy edit and a network refresh do not change a running login.
            grant(False)
            box.apply_network(self.layout, name, **tools)
            self.assertTrue((private / "authorized_keys").exists())
            self.assertTrue(agent.is_socket())
            rebuilt = box.rebuild_box(self.layout, name, **start)
            self.assertFalse(rebuilt["host_ssh"])
            self.assertFalse(agent.exists())
            self.assertFalse(private.exists())

            grant(True)
            box.rebuild_box(self.layout, name, **start)
            self.assertEqual(box.box_status(self.layout, name, **tools)["host_ssh_agent"], "running")
            # Do not report success or discard a live agent with a damaged PID record.
            record = runtime / "ssh.pid"
            original = record.read_bytes()
            try:
                record.write_text("corrupt")
                with self.assertRaisesRegex(box.BoxError, "valid process record"):
                    box.stop_box(self.layout, name, podman_bin=tools["podman_bin"])
                self.assertTrue(agent.is_socket())
                self.assertFalse((private / "authorized_keys").exists())
                self.assertEqual(box.box_status(self.layout, name, **tools)["host_ssh_agent"], "unknown")
                record.unlink()
                self.assertEqual(box.box_status(self.layout, name, **tools)["host_ssh_agent"], "unknown")
            finally:
                record.write_bytes(original)
            # A damaged registry cannot establish that no live sessions remain.
            sessions = private / "sessions.json"
            original = sessions.read_bytes()
            try:
                entry = json.loads(original)[0]
                for data in ("corrupt", json.dumps([dict(entry, starttime=-1)]),
                             json.dumps([dict(entry, boot_id="invalid")])):
                    sessions.write_text(data)
                    with self.assertRaisesRegex(box.BoxError, "SSH session records"):
                        box.stop_box(self.layout, name, podman_bin=tools["podman_bin"])
                    self.assertFalse(agent.exists())
                    self.assertTrue(endpoint.is_socket())
            finally:
                sessions.write_bytes(original)
            box.rebuild_box(self.layout, name, **start)
            # A failed preflight is not a stop request. An explicit stop
            # must close SSH even if Podman cannot inspect the container.
            failed = self.tmp / "failed-podman"
            failed.write_text("#!/usr/bin/env python3\nraise SystemExit('inspect unavailable')\n")
            failed.chmod(0o755)
            with self.assertRaisesRegex(box.BoxError, "pylon box stop privileged"):
                box.delete_box(self.layout, name, podman_bin=failed)
            self.assertTrue((private / "authorized_keys").is_file())
            agent_pid = json.loads(record.read_bytes())["pid"]
            with self.assertRaisesRegex(box.BoxError, "inspect unavailable"):
                box.stop_box(self.layout, name, podman_bin=failed)
            self.assertFalse(private.exists())
            self.assertFalse(config.pid_alive(agent_pid))
            status = box.box_status(self.layout, name, **tools)
            self.assertEqual(status["state"], "running")
            self.assertEqual(status["host_ssh_agent"], "stopped")
            box.rebuild_box(self.layout, name, **start)
            self.assertTrue(agent.is_socket())
            agent_pid = json.loads(record.read_bytes())["pid"]
            box.delete_box(self.layout, name, podman_bin=tools["podman_bin"], preflight={})
            self.assertFalse(config.pid_alive(agent_pid))
        finally:
            if self.layout.box_meta(name).exists():
                box.stop_box(self.layout, name, podman_bin=tools["podman_bin"])
        self.assertTrue(endpoint.is_socket())
        self.assertFalse(runtime.exists())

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
