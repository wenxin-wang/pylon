"""Headless boot entry points, runtime boundaries and GC roots."""

from dataclasses import replace
import json
import os
from pathlib import Path
import stat
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, gc_roots, lifecycle, paseo, paseo_host

CLI = Path(__file__).resolve().parents[4] / "bin/pylon"


class HostBootTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.base = Path(temp.name)
        self.env = {
            "PYLON_RUNTIME_DIR": str(self.base / "run"),
            "XDG_STATE_HOME": str(self.base / "state"),
            "XDG_CONFIG_HOME": str(self.base / "config"),
            "XDG_RUNTIME_DIR": str(self.base / "desktop"),
        }
        self.enterContext(mock.patch.dict(os.environ, self.env))
        self.enterContext(mock.patch.object(config, "SYSTEM_RUNTIME", self.base / "system"))
        self.system = config.SYSTEM_RUNTIME / str(os.getuid())
        self.layout = box.Layout.default()

    def cli(self, *args):
        return subprocess.run([sys.executable, str(CLI), *args], capture_output=True, text=True)

    def test_runtime_priority_and_private_directories(self):
        self.system.mkdir(mode=0o700, parents=True)
        self.assertEqual(box.Layout.default().runtime_root, self.base / "run/boxes")
        self.assertEqual(stat.S_IMODE((self.base / "run").stat().st_mode), 0o700)
        os.environ["PYLON_RUNTIME_DIR"] = ""
        layout = box.Layout.default()
        self.assertEqual(layout.runtime_root, self.system / "boxes")
        self.assertEqual(layout.paseo_sockets_dir, self.system / "paseo")
        self.assertEqual(layout.box_run_dir("dev"), self.system / "paseo/dev")
        self.assertEqual(layout.gcroots_dir, self.system / "gcroots")
        self.assertEqual(layout.podman_xdg_runtime_dir, self.system / "xdg-runtime")
        self.system.rmdir()
        self.assertEqual(box.Layout.default().runtime_root, self.base / "desktop/pylon/boxes")
        os.environ["XDG_RUNTIME_DIR"] = "relative"
        # Exercise the real fallback path selection without touching a shared /tmp directory.
        with mock.patch.object(config, "ensure_private_dir", side_effect=lambda path, uid: path):
            self.assertEqual(box.Layout.default().runtime_root, Path(f"/tmp/pylon-runtime-{os.getuid()}/boxes"))
        other = replace(layout, runtime_root=self.base / "runtime")
        self.assertEqual(other.box_run_dir("dev"), other.runtime_root / "_paseo/dev")
        self.assertEqual(other.gcroots_dir, other.runtime_root / "_gcroots")
        self.assertEqual(other.podman_xdg_runtime_dir, other.runtime_root / "_xdg-runtime")

    def test_unsafe_runtime_never_falls_back(self):
        os.environ["PYLON_RUNTIME_DIR"] = "relative"
        with self.assertRaisesRegex(box.BoxError, "absolute"):
            box.Layout.default()
        for override in ("", str(self.system)):
            os.environ["PYLON_RUNTIME_DIR"] = override
            self.system.mkdir(parents=True)
            self.system.chmod(0o750)
            with self.assertRaisesRegex(box.BoxError, "unsafe"):
                box.Layout.default()
            self.system.chmod(0o700)
            with self.assertRaises(box.BoxError):
                config.ensure_private_dir(self.system, os.getuid() + 1)
            self.system.rmdir()
            self.system.symlink_to(self.base / "run")
            with self.assertRaisesRegex(box.BoxError, "unsafe"):
                box.Layout.default()
            self.system.unlink()
            self.system.touch()
            with self.assertRaisesRegex(box.BoxError, "unsafe"):
                box.Layout.default()
            self.system.unlink()

    def test_podman_env(self):
        layout = self.layout
        os.environ["PATH"] = "/system/bin:/run/setuid-programs"
        with mock.patch.object(Path, "is_dir", return_value=True):
            env = config.podman_env(layout, host_profile=self.base)
        self.assertEqual(env["PATH"].split(":"), [
            str(self.base / "bin"), str(self.base / "sbin"), "/system/bin",
            "/run/setuid-programs", "/run/privileged/bin",
        ])
        self.assertEqual(env["HOME"], str(layout.owner_home))
        self.assertEqual(env["USER"], layout.owner_name)
        self.assertEqual(env["LOGNAME"], layout.owner_name)
        xdg = layout.podman_xdg_runtime_dir
        self.assertEqual(env["XDG_RUNTIME_DIR"], str(xdg))
        self.assertEqual(stat.S_IMODE(xdg.stat().st_mode), 0o700)
        xdg.rmdir()
        xdg.symlink_to(self.base)
        with self.assertRaises(box.BoxError):
            config.podman_env(layout)

    def test_runtime_gc_root(self):
        link = self.layout.gcroots_dir / "test"
        target = self.base / "profile"
        target.symlink_to(self.base / "run")
        self.assertEqual(gc_roots.register_runtime_gc_root(link, target), target.resolve())
        self.assertEqual(link.readlink(), target.resolve())
        self.assertEqual(stat.S_IMODE(link.parent.stat().st_mode), 0o700)
        store = Path("/gnu/store/test-profile")
        self.assertTrue(gc_roots.REGISTER_ROOT.is_file())
        with mock.patch.object(Path, "resolve", return_value=store), \
                mock.patch.object(subprocess, "run", return_value=subprocess.CompletedProcess([], 0)) as run:
            self.assertEqual(gc_roots.register_runtime_gc_root(link, target, guix_bin="/bin/guix"), store)
            self.assertEqual(run.call_args.args[0], [
                "/bin/guix", "repl", "--", str(gc_roots.REGISTER_ROOT), str(store), str(link),
            ])
            self.assertFalse(link.is_symlink())
            run.return_value = subprocess.CompletedProcess([], 1, "", "failed")
            with self.assertRaisesRegex(box.BoxError, "failed to register"):
                gc_roots.register_runtime_gc_root(link, target, guix_bin="/bin/guix")
            with mock.patch.object(os, "access", return_value=False), \
                    mock.patch.object(gc_roots.shutil, "which", return_value=None), \
                    self.assertRaisesRegex(box.BoxError, "guix is required"):
                gc_roots.register_runtime_gc_root(link, target)

    def prepare_host(self):
        profile = self.base / "generation"
        (profile / "bin").mkdir(parents=True)
        for tool in ("bash", "bwrap", "env", "git", "paseo"):
            (profile / "bin" / tool).touch(mode=0o755)
        ca = profile / "etc/ssl/certs/ca-certificates.crt"
        ca.parent.mkdir(parents=True)
        ca.touch()
        self.layout.host_profile.parent.mkdir(parents=True)
        self.layout.host_profile.symlink_to(profile)
        home = self.layout.paseo_host_dir
        home.mkdir()
        (home / "config.json").write_text("{}")
        (home / "paseo.pid").write_text("123")
        return profile, home

    def test_paseo_host_check_and_run(self):
        profile, home = self.prepare_host()
        layout = self.layout
        result = self.cli("paseo-host", "--listen", "127.0.0.1:6768", "check", "--json")
        self.assertEqual(result.returncode, 0, result.stderr)
        plan = json.loads(result.stdout)
        self.assertEqual(plan["resolved_host_profile"], str(profile))
        self.assertEqual(plan["host_profile"], str(layout.host_profile))
        self.assertEqual(plan["paseo_home"], str(home))
        self.assertEqual((home / "paseo.pid").read_text(), "123")
        self.assertFalse(layout.gcroots_dir.exists())
        argv = plan["argv"]
        self.assertEqual(argv[0], str(profile / "bin/bwrap"))
        self.assertEqual(argv[-6:], ["--", str(profile / "bin/paseo"), "daemon", "run", "--home", str(home)])
        for flag in ("--unshare-user", "--unshare-pid", "--unshare-uts", "--unshare-ipc",
                     "--die-with-parent", "--clearenv"):
            self.assertIn(flag, argv)
        self.assertNotIn("--unshare-net", argv)
        self.assertEqual(argv[argv.index("--dir") + 1], str(layout.owner_home))
        mounts = [(flag, *argv[i+1:i+3]) for i, flag in enumerate(argv) if flag in ("--bind", "--ro-bind")]
        self.assertEqual([m for m in mounts if m[0] == "--bind"], [("--bind", str(home), str(home))])
        sockets = layout.paseo_sockets_dir
        self.assertIn(("--ro-bind", str(profile), str(profile)), mounts)
        self.assertIn(("--ro-bind", str(sockets), str(sockets)), mounts)
        self.assertIn(("--ro-bind", "/gnu/store", "/gnu/store"), mounts)
        for _, source, _ in mounts:
            self.assertNotEqual(Path(source), layout.owner_home)
            self.assertFalse(layout.runtime_root.is_relative_to(source))
            self.assertFalse(Path(source).is_relative_to(layout.runtime_root))
        for path in (sockets, layout.paseo_host_etc_dir):
            self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o700)
        env = {argv[i+1]: argv[i+2] for i, flag in enumerate(argv) if flag == "--setenv"}
        self.assertEqual(env["PATH"], str(profile / "bin"))
        self.assertEqual(env["SSL_CERT_DIR"], str(profile / "etc/ssl/certs"))
        self.assertEqual(env["PASEO_LISTEN"], "127.0.0.1:6768")
        self.assertEqual(env["HOME"], str(layout.owner_home))
        for name in ("SSL_CERT_FILE", "GIT_SSL_CAINFO", "NODE_EXTRA_CA_CERTS"):
            self.assertEqual(env[name], paseo_host.CA_BUNDLE)
        with mock.patch.object(os, "execv") as execute:
            paseo_host.run(layout, listen="127.0.0.1:6768")
            execute.assert_called_once_with(argv[0], argv)
        self.assertEqual((layout.gcroots_dir / "paseo-host").readlink(), profile)
        self.assertFalse((home / "paseo.pid").exists())
        self.assertEqual((home / "config.json").read_text(), "{}")

    def test_host_dns_and_synthetic_hosts(self):
        self.prepare_host()
        nm = self.base / "NetworkManager/resolv.conf"
        nm.parent.mkdir()
        nm.touch()
        resolv = self.base / "resolv.conf"
        resolv.touch()
        with mock.patch.multiple(paseo_host, NM_RESOLV=nm, RESOLV=resolv, HOSTS=self.base / "none"):
            args = paseo_host.check(self.layout)["argv"]
            i = args.index(str(nm))
            self.assertEqual(args[i-4:i+2], ["--ro-bind", str(nm.parent), str(nm.parent),
                                             "--symlink", str(nm), "/etc/resolv.conf"])
            self.assertNotIn(str(resolv), args)
            self.assertIn("localhost", (self.layout.paseo_host_etc_dir / "hosts").read_text())
            nm.unlink()
            args = paseo_host.check(self.layout)["argv"]
            i = args.index(str(resolv))
            self.assertEqual(args[i-1:i+2], ["--ro-bind", str(resolv), "/etc/resolv.conf"])

    def test_host_requires_config_and_strict_profile(self):
        profile, home = self.prepare_host()
        with mock.patch.dict(os.environ, PATH=str(profile / "bin")):
            with self.assertRaisesRegex(box.BoxError, "bwrap"):
                paseo_host.check(self.layout, host_profile=self.base)
        for file in (profile / "bin/git", profile / "etc/ssl/certs/ca-certificates.crt", home / "config.json"):
            file.rename(self.base / "off")
            with self.assertRaisesRegex(box.BoxError, file.name):
                paseo_host.check(self.layout)
            (self.base / "off").rename(file)
        (self.base / "config.json").touch()
        with self.assertRaisesRegex(box.BoxError, "dedicated"):
            paseo_host.check(replace(self.layout, owner_home=self.base), paseo_home=self.base)
        self.assertEqual((home / "paseo.pid").read_text(), "123")

    def test_autostart_config(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        self.assertIsNone(config.read_host_config(cfg, self.base).boxes)
        cfg.write_text('[boxes]\nautostart = ["two", "one", "two"]')
        self.assertEqual(config.read_host_config(cfg, self.base).boxes.autostart, ("two", "one"))
        for text in ('boxes = []', '[boxes]\nextra = 0', '[boxes]\nautostart = "one"',
                     '[boxes]\nautostart = ["../bad"]', '[boxes]\nautostart = [42]'):
            cfg.write_text(text)
            with self.assertRaises(box.BoxError):
                config.read_host_config(cfg, self.base)

    def test_wait_for_host_paseo(self):
        cfg = config.HostPaseo(host="127.0.0.1:6768")
        with mock.patch.object(paseo.time, "sleep"), mock.patch.object(subprocess, "run") as run:
            run.side_effect = [subprocess.CompletedProcess([], rc) for rc in (1, 0)]
            paseo.wait_for_host_paseo(self.layout, cfg, paseo_bin="/bin/paseo")
            self.assertEqual(run.call_count, 2)
            self.assertEqual(run.call_args.args[0],
                             ["/bin/paseo", "host", "ls", "--json", "--host", cfg.host])
            run.side_effect = subprocess.TimeoutExpired("paseo", 1)
            with self.assertRaisesRegex(box.BoxError, "timed out"):
                paseo.wait_for_host_paseo(self.layout, cfg, timeout=1, paseo_bin="/bin/paseo")
            self.assertLessEqual(run.call_args.kwargs["timeout"], 1)

    def test_autostart_continues_and_reregisters(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text('[paseo]\nhome = "~/.paseo"\n[boxes]\nautostart = ["a", "b", "c", "d"]')
        with mock.patch.object(paseo, "wait_for_host_paseo") as wait, \
                mock.patch.object(lifecycle, "container_state", side_effect=["running", "absent", "stopped", "absent"]), \
                mock.patch.object(paseo, "paseo_socket_ready", return_value=True), \
                mock.patch.object(paseo, "register_paseo_host") as register, \
                mock.patch.object(lifecycle, "start_box", side_effect=[box.BoxError("bad"), OSError("io"), {}]) as start:
            results = box.autostart_boxes(self.layout, wait_paseo_timeout=3)
            wait.assert_called_once()
            self.assertEqual(wait.call_args.kwargs["timeout"], 3)
            register.assert_called_once()
            self.assertEqual(register.call_args.args[3], self.layout.box_run_dir("a") / "paseo.sock")
            self.assertEqual([c.args[1] for c in start.call_args_list], ["b", "c", "d"])
            self.assertEqual(results, [
                {"name": "a", "status": "already_running"},
                {"name": "b", "status": "failed", "error": "bad"},
                {"name": "c", "status": "failed", "error": "io"},
                {"name": "d", "status": "started"},
            ])
        with mock.patch.object(paseo, "wait_for_host_paseo", side_effect=box.BoxError("timeout")), \
                mock.patch.object(lifecycle, "container_state") as state, self.assertRaises(box.BoxError):
            box.autostart_boxes(self.layout)
        state.assert_not_called()

    def test_cli_reports_selected_and_running_profile(self):
        layout = self.layout
        binary = layout.host_profile / "bin/podman"
        binary.parent.mkdir(parents=True)
        binary.write_text("#!/bin/sh\necho running\n")
        binary.chmod(0o755)
        layout.guest_profile.mkdir()
        config.atomic_write_json(layout.box_meta("live"), {
            "format": 1, "name": "live", "box_profile": str(layout.guest_profile),
        })
        old = self.base / "old"
        old.mkdir()
        gc_roots.register_runtime_gc_root(layout.gcroots_dir / "box-live-guest", old)
        result = self.cli("box", "status", "live")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(f"selected_box_profile: {layout.guest_profile}", result.stdout)
        self.assertIn(f"running_box_profile: {old}", result.stdout)

    def test_autostart_cli(self):
        result = self.cli("box", "autostart")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), "no autostart boxes configured")
        binary = self.layout.host_profile / "bin/podman"
        binary.parent.mkdir(parents=True)
        binary.write_text('#!/bin/sh\ncase "$*" in *pylon-box-live) echo running;; *) exit 1;; esac\n')
        binary.chmod(0o755)
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text('[boxes]\nautostart = ["missing", "live"]')
        result = self.cli("box", "autostart", "--wait-paseo", "1")
        self.assertEqual(result.returncode, 1)
        self.assertEqual(len(result.stdout.splitlines()), 2)
        self.assertIn("missing: failed", result.stdout)
        self.assertIn("live: already_running", result.stdout)
        explicit = self.cli("box", "autostart", "live")
        self.assertEqual(explicit.returncode, 0, explicit.stderr)
        self.assertEqual(explicit.stdout.strip(), "live: already_running")
