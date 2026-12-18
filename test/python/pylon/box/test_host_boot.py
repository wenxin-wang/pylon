"""Headless boot entry points, runtime boundaries and GC roots."""

from dataclasses import replace
import fcntl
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
        legacy_xdg = self.base / "desktop/pylon"
        legacy_xdg.mkdir(mode=0o755, parents=True)
        self.assertEqual(box.Layout.default().runtime_root, legacy_xdg / "boxes")
        self.assertEqual(stat.S_IMODE(legacy_xdg.stat().st_mode), 0o700)
        os.environ["XDG_RUNTIME_DIR"] = "relative"
        # Exercise the real fallback path selection without touching a shared /tmp directory.
        with mock.patch.object(config, "ensure_private_dir", side_effect=lambda path, uid, **_: path):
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
        os.environ["PATH"] = f"/system/bin:/run/setuid-programs:/system/bin:{self.base}/bin:/run/privileged/bin"
        with mock.patch.object(Path, "is_dir", return_value=True):
            env = config.podman_env(layout, host_profile=self.base)
        self.assertEqual(env["PATH"].split(":"), [
            str(self.base / "bin"), str(self.base / "sbin"),
            "/run/privileged/bin", "/run/setuid-programs", "/system/bin",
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
        staging = link.with_name(f".test.{os.getpid()}")
        old = link.readlink()

        def register(argv, **kwargs):
            self.assertTrue(kwargs["close_fds"])
            self.assertEqual(argv[:-1], ["/bin/guix", "repl", "--", str(gc_roots.REGISTER_ROOT), str(store)])
            destination = Path(argv[-1])
            if destination == staging:
                self.assertEqual(link.readlink(), old)
            else:
                self.assertEqual(destination, link)
                self.assertEqual(staging.readlink(), store)
            destination.symlink_to(store)
            return subprocess.CompletedProcess([], 0)

        with mock.patch.object(Path, "resolve", return_value=store), \
                mock.patch.object(subprocess, "run", side_effect=register) as run:
            self.assertEqual(gc_roots.register_runtime_gc_root(link, target, guix_bin="/bin/guix"), store)
            self.assertEqual(run.call_count, 2)
            self.assertEqual(link.readlink(), store)
            self.assertFalse(staging.is_symlink())
            link.unlink()
            link.symlink_to(old)
            failure = subprocess.CompletedProcess([], 1, "", "failed")
            for outcomes in ([failure], [subprocess.CompletedProcess([], 0), failure]):
                run.side_effect = outcomes
                with self.assertRaisesRegex(box.BoxError, "failed to register"):
                    gc_roots.register_runtime_gc_root(link, target, guix_bin="/bin/guix")
                self.assertEqual(link.readlink(), old)
                self.assertFalse(staging.is_symlink())
            with mock.patch.object(os, "access", return_value=False), \
                    mock.patch.object(gc_roots.shutil, "which", return_value=None), \
                    self.assertRaisesRegex(box.BoxError, "guix is required"):
                gc_roots.register_runtime_gc_root(link, target)
            self.assertEqual(link.readlink(), old)
        with mock.patch.object(Path, "replace", side_effect=OSError("replace")), self.assertRaises(OSError):
            gc_roots.register_runtime_gc_root(link, self.base)
        self.assertEqual(link.readlink(), old)
        self.assertFalse(staging.is_symlink())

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

        def verify_exec(binary, args):
            self.assertEqual(binary, argv[0])
            self.assertEqual(args[1], "--sync-fd")
            self.assertTrue(os.get_inheritable(int(args[2])))
            self.assertEqual(args[3:], argv[1:])
            with self.assertRaisesRegex(box.BoxError, "already running"):
                paseo_host.run(layout)

        with mock.patch.object(os, "execv", side_effect=verify_exec) as execute:
            paseo_host.run(layout, listen="127.0.0.1:6768")
            execute.assert_called_once()
        self.assertEqual(stat.S_IMODE((layout.runtime_base / "paseo-host.lock").stat().st_mode), 0o600)
        self.assertEqual((layout.gcroots_dir / "paseo-host").readlink(), profile)
        self.assertFalse((home / "paseo.pid").exists())
        self.assertEqual((home / "config.json").read_text(), "{}")

    def test_host_lock_blocks_duplicate_and_closes_on_error(self):
        profile, home = self.prepare_host()
        lock = self.layout.runtime_base / "paseo-host.lock"
        root = self.layout.gcroots_dir / "paseo-host"
        gc_roots.register_runtime_gc_root(root, profile)
        with lock.open("w") as stream, mock.patch.object(paseo_host, "register_runtime_gc_root") as register:
            fcntl.flock(stream, fcntl.LOCK_EX)
            with self.assertRaisesRegex(box.BoxError, "already running"):
                paseo_host.run(self.layout)
            register.assert_not_called()
        self.assertEqual((home / "paseo.pid").read_text(), "123")
        self.assertEqual(root.readlink(), profile)
        with mock.patch.object(paseo_host, "register_runtime_gc_root", side_effect=box.BoxError("guix")), \
                self.assertRaisesRegex(box.BoxError, "guix"):
            paseo_host.run(self.layout)
        with lock.open() as stream:
            fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        self.assertEqual((home / "paseo.pid").read_text(), "123")

    def test_host_dns_and_synthetic_hosts(self):
        self.prepare_host()
        resolv = self.base / "resolv.conf"
        resolv.touch()
        with mock.patch.multiple(paseo_host, RESOLV=resolv, HOSTS=self.base / "none"):
            args = paseo_host.check(self.layout)["argv"]
            i = args.index(str(resolv))
            self.assertEqual(args[i-1:i+2], ["--ro-bind", str(resolv), "/etc/resolv.conf"])
            self.assertFalse(any("NetworkManager" in arg for arg in args))
            self.assertIn("localhost", (self.layout.paseo_host_etc_dir / "hosts").read_text())
            resolv.unlink()
            self.assertNotIn("/etc/resolv.conf", paseo_host.check(self.layout)["argv"])

    def test_host_rejects_malformed_config_without_echoing_contents(self):
        _, home = self.prepare_host()
        config_file = home / "config.json"
        for raw in (b'["invalid"]', b"not-json", b"null", b"42", b"\xff"):
            config_file.write_bytes(raw)
            with self.assertRaises(box.BoxError) as caught:
                paseo_host.check(self.layout)
            self.assertEqual(str(caught.exception), f"invalid Paseo config {config_file}")
            self.assertEqual(config_file.read_bytes(), raw)

    def test_host_rejects_overlapping_paths_in_both_directions(self):
        profile, _ = self.prepare_host()
        layout = replace(self.layout, sources_root=self.base / "sources/accepted")
        for path in (layout.boxes_dir, layout.podman_root, layout.policy_snapshot_dir, profile,
                     layout.guest_profile, layout.sources_root, layout.session_notes_dir, layout.runtime_base):
            for home in (path.parent, path, path / "nested"):
                home.mkdir(parents=True, exist_ok=True)
                (home / "config.json").write_text("{}")
                with self.subTest(home=home), self.assertRaisesRegex(box.BoxError, "dedicated"):
                    paseo_host.check(layout, paseo_home=home)
        alias = self.base / "alias"
        alias.symlink_to(layout.boxes_dir)
        with self.assertRaisesRegex(box.BoxError, "dedicated"):
            paseo_host.check(layout, paseo_home=alias)

    def test_paseo_home_cannot_contain_profile_symlinks(self):
        profile, _ = self.prepare_host()
        guest = self.base / "guest-generation"
        guest.mkdir()
        self.layout.guest_profile.symlink_to(guest)
        override = self.base / "custom/host"
        override.parent.mkdir()
        override.symlink_to(profile)
        for home in (self.layout.host_profile.parent, override.parent):
            (home / "config.json").write_text("{}")
            with self.subTest(home=home), self.assertRaisesRegex(box.BoxError, "dedicated"):
                paseo_host.check(self.layout, host_profile=override, paseo_home=home)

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

    def test_reflection_config(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text("[boxes]\n")
        self.assertIsNone(config.read_host_config(cfg, self.base).reflection)
        cfg.write_text('[reflection]\nprovider = "claude"\nmode = "bypassPermissions"\n')
        reflection = config.read_host_config(cfg, self.base).reflection
        self.assertEqual(reflection, box.HostReflection(
            provider="claude", mode="bypassPermissions", cwd=self.base,
            cron="0 9 1,15 * *", timezone="Asia/Shanghai", model=None, thinking=None,
        ))
        for path, expected in (("~/src/work", self.base / "src/work"), ("/work", Path("/work"))):
            cfg.write_text('[reflection]\nprovider = "opencode"\nmode = "build"\n'
                           'model = "deepseek/deepseek-flash"\nthinking = "high"\n'
                           f'cron = "*/30 * * * *"\ntimezone = "UTC"\ncwd = "{path}"\n')
            self.assertEqual(config.read_host_config(cfg, self.base).reflection, box.HostReflection(
                provider="opencode", mode="build", cwd=expected, cron="*/30 * * * *", timezone="UTC",
                model="deepseek/deepseek-flash", thinking="high",
            ))
        for model in ("gpt-6-luna", "org/model.v2:fast"):
            cfg.write_text(f'[reflection]\nprovider = "codex"\nmode = "full-access"\nmodel = "{model}"')
            self.assertEqual(config.read_host_config(cfg, self.base).reflection, box.HostReflection(
                provider="codex", mode="full-access", cwd=self.base, model=model, thinking=None,
            ))

    def test_reflection_readers_config(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text(
            '[reflection]\nprovider = "opencode"\nmode = "build"\n'
            '[[reflection.readers]]\nprovider = "opencode"\nmodel = "deepseek/deepseek-flash"\n'
            'mode = "build"\nthinking = "high"\n'
            '[[reflection.readers]]\nprovider = "codex"\nmodel = "gpt-6-luna"\nmode = "full-access"\n',
            encoding="utf-8",
        )
        readers = config.read_host_config(cfg, self.base).reflection.readers
        self.assertEqual(readers, (
            box.HostReflectionReader("opencode", "build", "deepseek/deepseek-flash", "high"),
            box.HostReflectionReader("codex", "full-access", "gpt-6-luna", None),
        ))
        cfg.write_text('[reflection]\nprovider = "opencode"\nmode = "build"\nreaders = []\n', encoding="utf-8")
        self.assertEqual(config.read_host_config(cfg, self.base).reflection.readers, ())

    def test_invalid_reflection_readers_config(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        base = '[reflection]\nprovider = "opencode"\nmode = "build"\n'
        for text in (
            base + 'readers = "bad"\n',
            base + 'readers = ["bad"]\n',
            base + '[[reflection.readers]]\nprovider = "codex"\n',
            base + '[[reflection.readers]]\nprovider = "codex"\nmode = "full-access"\nextra = 1\n',
            base + '[[reflection.readers]]\nprovider = "codex/model"\nmode = "full-access"\n',
            base + '[[reflection.readers]]\nprovider = "codex"\nmode = "full access"\n',
            base + '[[reflection.readers]]\nprovider = "codex"\nmode = "full-access"\nmodel = "bad model"\n',
            base + '[[reflection.readers]]\nprovider = "codex"\nmode = "full-access"\nmodel = "-bad"\n',
            base + '[[reflection.readers]]\nprovider = "codex"\nmode = "full-access"\nthinking = "very high"\n',
        ):
            cfg.write_text(text, encoding="utf-8")
            with self.subTest(text=text), self.assertRaisesRegex(box.BoxError, "reflection"):
                config.read_host_config(cfg, self.base)

    def test_reflection_cron_ranges_and_sunday(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        for cron, expected in (
            ("0,59 0-23 1-31/2 1,12 0-6", "0,59 0-23 1-31/2 1,12 0-6"),
            ("0 0 * * 7", "0 0 * * 0"),
            ("*/15 8-18/2 * * 1,5-7", "*/15 8-18/2 * * 1,5,6,0"),
            ("0 9 * * 1-7/2", "0 9 * * 1,3,5,0"),
            ("0 9 * * 2-7/2", "0 9 * * 2,4,6"),
        ):
            cfg.write_text(f'[reflection]\nprovider = "opencode"\nmode = "build"\ncron = "{cron}"')
            with self.subTest(cron=cron):
                self.assertEqual(config.read_host_config(cfg, self.base).reflection.cron, expected)

    def test_invalid_reflection_config(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        for text in ('reflection = true', '[reflection]\nmode = "build"', '[reflection]\nprovider = "codex"',
                     '[reflection]\nprovider = "codex"\nmode = "full-access"\nextra = false'):
            cfg.write_text(text)
            with self.subTest(text=text), self.assertRaisesRegex(box.BoxError, "reflection"):
                config.read_host_config(cfg, self.base)
        for key, invalid in (
            ("provider", ["two providers", "codex/model"]), ("mode", []),
            ("model", ["two models"]), ("thinking", ["very high"]),
            ("cron", ["bad", "0 0 * *", "99 99 99 99 99", "60 0 * * *", "0 24 * * *",
                      "0 0 0 * *", "0 0 32 * *", "0 0 * 0 *", "0 0 * 13 *", "0 0 * * 8",
                      "0 0 * * 5-2", "0 0 * * 1,8", "0 0 * * 1,,2", "0 0 * * 1-",
                      "*/0 * * * *", "1/2 * * * *", "*/2/3 * * * *", "0 0 * * 1-7/0"]),
            ("timezone", ["not a zone", "/UTC"]),
            ("cwd", ["relative", "~alice/src"]),
        ):
            for value in [42, "", " ", " a", "a ", "a\nb", "a\tb", "a\x7f", "-x", "--help", *invalid]:
                fields = {"provider": "codex", "mode": "full-access", key: value}
                cfg.write_text("[reflection]\n" + "\n".join(f"{k} = {json.dumps(v)}" for k, v in fields.items()))
                with self.subTest(key=key, value=value), self.assertRaisesRegex(box.BoxError, key):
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

    def prepare_box(self, name):
        config.atomic_write_json(self.layout.box_meta(name), {
            "format": 1, "name": name, "box_profile": str(self.layout.guest_profile),
        })
        self.layout.box_lock(name).touch()

    def test_invalid_policy_links_or_repositories_fail_only_the_affected_box(self):
        self.prepare_box("bad")
        self.prepare_box("ok")
        meta = config.load_meta(self.layout, "bad")
        for field, invalid in (
            ("managed_policy_links", "link"), ("managed_policy_links", [None]),
            ("managed_guest_skill_links", ["link"]), ("managed_guest_skill_links", {"link": None}),
            ("repositories", {}), ("repositories", ["repo"]), ("repositories", [{}]),
            ("repositories", [{"source": "a", "target": "b", "kind": 1}]),
        ):
            config.atomic_write_json(self.layout.box_meta("bad"), {**meta, field: invalid})
            with self.subTest(field=field, invalid=invalid), self.assertRaisesRegex(box.BoxError, field):
                box.box_status(self.layout, "bad")
            with mock.patch.object(lifecycle, "container_state", return_value="running") as state:
                results = box.autostart_boxes(self.layout, names=["bad", "ok"], podman_bin="/bin/podman")
            self.assertEqual([row["status"] for row in results], ["failed", "already_running"])
            state.assert_called_once()
            self.assertEqual(state.call_args.args[1], "ok")

    def test_autostart_requires_profile_and_uses_strict_paseo(self):
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        with self.assertRaisesRegex(box.BoxError, "host profile not found"):
            box.autostart_boxes(self.layout, names=["a"])
        cfg.write_text('[paseo]\nhome = "~/.paseo"')
        with self.assertRaisesRegex(box.BoxError, "host profile not found"):
            box.autostart_boxes(self.layout, names=["a"], podman_bin="/bin/podman")
        self.layout.host_profile.mkdir(parents=True)
        with mock.patch.object(config.shutil, "which", return_value="/bin/paseo") as which, \
                self.assertRaisesRegex(box.BoxError, "required tool 'paseo'"):
            box.autostart_boxes(self.layout, names=["a"])
        which.assert_not_called()

    def test_autostart_handles_busy_and_corrupt_boxes_under_lock(self):
        for name in ("busy", "list", "missing-profile", "invalid-profile", "empty", "ok"):
            self.prepare_box(name)
        self.layout.box_meta("list").write_text("[]")
        for name, extra in (("missing-profile", {}), ("invalid-profile", {"box_profile": 42}),
                            ("empty", {"box_profile": "  "})):
            config.atomic_write_json(self.layout.box_meta(name), {"format": 1, "name": name, **extra})

        def assert_locked(layout, name, *args, **kwargs):
            self.assertEqual(name, "ok")
            with self.assertRaisesRegex(box.BoxError, "busy"), config.box_lock(layout, name):
                self.fail("lock was released")
            return "absent"

        with config.box_lock(self.layout, "busy"), \
                mock.patch.object(lifecycle, "container_state", side_effect=assert_locked) as state, \
                mock.patch.object(lifecycle, "_start_box_locked", side_effect=assert_locked) as start:
            results = box.autostart_boxes(
                self.layout, names=["busy", "missing", "list", "missing-profile", "invalid-profile",
                                    "empty", "ok", "ok"], podman_bin="/bin/podman",
            )
        self.assertEqual([row["status"] for row in results], ["failed"] * 6 + ["started"])
        self.assertIn("busy", results[0]["error"])
        self.assertIn("does not exist", results[1]["error"])
        state.assert_called_once()
        start.assert_called_once()

    def test_autostart_running_reflection_without_host_registration(self):
        layout = self.layout
        layout.host_profile.mkdir(parents=True)
        layout.host_config.parent.mkdir(parents=True)
        layout.host_config.write_text('[reflection]\nprovider = "codex"\nmode = "full-access"')
        for name in ("bad", "offline", "live"):
            self.prepare_box(name)
        running = layout.gcroots_dir / "box-live-guest"
        old = self.base / "old"
        old.mkdir()
        gc_roots.register_runtime_gc_root(running, old)
        with mock.patch.object(lifecycle, "container_state", return_value="running"), \
                mock.patch.object(paseo, "paseo_socket_ready", side_effect=[True, False, True]), \
                mock.patch.object(paseo, "ensure_reflection_schedule",
                                  side_effect=[box.BoxError("schedule failed"), "added"]) as ensure, \
                mock.patch.object(paseo, "register_paseo_host") as register, \
                mock.patch.object(lifecycle, "_start_box_locked") as start:
            results = box.autostart_boxes(layout, names=["bad", "offline", "live"])
        self.assertEqual(results, [
            {"name": "bad", "status": "failed", "error": "schedule failed"},
            {"name": "offline", "status": "already_running"},
            {"name": "live", "status": "already_running"},
        ])
        register.assert_not_called()
        start.assert_not_called()
        self.assertEqual(ensure.call_count, 2)
        self.assertEqual(ensure.call_args.args[1], layout.box_run_dir("live") / "paseo.sock")
        self.assertEqual(ensure.call_args.kwargs["guest_profile"].resolve(), old)
        self.assertEqual(ensure.call_args.kwargs["host_profile"], layout.host_profile)

    def test_autostart_continues_and_reregisters(self):
        self.layout.host_profile.mkdir(parents=True)
        for name in "abcd":
            self.prepare_box(name)

        def assert_locked(layout, name, *args, **kwargs):
            with self.assertRaisesRegex(box.BoxError, "busy"), config.box_lock(layout, name):
                self.fail("registration outside lock")

        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text('[paseo]\nhome = "~/.paseo"\n[boxes]\nautostart = ["a", "b", "c", "d"]')
        with mock.patch.object(paseo, "wait_for_host_paseo") as wait, \
                mock.patch.object(lifecycle, "container_state", side_effect=["running", "absent", "stopped", "absent"]), \
                mock.patch.object(paseo, "paseo_socket_ready", return_value=True), \
                mock.patch.object(paseo, "register_paseo_host", side_effect=assert_locked) as register, \
                mock.patch.object(lifecycle, "_start_box_locked", side_effect=[box.BoxError("bad"), OSError("io"), {}]) as start:
            results = box.autostart_boxes(self.layout, wait_paseo_timeout=3)
            wait.assert_called_once()
            self.assertEqual(wait.call_args.kwargs["host_profile"], self.layout.host_profile)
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
        self.prepare_box("live")
        old = self.base / "old"
        old.mkdir()
        gc_roots.register_runtime_gc_root(layout.gcroots_dir / "box-live-guest", old)
        result = self.cli("box", "status", "live")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(f"selected_box_profile: {layout.guest_profile}", result.stdout)
        self.assertIn(f"running_box_profile: {old}", result.stdout)

    def test_autostart_cli(self):
        self.prepare_box("live")
        result = self.cli("box", "autostart")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), "no autostart boxes configured")
        binary = self.layout.host_profile / "bin/podman"
        binary.parent.mkdir(parents=True)
        binary.write_text('#!/bin/sh\ncase "$*" in *pylon-box-live) echo running;; *) echo Error: no such container >&2; exit 1;; esac\n')
        binary.chmod(0o755)
        cfg = self.layout.host_config
        cfg.parent.mkdir(parents=True)
        cfg.write_text('[boxes]\nautostart = ["missing", "live"]')
        result = self.cli("box", "autostart", "--wait-paseo", "1")
        self.assertEqual(result.returncode, 1)
        self.assertEqual(len(result.stdout.splitlines()), 2)
        self.assertIn("missing: failed", result.stdout)
        self.assertIn("live: already_running", result.stdout)
        explicit = self.cli("box", "autostart", "live", "live")
        self.assertEqual(explicit.returncode, 0, explicit.stderr)
        self.assertEqual(explicit.stdout.strip(), "live: already_running")
