"""Unit tests for pylon.box."""

from concurrent.futures import ThreadPoolExecutor
from contextlib import redirect_stderr
from dataclasses import replace
import errno
import fcntl
import http.server
import io
import json
import os
from pathlib import Path
import re
import runpy
import shutil
import socket
import socketserver
import stat
import subprocess
import sys
import tempfile
import textwrap
import threading
import time
import tomllib
import types
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, lifecycle as box_lifecycle, paseo, rootfs as box_rootfs, snapshot
from pylon.credentials import client
from pylon.credentials.broker import CredentialError
from pylon.policy import box_policy, skills


def _run_git(cwd, *args):
    env = {
        "PATH": os.environ.get("PATH", ""),
        "HOME": str(cwd),
        "LC_ALL": "C",
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_CONFIG_GLOBAL": "/dev/null",
        "GIT_AUTHOR_NAME": "Test",
        "GIT_AUTHOR_EMAIL": "test@example.com",
        "GIT_COMMITTER_NAME": "Test",
        "GIT_COMMITTER_EMAIL": "test@example.com",
    }
    result = subprocess.run(
        ["git", "-C", str(cwd), *args],
        env=env, capture_output=True, text=True, check=True,
    )
    return result.stdout.strip()


def _make_git_repo(path, *, remote=None, branch="main"):
    path.mkdir(parents=True, exist_ok=True)
    _run_git(path, "init", "-b", branch)
    (path / "README.md").write_text("hello\n", encoding="utf-8")
    _run_git(path, "add", "README.md")
    _run_git(path, "commit", "-m", "init")
    if remote:
        _run_git(path, "remote", "add", "origin", remote)


def _assert_waits_for_policy_update(case, operation):
    """Hold the writer lock until the box operation actually contends for it."""
    repo = case.layout.sources_root / skills.POLICY
    _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
    published = case.layout.box_meta("dev").exists()
    waiting = threading.Event()
    flock = fcntl.flock

    def observe_lock(stream, mode):
        if mode == fcntl.LOCK_SH and Path(stream.name) == case.layout.sources_root / ".update.lock":
            try:
                return flock(stream, mode | fcntl.LOCK_NB)
            except BlockingIOError:
                waiting.set()
        return flock(stream, mode)

    with ThreadPoolExecutor(max_workers=1) as pool, mock.patch.object(fcntl, "flock", observe_lock):
        with skills.source_lock(case.layout.sources_root):
            (repo / "preferences.md").write_text("updated")
            future = pool.submit(operation)
            case.assertTrue(waiting.wait(5))
            case.assertFalse(future.done())
            case.assertEqual(case.layout.box_meta("dev").exists(), published)
            _run_git(repo, "add", ".")
            _run_git(repo, "commit", "-m", "preferences")
        future.result(timeout=10)
    case.assertEqual((case.layout.policy_snapshot_dir / "current/preferences.md").read_text(), "updated")
    case.assertTrue((case.layout.box_home("dev") / ".codex/AGENTS.md").is_symlink())


def _add_bundled_skill(profile, name="lark-doc", subdir="share/lark-cli/skills"):
    skill = profile / subdir / name
    skill.mkdir(parents=True)
    (skill / "SKILL.md").touch()
    return skill


def _make_fake_guest_profile(path):
    bin_dir = path / "bin"
    bin_dir.mkdir(parents=True, exist_ok=True)
    for name in ("bash", "sh", "env", "sleep", "python3", "paseo", "pylon",
                 "newuidmap", "newgidmap", "fuse-overlayfs"):
        target = bin_dir / name
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        target.chmod(0o755)
    sbin_dir = path / "sbin"
    sbin_dir.mkdir(parents=True, exist_ok=True)
    setcap = sbin_dir / "setcap"
    setcap.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    setcap.chmod(0o755)
    (path / "lib").mkdir(exist_ok=True)
    (path / "lib/ld-linux-x86-64.so.2").touch(mode=0o755)
    ldconfig = sbin_dir / "ldconfig"
    ldconfig.write_text('#!/bin/sh\n: > "$2"\n')
    ldconfig.chmod(0o755)
    certs = path / "etc/ssl/certs"
    certs.mkdir(parents=True, exist_ok=True)
    (certs / "ca-certificates.crt").write_text("dummy-ca\n", encoding="utf-8")
    return path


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

        if "--root" in argv:
            db = Path(argv[argv.index("--root") + 1])
            if "inspect" in argv and (db / "inspect-error").exists():
                sys.exit((db / "inspect-error").read_text())
            if "rm" in argv and (db / "rm-error").exists():
                sys.exit("podman rm failed")

        # Strip global --root / --runroot flags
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
            if isinstance(entry, str):
                entry = {{"status": entry, "pid": os.getpid(), "network": "pasta"}}
            if "{{{{.State.Status}}}}" in fmt:
                print(f"{{entry['status']}}\\t{{entry['pid']}}\\t0")
            elif "{{{{.State.Pid}}}}" in fmt:
                print(f"{{entry['pid']}}\\t{{entry['network']}}")
            else:
                print(entry["status"])
            sys.exit(0)
        elif rest and rest[0] == "run":
            for arg in rest:
                if arg.startswith("type=bind,source=/proc/"):
                    source = arg.split(",")[1].split("=", 1)[1]
                    assert Path(source).is_dir()
            idx = rest.index("--name") + 1
            name = rest[idx]
            net = "pasta"
            for arg in rest:
                if arg.startswith("--network="):
                    net = arg.split("=", 1)[1]
            state[name] = {{"status": "running", "pid": int(os.getenv("FAKE_PARENT", os.getppid())), "network": net}}
            state_path.write_text(json.dumps(state))
            print("fake-container-id")
            sys.exit(0)
        elif rest and rest[0] == "rm":
            name = rest[-1]
            state.pop(name, None)
            state_path.write_text(json.dumps(state))
            sys.exit(0)
        elif rest and rest[0] == "exec":
            if "FAIL_CMD" in rest:
                sys.exit(42)
            sys.exit(0)
        elif rest and rest[0] == "unshare":
            if rest[2:4] == ["-I", "-B"]:
                os.environ["FAKE_PARENT"] = str(os.getppid())
                os.execv(rest[1], rest[1:])
            sys.exit(0)
        elif rest and rest[0] == "logs":
            sys.exit(0)
        sys.exit(1)
    """)
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return path


def _make_fake_network_tools(base_dir):
    nft = base_dir / "fake-nft"
    nft.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    nft.chmod(0o755)
    nsenter = base_dir / "fake-nsenter"
    nsenter.write_text(
        textwrap.dedent("""\
            #!/usr/bin/env python3
            import os, sys
            argv = sys.argv[1:]
            sep = argv.index("--")
            cmd = argv[sep + 1:]
            os.execv(cmd[0], cmd)
        """),
        encoding="utf-8",
    )
    nsenter.chmod(0o755)
    return nft, nsenter


class BoxManagerTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pylon-box-test-"))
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
        self.guest_profile = _make_fake_guest_profile(self.layout.guest_profile)
        self.podman_state = self.tmp / "podman-state.json"
        self.podman_log = self.tmp / "podman-log.jsonl"
        self.fake_podman = _make_fake_podman(
            self.tmp / "fake-podman", self.podman_state, self.podman_log
        )
        self.fake_nft, self.fake_nsenter = _make_fake_network_tools(self.tmp)

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

    def _minimal_start(self, name):
        return box.start_box(
            self.layout, name, network=False, paseo=False, github_credentials=False,
            nested_podman=False, gpu=False, podman_bin=self.fake_podman,
        )

    def test_create_cli_only_infers_name_for_privileged_box(self):
        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        main = runpy.run_path(str(entry))["main"]

        def create(*args):
            with mock.patch.object(sys, "argv", [str(entry), "box", "create", *args]):
                return main()

        with (
            mock.patch.object(config.Layout, "default", return_value=self.layout),
            mock.patch.object(box, "create_box") as initialize,
            mock.patch.object(box, "start_box") as start,
            mock.patch.object(sys, "stdout"), mock.patch.object(sys, "stderr"),
        ):
            with self.assertRaises(SystemExit) as error:
                create("--start")
            self.assertEqual(error.exception.code, 2)
            initialize.assert_not_called()
            start.assert_not_called()

            self.assertEqual(create("--privileged", "--start"), 0)
            self.assertEqual(initialize.call_args.args, (self.layout, "privileged"))
            self.assertTrue(initialize.call_args.kwargs["privileged"])
            start.assert_called_once_with(self.layout, "privileged", host_profile=None)

            for name, flags in (("dev", ()), ("privileged", ("--privileged",))):
                self.assertEqual(create(name, *flags), 0)
                self.assertEqual(initialize.call_args.args, (self.layout, name))
                self.assertEqual(initialize.call_args.kwargs["privileged"], bool(flags))
            self.assertEqual(start.call_count, 1)

    def test_box_cli_reports_overrides_on_start_create_start_and_rebuild(self):
        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        main = runpy.run_path(str(entry))["main"]
        result = {
            "name": "dev", "network": "none", "network_isolated": False, "paseo": False,
            "fhs": True, "guix_daemon": False,
            "schedule_guard": False, "nested_podman": False, "gpu_devices": [], "github_credentials": False,
            "box_profile": str(self.guest_profile), "local_overrides": [".agents/skills/demo"],
        }
        with mock.patch.object(config.Layout, "default", return_value=self.layout), \
                mock.patch.object(box, "create_box"), mock.patch.object(box, "start_box", return_value=result), \
                mock.patch.object(box, "rebuild_box", return_value=result):
            for args in (("start", "dev"), ("create", "dev", "--start"), ("rebuild", "dev")):
                output = io.StringIO()
                with mock.patch.object(sys, "argv", [str(entry), "box", *args]), \
                        mock.patch.object(sys, "stdout", output):
                    self.assertEqual(main(), 0)
                self.assertIn("box-local overrides: demo (.agents)", output.getvalue())
                if args[0] != "rebuild":
                    self.assertIn("fhs=True, guix_daemon=False", output.getvalue())

    def test_cli_can_disable_fhs_and_daemon_on_start_and_rebuild(self):
        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        main = runpy.run_path(str(entry))["main"]
        for action in ("start", "rebuild"):
            with (
                self.subTest(action=action),
                mock.patch.object(config.Layout, "default", return_value=self.layout),
                mock.patch.object(box, f"{action}_box") as run,
                mock.patch.object(sys, "stdout"),
                mock.patch.object(sys, "argv", [
                    str(entry), "box", action, "dev", "--no-fhs", "--no-guix-daemon",
                ]),
            ):
                self.assertEqual(main(), 0)
                self.assertTrue(run.call_args.kwargs["network"])
                self.assertFalse(run.call_args.kwargs["fhs"])
                self.assertFalse(run.call_args.kwargs["guix_daemon"])

    def test_models_config_is_per_box_and_only_replaced_on_explicit_force(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.owner_home / rel
        target = self.layout.box_home("dev") / rel
        source.parent.mkdir(parents=True)
        source.write_bytes(b'# local defaults\n[defaults]\nreview = ["example"]\n')
        source.chmod(0o644)
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.assertEqual(meta["models_result"], "copied")
        self.assertEqual(target.read_bytes(), source.read_bytes())
        self.assertEqual(stat.S_IMODE(target.stat().st_mode), 0o600)
        self.assertFalse(target.samefile(source))

        target.write_text("# box only")
        source.write_text("# updated")
        synced = box.sync_auth(self.layout, "dev", host_home=self.owner_home)
        self.assertEqual(synced["models_result"], "retained")
        self.assertEqual(target.read_text(), "# box only")
        with mock.patch.object(box_lifecycle, "container_state") as state:
            synced = box.sync_auth(self.layout, "dev", host_home=self.owner_home, force=True)
            state.assert_not_called()
        self.assertEqual(synced["models_result"], "copied")
        self.assertEqual(synced["paseo_refresh_mode"], "skipped")
        self.assertEqual(target.read_text(), "# updated")
        source.unlink()
        synced = box.sync_auth(self.layout, "dev", host_home=self.owner_home, force=True)
        self.assertEqual(synced["models_result"], "absent")
        self.assertEqual(target.read_text(), "# updated")

    def test_sync_auth_adds_models_to_an_existing_box_even_with_agent_filter(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.owner_home / rel
        target = self.layout.box_home("dev") / rel
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.assertEqual(meta["models_result"], "absent")
        self.assertFalse(target.parent.exists())

        source.parent.mkdir(parents=True)
        source.write_text("# new")
        auth = self.layout.box_home("dev") / ".codex/auth.json"
        auth.touch(mode=0o600)
        synced = box.sync_auth(self.layout, "dev", agents=("codex",), host_home=self.owner_home)
        self.assertEqual(synced["agents"], {"codex": "retained"})
        self.assertEqual(synced["models_result"], "copied")
        self.assertEqual(target.read_bytes(), source.read_bytes())

    def test_failed_auth_does_not_overwrite_local_models(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        rel = Path(".config/agent-collaboration/models.toml")
        target = self.layout.box_home("dev") / rel
        source = self.owner_home / rel
        target.parent.mkdir()
        target.write_text("# box only")
        source.parent.mkdir(parents=True)
        source.write_text("# host")
        with self.assertRaisesRegex(box.BoxError, "claude auth sync failed"):
            box.sync_auth(self.layout, "dev", agents=("claude",), force=True, host_home=self.owner_home)
        self.assertEqual(target.read_text(), "# box only")
        self.assertEqual(config.load_meta(self.layout, "dev")["models_result"], "absent")

    def test_models_failure_reports_already_copied_auth(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        source = self.owner_home / ".config/agent-collaboration/models.toml"
        source.parent.mkdir(parents=True)
        source.write_text("# host")
        (self.layout.box_home("dev") / ".config/agent-collaboration").symlink_to(self.tmp)
        auth = self.owner_home / ".claude/.credentials.json"
        auth.parent.mkdir()
        auth.touch(mode=0o600)
        auth.write_text('{"synthetic": true}')
        with self.assertRaisesRegex(box.BoxError, "models.toml sync failed") as caught:
            box.sync_auth(self.layout, "dev", agents=("claude",), host_home=self.owner_home)
        self.assertIn("Already copied auth for claude", caught.exception.__notes__[0])
        self.assertEqual(config.load_meta(self.layout, "dev")["claude_auth_result"], "copied")
        self.assertFalse((self.tmp / "models.toml").exists())

    def test_sync_auth_rejects_linked_config_before_any_config_write(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        config_dir = self.layout.box_home("dev") / ".config"
        config_dir.rename(config_dir.with_name("original"))
        outside = self.tmp / "outside"
        outside.mkdir()
        config_dir.symlink_to(outside)
        for rel in ("opencode/opencode.json", "agent-collaboration/models.toml"):
            source = self.owner_home / ".config" / rel
            source.parent.mkdir(parents=True)
            source.write_text('{"key": "example"}' if rel.endswith(".json") else "# host")
        with self.assertRaises(box.BoxError):
            box.sync_auth(self.layout, "dev", host_home=self.owner_home, force=True)
        self.assertEqual(list(outside.iterdir()), [])

    def test_sync_models_updates_boxes_without_touching_auth_or_paseo(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.owner_home / rel
        self.assertEqual(box.sync_models(self.layout, host_home=self.owner_home), [])

        for name in ("alpha", "beta"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        host_codex = self.owner_home / ".codex/auth.json"
        host_codex.parent.mkdir(parents=True)
        host_codex.touch(mode=0o600)
        host_codex.write_text('{"token": "host"}')
        alpha_codex = self.layout.box_home("alpha") / ".codex/auth.json"
        alpha_codex.touch(mode=0o600)
        alpha_codex.write_text('{"token": "box"}')
        alpha_models = self.layout.box_home("alpha") / rel
        beta_models = self.layout.box_home("beta") / rel
        alpha_models.parent.mkdir(parents=True)
        alpha_models.write_text("# alpha local")

        source.parent.mkdir(parents=True)
        source.write_bytes(b'# host v1\n[defaults]\nsearch = ["deepseek-flash"]\n')
        source.chmod(0o644)

        with (
            mock.patch.object(box_lifecycle, "container_state") as state,
            mock.patch.object(box_lifecycle.box_paseo, "refresh_paseo") as refresh,
            mock.patch.object(box_lifecycle.box_paseo, "soft_refresh_paseo") as soft_refresh,
        ):
            results = box.sync_models(self.layout, host_home=self.owner_home)
            self.assertEqual(
                results,
                [{"name": "alpha", "status": "retained"}, {"name": "beta", "status": "copied"}],
            )
            self.assertEqual(alpha_models.read_text(), "# alpha local")
            self.assertEqual(beta_models.read_bytes(), source.read_bytes())
            self.assertEqual(stat.S_IMODE(beta_models.stat().st_mode), 0o600)
            self.assertFalse(beta_models.samefile(source))
            self.assertEqual(config.load_meta(self.layout, "alpha")["models_result"], "retained")
            self.assertEqual(config.load_meta(self.layout, "beta")["models_result"], "copied")

            source.write_text("# host v2")
            results = box.sync_models(
                self.layout, ("alpha", "alpha"), force=True, host_home=self.owner_home,
            )
            self.assertEqual(results, [{"name": "alpha", "status": "copied"}])
            self.assertEqual(alpha_models.read_text(), "# host v2")
            self.assertEqual(beta_models.read_text(), '# host v1\n[defaults]\nsearch = ["deepseek-flash"]\n')
            self.assertEqual(alpha_codex.read_text(), '{"token": "box"}')
            self.assertFalse((self.layout.box_home("beta") / ".codex/auth.json").exists())

            source.unlink()
            results = box.sync_models(self.layout, force=True, host_home=self.owner_home)
            self.assertEqual(
                results,
                [{"name": "alpha", "status": "absent"}, {"name": "beta", "status": "absent"}],
            )
            self.assertEqual(alpha_models.read_text(), "# host v2")
            self.assertEqual(config.load_meta(self.layout, "alpha")["models_result"], "absent")
            state.assert_not_called()
            refresh.assert_not_called()
            soft_refresh.assert_not_called()

    def test_sync_models_rejects_invalid_names_and_host_source_up_front(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        rel = Path(".config/agent-collaboration/models.toml")
        target = self.layout.box_home("dev") / rel
        target.parent.mkdir(parents=True)
        target.write_text("# box")

        with self.assertRaisesRegex(box.BoxError, "invalid box name"):
            box.sync_models(self.layout, ("../bad",), host_home=self.owner_home)
        with self.assertRaisesRegex(box.BoxError, "no such box: missing"):
            box.sync_models(self.layout, ("missing",), host_home=self.owner_home)

        source = self.owner_home / rel
        source.parent.mkdir(parents=True)
        other = self.owner_home / "other.toml"
        other.write_text("# symlink target")
        source.symlink_to(other)
        with self.assertRaisesRegex(box.BoxError, "models.toml sync failed"):
            box.sync_models(self.layout, force=True, host_home=self.owner_home)
        self.assertEqual(target.read_text(), "# box")

    def test_sync_models_cli_partial_failure_and_retry(self):
        rel = Path(".config/agent-collaboration/models.toml")
        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        main = runpy.run_path(str(entry))["main"]

        def run_sync(*args):
            stdout = io.StringIO()
            stderr = io.StringIO()
            with (
                mock.patch.object(config.Layout, "default", return_value=self.layout),
                mock.patch.object(sys, "argv", [str(entry), "box", "sync-models", *args]),
                mock.patch.object(sys, "stdout", stdout),
                mock.patch.object(sys, "stderr", stderr),
            ):
                code = main()
            return types.SimpleNamespace(
                returncode=code,
                stdout=stdout.getvalue(),
                stderr=stderr.getvalue(),
            )

        empty = run_sync()
        self.assertEqual(empty.returncode, 0, empty.stderr)
        self.assertIn("no boxes", empty.stdout)

        for name in ("busy", "bad", "ok"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        source = self.owner_home / rel
        source.parent.mkdir(parents=True)
        source.write_text("# host v1")
        outside = self.tmp / "outside.toml"
        outside.write_text("# outside")
        bad_target = self.layout.box_home("bad") / rel
        bad_target.parent.mkdir(parents=True)
        bad_target.symlink_to(outside)

        with config.box_lock(self.layout, "busy"):
            result = run_sync()
        self.assertEqual(result.returncode, 1)
        self.assertIn("ok: models.toml=copied", result.stdout)
        self.assertIn("busy: models.toml sync failed:", result.stderr)
        self.assertIn("busy with another operation", result.stderr)
        self.assertIn("bad: models.toml sync failed:", result.stderr)
        self.assertEqual((self.layout.box_home("ok") / rel).read_text(), "# host v1")
        self.assertEqual(outside.read_text(), "# outside")

        bad_target.unlink()
        retry = run_sync("busy", "bad")
        self.assertEqual(retry.returncode, 0, retry.stderr)
        self.assertIn("busy: models.toml=copied", retry.stdout)
        self.assertIn("bad: models.toml=copied", retry.stdout)
        self.assertNotIn("ok:", retry.stdout)

        source.write_text("# host v2")
        retained = run_sync("ok")
        self.assertEqual(retained.returncode, 0, retained.stderr)
        self.assertIn("ok: models.toml=retained", retained.stdout)
        self.assertEqual((self.layout.box_home("ok") / rel).read_text(), "# host v1")

        forced = run_sync("--force", "ok")
        self.assertEqual(forced.returncode, 0, forced.stderr)
        self.assertIn("ok: models.toml=copied", forced.stdout)
        self.assertEqual((self.layout.box_home("ok") / rel).read_text(), "# host v2")

        mixed = run_sync("ok", "missing")
        self.assertEqual(mixed.returncode, 1)
        self.assertIn("ok: models.toml=retained", mixed.stdout)
        self.assertIn("missing: models.toml sync failed:", mixed.stderr)
        self.assertEqual(run_sync("../bad").returncode, 1)
        self.assertEqual(run_sync("missing").returncode, 1)

    def test_sync_models_handles_string_name_permission_error_and_meta_write_failure(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.owner_home / rel
        source.parent.mkdir(parents=True)
        source.write_text("# host v1")

        for name in ("a", "b", "ab"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
            (self.layout.box_home(name) / rel).write_text(f"# {name} local")

        source.write_text("# host v2")
        # Single string must target that box name, never iterate characters or default to all.
        self.assertEqual(
            box.sync_models(self.layout, "ab", force=True, host_home=self.owner_home),
            [{"name": "ab", "status": "copied"}],
        )
        self.assertEqual((self.layout.box_home("ab") / rel).read_text(), "# host v2")
        self.assertEqual((self.layout.box_home("a") / rel).read_text(), "# a local")
        self.assertEqual((self.layout.box_home("b") / rel).read_text(), "# b local")

        with self.assertRaisesRegex(box.BoxError, "invalid box name"):
            box.sync_models(self.layout, "", force=True, host_home=self.owner_home)
        self.assertEqual((self.layout.box_home("a") / rel).read_text(), "# a local")
        self.assertEqual((self.layout.box_home("b") / rel).read_text(), "# b local")

        # An unreadable box directory must fail only that box regardless of target order,
        # even if Path.is_file()/Path.exists() swallow OSError (Python 3.14 behavior).
        def py314_false_on_oserror(orig):
            def wrapped(path):
                try:
                    return orig(path)
                except OSError:
                    return False
            return wrapped

        box_a_dir = self.layout.box_dir("a")
        box_a_mode = stat.S_IMODE(box_a_dir.stat().st_mode)
        box_a_dir.chmod(0o000)
        try:
            with (
                mock.patch.object(Path, "is_file", py314_false_on_oserror(Path.is_file)),
                mock.patch.object(Path, "is_dir", py314_false_on_oserror(Path.is_dir)),
                mock.patch.object(Path, "exists", py314_false_on_oserror(Path.exists)),
            ):
                for names, expected_order in (
                    ((), ["a", "ab", "b"]),
                    (("a", "b"), ["a", "b"]),
                    (("b", "a"), ["b", "a"]),
                    (("a",), ["a"]),
                ):
                    source.write_text(f"# host {expected_order}")
                    results = box.sync_models(self.layout, names, force=True, host_home=self.owner_home)
                    self.assertEqual([item["name"] for item in results], expected_order)
                    by_name = {item["name"]: item for item in results}
                    self.assertEqual(by_name["a"]["status"], "failed")
                    self.assertNotIn("does not exist", by_name["a"]["error"])
                    if "b" in by_name:
                        self.assertEqual(by_name["b"]["status"], "copied")
                        self.assertEqual((self.layout.box_home("b") / rel).read_text(), f"# host {expected_order}")
        finally:
            box_a_dir.chmod(box_a_mode)

        # If models.toml was already copied when saving box.json fails, report the copy clearly.
        source.write_text("# host v3")
        with mock.patch.object(
            box_lifecycle, "atomic_write_json", side_effect=PermissionError("box.json denied"),
        ):
            # Force models_result transition (retained -> copied) so box.json write runs.
            results = box.sync_models(self.layout, ("a",), host_home=self.owner_home)
            self.assertEqual(results[0]["status"], "failed")
            self.assertIn("models.toml=retained, but saving box.json failed", results[0]["error"])
            self.assertEqual((self.layout.box_home("a") / rel).read_text(), "# a local")

            meta = config.load_meta(self.layout, "a")
            meta["models_result"] = "retained"
            config.atomic_write_json(self.layout.box_meta("a"), meta)
            results = box.sync_models(self.layout, ("a",), force=True, host_home=self.owner_home)
            self.assertEqual(results[0]["status"], "failed")
            self.assertIn("models.toml was copied to box 'a'", results[0]["error"])
            self.assertIn("saving box.json failed", results[0]["error"])
            self.assertEqual((self.layout.box_home("a") / rel).read_text(), "# host v3")

    def test_dead_pid_and_runroot_migration_discard_only_outer_db(self):
        for name in ("dead", "moved"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
            keep = [self.layout.box_home(name) / "marker", self.layout.box_podman_dir(name) / "marker"]
            for marker in keep:
                marker.touch()
            db = self.layout.box_podman_root(name)
            runroot = self.layout.box_runtime(name) / "runroot"
            for action in ("start", "stop"):
                db.mkdir(parents=True, exist_ok=True)
                runroot.mkdir(parents=True, exist_ok=True)
                (db / "rm-error").touch()
                (runroot / "old").touch()
                if name == "dead":
                    self.podman_state.write_text(json.dumps({
                        config.container_name(name): {"status": "running", "pid": 99999999},
                    }))
                else:
                    old = self.tmp / "old/runroot"
                    (db / "inspect-error").write_text(
                        f'Error: database run root "{old}" does not match: database configuration mismatch'
                    )
                self.assertEqual(config.container_state(self.layout, name, podman_bin=self.fake_podman), "stopped")
                if action == "start":
                    self._minimal_start(name)
                    self.assertEqual(config.container_state(self.layout, name, podman_bin=self.fake_podman), "running")
                else:
                    box.stop_box(self.layout, name, podman_bin=self.fake_podman)
                    self.assertFalse(db.exists())
                    self.assertFalse(runroot.exists())
                self.assertFalse((db / "rm-error").exists())
                self.assertFalse((runroot / "old").exists())
                self.assertTrue(all(marker.is_file() for marker in keep))

    def test_unknown_inspect_failure_preserves_runtime(self):
        name = "uncertain"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start(name)
        db = self.layout.box_podman_root(name)
        rootfs = self.layout.box_runtime(name) / "rootfs"
        marker = rootfs / "marker"
        marker.touch()
        root = self.layout.gcroots_dir / f"box-{name}-guest"
        for error in ("database configuration mismatch", "database run root unavailable",
                      "database locked", "permission denied", "corrupt database"):
            (db / "inspect-error").write_text(error)
            for action in (box.start_box, box.stop_box):
                with self.subTest(error=error, action=action), self.assertRaises(box.BoxError):
                    action(self.layout, name, podman_bin=self.fake_podman)
                self.assertTrue(marker.exists())
                self.assertTrue(db.is_dir())
                self.assertTrue(root.is_symlink())
        self.assertNotIn('"rm"', self.podman_log.read_text())
        for output in ("NO SUCH CONTAINER", ""):
            result = subprocess.CompletedProcess([], 1, output, "")
            with mock.patch.object(subprocess, "run", return_value=result):
                if output:
                    self.assertEqual(config.container_state(self.layout, name, podman_bin=self.fake_podman), "absent")
                else:
                    with self.assertRaises(box.BoxError):
                        config.container_state(self.layout, name, podman_bin=self.fake_podman)
        pause_err = (
            f"Error: fatal error, invalid internal status, unable to create a new pause process: "
            f"open {self.layout.box_runtime(name) / 'runroot/overlay-containers/id/userdata/conmon.pid'}: "
            "no such file or directory"
        )
        with mock.patch.object(subprocess, "run", return_value=subprocess.CompletedProcess([], 125, "", pause_err)):
            # Live rootfs still present -> uncertain, must raise BoxError.
            with self.assertRaises(box.BoxError):
                config.container_state(self.layout, name, podman_bin=self.fake_podman)
            shutil.rmtree(rootfs)
            # Wiped tmpfs rootfs + missing runroot conmon.pid on cold boot -> stopped.
            self.assertEqual(config.container_state(self.layout, name, podman_bin=self.fake_podman), "stopped")

    def test_unknown_or_inconsistent_status_preserves_runtime(self):
        name = "uncertain"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start(name)
        marker = self.layout.box_runtime(name) / "rootfs/keep"
        marker.touch()
        for output in ("paused", "stopping", "unknown", "", "invalid output", f"running\t{os.getpid()}\t99999999"):
            for action in (box.start_box, box.stop_box):
                with self.subTest(output=output, action=action), mock.patch.object(
                    subprocess, "run", return_value=subprocess.CompletedProcess([], 0, output, "")
                ) as run, self.assertRaises(box.BoxError):
                    action(self.layout, name, podman_bin=self.fake_podman)
                run.assert_called_once()
                self.assertTrue(marker.is_file())
                self.assertTrue(self.layout.box_podman_root(name).is_dir())
                self.assertTrue((self.layout.gcroots_dir / f"box-{name}-guest").is_symlink())

    def test_absent_container_with_live_credentials_preserves_old_roots(self):
        name = "leftover"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        root = self.layout.gcroots_dir / f"box-{name}-guest"
        root.parent.mkdir(mode=0o700, parents=True)
        root.symlink_to(self.tmp / "previous")
        with mock.patch.object(box_lifecycle, "_stop_credentials_server", side_effect=box.BoxError("busy")), \
                mock.patch.object(box_lifecycle, "register_runtime_gc_root") as register, \
                self.assertRaisesRegex(box.BoxError, "busy"):
            self._minimal_start(name)
        register.assert_not_called()
        self.assertEqual(root.readlink(), self.tmp / "previous")

    def test_partial_helper_start_must_be_cleaned_before_releasing_roots(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text('[github_app]\napp_id = 1\nprivate_key = "/tmp/fake.pem"\n')
        for helper in ("credentials", "publish"):
            box.create_box(self.layout, helper, codex_auth_mode="login", host_home=self.owner_home)
            with self.subTest(helper=helper), \
                    mock.patch.object(box_lifecycle, f"_start_{helper}_server", side_effect=OSError("interrupted")), \
                    mock.patch.object(box_lifecycle, f"_stop_{helper}_server",
                                      side_effect=[None, box.BoxError("still running")]) as stop, \
                    self.assertRaisesRegex(OSError, "interrupted") as caught:
                box.start_box(self.layout, helper, github_credentials=helper == "credentials",
                              network=helper == "publish", nested_podman=False, gpu=False,
                              paseo=False, podman_bin=self.fake_podman,
                              nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter)
            self.assertEqual(stop.call_count, 2)
            self.assertIn("still running", caught.exception.__notes__[0])
            self.assertTrue((self.layout.gcroots_dir / f"box-{helper}-guest").is_symlink())
            self.assertEqual(config.container_state(self.layout, helper, podman_bin=self.fake_podman), "absent")

    def test_partial_podman_run_rechecks_state_and_retains_roots_on_cleanup_error(self):
        for name, current, removed in (
            ("gone", "absent", None), ("live", "running", True),
            ("failed", "stopped", False), ("unknown", box.BoxError("locked"), None),
        ):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
            with self.subTest(name=name), \
                    mock.patch.object(box_lifecycle, "container_state", side_effect=["absent", current]) as inspect, \
                    mock.patch.object(box_lifecycle.box_shared_paths, "run_container", side_effect=KeyboardInterrupt), \
                    mock.patch.object(box_lifecycle, "_remove_container", return_value=removed) as remove, \
                    self.assertRaises(KeyboardInterrupt) as caught:
                self._minimal_start(name)
            self.assertEqual(inspect.call_count, 2)
            if removed is None:
                remove.assert_not_called()
            else:
                self.assertEqual(remove.call_args.args[2], current)
            keep = name in ("failed", "unknown")
            self.assertEqual((self.layout.gcroots_dir / f"box-{name}-guest").is_symlink(), keep)
            if keep:
                self.assertIn("failed to remove container", caught.exception.__notes__[0])

    def test_rollback_continues_after_publish_and_container_errors(self):
        name = "rollback"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text('[github_app]\napp_id = 1\nprivate_key = "/tmp/fake.pem"\n')
        runtime = self.layout.box_runtime(name)
        marker = self.layout.box_run_dir(name) / config.NETWORK_READY_NAME
        original = box.BoxError("original failure")
        with mock.patch.object(box_lifecycle, "_start_credentials_server", return_value=runtime / "credentials"), \
                mock.patch.object(box_lifecycle, "_start_publish_server", return_value=runtime / "publish.sock"), \
                mock.patch.object(paseo, "wait_for_paseo_socket", side_effect=original), \
                mock.patch.object(box_lifecycle, "_stop_publish_server", side_effect=[None, OSError("publish")]), \
                mock.patch.object(box_lifecycle, "_remove_container", side_effect=box.BoxError("rm")) as remove, \
                mock.patch.object(box_lifecycle, "_stop_credentials_server", side_effect=[None, OSError("creds")]) as stop, \
                self.assertRaises(box.BoxError) as caught:
            box.start_box(self.layout, name, nested_podman=False, gpu=False, podman_bin=self.fake_podman,
                          nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter)
        self.assertIs(caught.exception, original)
        remove.assert_called_once()
        self.assertEqual(stop.call_args_list, [mock.call(self.layout, name)] * 2)
        self.assertEqual(len(original.__notes__), 3)
        for note, detail in zip(original.__notes__, ("publish", "rm", "creds")):
            self.assertIn(detail, note)
        self.assertFalse(marker.exists())
        self.assertTrue((self.layout.gcroots_dir / f"box-{name}-guest").is_symlink())

    def test_stale_helper_identity_never_signals_live_process(self):
        name = "identity"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        pid_path = self.layout.box_runtime(name) / "credentials.pid"
        with subprocess.Popen([sys.executable, "-c", "import time; time.sleep(30)"]) as child:
            try:
                box_lifecycle.record_helper(pid_path, child.pid)
                record = json.loads(pid_path.read_text())
                self.assertEqual(record["pid"], child.pid)
                self.assertTrue(box.box_status(self.layout, name, podman_bin=self.fake_podman)["github_credentials_running"])
                for invalid in (str(child.pid), "{", "{}", json.dumps(dict(record, boot_id="old")),
                                json.dumps(dict(record, starttime=record["starttime"] + 1))):
                    pid_path.write_text(invalid)
                    with mock.patch.object(os, "kill") as kill, \
                            mock.patch.object(box_lifecycle.signal, "pidfd_send_signal") as send:
                        box_lifecycle._stop_credentials_server(self.layout, name)
                        kill.assert_not_called()
                        send.assert_not_called()
                    self.assertFalse(pid_path.exists())
                    self.assertIsNone(child.poll())
                pid_path.write_text(str(child.pid))
                pub_pid = pid_path.with_name("publish.pid")
                pub_pid.write_text("{")
                status = box.box_status(self.layout, name, podman_bin=self.fake_podman)
                self.assertFalse(status["github_credentials_running"])
                self.assertFalse(status["publish_running"])
                box.list_boxes(self.layout, podman_bin=self.fake_podman)
                self.assertEqual(pid_path.read_text(), str(child.pid))
                self.assertEqual(pub_pid.read_text(), "{")
            finally:
                child.terminate()

    def test_pidfd_rechecks_identity_before_signaling(self):
        record = {"pid": os.getpid(), "starttime": 123, "boot_id": box_lifecycle.current_boot_id()}
        with mock.patch.object(os, "pidfd_open", return_value=55) as opened, \
                mock.patch.object(os, "close") as close, \
                mock.patch.object(box_lifecycle, "proc_starttime", return_value=456), \
                mock.patch.object(box_lifecycle.signal, "pidfd_send_signal") as send, \
                mock.patch.object(os, "kill") as kill:
            box_lifecycle._signal_helper(record, box_lifecycle.signal.SIGTERM)
            opened.assert_called_once_with(record["pid"], 0)
            send.assert_not_called()
            kill.assert_not_called()
            close.assert_called_once_with(55)

    def test_active_old_runtime_prevents_cleanup(self):
        name = "old"
        box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        db = self.layout.box_podman_root(name)
        db.mkdir(parents=True)
        old = self.tmp / "active/runroot"
        old.mkdir(parents=True)
        (old.parent / "rootfs").mkdir()
        (db / "inspect-error").write_text(f'database run root "{old}" does not match')
        for action in (config.container_state, box.start_box, box.stop_box):
            with self.assertRaisesRegex(box.BoxError, "active runtime"):
                action(self.layout, name, podman_bin=self.fake_podman)
        self.assertTrue((db / "inspect-error").exists())
        self.assertNotIn('"rm"', self.podman_log.read_text())

    def test_inspect_pid_and_conmon_validation(self):
        pid = os.getpid()

        def state(fields):
            result = subprocess.CompletedProcess([], 0, fields, "")
            with mock.patch.object(subprocess, "run", return_value=result):
                return config.container_state(self.layout, "test", podman_bin=self.fake_podman)

        self.assertEqual(state("running"), "running")
        for status in ("created", "configured", "exited", "stopped"):
            self.assertEqual(state(status), "stopped")
        for field in ("bad", "0", "", "99999999"):
            self.assertEqual(state(f"running\t{field}\t0"), "stopped")
        self.assertEqual(state(f"running\t{pid}\t99999999"), "stopped")
        self.assertEqual(state(f"running\t{pid}\t{pid}"), "stopped")
        with mock.patch.object(Path, "read_text", return_value="conmon"), \
                self.assertRaisesRegex(box.BoxError, "inconsistent container state"):
            state(f"running\t{pid}\t{pid}")
        (self.layout.box_runtime("test") / "rootfs").mkdir()
        for conmon in (pid, 99999999):  # Recycled by Python or no longer alive.
            with self.assertRaisesRegex(box.BoxError, "inconsistent container state"):
                state(f"running\t{pid}\t{conmon}")
        with mock.patch.object(Path, "read_text", return_value="conmon"):
            self.assertEqual(state(f"running\t{pid}\t{pid}"), "running")

    def test_generation_tracking_and_rollback(self):
        name = "drift"
        selected = self.tmp / "current"
        selected.symlink_to(self.guest_profile)
        box.create_box(self.layout, name, box_profile=selected, codex_auth_mode="login", host_home=self.owner_home)
        self.layout.host_profile.mkdir()
        guest_root = self.layout.gcroots_dir / "box-drift-guest"
        host_root = self.layout.gcroots_dir / "box-drift-host"
        with mock.patch.object(box_lifecycle, "podman_base_cmd", side_effect=box.BoxError("run failed")), \
                self.assertRaisesRegex(box.BoxError, "run failed"):
            self._minimal_start(name)
        self.assertFalse(guest_root.is_symlink())
        self.assertFalse(host_root.is_symlink())
        self._minimal_start(name)
        self.assertEqual(host_root.readlink(), self.layout.host_profile)
        self.assertEqual(guest_root.readlink(), self.guest_profile)
        selected.unlink()
        new = _make_fake_guest_profile(self.tmp / "generation-2")
        selected.symlink_to(new)
        status = box.box_status(self.layout, name, podman_bin=self.fake_podman)
        self.assertEqual(status["selected_box_profile"], str(new))
        self.assertEqual(status["running_box_profile"], str(self.guest_profile))
        self.assertEqual(status["paseo_socket"], str(self.layout.box_run_dir(name) / "paseo.sock"))
        for profile in (self.guest_profile, new):
            shutil.copy(profile / "bin/sh", profile / "bin/opencode")
        with mock.patch.object(box_lifecycle.agent_auth, "initialize_opencode", return_value="absent") as sync:
            box.sync_auth(self.layout, name, agents=("opencode",), host_home=self.owner_home,
                          podman_bin=self.fake_podman, refresh_paseo_daemon=False)
            self.assertEqual(sync.call_args.kwargs["opencode_bin"], self.guest_profile / "bin/opencode")
        guest_root.unlink()
        with self.assertRaisesRegex(box.BoxError, "running guest profile"):
            box.sync_auth(self.layout, name, agents=("opencode",), host_home=self.owner_home,
                          podman_bin=self.fake_podman, refresh_paseo_daemon=False)
        guest_root.symlink_to(self.guest_profile)
        failure = self.layout.box_podman_root(name) / "rm-error"
        failure.touch()
        with self.assertRaisesRegex(box.BoxError, "podman rm failed"):
            box.stop_box(self.layout, name, podman_bin=self.fake_podman)
        self.assertTrue(host_root.is_symlink() and guest_root.is_symlink())
        self.assertTrue((self.layout.box_runtime(name) / "rootfs").is_dir())
        self.assertTrue(failure.exists())
        failure.unlink()
        box.stop_box(self.layout, name, podman_bin=self.fake_podman)
        self.assertFalse(host_root.is_symlink())
        self.assertFalse(guest_root.is_symlink())
        selected.unlink()
        status = box.box_status(self.layout, name, podman_bin=self.fake_podman)
        self.assertIsNone(status["running_box_profile"])
        self.assertIsNone(status["selected_box_profile"])

    def test_opencode_in_hot_profiles_precedes_guest_on_create_and_sync(self):
        profiles = self.layout.profiles_dir
        self.assertEqual(self.layout.hot_profiles(), (
            ("box-harnesses", profiles / "box-harnesses"), ("lark-cli", profiles / "lark-cli"),
        ))
        for profile in (self.guest_profile, profiles / "box-harnesses", profiles / "lark-cli"):
            (profile / "bin").mkdir(parents=True, exist_ok=True)
            shutil.copy(self.guest_profile / "bin/sh", profile / "bin/opencode")
        with mock.patch.object(box_lifecycle.agent_auth, "initialize_opencode", return_value="absent") as init:
            box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
            self.assertEqual(init.call_args.kwargs["opencode_bin"], profiles / "box-harnesses/bin/opencode")
            self._minimal_start("dev")
            box.sync_auth(self.layout, "dev", agents=("opencode",), host_home=self.owner_home,
                          podman_bin=self.fake_podman, refresh_paseo_daemon=False)
            self.assertEqual(init.call_count, 2)
            self.assertEqual(init.call_args.kwargs["opencode_bin"], profiles / "box-harnesses/bin/opencode")

    def test_start_installs_opencode_wrapper_only_for_box_profiles(self):
        hot = self.layout.hot_profile("box-harnesses")
        host_bin = self.tmp / "host-bin"
        host_bin.mkdir()
        shutil.copy(self.guest_profile / "bin/sh", host_bin / "opencode")
        for name, profile in (("absent", None), ("hot", hot), ("guest", self.guest_profile)):
            with self.subTest(name=name), mock.patch.dict(os.environ, {"PATH": f"{host_bin}:{os.environ['PATH']}"}):
                if profile:
                    (profile / "bin").mkdir(parents=True, exist_ok=True)
                    shutil.copy(self.guest_profile / "bin/sh", profile / "bin/opencode")
                box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
                self._minimal_start(name)
                wrappers = self.layout.box_runtime(name) / "rootfs/etc/pylon/wrappers"
                path = [str(self.owner_home / ".local/bin"), str(self.layout.box_guix_profile(name) / "bin")]
                if profile:
                    source = Path(box_rootfs.__file__).with_name("opencode_wrapper.py")
                    self.assertEqual((wrappers / "opencode").read_bytes(), source.read_bytes())
                    path.append("/etc/pylon/wrappers")
                    (profile / "bin/opencode").unlink()
                else:
                    self.assertFalse(wrappers.exists())
                path.extend(["/run/box-profiles/box-harnesses/bin", "/run/box-profiles/lark-cli/bin",
                             str(self.guest_profile / "bin")])
                calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
                run = next(call for call in reversed(calls) if "run" in call)
                self.assertIn("PATH=" + ":".join(path), run)

    def test_sync_auth_skips_unmounted_hot_profile_on_running_legacy_box(self):
        selected = self.tmp / "selected"
        selected.symlink_to(self.guest_profile)
        hot = self.layout.hot_profile("box-harnesses")
        next_guest = _make_fake_guest_profile(self.tmp / "next")
        for profile in (self.guest_profile, next_guest, hot):
            (profile / "bin").mkdir(parents=True, exist_ok=True)
            shutil.copy(self.guest_profile / "bin/sh", profile / "bin/opencode")
        box.create_box(self.layout, "dev", box_profile=selected, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("dev")
        (self.layout.box_runtime("dev") / "rootfs/run/box-profiles").rmdir()
        selected.unlink()
        selected.symlink_to(next_guest)
        with mock.patch.object(box_lifecycle.agent_auth, "initialize_opencode", return_value="absent") as init:
            box.sync_auth(self.layout, "dev", agents=("opencode",), host_home=self.owner_home,
                          podman_bin=self.fake_podman, refresh_paseo_daemon=False)
            self.assertEqual(init.call_args.kwargs["opencode_bin"], self.guest_profile / "bin/opencode")

    def test_validate_box_name(self):
        for good in ("system-dev", "a0-b1", "a", "a" * 63):
            self.assertEqual(config.validate_box_name(good), good)
        for bad in ("", "Upper", "-lead", "trail-", "a--b", "has space", "a/b", "a_b", "a" * 64):
            with self.assertRaises(config.BoxError):
                config.validate_box_name(bad)

    def test_expand_owner_path_and_repo_spec(self):
        self.assertEqual(
            config.expand_owner_path("~/src/pylon", self.owner_home, require_under_home=True),
            self.owner_home / "src/pylon",
        )
        with self.assertRaises(config.BoxError):
            config.expand_owner_path("~bob/src", self.owner_home)
        with self.assertRaises(config.BoxError):
            config.expand_owner_path("relative/path", self.owner_home)
        with self.assertRaises(config.BoxError):
            config.expand_owner_path("/tmp/outside", self.owner_home, require_under_home=True)

        src, is_remote, tgt = config.parse_repo_spec("~/src/pylon", self.owner_home)
        self.assertFalse(is_remote)
        self.assertEqual(src, str(self.owner_home / "src/pylon"))
        self.assertEqual(tgt, self.owner_home / "src/pylon")

        src, is_remote, tgt = config.parse_repo_spec(
            "https://github.com/wenxin-wang/pylon.git=~/src/pylon", self.owner_home
        )
        self.assertTrue(is_remote)
        self.assertEqual(src, "https://github.com/wenxin-wang/pylon.git")
        self.assertEqual(tgt, self.owner_home / "src/pylon")

        with self.assertRaises(config.BoxError):
            config.parse_repo_spec("https://github.com/wenxin-wang/pylon.git", self.owner_home)

    def test_codex_seed_validation(self):
        default_seed = config.validate_codex_seed()
        self.assertIn('cli_auth_credentials_store = "file"', default_seed)
        self.assertIn("hooks = true", default_seed)

        bad_cfg = self.tmp / "bad.toml"
        bad_cfg.write_text('approval_policy = "never"\n', encoding="utf-8")
        with self.assertRaises(config.BoxError):
            config.validate_codex_seed(bad_cfg)

        bad_url = self.tmp / "bad-url.toml"
        bad_url.write_text('[model_providers.p]\nbase_url = "https://user:pass@example.com"\n', encoding="utf-8")
        with self.assertRaises(config.BoxError):
            config.validate_codex_seed(bad_url)

    def test_read_host_config(self):
        self.assertIsNone(config.read_host_config(self.layout.host_config, self.owner_home).github_app)
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[github_app]\napp_id = 42\nprivate_key = "~/keys/app.pem"\npermission_issue = "owner/policy"\n'
            '[paseo]\nhost = "unix:///tmp/host-paseo.sock"\n',
            encoding="utf-8",
        )
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertEqual(cfg.github_app.app_id, 42)
        self.assertEqual(cfg.github_app.private_key, self.owner_home / "keys/app.pem")
        self.assertEqual(cfg.github_app.permission_issue, "owner/policy")
        self.assertEqual(cfg.paseo.host, "unix:///tmp/host-paseo.sock")
        self.assertIsNone(cfg.paseo.home)
        self.assertIsNone(cfg.paseo.label_suffix)

        self.layout.host_config.write_text('[paseo]\nhome = "~/.paseo"\nlabel_suffix = "-lab"\n', encoding="utf-8")
        cfg = config.read_host_config(self.layout.host_config, self.owner_home)
        self.assertIsNone(cfg.paseo.host)
        self.assertEqual(cfg.paseo.home, self.owner_home / ".paseo")
        self.assertEqual(cfg.paseo.label_suffix, "-lab")

        for value in (42, " -lab", "bad\nname", "😀" * 97):
            with self.subTest(value=value):
                self.layout.host_config.write_text(
                    f'[paseo]\nhost = "localhost:6768"\nlabel_suffix = {json.dumps(value, ensure_ascii=False)}\n',
                    encoding="utf-8",
                )
                with self.assertRaisesRegex(config.BoxError, "label_suffix"):
                    config.read_host_config(self.layout.host_config, self.owner_home)

        for fields in ("", 'host = "unix:///tmp/host-paseo.sock"\nhome = "~/.paseo"\n'):
            with self.subTest(fields=fields):
                self.layout.host_config.write_text("[paseo]\n" + fields, encoding="utf-8")
                with self.assertRaisesRegex(config.BoxError, "exactly one of host or home"):
                    config.read_host_config(self.layout.host_config, self.owner_home)

        self.layout.host_config.write_text("unknown = 1\n", encoding="utf-8")
        with self.assertRaises(config.BoxError):
            config.read_host_config(self.layout.host_config, self.owner_home)

    def test_policy_sources_config(self):
        host = self.layout.host_config
        host.parent.mkdir(parents=True)

        def read(text):
            host.write_text(text)
            return config.resolve_policy_sources(config.read_host_config(host, self.owner_home))

        self.assertEqual(read(""), skills.normalize_sources(skills.SOURCES))
        self.assertEqual(read("[policy]\nsources = {}"), {})
        remote = "https://github.com/example/policy.git"
        other = "https://github.com/example/tools.git"
        policy = f'[policy.sources.base]\nrole = "policy"\nremote = "{remote}"\n'
        tools = f'[policy.sources.tools]\nrole = "skills"\nremote = "{other}"\n'
        self.assertEqual(read(policy + tools), {
            "base": skills.PolicySource("base", remote),
            "tools": skills.PolicySource("tools", other, "skills", "none", False),
        })
        self.assertEqual(read(tools + 'auth = "github_app"\nallow_hooks = true'), {
            "tools": skills.PolicySource("tools", other, "skills", "github_app", True),
        })
        for invalid in (
            "policy = 1", "[policy]", "[policy]\nsources = []", "[policy]\nsources.a = 1",
            "[policy]\nsources = {}\nother = true", policy + "unknown = true",
            policy.replace("base", "Bad"), policy.replace("policy.sources.base", 'policy.sources.".."'),
            policy.replace('role = "policy"', ""), policy.replace('"policy"', '"other"'),
            policy.replace(f'remote = "{remote}"', ""), policy.replace(remote, "file:///repo"),
            policy.replace(remote, "https://github.com/example/repo"), policy + "allow_hooks = 1",
            policy + 'auth = "gh"', policy + tools.replace('"skills"', '"policy"'),
            policy + tools.replace(other, "https://github.com/Example/POLICY.git"),
        ):
            with self.subTest(invalid=invalid), self.assertRaises(box.BoxError):
                read(invalid)

        with self.assertRaisesRegex(box.BoxError, "source name 'host-local' is reserved"):
            read(tools.replace("sources.tools", "sources.host-local"))

    def test_missing_checkout_blocks_partial_snapshot_and_start(self):
        host = self.layout.host_config
        host.parent.mkdir(parents=True)
        host.write_text('[policy.sources.base]\nrole = "policy"\nremote = "https://github.com/example/base.git"\n'
                        '[policy.sources.tools]\nrole = "skills"\nremote = "https://github.com/example/tools.git"\n')
        for name in ("base", "tools"):
            _make_git_repo(self.layout.sources_root / name, remote=f"https://github.com/example/{name}.git")
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        current = self.layout.policy_snapshot_dir / "current"
        previous = current.readlink()
        for name in ("base", "tools"):
            checkout = self.layout.sources_root / name
            moved = checkout.rename(self.tmp / name)
            with self.subTest(missing=name):
                with self.assertRaisesRegex(box.BoxError, f"{name}.*pylon skills update"):
                    snapshot.sync_agent_policy_snapshot(self.layout)
                with self.assertRaisesRegex(box.BoxError, f"{name}.*pylon skills update"):
                    self._minimal_start("dev")
                self.assertEqual(current.readlink(), previous)
            moved.rename(checkout)

    def test_snapshot_switches_sources_and_hooks_without_changing_commits(self):
        host = self.layout.host_config
        host.parent.mkdir(parents=True)
        old = self.layout.sources_root / skills.POLICY
        _make_git_repo(old, remote=skills.SOURCES[skills.POLICY])
        (old / "preferences.md").write_text("preferences")
        (old / "skills/old").mkdir(parents=True)
        (old / "skills/old/SKILL.md").touch()
        _run_git(old, "add", ".")
        _run_git(old, "commit", "-m", "old policy")
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        home = self.layout.box_home("dev")
        local = home / ".agents/skills/local"
        local.mkdir()
        pref = home / ".codex/AGENTS.md"
        self.assertTrue(pref.is_symlink())
        replaced = home / ".claude/CLAUDE.md"
        replaced.unlink()
        replaced.write_text("local")
        current = self.layout.policy_snapshot_dir / "current"
        previous = current.readlink()
        remote = "https://github.com/example/tools.git"
        tools = f'[policy.sources.tools]\nrole = "skills"\nremote = "{remote}"\n'
        host.write_text(tools)
        self.assertIsNone(snapshot.sync_agent_policy_snapshot(self.layout))
        self.assertEqual(current.readlink(), previous)
        repo = self.layout.sources_root / "tools"
        _make_git_repo(repo, remote=remote)
        skill = repo / "skills/session-notes"
        (skill / "scripts").mkdir(parents=True)
        for path in ("SKILL.md", "scripts/pylon-codex.py", snapshot.OPENCODE_PLUGIN,
                     "antigravity-hooks.json", "scripts/helper.py"):
            (skill / path).touch()
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "adapters")
        interpreter = self.layout.box_runtime("dev") / "rootfs/usr/bin/python3"
        interpreter.parent.mkdir(parents=True, exist_ok=True)
        interpreter.symlink_to(sys.executable)
        host.write_text(tools + "allow_hooks = true\n")
        box.sync_policy(self.layout)
        self.assertFalse(pref.is_symlink())
        self.assertFalse((home / ".agents/skills/old").is_symlink())
        hooks = [home / snapshot.ANTIGRAVITY_SLOT, home / (snapshot.OPENCODE_SLOT + "session-notes.js")]
        self.assertTrue(all(path.is_symlink() for path in hooks))
        self.assertTrue(box_rootfs.codex_hooks(current)["hooks"])
        previous = current.readlink()
        host.write_text(tools)
        box.sync_policy(self.layout)
        self.assertNotEqual(current.readlink(), previous)
        self.assertFalse(box_rootfs.codex_hooks(current)["hooks"])
        self.assertTrue((current / "skills/session-notes/scripts/helper.py").is_file())
        self.assertFalse(any(path.is_symlink() for path in hooks))
        link = home / ".agents/skills/session-notes"
        self.assertTrue(link.is_symlink())
        host.write_text("[policy]\nsources = {}\n")
        box.sync_policy(self.layout)
        self.assertEqual(snapshot.sync_agent_policy_snapshot(self.layout), ((), False, ()))
        self.assertEqual(list((current / "skills").iterdir()), [])
        self.assertFalse((current / "preferences.md").exists())
        self.assertFalse(link.is_symlink())
        self.assertTrue(local.is_dir())
        self.assertEqual(replaced.read_text(), "local")

    def test_snapshot_rejects_policy_in_skills_source(self):
        repo = self.layout.sources_root / "tools"
        remote = "https://github.com/example/tools.git"
        _make_git_repo(repo, remote=remote)
        source = skills.PolicySource("tools", remote, "skills", "none", False)
        for path in ("boxes", "preferences.md"):
            (repo / path).touch()
            _run_git(repo, "add", "-A")
            _run_git(repo, "commit", "-m", path)
            with self.assertRaisesRegex(box.BoxError, "skills source"):
                snapshot.sync_agent_policy_snapshot(self.layout, sources={"tools": source})
            (repo / path).unlink()

    def test_host_roles_update_without_changing_global_policy(self):
        host = self.layout.host_config
        host.parent.mkdir(parents=True)
        host.write_text(
            '[paseo]\nhome = "~/.paseo"\nlabel_suffix = "-private"\n'
            '[boxes]\nautostart = ["dev"]\n[boxes.roles]\n'
            "dev = '开发 \"工具\" 🧰 C:\\src'\nsystem-dev = \"检查日志\"\n",
            encoding="utf-8",
        )
        published = self.layout.policy_snapshot_dir / "box-roles.toml"
        # The host can supply roles even before the first global policy update.
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.assertEqual(tomllib.loads(published.read_text(encoding="utf-8")), {
            "boxes": {"roles": {"dev": r'开发 "工具" 🧰 C:\src', "system-dev": "检查日志"}},
        })
        _make_git_repo(self.layout.sources_root / skills.POLICY, remote=skills.SOURCES[skills.POLICY])
        box.sync_policy(self.layout)
        current = self.layout.policy_snapshot_dir / "current"
        generation = current.readlink()
        host.write_text('[boxes.roles]\ndev = "New role"\n')
        box.sync_policy(self.layout, ["dev"])
        self.assertEqual(tomllib.loads(published.read_text()), {"boxes": {"roles": {"dev": "New role"}}})
        self.assertEqual(current.readlink(), generation)
        self.assertFalse((current / published.name).exists())
        host.write_text('[boxes]\nautostart = ["dev"]\n')
        box.sync_policy(self.layout)
        self.assertFalse(published.exists())

    def test_invalid_host_roles_leave_last_published_file_intact(self):
        host = self.layout.host_config
        host.parent.mkdir(parents=True)
        host.write_text('[boxes.roles]\ndev = "Tools"\n')
        snapshot.sync_agent_policy_snapshot(self.layout)
        published = self.layout.policy_snapshot_dir / "box-roles.toml"
        before = published.read_bytes()
        for roles in ('roles = []', 'roles."bad.name" = "X"', 'roles.dev = 3',
                      'roles.dev = "  "', 'roles.dev = "one\\ntwo"', 'roles.dev.extra = "X"'):
            with self.subTest(roles=roles):
                host.write_text(f"[boxes]\n{roles}\n")
                with self.assertRaises(box.BoxError):
                    snapshot.sync_agent_policy_snapshot(self.layout)
                self.assertEqual(published.read_bytes(), before)

    def test_policy_snapshot_does_not_fall_back_to_login_git(self):
        _make_git_repo(self.layout.sources_root / skills.POLICY)
        self.layout.host_profile.mkdir()
        with self.assertRaisesRegex(box.BoxError, "required tool 'git'"):
            snapshot.sync_agent_policy_snapshot(self.layout)

    def test_start_waits_for_source_update_before_reading_policy(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        _assert_waits_for_policy_update(self, lambda: self._minimal_start("dev"))

    def test_create_waits_for_source_update_before_reading_policy(self):
        _assert_waits_for_policy_update(self, lambda: box.create_box(
            self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home,
        ))

    def test_hot_profile_wins_on_create_and_tracks_generation_without_relinking(self):
        _add_bundled_skill(self.guest_profile)
        hot = self.layout.hot_profile("lark-cli")
        for generation in ("one", "two"):
            _add_bundled_skill(self.tmp / generation)
        hot.symlink_to(self.tmp / "one")
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        home = self.layout.box_home("dev")
        expected = "/run/box-profiles/lark-cli/share/lark-cli/skills/lark-doc"
        targets = {f"{root}/skills/lark-doc": expected for root in (".agents", ".claude", ".qoder")}
        self.assertEqual(meta["managed_guest_skill_links"], targets)
        self._minimal_start("dev")
        before = {rel: (home / rel).lstat() for rel in targets}
        hot.unlink()
        hot.symlink_to(self.tmp / "two")
        status = box.box_status(self.layout, "dev", podman_bin=self.fake_podman)
        self.assertEqual(status["hot_profiles"], {"lark-cli": str(self.tmp / "two"), "box-harnesses": None})
        self.assertEqual(status["local_skill_overrides"], [])
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text("[policy]\nsources = {}\n")
        with mock.patch.object(box_lifecycle, "atomic_write_json") as write:
            self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
            write.assert_not_called()
        for rel in targets:
            self.assertEqual(os.readlink(home / rel), expected)
            self.assertTrue(os.path.samestat(before[rel], (home / rel).lstat()))

    def test_hot_profile_sync_respects_old_mount_and_pinned_guest_skills(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text("[policy]\nsources = {}\n")
        old = _add_bundled_skill(self.guest_profile)
        pinned = _add_bundled_skill(self.guest_profile, "legacy")
        for name in ("old", "live", "idle"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("live")
        old_root = self.layout.box_runtime("old") / "rootfs"
        old_root.mkdir(parents=True, exist_ok=True)
        hot = self.layout.hot_profile("lark-cli")
        _add_bundled_skill(hot)
        _add_bundled_skill(hot, "new")
        prior = config.load_meta(self.layout, "old")
        self.assertEqual([item["status"] for item in box.sync_policy(self.layout)], ["synced"] * 3)
        self.assertEqual(config.load_meta(self.layout, "old"), prior)
        old_home = self.layout.box_home("old")
        self.assertEqual((old_home / ".agents/skills/lark-doc").readlink(), old)
        self.assertFalse((old_home / ".agents/skills/new").is_symlink())
        for name in ("live", "idle"):
            root = self.layout.box_home(name) / ".agents/skills"
            for skill in ("lark-doc", "new"):
                self.assertEqual((root / skill).readlink(),
                                 config.PROFILES_MOUNT / "lark-cli/share/lark-cli/skills" / skill)
            self.assertEqual((root / "legacy").readlink(), pinned)
        shutil.rmtree(hot)
        self.assertTrue(all(row["status"] == "synced" for row in box.sync_policy(self.layout)))
        for name in ("live", "idle"):
            root = self.layout.box_home(name) / ".agents/skills"
            self.assertEqual((root / "lark-doc").readlink(), old)
            self.assertFalse((root / "new").is_symlink())
            self.assertEqual((root / "legacy").readlink(), pinned)
            self.assertEqual(len(config.load_meta(self.layout, name)["managed_guest_skill_links"]), 6)
        self._minimal_start("idle")
        self.assertEqual((self.layout.box_home("idle") / ".agents/skills/lark-doc").readlink(), old)

    def _start_pre_upgrade_box(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text("[policy]\nsources = {}\n")
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("dev")
        (self.layout.box_runtime("dev") / "rootfs/run/box-profiles").rmdir()
        meta = config.load_meta(self.layout, "dev")
        del meta["profiles_mount"]
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        return replace(self.layout, runtime_root=self.tmp / "other-runtime/boxes")

    def test_cross_runtime_sync_preserves_legacy_skills_until_restart(self):
        _add_bundled_skill(self.guest_profile)
        other = self._start_pre_upgrade_box()
        home = self.layout.box_home("dev")
        meta = config.load_meta(self.layout, "dev")
        # The selected guest has moved on, but the running box still uses the old store links.
        meta["box_profile"] = str(_make_fake_guest_profile(self.tmp / "next"))
        old = "/gnu/store/old-box-guest/share/lark-cli/skills/lark-doc"
        links = {f"{root}/skills/lark-doc": old for root in snapshot.SKILL_ROOTS}
        for rel in links:
            (home / rel).unlink()
            (home / rel).symlink_to(old)
        meta["managed_guest_skill_links"] = links
        config.atomic_write_json(self.layout.box_meta("dev"), meta)

        def check_pinned_links():
            self.assertEqual(box.sync_policy(other)[0]["status"], "synced")
            current = config.load_meta(other, "dev")
            self.assertNotIn("profiles_mount", current)
            self.assertEqual(current["managed_guest_skill_links"], links)
            self.assertEqual({rel: os.readlink(home / rel) for rel in links}, links)
            self.assertEqual(snapshot.detect_local_overrides(other, "dev", current), [])

        check_pinned_links()
        hot = self.layout.hot_profile("lark-cli")
        _add_bundled_skill(hot)
        _add_bundled_skill(hot, "new")
        (home / ".agents/skills/new").mkdir()
        check_pinned_links()

        box.stop_box(self.layout, "dev", podman_bin=self.fake_podman)
        self._minimal_start("dev")
        current = config.load_meta(other, "dev")
        self.assertIs(current["profiles_mount"], True)
        for rel in links:
            self.assertEqual(os.readlink(home / rel), "/run/box-profiles/lark-cli/share/lark-cli/skills/lark-doc")
        self.assertEqual(snapshot.detect_local_overrides(other, "dev", current), [".agents/skills/new"])

    def test_cross_runtime_sync_auth_skips_hot_profile_until_restart(self):
        other = self._start_pre_upgrade_box()
        hot = self.layout.hot_profile("box-harnesses")
        (hot / "bin").mkdir(parents=True)
        for profile in (self.guest_profile, hot):
            shutil.copy(self.guest_profile / "bin/sh", profile / "bin/opencode")

        def sync_opencode():
            with mock.patch.object(box_lifecycle.agent_auth, "initialize_opencode", return_value="absent") as init:
                box.sync_auth(other, "dev", agents=("opencode",), host_home=self.owner_home,
                              podman_bin=self.fake_podman, refresh_paseo_daemon=False)
                return init.call_args.kwargs["opencode_bin"]

        self.assertEqual(sync_opencode(), self.guest_profile / "bin/opencode")
        self.assertNotIn("profiles_mount", config.load_meta(other, "dev"))
        box.stop_box(self.layout, "dev", podman_bin=self.fake_podman)
        self._minimal_start("dev")
        self.assertEqual(sync_opencode(), hot / "bin/opencode")

    def test_profiles_mount_requires_a_boolean_when_present(self):
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.assertIs(config.load_meta(self.layout, "dev")["profiles_mount"], True)
        meta["profiles_mount"] = False
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        self.assertIs(config.load_meta(self.layout, "dev")["profiles_mount"], False)
        for invalid in (0, 1, "true", None):
            with self.subTest(invalid=invalid):
                config.atomic_write_json(self.layout.box_meta("dev"), {**meta, "profiles_mount": invalid})
                with self.assertRaisesRegex(box.BoxError, "profiles_mount"):
                    config.load_meta(self.layout, "dev")

    def test_sync_detects_guest_collision_after_all_three_slots_are_released(self):
        _add_bundled_skill(self.guest_profile)
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("dev")
        (self.layout.box_runtime("dev") / "rootfs/run/box-profiles").rmdir()
        home = self.layout.box_home("dev")
        paths = [f"{root}/skills/lark-doc" for root in snapshot.SKILL_ROOTS]
        for rel in paths:
            (home / rel).unlink()
            (home / rel).mkdir()
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], paths)
        self.assertEqual(config.load_meta(self.layout, "dev")["managed_guest_skill_links"], {})

        _add_bundled_skill(repo, subdir="skills")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "conflict with active guest")
        result, = box.sync_policy(self.layout)
        self.assertEqual(result["status"], "failed")
        self.assertIn("duplicate skill 'lark-doc' in agent-policy and guest profile", result["error"])
        self.assertTrue(all((home / rel).is_dir() for rel in paths))

    def test_running_guest_fallback_releases_restores_and_checks_parents(self):
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text("[policy]\nsources = {}\n")
        selected = self.tmp / "selected"
        selected.symlink_to(self.guest_profile)
        guest = _add_bundled_skill(self.guest_profile)
        hot = self.layout.hot_profile("lark-cli")
        _add_bundled_skill(hot)
        box.create_box(self.layout, "dev", box_profile=selected, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("dev")
        selected.unlink()
        selected.symlink_to(_make_fake_guest_profile(self.tmp / "next"))
        rel = ".agents/skills/lark-doc"
        link = self.layout.box_home("dev") / rel
        self.assertTrue(link.readlink().is_relative_to(config.PROFILES_MOUNT))
        shutil.rmtree(hot)
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
        self.assertEqual(link.readlink(), guest)
        link.unlink()
        link.write_text("local")
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [rel])
        self.assertEqual(link.read_text(), "local")
        meta = config.load_meta(self.layout, "dev")
        self.assertNotIn(rel, meta["managed_guest_skill_links"])
        self.assertEqual(snapshot.detect_local_overrides(self.layout, "dev", meta), [rel])
        link.unlink()
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
        self.assertEqual(link.readlink(), guest)
        self.assertEqual(config.load_meta(self.layout, "dev")["managed_guest_skill_links"][rel], str(guest))

        link.unlink()
        link.parent.rmdir()
        outside = self.tmp / "outside"
        outside.mkdir()
        link.parent.symlink_to(outside)
        self.assertIn("not a real directory", box.sync_policy(self.layout)[0]["error"])
        self.assertEqual(list(outside.iterdir()), [])

    def test_list_boxes_skips_unsafe_override_scan_but_status_remains_strict(self):
        _add_bundled_skill(self.guest_profile)
        for name in ("bad", "good"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        parent = self.layout.box_home("bad") / ".agents/skills"
        outside = self.tmp / "outside"
        parent.rename(outside)
        parent.symlink_to(outside)
        rows = box.list_boxes(self.layout, podman_bin=self.fake_podman)
        self.assertEqual([row["name"] for row in rows], ["bad", "good"])
        self.assertTrue(all(row["local_skill_overrides"] is None for row in rows))
        with self.assertRaisesRegex(box.BoxError, "not a real directory"):
            box.box_status(self.layout, "bad", podman_bin=self.fake_podman)
        self.assertEqual(box.box_status(self.layout, "good", podman_bin=self.fake_podman)["local_skill_overrides"], [])

    def test_duplicate_host_skills_fail_even_with_local_overrides(self):
        home = self.tmp / "box-home"
        local = home / ".agents/skills/lark-doc"
        local.mkdir(parents=True)
        first = self.layout.hot_profile("box-harnesses")
        second = self.layout.hot_profile("lark-cli")
        _add_bundled_skill(first)

        def sync(names=()):
            return snapshot.sync_box_policy_links(
                home, [], names, False, hot_profiles=self.layout.hot_profiles(), guest_profile=self.guest_profile,
            )

        with self.assertRaisesRegex(box.BoxError, "duplicate skill.*agent-policy"):
            sync(["lark-doc"])
        _add_bundled_skill(second)
        with self.assertRaisesRegex(box.BoxError, "duplicate skill.*hot"):
            sync()
        shutil.rmtree(second)
        _add_bundled_skill(first, subdir="other")
        with mock.patch.object(snapshot, "BUNDLED_SKILL_DIRS", (*snapshot.BUNDLED_SKILL_DIRS, "other")):
            with self.assertRaisesRegex(box.BoxError, "duplicate skill.*hot"):
                sync()
        self.assertTrue(local.is_dir())
        self.assertFalse((home / ".claude").exists())

        sources = {}
        for name in ("first", "second"):
            remote = f"https://github.com/example/{name}.git"
            sources[name] = skills.PolicySource(name, remote, "skills", "none", False)
            repo = self.layout.sources_root / name
            _make_git_repo(repo, remote=remote)
            _add_bundled_skill(repo, subdir="skills")
            _run_git(repo, "add", ".")
            _run_git(repo, "commit", "-m", "same skill")
        with self.assertRaisesRegex(box.BoxError, "duplicate global skill"):
            snapshot.sync_agent_policy_snapshot(self.layout, sources=sources)
        self.assertFalse((self.layout.policy_snapshot_dir / "current").is_symlink())

    def test_sync_policy_live_and_stopped_boxes(self):
        bundled = self.guest_profile / "share/lark-cli/skills/lark-doc"
        bundled.mkdir(parents=True)
        (bundled / "SKILL.md").touch()
        selected = self.tmp / "selected"
        selected.symlink_to(self.guest_profile)
        for name in ("live", "idle"):
            box.create_box(self.layout, name, box_profile=selected, codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("live")
        calls = self.podman_log.read_text()
        self.assertIn(f"source={self.layout.policy_snapshot_dir},destination={config.POLICY_MOUNT},readonly=true",
                      calls)
        # Simulate switching the profile symlink while the running box stays pinned.
        selected.unlink()
        selected.symlink_to(_make_fake_guest_profile(self.tmp / "new-profile"))
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "preferences.md").write_text("first")
        skill = repo / "skills/example"
        skill.mkdir(parents=True)
        (skill / "SKILL.md").write_text("example")
        (skill / "scripts").mkdir()
        (skill / snapshot.OPENCODE_PLUGIN).write_text("export default {}")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "add policy")

        with mock.patch.object(snapshot, "sync_agent_policy_snapshot",
                               wraps=snapshot.sync_agent_policy_snapshot) as build:
            self.assertEqual(box.sync_policy(self.layout), [
                {"name": "idle", "status": "synced", "overrides": []},
                {"name": "live", "status": "synced", "overrides": []},
            ])
            build.assert_called_once()
        current = self.layout.policy_snapshot_dir / "current"
        first = current.readlink()
        self.assertEqual((current / "preferences.md").read_text(), "first")
        live = self.layout.box_home("live")
        idle = self.layout.box_home("idle")
        plugin = ".config/opencode/plugins/pylon-example.js"
        self.assertTrue((live / plugin).is_symlink())
        self.assertTrue((idle / plugin).is_symlink())
        self.assertEqual(config.load_meta(self.layout, "live")["managed_hook_links"], [plugin])
        self.assertEqual((live / ".agents/skills/lark-doc").readlink(), bundled)
        self.assertFalse((idle / ".agents/skills/lark-doc").is_symlink())
        for home in (live, idle):
            self.assertTrue((home / ".codex/AGENTS.md").is_symlink())
            for root in (".agents", ".claude", ".qoder"):
                self.assertEqual((home / root / "skills/example").readlink(),
                                 config.POLICY_MOUNT / "current/skills/example")
        (repo / "preferences.md").write_text("second")
        shutil.rmtree(skill)
        _run_git(repo, "commit", "-am", "remove skill")
        box.sync_policy(self.layout, ["live"])
        self.assertNotEqual(current.readlink(), first)
        self.assertEqual((current / "preferences.md").read_text(), "second")
        self.assertFalse((live / plugin).is_symlink())
        self.assertFalse((live / ".agents/skills/example").is_symlink())
        self.assertTrue((idle / ".agents/skills/example").is_symlink())
        meta = config.load_meta(self.layout, "live")
        self.assertEqual(meta["managed_policy_links"], sorted(snapshot.PREFERENCE_LINKS))
        self.assertEqual(meta["managed_guest_skill_links"][".agents/skills/lark-doc"], str(bundled))
        with mock.patch.object(box_lifecycle, "atomic_write_json") as write:
            box.sync_policy(self.layout, ["live"])
            write.assert_not_called()
        self.assertEqual(self.podman_log.read_text(), calls)

        # Reserve the bundled name even if its links are missing from HOME.
        for root in (".agents", ".claude", ".qoder"):
            (live / root / "skills/lark-doc").unlink()
        duplicate = repo / "skills/lark-doc"
        duplicate.mkdir()
        (duplicate / "SKILL.md").touch()
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "duplicate skill")
        self.assertIn("duplicate skill", box.sync_policy(self.layout, ["live"])[0]["error"])
        self.assertEqual(config.load_meta(self.layout, "live"), meta)

    def test_snapshot_reads_only_committed_files(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / ".gitignore").write_text("preferences.md\nskills/local/\n*.private\n")
        skill = repo / "skills/demo"
        skill.mkdir(parents=True)
        (skill / "SKILL.md").write_text("approved")
        script = skill / "run"
        script.write_bytes(b"\x00\xff")
        script.chmod(0o755)
        (skill / "alias").symlink_to("run")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "tracked files")
        (repo / "preferences.md").touch()
        (skill / "ignored.private").touch()
        (repo / "skills/local").mkdir()
        (repo / "skills/local/SKILL.md").touch()
        self.assertEqual(snapshot.sync_agent_policy_snapshot(self.layout), (["demo"], False, []))
        current = self.layout.policy_snapshot_dir / "current"
        self.assertFalse((current / "preferences.md").exists())
        self.assertFalse((current / "skills/local").exists())
        self.assertFalse((current / "skills/demo/ignored.private").exists())
        self.assertEqual((current / "skills/demo/alias").read_bytes(), script.read_bytes())
        self.assertTrue(os.access(current / "skills/demo/run", os.X_OK))

    def test_policy_does_not_adopt_matching_local_links(self):
        home = self.tmp / "home"
        pref = home / ".codex/AGENTS.md"
        pref.parent.mkdir()
        pref.symlink_to(config.POLICY_MOUNT / "current/preferences.md")
        with self.assertRaisesRegex(box.BoxError, "unregistered policy"):
            snapshot.sync_box_policy_links(home, [], ["demo"], True)
        self.assertFalse((home / ".claude/CLAUDE.md").is_symlink())
        pref.unlink()

        rel = ".agents/skills/demo"
        local = home / rel
        local.parent.mkdir(parents=True)
        local.symlink_to(config.POLICY_MOUNT / "current/skills/demo")
        managed, _, overrides = snapshot.sync_box_policy_links(home, [], ["demo"], True)
        self.assertEqual(overrides, [rel])
        self.assertNotIn(rel, managed)
        snapshot.sync_box_policy_links(home, managed, [], False)
        self.assertTrue(local.is_symlink())

    def test_status_and_sync_report_overrides_before_and_after_metadata_release(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        skill = _add_bundled_skill(repo, "demo", "skills")
        (skill / "scripts").mkdir()
        (skill / snapshot.OPENCODE_PLUGIN).touch()
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "demo")
        hot = self.layout.hot_profile("lark-cli")
        _add_bundled_skill(hot)
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("dev")
        home = self.layout.box_home("dev")
        plugin = snapshot.OPENCODE_SLOT + "demo.js"
        lark = ".claude/skills/lark-doc"
        paths = sorted([f"{root}/skills/demo" for root in snapshot.SKILL_ROOTS] + [plugin, lark])
        for rel in paths:
            slot = home / rel
            slot.unlink()
            if rel == plugin:
                slot.write_text("local")
            elif rel == lark:
                slot.symlink_to("box-profile")
            else:
                slot.mkdir()
        (home / ".agents/skills/unrelated").mkdir()

        def status():
            return box.box_status(self.layout, "dev", podman_bin=self.fake_podman)["local_skill_overrides"]

        before = config.load_meta(self.layout, "dev")
        self.assertEqual(status(), paths)
        self.assertEqual(config.load_meta(self.layout, "dev"), before)
        for _ in range(2):
            self.assertEqual(box.sync_policy(self.layout), [{"name": "dev", "status": "synced", "overrides": paths}])
            updated = config.load_meta(self.layout, "dev")
            self.assertEqual(snapshot.managed_links(updated), [])
            self.assertNotIn(lark, updated["managed_guest_skill_links"])
            self.assertEqual(status(), paths)
            self.assertEqual((home / lark).readlink(), Path("box-profile"))
            self.assertEqual((home / plugin).read_text(), "local")

        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        output = io.StringIO()
        with mock.patch.object(config.Layout, "default", return_value=self.layout), \
                mock.patch.object(sys, "argv", [str(entry), "box", "status", "dev"]), \
                mock.patch.object(sys, "stdout", output), \
                mock.patch.object(box_lifecycle, "container_state", return_value="stopped"):
            self.assertEqual(runpy.run_path(str(entry))["main"](), 0)
        self.assertIn("hot_profile[box-harnesses]: absent", output.getvalue())
        self.assertIn(f"hot_profile[lark-cli]: {hot}", output.getvalue())
        self.assertIn(f"local_overrides: demo, lark-doc (.claude), {plugin}", output.getvalue())
        self.assertNotIn("box-profile\n", output.getvalue())

        for rel in paths:
            slot = home / rel
            if rel in (plugin, lark):
                slot.unlink()
            else:
                slot.rmdir()
        self.assertEqual(status(), [])
        self.assertTrue(all(not os.path.lexists(home / rel) for rel in paths))
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
        restored = config.load_meta(self.layout, "dev")
        self.assertEqual(snapshot.managed_links(restored), snapshot.managed_links(meta))
        self.assertEqual(restored["managed_guest_skill_links"], meta["managed_guest_skill_links"])
        self.assertTrue(all((home / rel).is_symlink() for rel in paths))

    def _legacy_hook_box(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        hooks = {
            snapshot.OPENCODE_SLOT + "demo.js": "demo/scripts/pylon-opencode.js",
            snapshot.ANTIGRAVITY_SLOT: "session-notes/antigravity-hooks.json",
        }
        for script in hooks.values():
            _add_bundled_skill(repo, script.split("/")[0], "skills")
            path = repo / "skills" / script
            path.parent.mkdir(exist_ok=True)
            path.touch()
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "hook adapters")
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.assertEqual(meta.pop("hook_links_format"), 2)
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        home = self.layout.box_home("dev")
        for rel, script in hooks.items():
            link = home / rel
            link.unlink()
            link.symlink_to(config.POLICY_MOUNT / "current/skills" / script)
        return home, hooks

    def test_sync_migrates_legacy_hooks_once_then_yields_to_absolute_links(self):
        home, hooks = self._legacy_hook_box()
        self.assertEqual(box.box_status(self.layout, "dev", podman_bin=self.fake_podman)["local_skill_overrides"], [])
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
        meta = config.load_meta(self.layout, "dev")
        self.assertEqual(meta["hook_links_format"], 2)
        self.assertEqual(meta["managed_hook_links"], sorted(hooks))
        for rel, script in hooks.items():
            link = home / rel
            prefix = "../../" if rel == snapshot.ANTIGRAVITY_SLOT else "../../../"
            self.assertEqual(os.readlink(link), prefix + ".agents/skills/" + script)
            link.unlink()
            link.symlink_to(config.POLICY_MOUNT / "current/skills" / script)

        for _ in range(2):
            self.assertEqual(snapshot.detect_local_overrides(self.layout, "dev", meta), sorted(hooks))
            self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], sorted(hooks))
            meta = config.load_meta(self.layout, "dev")
            self.assertEqual(meta["managed_hook_links"], [])
            for rel, script in hooks.items():
                self.assertEqual((home / rel).readlink(), config.POLICY_MOUNT / "current/skills" / script)

    def test_old_rootfs_defers_hook_migration_without_losing_ownership(self):
        home, hooks = self._legacy_hook_box()
        meta = config.load_meta(self.layout, "dev")
        meta["hook_links_format"] = 1
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        rootfs = self.layout.box_runtime("dev") / "rootfs"
        rootfs.mkdir(parents=True)
        # Force a metadata write even though the hooks cannot be reconciled yet.
        local = home / ".agents/skills/demo"
        local.unlink()
        local.mkdir()
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [".agents/skills/demo"])
        deferred = config.load_meta(self.layout, "dev")
        self.assertEqual(deferred["hook_links_format"], 1)
        self.assertEqual(deferred["managed_hook_links"], sorted(hooks))
        for rel, script in hooks.items():
            self.assertEqual((home / rel).readlink(), config.POLICY_MOUNT / "current/skills" / script)
        rootfs.rmdir()
        self._minimal_start("dev")
        self.assertEqual(config.load_meta(self.layout, "dev")["hook_links_format"], 2)
        self.assertTrue(all(not (home / rel).readlink().is_absolute() for rel in hooks))

    def test_stopped_box_sync_reports_local_plugin(self):
        home, _ = self._legacy_hook_box()
        plugin = snapshot.OPENCODE_SLOT + "demo.js"
        (home / plugin).unlink()
        (home / plugin).write_text("local plugin")
        self.assertFalse((self.layout.box_runtime("dev") / "rootfs").exists())
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [plugin])
        self.assertEqual((home / plugin).read_text(), "local plugin")
        meta = config.load_meta(self.layout, "dev")
        self.assertEqual(meta["managed_hook_links"], [snapshot.ANTIGRAVITY_SLOT])
        self.assertEqual(snapshot.detect_local_overrides(self.layout, "dev", meta), [plugin])

    def test_hook_links_format_rejects_non_integer_and_unknown_versions(self):
        meta = box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        for invalid in (True, False, None, 1.0, "2", 0, 3):
            with self.subTest(invalid=invalid):
                config.atomic_write_json(self.layout.box_meta("dev"), {**meta, "hook_links_format": invalid})
                with self.assertRaisesRegex(box.BoxError, "hook_links_format"):
                    config.load_meta(self.layout, "dev")

    def test_failed_hook_migration_restores_previous_links_and_retries(self):
        home, hooks = self._legacy_hook_box()
        before = config.load_meta(self.layout, "dev")
        rename = os.rename

        def fail_second_removal(name, target, **kwargs):
            if name == "hooks.json":
                raise PermissionError("second removal failed")
            return rename(name, target, **kwargs)

        with mock.patch.object(os, "rename", side_effect=fail_second_removal):
            self.assertIn("second removal failed", box.sync_policy(self.layout)[0]["error"])
        for rel, script in hooks.items():
            self.assertEqual((home / rel).readlink(), config.POLICY_MOUNT / "current/skills" / script)
        with mock.patch.object(box_lifecycle, "atomic_write_json", side_effect=OSError("disk full")):
            self.assertIn("disk full", box.sync_policy(self.layout)[0]["error"])
        self.assertEqual(config.load_meta(self.layout, "dev"), before)
        for rel, script in hooks.items():
            self.assertEqual((home / rel).readlink(), config.POLICY_MOUNT / "current/skills" / script)
        self.assertEqual(box.sync_policy(self.layout)[0]["overrides"], [])
        self.assertEqual(config.load_meta(self.layout, "dev")["hook_links_format"], 2)

    def test_rollback_preserves_concurrent_guest_file_and_rejects_redirected_parent(self):
        home, hooks = self._legacy_hook_box()
        plugin = home / (snapshot.OPENCODE_SLOT + "demo.js")
        config_file = home / snapshot.ANTIGRAVITY_SLOT
        outside = self.tmp / "outside"
        outside.mkdir()

        def fail_save(*_):
            plugin.write_text("guest edit")
            config_file.parent.rmdir()
            config_file.parent.symlink_to(outside)
            raise OSError("disk full")

        with self.assertRaisesRegex(box.BoxError, "rollback incomplete.*hooks.json.*cannot restore"):
            snapshot.sync_box_policy_links(home, list(hooks), [], False, save=fail_save)
        self.assertEqual(plugin.read_text(), "guest edit")
        self.assertEqual(list(outside.iterdir()), [])

    def test_legacy_hooks_migrate_or_retire_only_if_registered(self):
        home = self.layout.box_home("dev")
        home.mkdir(parents=True)
        hooks = {
            snapshot.ANTIGRAVITY_SLOT: ("session-notes/antigravity-hooks.json", "../../"),
            snapshot.OPENCODE_SLOT + "demo.js": ("demo/scripts/pylon-opencode.js", "../../../"),
        }
        meta = {"managed_hook_links": list(hooks), "box_profile": str(self.guest_profile)}
        for rel, (script, _) in hooks.items():
            link = home / rel
            link.parent.mkdir(parents=True)
            link.symlink_to(config.POLICY_MOUNT / "current/skills" / script)
        self.assertEqual(snapshot.detect_local_overrides(self.layout, "dev", meta), [])
        self.assertEqual(snapshot.sync_box_policy_links(home, [], [], False, hooks), ([], {}, sorted(hooks)))
        managed, _, overrides = snapshot.sync_box_policy_links(home, list(hooks), [], False, hooks)
        self.assertEqual(managed, sorted(hooks))
        self.assertEqual(overrides, [])
        for rel, (script, prefix) in hooks.items():
            link = home / rel
            self.assertEqual(os.readlink(link), prefix + ".agents/skills/" + script)
            link.unlink()
            link.symlink_to(config.POLICY_MOUNT / "current/skills" / script)
        snapshot.sync_box_policy_links(home, managed, [], False)
        for rel in hooks:
            link = home / rel
            self.assertFalse(link.is_symlink())
            link.symlink_to("box-config")
        snapshot.sync_box_policy_links(home, managed, [], False)
        for rel in hooks:
            self.assertEqual(os.readlink(home / rel), "box-config")

    def test_unsafe_parents_block_override_inspection_and_sync_before_writes(self):
        home = self.layout.box_home("dev")
        outside = self.tmp / "outside"
        home.mkdir(parents=True)
        outside.mkdir()
        plugin = snapshot.OPENCODE_SLOT + "demo.js"
        for rel in (plugin, snapshot.ANTIGRAVITY_SLOT, ".qoder/skills/demo"):
            parent = (home / rel).parent
            parent.parent.mkdir(parents=True, exist_ok=True)
            parent.symlink_to(outside)
            meta = {"managed_policy_links": [rel], "box_profile": str(self.guest_profile)}
            with self.assertRaisesRegex(box.BoxError, "not a real directory"):
                snapshot.detect_local_overrides(self.layout, "dev", meta)
            with self.assertRaisesRegex(box.BoxError, "not a real directory"):
                snapshot.sync_box_policy_links(home, [], ["demo"], True, [plugin, snapshot.ANTIGRAVITY_SLOT])
            self.assertEqual(list(outside.iterdir()), [])
            self.assertFalse((home / ".agents").exists())
            parent.unlink()

    def test_policy_link_replaced_during_removal_preserves_both_saves(self):
        rename = os.rename
        for save_again in (False, True):
            home = self.tmp / str(save_again) / "home"
            home.mkdir(parents=True)
            managed, _, _ = snapshot.sync_box_policy_links(home, [], [], True)
            local = home / managed[0]

            def race(src, dst, **kwargs):
                local.unlink()
                local.write_text("replacement")
                rename(src, dst, **kwargs)
                if save_again:
                    local.write_text("later save")

            with mock.patch.object(os, "rename", side_effect=race), self.assertRaises(box.BoxError) as error:
                snapshot.sync_box_policy_links(home, managed, [], False)
            self.assertIn(managed[0], str(error.exception))
            held = list(home.parent.glob(".policy-link-*"))
            if save_again:
                self.assertEqual(local.read_text(), "later save")
                self.assertEqual(len(held), 1)
                self.assertEqual(held[0].read_text(), "replacement")
                self.assertIn(held[0].name, str(error.exception))
            else:
                self.assertEqual(local.read_text(), "replacement")
                self.assertEqual(held, [])

    def test_local_replacement_during_creation_is_not_adopted_or_rolled_back(self):
        home = self.tmp / "home"
        rel = ".agents/skills/demo"
        local = home / rel
        symlink = os.symlink

        def race(target, name, *, dir_fd):
            if not local.is_symlink():
                symlink(target, name, dir_fd=dir_fd)
            symlink(target, name, dir_fd=dir_fd)

        def fail(managed, guest_links):
            self.assertNotIn(rel, managed)
            raise OSError("disk full")

        with mock.patch.object(os, "symlink", side_effect=race), self.assertRaisesRegex(OSError, "disk full"):
            snapshot.sync_box_policy_links(home, [], ["demo"], False, save=fail)
        self.assertTrue(local.is_symlink())
        self.assertFalse((home / ".claude/skills/demo").is_symlink())
        self.assertEqual(snapshot.sync_box_policy_links(home, [], ["demo"], False)[2], [rel])

    def test_cleanup_error_identifies_relative_path(self):
        home = self.tmp / "home"
        managed, _, _ = snapshot.sync_box_policy_links(home, [], ["demo"], False)
        with mock.patch.object(os, "readlink", side_effect=OSError(22, "Invalid argument")), \
                self.assertRaisesRegex(box.BoxError, ".agents/skills/demo: .*Invalid argument"):
            snapshot.sync_box_policy_links(home, managed, [], False)
        self.assertTrue((home / managed[0]).is_symlink())

    def test_policy_rollback_reports_all_uncleared_links(self):
        home = self.tmp / "home"
        save = mock.Mock(side_effect=OSError("disk full"))
        with mock.patch.object(os, "rename", side_effect=PermissionError("denied")), \
                self.assertRaisesRegex(box.BoxError, "disk full.*rollback incomplete") as error:
            snapshot.sync_box_policy_links(home, [], ["demo"], False, save=save)
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/demo"
            self.assertEqual(str(error.exception).count(rel), 1)
            self.assertTrue((home / rel).is_symlink())
        self.assertNotIn(str(config.POLICY_MOUNT), str(error.exception))

    def test_rollback_reports_link_when_parent_is_replaced(self):
        home = self.tmp / "home"
        parent = home / ".claude/skills"
        outside = self.tmp / "outside"
        outside.mkdir()
        local = outside / "demo"
        local.symlink_to(config.POLICY_MOUNT / "current/skills/demo")

        def save(*_):
            parent.rename(home / ".claude/saved")
            parent.symlink_to(outside)
            raise OSError("disk full")

        with self.assertRaisesRegex(box.BoxError, "disk full.*rollback incomplete") as error:
            snapshot.sync_box_policy_links(home, [], ["demo"], False, save=save)
        self.assertEqual(str(error.exception).count(".claude/skills/demo"), 1)
        self.assertTrue(local.is_symlink())

    def test_sync_policy_failed_save_rolls_back_new_links(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "preferences.md").touch()
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "preferences")
        home = self.layout.box_home("dev")
        with mock.patch.object(box_lifecycle, "atomic_write_json", side_effect=OSError("disk full")):
            self.assertIn("disk full", box.sync_policy(self.layout)[0]["error"])
        (repo / "preferences.md").unlink()
        _run_git(repo, "commit", "-am", "remove preferences")
        self.assertEqual(box.sync_policy(self.layout)[0]["status"], "synced")
        for rel in snapshot.PREFERENCE_LINKS:
            self.assertFalse((home / rel).is_symlink())

    def test_sync_policy_preserves_snapshot_without_a_safe_source(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        pref = repo / "preferences.md"
        pref.write_text("approved")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "preferences")
        box.sync_policy(self.layout)
        current = self.layout.policy_snapshot_dir / "current"
        first = current.readlink()
        pref.unlink()
        pref.symlink_to(self.tmp / "outside")
        _run_git(repo, "commit", "-am", "symlink")
        with self.assertRaisesRegex(box.BoxError, "symlink"):
            box.sync_policy(self.layout)
        repo.rename(self.tmp / "removed")
        with self.assertRaisesRegex(box.BoxError, "no accepted"):
            box.sync_policy(self.layout)
        self.assertEqual(current.readlink(), first)
        self.assertTrue((self.layout.box_home("dev") / ".codex/AGENTS.md").is_symlink())

    def test_sync_policy_cli_partial_failure_and_retry(self):
        for name in ("busy", "conflict", "ok"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        pref = repo / "preferences.md"
        pref.write_text("approved")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "preferences")
        local = self.layout.box_home("conflict") / ".codex/AGENTS.md"
        local.write_text("keep")

        def sync(*names):
            cli = Path(__file__).resolve().parents[4] / "bin/pylon"
            return subprocess.run(
                [sys.executable, cli, "box", "sync-policy", *names], capture_output=True, text=True,
                env={**os.environ, "HOME": str(self.tmp / "host"),
                     "XDG_STATE_HOME": str(self.layout.state_root.parent),
                     "PYLON_RUNTIME_DIR": str(self.tmp / "run")},
            )

        (self.tmp / "host/.local").mkdir(parents=True)
        (self.tmp / "host/.local/share").symlink_to(self.tmp / "share")
        with config.box_lock(self.layout, "busy"):
            result = sync()
        self.assertEqual(result.returncode, 1)
        self.assertIn("busy with another operation", result.stderr)
        self.assertIn("conflict: policy link sync failed", result.stderr)
        self.assertIn("ok: policy links synced", result.stdout)
        self.assertEqual(local.read_text(), "keep")
        self.assertFalse((self.layout.box_home("conflict") / ".claude/CLAUDE.md").is_symlink())
        local.unlink()
        local.symlink_to("private-target")
        result = sync("conflict")
        self.assertEqual(result.returncode, 1)
        self.assertIn("symlink points elsewhere", result.stderr)
        self.assertNotIn("private-target", result.stderr)
        local.unlink()
        result = sync("busy", "conflict")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(local.is_symlink())
        self.assertNotIn("ok:", result.stdout)
        self.assertEqual(sync("../bad").returncode, 1)
        self.assertEqual(sync("missing").returncode, 1)
        current = self.layout.policy_snapshot_dir / "current"
        pref.write_text("dirty")
        self.assertEqual(sync().returncode, 1)
        self.assertEqual((current / "preferences.md").read_text(), "approved")

    def test_skills_update_syncs_boxes_after_source_approval(self):
        cli = runpy.run_path(str(Path(__file__).resolve().parents[4] / "bin/pylon"))
        home = self.owner_home
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "preferences.md").write_text("approved")
        _run_git(repo, "add", ".")
        _run_git(repo, "commit", "-m", "preferences")
        self.enterContext(mock.patch.dict(os.environ, {
            "XDG_STATE_HOME": str(self.layout.state_root.parent),
            "PYLON_RUNTIME_DIR": str(self.tmp / "run"),
        }))
        self.enterContext(mock.patch.multiple(
            skills, CHECKOUTS=self.layout.sources_root, TOOL_DIRS=[home / ".agents/skills"],
            GLOBAL_FILES=[home / ".codex/AGENTS.md"], HOOK_DIR=home / ".agents/skills",
            CLAUDE_SETTINGS=home / ".claude/settings.json", BACKUPS=self.tmp / "backups",
        ))
        self.enterContext(mock.patch("sys.stdout"))
        self.enterContext(mock.patch("sys.stderr"))
        self.enterContext(mock.patch.object(
            skills, "update_sources",
            return_value={"agent-policy": skills.git(repo, "rev-parse", "HEAD")},
        ))
        self.enterContext(mock.patch.object(sys, "argv", ["pylon", "skills", "update"]))
        self.assertEqual(cli["main"](), 0)
        self.assertFalse((self.tmp / "run").exists())
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=home)
        link = self.layout.box_home("dev") / ".codex/AGENTS.md"
        link.unlink()
        link.write_text("local")
        self.assertEqual(cli["main"](), 1)
        self.assertEqual(link.read_text(), "local")
        link.unlink()
        self.assertEqual(cli["main"](), 0)
        self.assertTrue(link.is_symlink())
        self.assertEqual((home / ".codex/AGENTS.md").read_text(), "approved")
        link.unlink()
        (home / ".agents/skills").rmdir()
        (home / ".agents/skills").touch()
        self.assertEqual(cli["main"](), 1)
        self.assertTrue(link.is_symlink())

    def test_antigravity_only_links_session_notes_and_respects_local_file(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        home = self.tmp / "antigravity-home"
        slot = home / ".gemini/config/hooks.json"
        slot.parent.mkdir(parents=True)
        slot.write_text("local")

        def publish():
            _run_git(repo, "add", ".")
            _run_git(repo, "commit", "-m", "change hooks")
            return snapshot.sync_agent_policy_snapshot(self.layout)

        def add_hooks(name):
            skill = repo / "skills" / name
            skill.mkdir(parents=True)
            (skill / "SKILL.md").write_text("# example")
            path = skill / "antigravity-hooks.json"
            path.write_text("{}")
            return path

        add_hooks("unrelated")
        self.assertEqual(publish()[2], [])
        config_file = add_hooks("session-notes")
        published = publish()
        previous, _, overrides = snapshot.sync_box_policy_links(home, [], *published)
        self.assertEqual(overrides, [str(slot.relative_to(home))])
        self.assertNotIn(overrides[0], previous)
        self.assertEqual(slot.read_text(), "local")
        slot.unlink()
        links, _, _ = snapshot.sync_box_policy_links(home, previous, *published)
        self.assertEqual(os.readlink(slot), "../../.agents/skills/session-notes/antigravity-hooks.json")
        metadata = {}
        snapshot.record_links(metadata, links)
        self.assertEqual(metadata["managed_hook_links"], [snapshot.ANTIGRAVITY_SLOT])
        self.assertEqual(snapshot.managed_links(metadata), links)
        config_file.unlink()
        snapshot.sync_box_policy_links(home, links, *publish())
        self.assertFalse(slot.is_symlink())

    def test_hook_slots_track_snapshot_without_overwriting_home(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        skill = repo / "skills/demo"
        (skill / "scripts").mkdir(parents=True)
        (skill / "SKILL.md").write_text("# demo")
        plugin = skill / snapshot.OPENCODE_PLUGIN
        plugin.write_text("export default {}")
        home = self.tmp / "hooks-home"
        home.mkdir()
        slot = home / ".config/opencode/plugins/pylon-demo.js"

        def publish():
            _run_git(repo, "add", ".")
            _run_git(repo, "commit", "-m", "change hooks")
            return snapshot.sync_agent_policy_snapshot(self.layout)

        published = publish()
        slot.parent.mkdir(parents=True)
        slot.write_text("local")
        previous, _, overrides = snapshot.sync_box_policy_links(home, [], *published)
        self.assertEqual(overrides, [str(slot.relative_to(home))])
        self.assertNotIn(overrides[0], previous)
        self.assertEqual(slot.read_text(), "local")
        slot.unlink()
        managed, _, _ = snapshot.sync_box_policy_links(home, previous, *published)
        self.assertEqual(os.readlink(slot),
                         "../../../.agents/skills/demo/scripts/pylon-opencode.js")
        self.assertEqual(snapshot.sync_box_policy_links(home, managed, *published)[0], managed)

        # Older updaters only replace managed_policy_links. They do not know
        # about plugins, but must leave enough state to update them again.
        metadata = {}
        snapshot.record_links(metadata, managed)
        previous = metadata["managed_policy_links"]
        self.assertNotIn(str(slot.relative_to(home)), previous)
        metadata["managed_policy_links"], _, _ = snapshot.sync_box_policy_links(
            home, previous, *published[:2])
        self.assertEqual(snapshot.managed_links(metadata), managed)
        snapshot.sync_box_policy_links(home, snapshot.managed_links(metadata), *published)
        plugin.unlink()
        snapshot.sync_box_policy_links(home, managed, *publish())
        self.assertFalse(slot.is_symlink())
        self.assertTrue((home / ".agents/skills/demo").is_symlink())

    def test_codex_uses_only_explicit_entry_points(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        skill = repo / "skills/example"
        scripts = skill / "scripts"
        scripts.mkdir(parents=True)
        (skill / "SKILL.md").write_text("# Example")
        (scripts / "start.py").write_text("print('example')")
        current = self.layout.policy_snapshot_dir / "current"

        def publish():
            _run_git(repo, "add", ".")
            _run_git(repo, "commit", "-m", "change skill")
            snapshot.sync_agent_policy_snapshot(self.layout)
            return box_rootfs.codex_hooks(current)["hooks"]

        # A Claude-only source can update and boxes can boot with it.
        command = "python3 ~/.agents/skills/example/scripts/start.py"
        group = [{"hooks": [{"type": "command", "command": command}]}]
        source = skill / "hooks.json"
        source.write_text(json.dumps({"SessionStart": group}))
        self.assertEqual(publish(), {})
        group[0]["matcher"] = "resume"
        source.write_text(json.dumps({"SessionStart": group}))
        (scripts / "pylon-codex.py").symlink_to("start.py")
        installed = publish()
        self.assertEqual(list(installed), ["SessionStart"])
        path = '"$HOME/.agents/skills/example/scripts/pylon-codex.py"'
        self.assertEqual(installed["SessionStart"][0]["hooks"], [{
            "type": "command", "command":
                f"if [ -f {path} ]; then PYLON_HOOK_HARNESS=codex /usr/bin/python3 -I {path}; fi"}])
        self.assertFalse((current / "codex-hooks.json").exists())
        (scripts / "pylon-codex.py").unlink()
        self.assertEqual(publish(), {})

    def test_only_workshop_gets_the_larger_codex_context(self):
        for name in ("workshop", "session-notes"):
            scripts = self.tmp / "skills" / name / "scripts"
            scripts.mkdir(parents=True)
            (scripts / "pylon-codex.py").touch()
        hooks = box_rootfs.codex_hooks(self.tmp)["hooks"]["SessionStart"][0]["hooks"]
        notes, workshop = hooks
        self.assertNotIn("additionalContextLimit", notes)
        self.assertNotIn("PYLON_CODEX_CONTEXT_LIMIT", notes["command"])
        self.assertEqual(workshop["additionalContextLimit"], 5000)
        self.assertIn("PYLON_CODEX_CONTEXT_LIMIT=5000 ", workshop["command"])
        self.assertIn("/workshop/scripts/pylon-codex.py", workshop["command"])

    def test_codex_ignores_non_command_names(self):
        current = self.tmp / "unsafe"
        scripts = current / "skills/oops; echo more/scripts"
        scripts.mkdir(parents=True)
        (scripts / "pylon-codex.py").touch()
        self.assertEqual(box_rootfs.codex_hooks(current), {"hooks": {}})

    def test_policy_snapshot_and_box_links(self):
        policy_repo = self.layout.sources_root / "agent-policy"
        _make_git_repo(policy_repo, remote=skills.SOURCES[skills.POLICY])
        (policy_repo / "preferences.md").write_text("be concise\n", encoding="utf-8")
        skill_dir = policy_repo / "skills/workshop"
        (skill_dir / "references").mkdir(parents=True)
        (skill_dir / "SKILL.md").write_text("[Guide](references/guide.md)\n", encoding="utf-8")
        (skill_dir / "references/guide.md").write_text("# Guide\n", encoding="utf-8")
        _run_git(policy_repo, "add", ".")
        _run_git(policy_repo, "commit", "-m", "add policy")

        first = snapshot.sync_agent_policy_snapshot(self.layout)
        self.assertEqual(first, (["workshop"], True, []))
        guide = self.layout.policy_snapshot_dir / "current/skills/workshop/references/guide.md"
        self.assertEqual(guide.read_text(encoding="utf-8"), "# Guide\n")
        gen1 = os.readlink(self.layout.policy_snapshot_dir / "current")

        # Unchanged source reuses existing generation.
        second = snapshot.sync_agent_policy_snapshot(self.layout)
        self.assertEqual(second, (["workshop"], True, []))
        self.assertEqual(os.readlink(self.layout.policy_snapshot_dir / "current"), gen1)

        box_home = self.tmp / "test-home"
        box_home.mkdir()
        # Local skill must survive sync.
        local_skill = box_home / ".agents/skills/my-local"
        local_skill.mkdir(parents=True)
        (local_skill / "SKILL.md").write_text("# local\n", encoding="utf-8")

        managed, _, _ = snapshot.sync_box_policy_links(box_home, (), ["workshop"], True)
        self.assertIn(".agents/skills/workshop", managed)
        self.assertIn(".qoder/skills/workshop", managed)
        self.assertIn(".config/opencode/AGENTS.md", managed)
        self.assertIn(".gemini/AGENTS.md", managed)
        self.assertIn(".qoder/AGENTS.md", managed)
        self.assertTrue(local_skill.is_dir())
        self.assertEqual(
            os.readlink(box_home / ".agents/skills/workshop"),
            "/run/box-agent-policy/current/skills/workshop",
        )
        self.assertEqual(
            os.readlink(box_home / ".qoder/skills/workshop"),
            "/run/box-agent-policy/current/skills/workshop",
        )

        # Removing a skill from managed set unlinks it cleanly.
        managed2, _, _ = snapshot.sync_box_policy_links(box_home, managed, [], True)
        self.assertFalse((box_home / ".agents/skills/workshop").exists())
        self.assertFalse((box_home / ".qoder/skills/workshop").exists())
        self.assertTrue(local_skill.is_dir())
        self.assertNotIn(".agents/skills/workshop", managed2)
        self.assertNotIn(".qoder/skills/workshop", managed2)

        # A box-local directory overrides only its own slot.
        (box_home / ".agents/skills/workshop").mkdir()
        managed2, _, overrides = snapshot.sync_box_policy_links(box_home, managed2, ["workshop"], True)
        self.assertEqual(overrides, [".agents/skills/workshop"])
        self.assertNotIn(overrides[0], managed2)
        self.assertIn(".claude/skills/workshop", managed2)
        (box_home / ".agents/skills/workshop").rmdir()

        # Retargeting a previously managed preference symlink to a local file must conflict and be preserved.
        local_rules = box_home / "my-antigravity.md"
        local_rules.write_text("# local rules\n", encoding="utf-8")
        (box_home / ".gemini/AGENTS.md").unlink()
        (box_home / ".gemini/AGENTS.md").symlink_to(local_rules)
        with self.assertRaises(config.BoxError):
            snapshot.sync_box_policy_links(box_home, managed2, [], True)
        self.assertEqual(os.readlink(box_home / ".gemini/AGENTS.md"), str(local_rules))

        # Removing preferences leaves the user's retargeted symlink intact while removing managed ones.
        managed3, _, _ = snapshot.sync_box_policy_links(box_home, managed2, [], False)
        self.assertEqual(managed3, [])
        self.assertEqual(os.readlink(box_home / ".gemini/AGENTS.md"), str(local_rules))
        self.assertFalse(os.path.lexists(box_home / ".codex/AGENTS.md"))
        self.assertFalse(os.path.lexists(box_home / ".config/opencode/AGENTS.md"))
        self.assertFalse(os.path.lexists(box_home / ".qoder/AGENTS.md"))

        # User symlink pinned to an older snapshot version or containing ".." must not be overwritten or removed.
        pinned_home = self.tmp / "pinned-home"
        (pinned_home / ".gemini").mkdir(parents=True)
        (pinned_home / ".codex").mkdir(parents=True)
        pinned_target = "/run/box-agent-policy/versions/old/preferences.md"
        traversal_target = "/run/box-agent-policy/current/../../outside.md"
        (pinned_home / ".gemini/AGENTS.md").symlink_to(pinned_target)
        (pinned_home / ".codex/AGENTS.md").symlink_to(traversal_target)
        with self.assertRaises(config.BoxError):
            snapshot.sync_box_policy_links(pinned_home, (), [], True)
        self.assertEqual(os.readlink(pinned_home / ".gemini/AGENTS.md"), pinned_target)
        self.assertEqual(os.readlink(pinned_home / ".codex/AGENTS.md"), traversal_target)
        snapshot.sync_box_policy_links(pinned_home, (".gemini/AGENTS.md", ".codex/AGENTS.md"), [], False)
        self.assertEqual(os.readlink(pinned_home / ".gemini/AGENTS.md"), pinned_target)
        self.assertEqual(os.readlink(pinned_home / ".codex/AGENTS.md"), traversal_target)

        # A symlinked parent directory escaping box HOME must be rejected with zero external writes.
        outside = self.tmp / "outside-dir"
        outside.mkdir()
        escape_home = self.tmp / "escape-home"
        escape_home.mkdir()
        (escape_home / ".gemini").symlink_to(outside)
        with self.assertRaises(config.BoxError):
            snapshot.sync_box_policy_links(escape_home, (), ["workshop"], True)
        self.assertEqual(list(outside.iterdir()), [])
        self.assertFalse((escape_home / ".codex").exists())

    def test_box_profile_skills_without_policy_checkout(self):
        profile = self.tmp / "current"
        profile.symlink_to(self.guest_profile)
        skills = Path("share/lark-cli/skills")
        added = ("lark-im", "lark-event")
        names = {"lark-doc", "lark-base", "lark-shared", "lark-sheets", "lark-wiki", *added}
        home = self.layout.box_home("dev")

        def assert_skills(generation, expected):
            targets = {}
            for root in (".agents", ".claude", ".qoder"):
                links = home / root / "skills"
                self.assertEqual({link.name for link in links.iterdir()}, expected)
                for name in expected:
                    link = links / name
                    target = generation / skills / name
                    self.assertEqual(link.readlink(), target)
                    self.assertTrue((link / "SKILL.md").is_file())
                    targets[str(link.relative_to(home))] = str(target)
            self.assertEqual(config.load_meta(self.layout, "dev")["managed_guest_skill_links"], targets)

        for name in names:
            skill = self.guest_profile / skills / name
            skill.mkdir(parents=True)
            (skill / "SKILL.md").touch()
        (self.guest_profile / skills / "incomplete").mkdir()
        meta = box.create_box(self.layout, "dev", box_profile=profile, codex_auth_mode="login", host_home=self.owner_home)
        self.assertEqual(meta["managed_policy_links"], [])
        assert_skills(self.guest_profile, names)

        # Simulate a rollback: the old manager updates only its policy path list.
        meta["managed_policy_links"] = [".codex/AGENTS.md"]
        policy_link = home / ".codex/AGENTS.md"
        policy_link.symlink_to(config.POLICY_MOUNT / "current/preferences.md")
        config.atomic_write_json(self.layout.box_meta("dev"), meta)

        # Switch generations behind the same profile path and retire the old target.
        new = _make_fake_guest_profile(self.tmp / "next")
        (new / skills / "lark-doc").mkdir(parents=True)
        (new / skills / "lark-doc/SKILL.md").touch()
        profile.unlink()
        profile.symlink_to(new)
        full = self.guest_profile.rename(self.tmp / "full")
        options = dict(network=False, github_credentials=False, paseo=False,
                       nested_podman=False, gpu=False, podman_bin=self.fake_podman)
        box.start_box(self.layout, "dev", **options)
        updated = config.load_meta(self.layout, "dev")
        self.assertEqual(updated["managed_policy_links"], [".codex/AGENTS.md"])
        self.assertTrue(policy_link.is_symlink())
        assert_skills(new, {"lark-doc"})

        box.stop_box(self.layout, "dev", podman_bin=self.fake_podman)
        profile.unlink()
        profile.symlink_to(full)
        for name in added:
            local = home / ".qoder/skills" / name
            local.unlink(missing_ok=True)
            local.write_text("local")
            result = box.start_box(self.layout, "dev", **options)
            self.assertEqual(result["local_overrides"], [f".qoder/skills/{name}"])
            self.assertEqual(local.read_text(), "local")
            box.stop_box(self.layout, "dev", podman_bin=self.fake_podman)
            local.unlink()
        box.start_box(self.layout, "dev", **options)
        assert_skills(full, names)

        (home / ".agents/skills/lark-im").unlink()
        box.rebuild_box(self.layout, "dev", **options)
        assert_skills(full, names)

        empty = _make_fake_guest_profile(self.tmp / "empty")
        box.rebuild_box(self.layout, "dev", box_profile=empty, **options)
        assert_skills(empty, set())

    def test_no_links_to_sync_skips_unrelated_directories(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        home = self.layout.box_home("dev")
        outside = self.tmp / "outside"
        (home / ".gemini").rename(outside)
        (home / ".gemini").symlink_to(outside)
        (home / ".agents/skills").rmdir()
        box.start_box(self.layout, "dev", network=False, github_credentials=False,
                      paseo=False, nested_podman=False, gpu=False, podman_bin=self.fake_podman)
        self.assertEqual((home / ".gemini").readlink(), outside)
        self.assertFalse((home / ".agents/skills").exists())

        skill = self.guest_profile / "share/lark-cli/skills/lark-doc"
        skill.mkdir(parents=True)
        (skill / "SKILL.md").touch()
        snapshot.sync_box_policy_links(home, [], None, False, guest_profile=self.guest_profile)
        self.assertEqual((home / ".agents/skills/lark-doc").readlink(), skill)
        self.assertFalse((outside / "AGENTS.md").is_symlink())

    def test_profile_skill_does_not_adopt_matching_local_link(self):
        home = self.tmp / "test-home"
        skill = self.guest_profile / "share/lark-cli/skills/lark-doc"
        skill.mkdir(parents=True)
        (skill / "SKILL.md").touch()
        local = home / ".claude/skills/lark-doc"
        local.parent.mkdir(parents=True)
        local.symlink_to(skill)
        _, guest, overrides = snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.guest_profile)
        self.assertEqual(overrides, [".claude/skills/lark-doc"])
        self.assertNotIn(overrides[0], guest)
        snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.tmp / "empty",
                                       previous_guest_links=guest)
        self.assertEqual(local.readlink(), skill)
        self.assertFalse((home / ".agents/skills/lark-doc").is_symlink())

        # Partial creation failure rolls back newly created links so a retry succeeds.
        local.unlink()
        (home / ".claude/skills").chmod(0o500)
        try:
            with self.assertRaises(PermissionError):
                snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.guest_profile)
            self.assertFalse((home / ".agents/skills/lark-doc").exists())
        finally:
            (home / ".claude/skills").chmod(0o700)
        _, guest, _ = snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.guest_profile)
        self.assertEqual((home / ".agents/skills/lark-doc").readlink(), skill)
        self.assertEqual((home / ".claude/skills/lark-doc").readlink(), skill)

        # A local link to the next generation is still owned by the box.
        next_profile = self.tmp / "next-profile"
        next_skill = next_profile / "share/lark-cli/skills/lark-doc"
        next_skill.mkdir(parents=True)
        (next_skill / "SKILL.md").touch()
        local.unlink()
        local.symlink_to(next_skill)
        _, guest, overrides = snapshot.sync_box_policy_links(
            home, [], [], False, guest_profile=next_profile, previous_guest_links=guest
        )
        self.assertEqual(overrides, [".claude/skills/lark-doc"])
        self.assertNotIn(overrides[0], guest)
        self.assertEqual(local.readlink(), next_skill)

    def test_profile_skill_conflicts_and_stale_targets(self):
        home = self.tmp / "test-home"
        home.mkdir()
        skill = Path("share/lark-cli/skills/lark-doc")
        for profile in (self.guest_profile, self.tmp / "next"):
            (profile / skill).mkdir(parents=True)
            (profile / skill / "SKILL.md").touch()
        with self.assertRaisesRegex(box.BoxError, "duplicate skill"):
            snapshot.sync_box_policy_links(home, [], ["lark-doc"], True, guest_profile=self.guest_profile)
        self.assertEqual(list(home.iterdir()), [])

        managed, guest, _ = snapshot.sync_box_policy_links(
            home, [], ["local"], False, guest_profile=self.guest_profile
        )
        self.assertEqual(managed, [".agents/skills/local", ".claude/skills/local",
                                   ".qoder/skills/local"])
        self.assertEqual((home / managed[0]).readlink(), config.POLICY_MOUNT / "current/skills/local")
        self.assertEqual(set(home.iterdir()), {home / ".agents", home / ".claude", home / ".qoder"})

        def sync(profile):
            return snapshot.sync_box_policy_links(
                home, managed, [], False, guest_profile=profile, previous_guest_links=guest
            )

        first = home / ".agents/skills/lark-doc"
        second = home / ".claude/skills/lark-doc"
        second.unlink()
        second.write_text("local")
        retired = home / managed[0]
        managed, guest, overrides = sync(self.tmp / "next")
        self.assertEqual(overrides, [".claude/skills/lark-doc"])
        self.assertEqual(second.read_text(), "local")
        self.assertEqual(first.readlink(), self.tmp / "next" / skill)
        self.assertFalse(retired.is_symlink())

        # Even a plausible profile path is foreign unless it matches the recorded target.
        second.unlink()
        foreign = self.tmp / "other" / skill
        second.symlink_to(foreign)
        self.assertEqual(sync(self.tmp / "next"), ([], guest, overrides))
        self.assertEqual(first.readlink(), self.tmp / "next" / skill)
        self.assertEqual(sync(self.tmp / "empty"), ([], {}, []))
        self.assertFalse(first.is_symlink())
        self.assertFalse((home / ".qoder/skills/lark-doc").is_symlink())
        self.assertEqual(second.readlink(), foreign)

        outside = self.tmp / "outside"
        outside.mkdir()
        first.parent.rmdir()
        first.parent.symlink_to(outside)
        with self.assertRaisesRegex(box.BoxError, "not a real directory"):
            snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.guest_profile)
        self.assertEqual(list(outside.iterdir()), [])

    def test_full_box_lifecycle(self):
        # Prepare a local repo with a forge remote and one without.
        repo_a = self.owner_home / "src/pylon"
        _make_git_repo(repo_a, remote="https://github.com/wenxin-wang/pylon.git")
        repo_b = self.owner_home / "src/local-only"
        _make_git_repo(repo_b)

        meta = box.create_box(
            self.layout,
            "system-dev",
            repos=["~/src/pylon"],
            codex_auth_mode="login",
            host_home=self.owner_home,
        )
        self.assertEqual(meta["name"], "system-dev")
        self.assertEqual(meta["codex_auth"], "login")
        cloned_a = self.layout.box_home("system-dev") / "src/pylon"
        self.assertTrue((cloned_a / "README.md").is_file())
        self.assertEqual(
            _run_git(cloned_a, "remote", "get-url", "origin"),
            "https://github.com/wenxin-wang/pylon.git",
        )
        # Mode of box HOME is private 0700.
        self.assertEqual(stat.S_IMODE(self.layout.box_home("system-dev").stat().st_mode), 0o700)

        # add-repo clones local-only and strips non-remote origin.
        box.add_repo(self.layout, "system-dev", "~/src/local-only")
        cloned_b = self.layout.box_home("system-dev") / "src/local-only"
        self.assertTrue((cloned_b / "README.md").is_file())
        self.assertEqual(_run_git(cloned_b, "remote"), "")

        # Overlapping repo target is rejected.
        with self.assertRaises(box.BoxError):
            box.add_repo(self.layout, "system-dev", "~/src/local-only", target="~/src/pylon/sub")

        # Enter fails while stopped.
        with self.assertRaises(box.BoxError):
            box.enter_box(self.layout, "system-dev", podman_bin=self.fake_podman)

        # Start box (minimal mode: no Paseo, no nested Podman, no GPU).
        started = box.start_box(
            self.layout, "system-dev", podman_bin=self.fake_podman,
            publish=False, github_credentials=False, paseo=False, nested_podman=False, gpu=False,
            nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter,
        )
        self.assertEqual(started["network"], "pasta")
        self.assertTrue(started["network_isolated"])
        self.assertFalse(started["github_credentials"])
        self.assertFalse(started["paseo"])
        self.assertFalse(started["nested_podman"])
        rootfs = self.layout.box_runtime("system-dev") / "rootfs"
        self.assertTrue((rootfs / "etc/passwd").is_file())
        self.assertTrue((rootfs / "bin/sh").is_symlink())
        self.assertTrue((rootfs / "var/tmp").is_dir())

        # Check podman run used isolated per-box --root and expected mounts/env.
        calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
        run_call = next(c for c in calls if "run" in c)
        self.assertIn(str(self.layout.box_podman_root("system-dev")), run_call)
        self.assertIn(f"GH_CONFIG_DIR={config.GH_CONFIG_DIR}", run_call)
        self.assertIn(f"type=bind,source={self.layout.profiles_dir},destination=/run/box-profiles,readonly=true",
                      run_call)
        self.assertIn(f"PATH={self.owner_home}/.local/bin:{self.layout.box_guix_profile('system-dev')}/bin:"
                      f"/run/box-profiles/box-harnesses/bin:"
                      f"/run/box-profiles/lark-cli/bin:{self.guest_profile}/bin", run_call)
        self.assertIn("--network=pasta", run_call)
        self.assertIn("--security-opt=no-new-privileges", run_call)

        # Enter succeeds and returns command exit code.
        self.assertEqual(
            box.enter_box(
                self.layout, "system-dev", directory="~/src/pylon",
                command=["echo", "hi"], podman_bin=self.fake_podman,
            ),
            0,
        )
        self.assertEqual(
            box.enter_box(
                self.layout, "system-dev", command=["FAIL_CMD"], podman_bin=self.fake_podman,
            ),
            42,
        )

        # Session notes must stay visible in this box's HOME across rebuilds.
        home = self.layout.box_home("system-dev")
        notes = Path(".local/state/agents")
        self.assertTrue((home / notes).is_dir())
        note = home / notes / "sessions/one/todo.md"
        note.parent.mkdir(parents=True)
        note.write_text("persist\n", encoding="utf-8")
        new_profile = _make_fake_guest_profile(self.tmp / "new-guest-profile")
        rebuilt = box.rebuild_box(
            self.layout, "system-dev", box_profile=str(new_profile),
            network=False, github_credentials=False, paseo=False,
            nested_podman=False, gpu=False, podman_bin=self.fake_podman,
        )
        self.assertEqual(rebuilt["box_profile"], str(new_profile))
        self.assertEqual(rebuilt["network"], "none")
        self.assertEqual(note.read_text(encoding="utf-8"), "persist\n")
        self.assertFalse(self.layout.session_notes_dir.exists())
        calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
        runs = [call for call in calls if "run" in call]
        self.assertEqual(len(runs), 2)
        for run in runs:
            self.assertIn(f"type=bind,source={home.resolve()},destination={self.owner_home}", run)
            self.assertFalse(any(str(self.owner_home / notes) in arg for arg in run))

        # Status and list reflect running state.
        st = box.box_status(self.layout, "system-dev", podman_bin=self.fake_podman)
        self.assertEqual(st["state"], "running")
        self.assertEqual(len(box.list_boxes(self.layout, podman_bin=self.fake_podman)), 1)

        # Stop removes container and cleans volatile rootfs, preserving HOME.
        box.stop_box(self.layout, "system-dev", podman_bin=self.fake_podman)
        self.assertFalse((self.layout.box_runtime("system-dev") / "rootfs").exists())
        self.assertTrue(note.is_file())
        self.assertEqual(
            box.box_status(self.layout, "system-dev", podman_bin=self.fake_podman)["state"],
            "absent",
        )

    def test_autostart_policy_and_credentials_use_host_git(self):
        box.create_box(self.layout, "cred-box", codex_auth_mode="login", host_home=self.owner_home)
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "boxes").mkdir()
        (repo / "boxes/cred-box.toml").write_text("version = 1\n")
        _run_git(repo, "add", "boxes")
        _run_git(repo, "commit", "-m", "add box")

        # Run the real credential service and policy reader without signing or contacting GitHub.
        key = self.tmp / "fake.pem"
        key.touch(mode=0o600)
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            f'[boxes]\nautostart = ["cred-box"]\n[github_app]\napp_id = 99\nprivate_key = "{key}"\n'
        )
        profile = self.tmp / "host-generation"
        self.layout.host_profile.symlink_to(profile)
        tools = profile / "bin"
        tools.mkdir(parents=True)
        (self.tmp / "python3").symlink_to(sys.executable)  # Interpreter for the fake tools.
        (tools / "git").symlink_to(shutil.which("git"))
        (tools / "openssl").write_text("#!/bin/sh\necho fake-signature\n")
        (tools / "openssl").chmod(0o755)

        with mock.patch.dict(os.environ, PATH=str(self.tmp)), \
                mock.patch.object(box_lifecycle, "_start_publish_server"), \
                mock.patch.object(paseo, "wait_for_paseo_socket"):
            results = box.autostart_boxes(
                self.layout, podman_bin=self.fake_podman,
                nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter,
            )
        self.assertEqual(results, [{"name": "cred-box", "status": "started"}])
        sock = self.layout.box_runtime("cred-box") / "credentials/credentials.sock"
        try:
            self.assertTrue((self.layout.policy_snapshot_dir / "current").is_symlink())
            self.assertTrue(sock.exists())
            st = box.box_status(self.layout, "cred-box", podman_bin=self.fake_podman)
            self.assertTrue(st["github_credentials_running"])
            # A profile switch must not break policy checks in the running service.
            self.layout.host_profile.unlink()
            with self.assertRaisesRegex(CredentialError, "^denied$"):
                client.request(sock, "owner/unlisted")
            # The service reads the same custom config directory as box start.
            local = self.layout.host_config.parent / "boxes"
            local.mkdir()
            (local / "cred-box.toml").write_text("version = 1\n")
            with self.assertRaisesRegex(CredentialError, "^invalid_policy$"):
                client.request(sock, "owner/unlisted")
        finally:
            box.stop_box(self.layout, "cred-box", podman_bin=self.fake_podman)
        self.assertFalse(sock.exists())
        self.assertFalse((self.layout.box_runtime("cred-box") / "credentials.pid").exists())

    def test_remove_tree_falls_back_to_podman_unshare(self):
        target = self.tmp / "subuid-leftover"
        (target / "var/tmp").mkdir(parents=True)
        real_rmtree = shutil.rmtree
        calls = []

        def fake_run(argv, **kwargs):
            calls.append(argv)
            real_rmtree(target)
            return subprocess.CompletedProcess(argv, 0, "", "")

        with mock.patch.object(box_rootfs.shutil, "rmtree"), \
             mock.patch.object(box_rootfs.subprocess, "run", side_effect=fake_run):
            box_rootfs.remove_tree(target, self.layout, podman_bin=self.fake_podman)

        self.assertFalse(target.exists())
        self.assertEqual(
            calls,
            [[str(self.fake_podman), "unshare", "rm", "-rf", "--", str(target)]],
        )

    def test_fhs_uses_resolved_lib_and_guest_ldconfig_and_marks_files_root_owned(self):
        root = self.tmp / "rootfs"
        guest = self.guest_profile
        lib = self.tmp / "real-lib"
        (guest / "lib").rename(lib)
        (guest / "lib").symlink_to(lib)
        conf, cache = root / "etc/ld.so.conf", root / "etc/ld.so.cache"
        for subdir in ("sbin", "bin"):
            tool = guest / subdir / "ldconfig"
            tool.write_text("#!/bin/sh\nexit 1\n")
            tool.chmod(0o755)
        for subdir in ("sbin", "bin"):
            tool = guest / subdir / "ldconfig"
            tool.write_text('#!/bin/sh\nprintf "%s\\n" "$@" > "$2"\nchmod 600 "$2"\n')
            with self.subTest(subdir=subdir), mock.patch.object(box_rootfs, "chown_rootfs_etc") as chown:
                self.assertTrue(box_rootfs.build_rootfs(root, guest, self.layout, fhs=True, chown_root_files=True))
                for rel in ("lib", "lib64", "usr/lib", "usr/lib64"):
                    self.assertEqual((root / rel).readlink(), lib)
                self.assertEqual(conf.read_text(), f"{lib}\n")
                self.assertEqual(cache.read_text().splitlines(), ["-C", str(cache), "-f", str(conf), "-X"])
                for path in (conf, cache):
                    self.assertIn(path, chown.call_args.args[1])
                    self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o644)
            tool.chmod(0o644)

    def test_fhs_ldconfig_error_aborts_but_missing_tool_keeps_loader(self):
        root = self.tmp / "rootfs"
        guest = self.guest_profile
        (guest / "sbin/ldconfig").unlink()
        ldconfig = guest / "bin/ldconfig"
        ldconfig.write_text("#!/bin/sh\necho 'cache write failed' >&2\nexit 1\n")
        ldconfig.chmod(0o755)
        with self.assertRaisesRegex(box.BoxError, "ldconfig.*cache write failed"):
            box_rootfs.build_rootfs(root, guest, self.layout, fhs=True)
        ldconfig.unlink()
        with redirect_stderr(io.StringIO()) as stderr:
            self.assertTrue(box_rootfs.build_rootfs(root, guest, self.layout, fhs=True))
        self.assertIn(f"warning: no ldconfig in {guest}", stderr.getvalue())
        self.assertIn("/etc/ld.so.cache was not generated", stderr.getvalue())
        for rel in ("lib", "lib64"):
            self.assertEqual((root / rel).readlink(), (guest / "lib").resolve())
        self.assertTrue((root / "etc/ld.so.conf").is_file())
        self.assertFalse((root / "etc/ld.so.cache").exists())
        self.assertFalse(box_rootfs.build_rootfs(root, guest, self.layout))
        self.assertFalse((root / "lib64").is_symlink())
        self.assertFalse((root / "etc/ld.so.conf").exists())

    def test_old_guest_warns_and_starts_without_fhs(self):
        lib = self.guest_profile / "lib"
        (lib / "ld-linux-x86-64.so.2").unlink()
        self.assertFalse(box_rootfs.has_fhs_loader(self.guest_profile))
        lib.rmdir()
        box.create_box(self.layout, "old", codex_auth_mode="login", host_home=self.owner_home)
        with redirect_stderr(io.StringIO()) as stderr:
            started = self._minimal_start("old")
        self.assertIn("skipping FHS", stderr.getvalue())
        self.assertIs(started["fhs"], False)
        root = self.layout.box_runtime("old") / "rootfs"
        for rel in ("lib", "lib64", "usr/lib", "usr/lib64", "etc/ld.so.conf", "etc/ld.so.cache"):
            self.assertFalse(os.path.lexists(root / rel))

    def test_fhs_rejects_non_executable_and_dangling_loaders(self):
        loader = self.guest_profile / "lib/ld-linux-x86-64.so.2"
        loader.chmod(0o644)
        self.assertFalse(box_rootfs.has_fhs_loader(self.guest_profile))
        loader.unlink()
        loader.symlink_to("missing-loader")
        box.create_box(self.layout, "broken", codex_auth_mode="login", host_home=self.owner_home)
        with redirect_stderr(io.StringIO()) as stderr:
            started = self._minimal_start("broken")
        self.assertIn("skipping FHS", stderr.getvalue())
        self.assertIs(started["fhs"], False)
        root = self.layout.box_runtime("broken") / "rootfs"
        self.assertFalse(os.path.lexists(root / "lib64"))
        self.assertFalse((root / "etc/ld.so.cache").exists())

    def test_daemon_mount_requires_network_enabled_daemon_and_real_socket(self):
        directory = self.tmp / "daemon-socket"
        directory.mkdir()
        sock = directory / "socket"
        alias = self.tmp / "alias"
        alias.symlink_to(directory)
        (directory / "link").symlink_to(sock)
        (directory / "file").touch()
        opts = dict(publish=False, github_credentials=False, paseo=False, gpu=False,
                    nested_podman=False, podman_bin=self.fake_podman,
                    nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter)
        dest = config.GUIX_DAEMON_SOCKET_DIR
        self.assertEqual(config.GUIX_DAEMON_SOCKET, Path("/var/guix/daemon-socket/socket"))
        with socket.socket(socket.AF_UNIX) as listener:
            listener.bind(str(sock))
            for name, path, flags in (
                ("default", sock, {}),
                ("offline", sock, {"network": False}),
                ("disabled", sock, {"guix_daemon": False}),
                ("missing", directory / "absent", {}),
                ("file", directory / "file", {}),
                ("link", directory / "link", {}),
                ("symlink-parent", alias / "socket", {}),
            ):
                with self.subTest(name=name):
                    box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
                    with mock.patch.object(box_lifecycle, "GUIX_DAEMON_SOCKET", path):
                        started = box.start_box(self.layout, name, **opts, **flags)
                    root = self.layout.box_runtime(name) / "rootfs"
                    expected = name == "default"
                    self.assertIs(started["guix_daemon"], expected)
                    self.assertEqual((root / dest.relative_to("/")).is_dir(), expected)
                    self.assertIs(started["fhs"], True)
                    run = next(json.loads(line) for line in reversed(self.podman_log.read_text().splitlines())
                               if '"run"' in line)
                    self.assertEqual([arg for arg in run if str(dest) in arg],
                                     [f"type=bind,source={directory},destination={dest},readonly=true"]
                                     if expected else [])
                    profiles = self.layout.box_guix_profiles_dir(name)
                    self.assertIn(f"type=bind,source={profiles},destination={profiles}", run)
                    self.assertTrue((root / profiles.relative_to("/")).is_dir())
                    self.assertIn(f"PYLON_BOX_GUIX_PROFILE={profiles}/user", run)
                    self.assertEqual(started["box_guix_profile"], str(profiles / "user"))
                    self.assertFalse(any("LD_LIBRARY_PATH" in arg for arg in run))
            rebuilt = box.rebuild_box(self.layout, "disabled", guix_daemon_socket=sock, fhs=False, **opts)
            self.assertTrue(rebuilt["guix_daemon"])
            self.assertFalse(rebuilt["fhs"])
            self.assertFalse((self.layout.box_runtime("disabled") / "rootfs/lib64").is_symlink())

    def test_box_profile_is_private_and_persists_at_the_same_home_path_offline(self):
        layout = replace(self.layout, state_root=self.owner_home / ".local/state/pylon")
        _make_fake_guest_profile(layout.guest_profile)
        opts = dict(network=False, paseo=False, github_credentials=False, nested_podman=False,
                    gpu=False, podman_bin=self.fake_podman)
        box.create_box(layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        profiles = layout.box_guix_profiles_dir("dev")
        self.assertEqual(profiles, layout.box_dir("dev") / "guix-profiles")
        self.assertEqual(stat.S_IMODE(profiles.stat().st_mode), 0o700)
        self.assertEqual(list(profiles.iterdir()), [])
        user = layout.box_guix_profile("dev")
        self.assertEqual(user, profiles / "user")
        status = box.box_status(layout, "dev", podman_bin=self.fake_podman)
        self.assertEqual(status["box_guix_profile"], str(user))
        self.assertIsNone(status["box_guix_profile_target"])
        profiles.rmdir()  # Simulate a box created before the profile mount existed.
        started = box.start_box(layout, "dev", **opts)
        self.assertEqual(started["box_guix_profile"], str(user))
        mount = layout.box_home("dev") / profiles.relative_to(self.owner_home)
        self.assertTrue(mount.is_dir())
        self.assertEqual(list(profiles.iterdir()), [])
        self.assertFalse((layout.box_runtime("dev") / "rootfs" / profiles.relative_to("/")).exists())

        generation = profiles / "user-1-link"
        generation.symlink_to(self.guest_profile)
        user.symlink_to(generation.name)
        box.rebuild_box(layout, "dev", guix_daemon=False, **opts)
        status = box.box_status(layout, "dev", podman_bin=self.fake_podman)
        self.assertEqual(status["box_guix_profile_target"], str(self.guest_profile))
        runs = [json.loads(line) for line in self.podman_log.read_text().splitlines() if '"run"' in line]
        self.assertEqual(len(runs), 2)
        for run in runs:
            self.assertIn(f"type=bind,source={profiles},destination={profiles}", run)
            self.assertIn(f"PYLON_BOX_GUIX_PROFILE={user}", run)
            self.assertFalse(any(str(config.GUIX_DAEMON_SOCKET_DIR) in arg for arg in run))
        self.assertTrue((user / "bin/python3").is_file())
        self.assertEqual(list(mount.iterdir()), [])

    def test_guix_profile_status_matches_mount_and_env_through_state_alias(self):
        alias = self.tmp / "state-alias"
        alias.symlink_to(self.layout.state_root)
        layout = replace(self.layout, state_root=alias)
        box.create_box(layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        started = box.start_box(layout, "dev", network=False, paseo=False, nested_podman=False,
                                gpu=False, podman_bin=self.fake_podman)
        status = box.box_status(layout, "dev", podman_bin=self.fake_podman)
        profiles = self.layout.box_dir("dev") / "guix-profiles"
        self.assertEqual(status["box_guix_profile"], str(profiles / "user"))
        self.assertEqual(started["box_guix_profile"], status["box_guix_profile"])
        run = next(json.loads(line) for line in self.podman_log.read_text().splitlines() if '"run"' in line)
        self.assertIn(f"PYLON_BOX_GUIX_PROFILE={profiles}/user", run)
        self.assertIn(f"type=bind,source={profiles},destination={profiles}", run)

    def test_custom_state_home_reserves_profile_mount_for_create_and_add_repo(self):
        layout = replace(self.layout, state_root=self.owner_home / "state/pylon")
        _make_fake_guest_profile(layout.guest_profile)
        mount = "~/state/pylon/boxes/dev/guix-profiles"
        targets = ("~/state/pylon/boxes/dev", mount, f"{mount}/repo")
        for target in targets:
            with self.subTest(create=target), self.assertRaisesRegex(box.BoxError, "overlaps.*guix-profiles"):
                box.create_box(layout, "dev", repos=[f"~/src/local={target}"],
                               codex_auth_mode="login", host_home=self.owner_home)
        box.create_box(layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        for target in targets:
            with self.subTest(add=target), self.assertRaisesRegex(box.BoxError, "overlaps.*guix-profiles"):
                box.add_repo(layout, "dev", "~/src/local", target=target)

    def test_guix_profile_mount_refuses_to_hide_existing_files(self):
        layout = replace(self.layout, state_root=self.owner_home / "state/pylon")
        _make_fake_guest_profile(layout.guest_profile)
        box.create_box(layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        mount = layout.box_home("dev") / layout.box_guix_profiles_dir("dev").relative_to(self.owner_home)
        mount.mkdir(parents=True)
        (mount / ".keep").write_text("local work")
        with self.assertRaisesRegex(box.BoxError, "Guix profiles mount point.*Move existing files aside"):
            box.start_box(layout, "dev", network=False, paseo=False, nested_podman=False,
                          gpu=False, podman_bin=self.fake_podman)
        self.assertEqual((mount / ".keep").read_text(), "local work")
        self.assertNotIn('"run"', self.podman_log.read_text())

    def test_guix_profile_mount_refuses_symlinks_in_home_or_at_source(self):
        layout = replace(self.layout, state_root=self.owner_home / ".local/state/pylon")
        _make_fake_guest_profile(layout.guest_profile)
        outside = self.tmp / "outside"
        outside.mkdir()
        for name in ("ancestor", "leaf", "source"):
            with self.subTest(name=name):
                box.create_box(layout, name, codex_auth_mode="login", host_home=self.owner_home)
                profiles = layout.box_guix_profiles_dir(name)
                home = layout.box_home(name)
                if name == "source":
                    profiles.rmdir()
                    link = profiles
                elif name == "ancestor":
                    link = home / ".local/state/pylon"
                else:
                    link = home / profiles.relative_to(self.owner_home)
                    link.parent.mkdir(parents=True)
                link.symlink_to(outside)
                with self.assertRaisesRegex(box.BoxError, "not a real directory|unsafe runtime directory"):
                    box.start_box(layout, name, network=False, paseo=False, nested_podman=False,
                                  gpu=False, podman_bin=self.fake_podman)
                self.assertEqual(list(outside.iterdir()), [])
        self.assertNotIn('"run"', self.podman_log.read_text())

    def test_reserved_profile_and_daemon_mount_paths(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        for target in ("~/.local/state", "~/.local/state/pylon", "~/.local/state/pylon/boxes/repo"):
            with self.subTest(target=target), self.assertRaisesRegex(box.BoxError, "overlaps"):
                box.add_repo(self.layout, "dev", "~/src/local", target=target)
        for path in ("/var/guix", "/var/guix/daemon-socket", "~/.local/state/pylon/boxes"):
            with self.subTest(path=path), self.assertRaisesRegex(box_policy.Error, "reserved"):
                policy = f'version = 1\n[[shared_paths]]\npath = "{path}"\nmode = "ro"\n'
                box_policy.parse(policy.encode(), source="local", path="boxes/dev.toml")

    def test_build_rootfs_sets_readable_modes_under_umask_077(self):
        runtime = self.tmp / "umask-runtime"
        runtime.mkdir(mode=0o700)
        runtime.chmod(0o700)
        rootfs = runtime / "rootfs"
        ca_bundle = self.tmp / "ca.crt"
        ca_bundle.write_text("dummy\n", encoding="utf-8")
        init_script = box_rootfs.render_box_init_script(
            uid=self.layout.uid,
            gid=self.layout.gid,
            owner_home=self.layout.owner_home,
            nested_podman=True,
            newuidmap_bin=Path("/usr/bin/newuidmap"),
            newgidmap_bin=Path("/usr/bin/newgidmap"),
            setcap_bin=Path("/usr/bin/setcap"),
            sleep_bin=Path("/bin/sleep"),
        )
        self.assertIn("os.chmod(HELPERS_DIR, 0o755)", init_script)

        modes_at_chown = {}

        def fake_run(argv, **kwargs):
            self.assertEqual(argv[1:4], ["unshare", "chown", "1:1"])
            for path_str in argv[5:]:
                p = Path(path_str)
                modes_at_chown[p.relative_to(rootfs).as_posix()] = stat.S_IMODE(p.stat().st_mode)
            return subprocess.CompletedProcess(argv, 0, "", "")

        old_umask = os.umask(0o077)
        try:
            with mock.patch.object(box_rootfs.subprocess, "run", side_effect=fake_run):
                box_rootfs.build_rootfs(
                    rootfs,
                    self.layout.guest_profile,
                    self.layout,
                    ca_bundle=ca_bundle,
                    podman_bin=self.fake_podman,
                    nested_podman=True,
                    init_script=init_script,
                    opencode_wrapper=True,
                    extra_mount_dirs=["/sys/devices/pci0000:00/0000:63:00.0"],
                    chown_root_files=True,
                )
        finally:
            os.umask(old_umask)

        self.assertEqual(stat.S_IMODE(runtime.stat().st_mode), 0o700)
        hooks = rootfs / "etc/codex/hooks.json"
        self.assertEqual(json.loads(hooks.read_text()), {"hooks": {}})
        self.assertEqual(stat.S_IMODE(hooks.stat().st_mode), 0o644)
        codex_config = rootfs / "etc/codex/config.toml"
        self.assertIs(tomllib.loads(codex_config.read_text())["features"]["omit_skill_descriptions"], False)
        self.assertEqual(stat.S_IMODE(codex_config.stat().st_mode), 0o644)
        self.assertEqual((rootfs / "usr/bin/python3").readlink(),
                         (self.layout.guest_profile / "bin/python3").resolve())
        self.assertEqual(
            modes_at_chown,
            {
                "etc/passwd": 0o644,
                "etc/group": 0o644,
                "etc/subuid": 0o644,
                "etc/subgid": 0o644,
                "etc/pylon-box-init.py": 0o755,
                "etc/pylon/wrappers/opencode": 0o755,
            },
        )
        for rel in (
            ".",
            "etc",
            "etc/containers",
            "etc/pylon",
            "etc/pylon/wrappers",
            "etc/ssl",
            "etc/ssl/certs",
            "bin",
            "usr",
            "usr/bin",
            "var",
            "var/tmp",
            "run/box-profiles",
            "sys",
            "sys/devices",
            "sys/devices/pci0000:00",
            "sys/devices/pci0000:00/0000:63:00.0",
        ):
            self.assertEqual(
                stat.S_IMODE((rootfs / rel).stat().st_mode),
                0o755,
                f"expected 0755 on directory {rel}",
            )
        for rel in (
            "etc/passwd",
            "etc/group",
            "etc/subuid",
            "etc/subgid",
            "etc/nsswitch.conf",
            "etc/hosts",
            "etc/containers/policy.json",
            "etc/containers/registries.conf",
            "etc/containers/storage.conf",
            "etc/ssl/certs/ca-certificates.crt",
        ):
            self.assertEqual(
                stat.S_IMODE((rootfs / rel).stat().st_mode),
                0o644,
                f"expected 0644 on file {rel}",
            )
        self.assertEqual(stat.S_IMODE((rootfs / "etc/pylon-box-init.py").stat().st_mode), 0o755)

    def test_paseo_config_preserves_user_keys(self):
        box_home = self.tmp / "paseo-home"
        box_home.mkdir()
        paseo.ensure_paseo_config(box_home)
        cfg_path = box_home / ".paseo/config.json"
        data = json.loads(cfg_path.read_text(encoding="utf-8"))
        self.assertEqual(data["daemon"]["listen"], config.PASEO_LISTEN_URI)
        self.assertFalse(data["daemon"]["relay"]["enabled"])
        self.assertFalse(data["daemon"]["enableTerminalAgentHooks"])
        self.assertNotIn("tools", data["daemon"])
        self.assertFalse(data["features"]["dictation"]["enabled"])
        self.assertFalse(data["features"]["voiceMode"]["enabled"])

        # User customizations must be preserved while listen/relay stay enforced.
        data["daemon"]["tools"] = {"enabled": True, "groups": {"browser": True}}
        data["daemon"]["enableTerminalAgentHooks"] = True
        data["agents"] = {"providers": {"codex": {"paseoTools": {"enabled": False}}}}
        data["daemon"]["listen"] = "127.0.0.1:6767"
        data["daemon"]["relay"]["enabled"] = True
        cfg_path.write_text(json.dumps(data), encoding="utf-8")
        paseo.ensure_paseo_config(box_home)
        updated = json.loads(cfg_path.read_text(encoding="utf-8"))
        self.assertEqual(updated["daemon"]["tools"], data["daemon"]["tools"])
        self.assertTrue(updated["daemon"]["enableTerminalAgentHooks"])
        self.assertEqual(updated["agents"]["providers"], data["agents"]["providers"])
        self.assertEqual(updated["daemon"]["listen"], config.PASEO_LISTEN_URI)
        self.assertFalse(updated["daemon"]["relay"]["enabled"])

    def test_antigravity_sandbox_store_rule_on_create_and_start(self):
        box.create_box(self.layout, "agy-box", codex_auth_mode="login", host_home=self.owner_home)
        path = self.layout.box_home("agy-box") / ".gemini/antigravity-cli/settings.json"
        self.assertEqual(json.loads(path.read_text()), {"permissions": {"allow": ["read_file(/gnu/store)"]}})

        # An older box keeps its own configuration when the rule is added.
        path.write_text('{"permissions": {"allow": ["command(git)"]}}')
        self._minimal_start("agy-box")
        self.assertEqual(
            json.loads(path.read_text())["permissions"]["allow"],
            ["command(git)", "read_file(/gnu/store)"],
        )

        box.stop_box(self.layout, "agy-box", podman_bin=self.fake_podman)
        path.write_text("{broken")
        err = io.StringIO()
        with redirect_stderr(err):
            self._minimal_start("agy-box")
        self.assertIn("agy-box: could not configure the Antigravity sandbox", err.getvalue())
        self.assertEqual(path.read_text(), "{broken")

    def test_shared_codex_auth_default_mount_recovery_and_sync_skip(self):
        host_codex = self.owner_home / ".codex"
        host_codex.mkdir(mode=0o700, exist_ok=True)
        host_auth = host_codex / "auth.json"
        host_auth.write_bytes(b'{"OPENAI_API_KEY":"sk-host-should-not-copy"}\n')
        host_auth.chmod(0o600)

        # Default mode for ordinary boxes is shared; privileged defaults to login and forbids shared.
        meta = box.create_box(self.layout, "shared-dev", host_home=self.owner_home)
        self.assertEqual(meta["codex_auth"], "shared")
        self.assertEqual(meta["codex_auth_result"], "shared")
        self.assertTrue(self.layout.codex_auth_dir.is_dir())
        self.assertEqual(stat.S_IMODE(self.layout.codex_auth_dir.lstat().st_mode), 0o700)
        # Host auth.json is not copied into the shared directory.
        self.assertEqual(list(self.layout.codex_auth_dir.iterdir()), [])
        box_codex = self.layout.box_home("shared-dev") / ".codex"
        self.assertEqual(os.readlink(box_codex / "auth.json"), str(config.CODEX_AUTH_MOUNT / "auth.json"))
        self.assertEqual(os.readlink(box_codex / "auth.lock"), str(config.CODEX_AUTH_MOUNT / "auth.lock"))

        with self.assertRaisesRegex(box.BoxError, "privileged box cannot use shared Codex auth"):
            box.create_box(
                self.layout, "privileged", privileged=True, codex_auth_mode="shared", host_home=self.owner_home,
            )
        self.assertFalse(self.layout.box_dir("privileged").exists())

        priv_meta = box.create_box(self.layout, "privileged", privileged=True, host_home=self.owner_home)
        self.assertEqual(priv_meta["codex_auth"], "login")
        self.assertEqual(priv_meta["codex_auth_result"], "login")

        # Manual box.json edit putting shared on privileged or an invalid mode is rejected.
        priv_meta_path = self.layout.box_meta("privileged")
        saved_priv = priv_meta_path.read_text(encoding="utf-8")
        priv_data = json.loads(saved_priv)
        priv_data["codex_auth"] = "shared"
        priv_meta_path.write_text(json.dumps(priv_data), encoding="utf-8")
        with self.assertRaisesRegex(box.BoxError, "privileged box cannot use shared Codex auth"):
            self._minimal_start("privileged")
        with self.assertRaisesRegex(box.BoxError, "privileged box cannot use shared Codex auth"):
            box.sync_auth(self.layout, "privileged", agents=("codex",), host_home=self.owner_home)
        priv_meta_path.write_text(saved_priv, encoding="utf-8")

        shared_meta_path = self.layout.box_meta("shared-dev")
        saved_shared = shared_meta_path.read_text(encoding="utf-8")
        bad_data = json.loads(saved_shared)
        bad_data["codex_auth"] = "shared "
        shared_meta_path.write_text(json.dumps(bad_data), encoding="utf-8")
        with self.assertRaisesRegex(box.BoxError, "invalid codex_auth"):
            self._minimal_start("shared-dev")
        with self.assertRaisesRegex(box.BoxError, "invalid codex_auth"):
            box.sync_auth(self.layout, "shared-dev", agents=("codex",), host_home=self.owner_home)
        shared_meta_path.write_text(saved_shared, encoding="utf-8")

        # Starting a shared box mounts codex_auth_dir rw at /run/box-codex-auth.
        self._minimal_start("shared-dev")
        calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
        run_call = [c for c in calls if "run" in c][-1]
        expected_mount = (
            f"type=bind,source={self.layout.codex_auth_dir.resolve()},"
            f"destination={config.CODEX_AUTH_MOUNT}"
        )
        self.assertIn(expected_mount, run_call)
        self.assertTrue((self.layout.box_runtime("shared-dev") / "rootfs/run/box-codex-auth").is_dir())

        # A non-shared (login) box does not get the shared Codex auth mount.
        box.create_box(self.layout, "login-dev", codex_auth_mode="login", host_home=self.owner_home)
        self._minimal_start("login-dev")
        calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
        login_run = [c for c in calls if "run" in c][-1]
        self.assertFalse(any(str(config.CODEX_AUTH_MOUNT) in arg for arg in login_run))

        # Simulating codex logout (which unlinks auth.json): next start restores the symlink.
        box.stop_box(self.layout, "shared-dev", podman_bin=self.fake_podman)
        (box_codex / "auth.json").unlink()
        self._minimal_start("shared-dev")
        self.assertEqual(os.readlink(box_codex / "auth.json"), str(config.CODEX_AUTH_MOUNT / "auth.json"))

        # Replacing auth.json with a regular file causes start_box to fail and preserve the file.
        box.stop_box(self.layout, "shared-dev", podman_bin=self.fake_podman)
        (box_codex / "auth.json").unlink()
        (box_codex / "auth.json").write_bytes(b'{"OPENAI_API_KEY":"sk-local-keep"}\n')
        (box_codex / "auth.json").chmod(0o600)
        with self.assertRaisesRegex(box.BoxError, "Codex shared auth setup failed"):
            self._minimal_start("shared-dev")
        self.assertEqual((box_codex / "auth.json").read_bytes(), b'{"OPENAI_API_KEY":"sk-local-keep"}\n')
        (box_codex / "auth.json").unlink()
        (box_codex / "auth.json").symlink_to(config.CODEX_AUTH_MOUNT / "auth.json")

        # sync_auth skips shared Codex both in full sync and explicit --agent codex --force.
        shared_file = self.layout.codex_auth_dir / "auth.json"
        shared_file.write_bytes(b'{"OPENAI_API_KEY":"sk-shared-live"}\n')
        shared_file.chmod(0o600)
        for agents, force in ((None, False), (("codex",), True)):
            synced = box.sync_auth(
                self.layout,
                "shared-dev",
                agents=agents,
                force=force,
                host_home=self.owner_home,
                podman_bin=self.fake_podman,
            )
            self.assertEqual(synced["agents"]["codex"], "shared")
            self.assertEqual(synced["paseo_refresh_mode"], "skipped")
            self.assertEqual(os.readlink(box_codex / "auth.json"), str(config.CODEX_AUTH_MOUNT / "auth.json"))
            self.assertEqual(shared_file.read_bytes(), b'{"OPENAI_API_KEY":"sk-shared-live"}\n')

        # Unsafe shared directory modes or symlinks are rejected on both start and create.
        self.layout.codex_auth_dir.chmod(0o755)
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            self._minimal_start("shared-dev")
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            box.create_box(self.layout, "bad-mode-box", host_home=self.owner_home)
        self.assertFalse(self.layout.box_dir("bad-mode-box").exists())

        self.layout.codex_auth_dir.chmod(0o500)
        with self.assertRaisesRegex(box.BoxError, "expected mode 0700"):
            self._minimal_start("shared-dev")
        self.layout.codex_auth_dir.chmod(0o700)

        backup = self.tmp / "codex-auth-backup"
        self.layout.codex_auth_dir.rename(backup)
        self.layout.codex_auth_dir.symlink_to(backup)
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            self._minimal_start("shared-dev")
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            box.create_box(self.layout, "symlink-dir-box", host_home=self.owner_home)
        self.assertFalse(self.layout.box_dir("symlink-dir-box").exists())
        self.layout.codex_auth_dir.unlink()
        backup.rename(self.layout.codex_auth_dir)

        # Deleting a shared box preserves the shared host directory and its credentials.
        box.delete_box(self.layout, "shared-dev", podman_bin=self.fake_podman)
        self.assertTrue(shared_file.is_file())
        self.assertEqual(shared_file.read_bytes(), b'{"OPENAI_API_KEY":"sk-shared-live"}\n')

    def test_nested_podman_paseo_and_gpu_start(self):
        box.create_box(self.layout, "full-box", codex_auth_mode="login", host_home=self.owner_home)
        shutil.copy(self.guest_profile / "bin/sh", self.guest_profile / "bin/opencode")
        fake_gpu_dev = Path("/dev/dri/renderD128")
        fake_pci_dir = Path("/sys/devices/pci0000:00/0000:63:00.0")

        with mock.patch.object(paseo, "paseo_socket_ready", return_value=True), \
             mock.patch.object(
                 box_rootfs,
                 "discover_gpu_mounts",
                 return_value=(
                     [fake_gpu_dev],
                     [
                         (Path("/sys/dev/char"), "/sys/dev/char", True),
                         (fake_pci_dir, str(fake_pci_dir), True),
                     ],
                 ),
             ):
            started = box.start_box(
                self.layout,
                "full-box",
                publish=False,
                github_credentials=False,
                paseo=True,
                nested_podman=True,
                gpu=True,
                podman_bin=self.fake_podman,
                nft_bin=self.fake_nft,
                nsenter_bin=self.fake_nsenter,
            )

        self.assertTrue(started["paseo"])
        self.assertTrue(started["nested_podman"])
        self.assertEqual(started["gpu_devices"], [str(fake_gpu_dev)])

        rootfs = self.layout.box_runtime("full-box") / "rootfs"
        self.assertEqual(
            (rootfs / "etc/subuid").read_text(encoding="utf-8"),
            f"alice:{config.NESTED_SUBID_START}:{config.NESTED_SUBID_COUNT}\n",
        )
        self.assertTrue((rootfs / "etc/containers/policy.json").is_file())
        self.assertIn("ignore_chown_errors", (rootfs / "etc/containers/storage.conf").read_text(encoding="utf-8"))
        self.assertTrue((rootfs / "etc/pylon-box-init.py").is_file())

        calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
        chown_call = next(c for c in calls if c[:2] == ["unshare", "chown"])
        self.assertEqual(chown_call[2], "1:1")
        run_call = next(c for c in calls if "run" in c)
        self.assertIn("--user=0:0", run_call)
        self.assertIn("--group-add=keep-groups", run_call)
        self.assertIn("--security-opt=unmask=/proc/*", run_call)
        self.assertIn(f"--tmpfs={config.BOX_HELPERS_MOUNT}:rw,suid,exec,mode=755", run_call)
        self.assertIn(f"PATH={self.owner_home}/.local/bin:{config.BOX_HELPERS_MOUNT}:"
                      f"{self.layout.box_guix_profile('full-box')}/bin:/etc/pylon/wrappers:"
                      f"/run/box-profiles/box-harnesses/bin:/run/box-profiles/lark-cli/bin:{self.guest_profile}/bin",
                      run_call)
        self.assertIn("--tmpfs=/var/tmp:rw,mode=1777", run_call)
        self.assertIn(f"--device={fake_gpu_dev}", run_call)
        # Paths with colons (PCI sysfs) must use --mount instead of --volume.
        self.assertIn(f"type=bind,source={fake_pci_dir},destination={fake_pci_dir},readonly=true", run_call)

    def _grant_weixin(self, *names):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "boxes").mkdir()
        for name in names:
            (repo / f"boxes/{name}.toml").write_text("version = 1\n[agent_connect]\nweixin = true\n")
        _run_git(repo, "add", "boxes")
        _run_git(repo, "commit", "-m", "grant weixin")

    def test_feishu_grant_mounts_agent_connect_and_starts_listener(self):
        repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(repo, remote=skills.SOURCES[skills.POLICY])
        (repo / "boxes").mkdir()
        (repo / "boxes/dev.toml").write_text("version = 1\n[agent_connect]\nfeishu = true\n")
        _run_git(repo, "add", "boxes")
        _run_git(repo, "commit", "-m", "grant feishu")
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        with mock.patch.object(paseo, "wait_for_paseo_socket"):
            box.start_box(self.layout, "dev", network=False, paseo=True,
                          nested_podman=False, gpu=False, podman_bin=self.fake_podman)
        run = json.loads(self.podman_log.read_text().splitlines()[-1])
        root = self.layout.agent_connect_dir
        self.assertIn(
            f"type=bind,source={root / 'dev'},destination=/run/agent-connect,readonly=true",
            run,
        )
        init = self.layout.box_runtime("dev") / "rootfs/etc/pylon-box-init.py"
        self.assertIn(f"AGENT_CONNECT_BIN = {str(self.guest_profile / 'bin/pylon')!r}", init.read_text())

    def test_weixin_mount_and_listener_require_grant_and_paseo(self):
        self._grant_weixin("dev", "offline")
        root = self.layout.agent_connect_dir
        self.assertEqual(root, self.layout.runtime_base / "agent-connect")
        pylon = self.guest_profile / "bin/pylon"
        for name in ("other", "offline", "dev"):
            box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
            with mock.patch.object(paseo, "wait_for_paseo_socket"):
                box.start_box(self.layout, name, network=False, paseo=name != "offline",
                              nested_podman=False, gpu=False, podman_bin=self.fake_podman)
            run = json.loads(self.podman_log.read_text().splitlines()[-1])
            self.assertIn("run", run)
            mounts = [arg for arg in run if "agent-connect" in arg]
            rootfs = self.layout.box_runtime(name) / "rootfs"
            init = rootfs / "etc/pylon-box-init.py"
            calls = mock.Mock()
            calls.execute.side_effect = SystemExit
            with mock.patch.object(os, "geteuid", return_value=0), \
                    mock.patch.object(os, "setgid", calls.setgid), \
                    mock.patch.object(os, "setuid", calls.setuid), \
                    mock.patch.object(Path, "unlink"), \
                    mock.patch.object(subprocess, "Popen", calls.spawn), \
                    mock.patch.object(os, "execv", calls.execute), self.assertRaises(SystemExit):
                runpy.run_path(str(init), run_name="__main__")
            if name == "offline":
                self.assertFalse(root.exists())
                self.assertEqual(mounts, [])
                calls.spawn.assert_not_called()
                continue
            if name == "other":
                self.assertFalse(root.exists())
                self.assertEqual(mounts, [])
                self.assertEqual(calls.mock_calls, [
                    mock.call.setgid(self.layout.gid),
                    mock.call.setuid(self.layout.uid),
                    mock.call.spawn([str(pylon), "schedule-guard", "serve"], stdin=subprocess.DEVNULL),
                    mock.call.execute(str(self.guest_profile / "bin/paseo"), mock.ANY),
                ])
                continue
            for path in (root, root / name):
                self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o700)
            self.assertEqual(mounts, [
                f"type=bind,source={root / name},destination=/run/agent-connect,readonly=true",
            ])
            self.assertTrue((rootfs / "run/agent-connect").is_dir())
            self.assertEqual(calls.mock_calls, [
                mock.call.setgid(self.layout.gid),
                mock.call.setuid(self.layout.uid),
                mock.call.spawn([str(pylon), "agent-connect", "listen"], stdin=subprocess.DEVNULL),
                mock.call.spawn([str(pylon), "schedule-guard", "serve"], stdin=subprocess.DEVNULL),
                mock.call.execute(str(self.guest_profile / "bin/paseo"), mock.ANY),
            ])

    def test_schedule_guard_degrades_gracefully_for_missing_or_old_guest_pylon(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        pylon = self.guest_profile / "bin/pylon"

        # Missing pylon in guest profile still starts Paseo without schedule-guard.
        pylon.unlink()
        err = io.StringIO()
        with mock.patch.object(paseo, "wait_for_paseo_socket"), redirect_stderr(err):
            started = box.start_box(
                self.layout, "dev", network=False, paseo=True,
                nested_podman=False, gpu=False, podman_bin=self.fake_podman,
            )
        self.assertFalse(started["schedule_guard"])
        self.assertIn("does not provide 'pylon'", err.getvalue())
        init = self.layout.box_runtime("dev") / "rootfs/etc/pylon-box-init.py"
        self.assertIn("SCHEDULE_GUARD_BIN = None", init.read_text(encoding="utf-8"))
        box.stop_box(self.layout, "dev", podman_bin=self.fake_podman)

        # Older pylon lacking schedule-guard subcommand (exits 2) also degrades cleanly.
        pylon.write_text("#!/bin/sh\nexit 2\n", encoding="utf-8")
        pylon.chmod(0o755)
        err = io.StringIO()
        with mock.patch.object(paseo, "wait_for_paseo_socket"), redirect_stderr(err):
            started = box.start_box(
                self.layout, "dev", network=False, paseo=True,
                nested_podman=False, gpu=False, podman_bin=self.fake_podman,
            )
        self.assertFalse(started["schedule_guard"])
        self.assertIn("does not support 'schedule-guard'", err.getvalue())
        init = self.layout.box_runtime("dev") / "rootfs/etc/pylon-box-init.py"
        self.assertIn("SCHEDULE_GUARD_BIN = None", init.read_text(encoding="utf-8"))

    def test_weixin_rejects_missing_guest_binary_and_unsafe_directories(self):
        self._grant_weixin("dev")
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        (self.guest_profile / "bin/pylon").unlink()

        def start():
            box.start_box(self.layout, "dev", network=False, nested_podman=False, gpu=False,
                          podman_bin=self.fake_podman, pylon_bin=self.fake_podman)

        with self.assertRaisesRegex(box.BoxError, "required tool 'pylon'"):
            start()
        shutil.copy(self.guest_profile / "bin/sleep", self.guest_profile / "bin/pylon")
        root = self.layout.agent_connect_dir
        root.mkdir()
        root.chmod(0o750)
        with self.assertRaisesRegex(box.BoxError, "unsafe runtime directory"):
            start()
        root.chmod(0o700)
        (root / "other").mkdir(mode=0o700)
        (root / "dev").symlink_to(root / "other")
        with self.assertRaisesRegex(box.BoxError, "unsafe runtime directory"):
            start()
        self.assertFalse(self.podman_state.exists())

    def test_box_sets_shm_size_without_host_browser_mount_or_override_env(self):
        host_snap = self.owner_home / ".local/state/agent-browser/published/current"
        host_snap.mkdir(parents=True)
        (host_snap / "marker.txt").write_text("host-only\n", encoding="utf-8")

        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        box.start_box(
            self.layout, "dev", network=False, paseo=False,
            nested_podman=False, gpu=False, podman_bin=self.fake_podman,
        )
        run = json.loads(self.podman_log.read_text().splitlines()[-1])
        self.assertIn("run", run)
        self.assertIn(f"--shm-size={config.BOX_SHM_SIZE}", run)
        self.assertFalse(any("BROWSER_PROFILE_" in arg for arg in run))
        self.assertFalse(any("box-browser" in arg for arg in run))
        self.assertFalse(any("agent-browser" in arg for arg in run))
        self.assertEqual((host_snap / "marker.txt").read_text(encoding="utf-8"), "host-only\n")
        self.assertFalse((self.layout.box_home("dev") / ".local/state/agent-browser").exists())

    def test_lark_bundled_skill_is_linked_in_box_and_detects_duplicates(self):
        self.assertEqual(snapshot.BUNDLED_SKILL_DIRS, ("share/lark-cli/skills",))
        home = self.tmp / "lark-skill-home"
        home.mkdir()
        lark_skill = self.guest_profile / "share/lark-cli/skills/lark-doc"
        lark_skill.mkdir(parents=True)
        (lark_skill / "SKILL.md").write_text("---\nname: lark-doc\n---\n", encoding="utf-8")

        _, guest, _ = snapshot.sync_box_policy_links(home, [], [], False, guest_profile=self.guest_profile)
        for root in (".agents", ".claude", ".qoder"):
            link = home / root / "skills/lark-doc"
            self.assertEqual(link.readlink(), lark_skill)
            self.assertEqual(guest[f"{root}/skills/lark-doc"], str(lark_skill))

        # Duplicate with agent-policy skill is rejected.
        with self.assertRaisesRegex(box.BoxError, "duplicate skill 'lark-doc'"):
            snapshot.sync_box_policy_links(
                home, [], ["lark-doc"], False,
                guest_profile=self.guest_profile, previous_guest_links=guest,
            )

        # Duplicate across bundled skill directories is rejected when multiple dirs are configured.
        dup_other = self.guest_profile / "share/other-tool/skills/lark-doc"
        dup_other.mkdir(parents=True)
        (dup_other / "SKILL.md").touch()
        with mock.patch.object(
            snapshot, "BUNDLED_SKILL_DIRS", ("share/lark-cli/skills", "share/other-tool/skills"),
        ):
            with self.assertRaisesRegex(box.BoxError, "duplicate skill 'lark-doc' in guest profile"):
                snapshot.sync_box_policy_links(
                    home, [], [], False,
                    guest_profile=self.guest_profile, previous_guest_links=guest,
                )

    def test_pylon_top_level_skills_layout_and_transition_from_legacy_guest_links(self):
        expected = (
            "agent-browser",
            "agent-collaboration",
            "agent-connect",
            "box-software",
            "github-credentials",
            "pylon-box",
            "schedule-guard",
            "scheduled-handoff",
            "session-notes",
            "workshop",
            "writing",
        )
        repo_root = Path(__file__).resolve().parents[4]
        skills_root = repo_root / "skills"
        self.assertEqual(
            tuple(sorted(p.name for p in skills_root.iterdir() if p.is_dir())),
            expected,
        )
        for name in expected:
            self.assertTrue((skills_root / name / "SKILL.md").is_file())
        privileged_guide = skills_root / "pylon-box/references/privileged.md"
        self.assertTrue(privileged_guide.is_file())
        privileged_text = privileged_guide.read_text(encoding="utf-8")
        self.assertNotIn("Until cross-box communication is in place", privileged_text)
        self.assertNotIn("temporary override", privileged_text)
        self.assertIn("## Cross-box handoff intake", privileged_text)
        self.assertIn("Verified Cross-Box Handoff Record", privileged_text)
        self.assertFalse((repo_root / "boxes").exists())
        self.assertFalse((repo_root / "preferences.md").exists())
        self.assertEqual(list((repo_root / "src/python/pylon/skill").rglob("SKILL.md")), [])

        pylon_scm = (repo_root / "src/guix/pylon/packages/pylon.scm").read_text(encoding="utf-8")
        browser_scm = (repo_root / "src/guix/pylon/packages/browser.scm").read_text(encoding="utf-8")
        self.assertNotIn("share/pylon/skills", pylon_scm)
        self.assertNotIn("share/browser-profile/skills", browser_scm)

        # Simulate a box created under an older host/guest profile whose box.json still
        # records legacy guest links under share/pylon/skills and share/browser-profile/skills,
        # alongside a third-party share/lark-cli/skills entry.
        home = self.tmp / "legacy-guest-transition-home"
        home.mkdir()
        legacy_pylon = ("pylon-box", "github-credentials", "agent-connect", "schedule-guard")
        legacy_guest_links = {}
        for name in legacy_pylon:
            target = self.guest_profile / "share/pylon/skills" / name
            target.mkdir(parents=True)
            (target / "SKILL.md").write_text(f"---\nname: {name}\n---\n", encoding="utf-8")
            for root in (".agents", ".claude", ".qoder"):
                rel = f"{root}/skills/{name}"
                link = home / rel
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(target)
                legacy_guest_links[rel] = str(target)
        browser_target = self.guest_profile / "share/browser-profile/skills/agent-browser"
        browser_target.mkdir(parents=True)
        (browser_target / "SKILL.md").write_text("---\nname: agent-browser\n---\n", encoding="utf-8")
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/agent-browser"
            link = home / rel
            link.symlink_to(browser_target)
            legacy_guest_links[rel] = str(browser_target)
        lark_target = self.guest_profile / "share/lark-cli/skills/lark-doc"
        lark_target.mkdir(parents=True)
        (lark_target / "SKILL.md").write_text("---\nname: lark-doc\n---\n", encoding="utf-8")
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/lark-doc"
            link = home / rel
            link.symlink_to(lark_target)
            legacy_guest_links[rel] = str(lark_target)

        # Running-box sync (guest_profile=None) refuses to overwrite active legacy guest links.
        with self.assertRaisesRegex(box.BoxError, "duplicate skill in agent-policy and guest profile"):
            snapshot.sync_box_policy_links(
                home, [], list(expected), False,
                guest_profile=None, previous_guest_links=legacy_guest_links,
            )

        # Starting the box with the updated host pylon retires the legacy guest links and
        # switches them to the policy snapshot in one step (even before rebuilding box-guest),
        # while keeping share/lark-cli/skills linked from the guest profile.
        managed, guest, _ = snapshot.sync_box_policy_links(
            home, [], list(expected), False,
            guest_profile=self.guest_profile, previous_guest_links=legacy_guest_links,
        )
        for name in expected:
            for root in (".agents", ".claude", ".qoder"):
                rel = f"{root}/skills/{name}"
                self.assertIn(rel, managed)
                self.assertNotIn(rel, guest)
                self.assertEqual(
                    (home / rel).readlink(),
                    config.POLICY_MOUNT / "current/skills" / name,
                )
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/lark-doc"
            self.assertEqual((home / rel).readlink(), lark_target)
            self.assertEqual(guest[rel], str(lark_target))

    def test_reflection_start_order_and_rollback(self):
        box.create_box(self.layout, "dev", codex_auth_mode="login", host_home=self.owner_home)
        self.layout.host_config.parent.mkdir(parents=True)
        self.layout.host_config.write_text(
            '[paseo]\nhost = "localhost:6768"\n[reflection]\nprovider = "claude"\nmode = "bypassPermissions"'
        )
        calls = mock.Mock()
        calls.ensure.side_effect = [box.BoxError("schedule failed"), "added"]
        calls.register.side_effect = box.BoxError("registration failed")
        with mock.patch.object(paseo, "wait_for_paseo_socket", calls.ready), \
                mock.patch.object(paseo, "register_paseo_host", calls.register), \
                mock.patch.object(paseo, "ensure_reflection_schedule", calls.ensure):
            for error, order in (("schedule failed", ["ready", "ensure"]),
                                 ("registration failed", ["ready", "ensure", "register"])):
                calls.reset_mock()
                with self.assertRaisesRegex(box.BoxError, error):
                    box.start_box(self.layout, "dev", network=False, nested_podman=False, gpu=False,
                                  podman_bin=self.fake_podman, paseo_bin="custom-paseo")
                self.assertEqual([call[0] for call in calls.mock_calls], order)
                calls.ensure.assert_called_once_with(
                    self.layout, self.layout.box_run_dir("dev") / "paseo.sock",
                    config.HostReflection(provider="claude", mode="bypassPermissions", cwd=self.owner_home),
                    paseo_bin="custom-paseo", host_profile=None, guest_profile=self.guest_profile,
                )
                self.assertEqual(json.loads(self.podman_state.read_text()), {})
                self.assertFalse((self.layout.gcroots_dir / "box-dev-guest").is_symlink())

    def test_reflection_requires_config_and_paseo(self):
        self.layout.host_config.parent.mkdir(parents=True)
        with mock.patch.object(paseo, "wait_for_paseo_socket") as ready, \
                mock.patch.object(paseo, "ensure_reflection_schedule") as ensure:
            for name in ("absent", "enabled", "disabled"):
                box.create_box(self.layout, name, codex_auth_mode="login", host_home=self.owner_home)
                if name == "enabled":
                    self.layout.host_config.write_text('[reflection]\nprovider = "opencode"\nmode = "build"')
                box.start_box(self.layout, name, network=False, paseo=name != "disabled",
                              nested_podman=False, gpu=False, podman_bin=self.fake_podman)
        self.assertEqual(ready.call_count, 2)
        ensure.assert_called_once()
        self.assertEqual(ensure.call_args.args[1], self.layout.box_run_dir("enabled") / "paseo.sock")

    def _reflection_socket(self):
        path = self.tmp / "paseo.sock"
        server = self.enterContext(socket.socket(socket.AF_UNIX))
        server.bind(str(path))
        server.listen()
        return path, server

    def test_reflection_schedule_create_update_and_repeat(self):
        cfg = config.HostReflection(provider="opencode", mode="build", cwd=self.owner_home / "work dir",
                                    cron="30 8 * * *", timezone="UTC")
        sock, _ = self._reflection_socket()
        prompt = "Use the reflection skill to run this box's scheduled reflection."
        cadence = {"type": "cron", "expression": cfg.cron, "timezone": "UTC"}
        agent = {"provider": "opencode", "modeId": "build", "cwd": str(cfg.cwd), "archiveOnFinish": True}
        target = {"type": "new-agent", "config": agent}
        current = {"name": "reflection", "id": "s1", "prompt": prompt, "cadence": cadence, "target": target,
                   "status": "active", "maxRuns": None, "expiresAt": None}
        summary = {"name": "reflection", "id": "s1", "cadence": "cron:30 8 * * * (UTC)",
                   "target": "new-agent:opencode"}
        binary = str(self.guest_profile / "bin/paseo")
        timing = ["--name=reflection", "--cron=30 8 * * *", "--timezone=UTC"]
        options = ["--provider=opencode", "--mode=build", f"--cwd={cfg.cwd}", "--archive-on-finish"]

        def reconcile(*responses, desired=cfg):
            outputs = [subprocess.CompletedProcess([], 0, json.dumps(data), "") for data in responses]
            with mock.patch.dict(os.environ, {"PASEO_PASSWORD": "test-only"}), \
                    mock.patch.object(subprocess, "run", side_effect=outputs) as run:
                status = paseo.ensure_reflection_schedule(self.layout, sock, desired, guest_profile=self.guest_profile)
                self.assertEqual(os.environ["PASEO_PASSWORD"], "test-only")
            fd, = run.call_args.kwargs["pass_fds"]
            for call in run.call_args_list:
                self.assertFalse(call.kwargs.get("shell", False))
                self.assertEqual(call.kwargs["timeout"], 30)
                self.assertEqual(call.kwargs["env"]["HOME"], str(self.owner_home))
                self.assertFalse("PASEO_PASSWORD" in call.kwargs["env"])
                self.assertEqual(call.kwargs["pass_fds"], (fd,))
                self.assertEqual(call.args[0][-3:], ["--json", "--host", f"unix:///proc/self/fd/{fd}"])
            with self.assertRaises(OSError):
                os.fstat(fd)
            return status, [call.args[0][:-3] for call in run.call_args_list]

        listing = [binary, "schedule", "ls", "--all"]
        inspect = [binary, "schedule", "inspect", "s1"]
        self.assertEqual(reconcile([{"name": None, "id": "other"}], summary), ("added", [
            listing, [binary, "schedule", "create", prompt, *timing, *options],
        ]))
        self.assertEqual(reconcile({"items": [summary]}, current), ("unchanged", [listing, inspect]))
        self.assertEqual(reconcile({"schedules": [current]}, dict(current, status="paused")),
                         ("unchanged", [listing, inspect]))
        defaults = dict(agent, model=None, thinkingOptionId=None)
        self.assertEqual(reconcile([summary], dict(current, target=dict(target, config=defaults))),
                         ("unchanged", [listing, inspect]))
        changes = [
            ({"prompt": "old"}, [f"--prompt={prompt}"]),
            ({"cadence": {"type": "every", "everyMs": 60000}},
             ["--cron=30 8 * * *", "--timezone=UTC"]),
            ({"cadence": dict(cadence, expression="0 0 * * *")},
             ["--cron=30 8 * * *", "--timezone=UTC"]),
            ({"cadence": dict(cadence, timezone="Asia/Shanghai")},
             ["--cron=30 8 * * *", "--timezone=UTC"]),
        ]
        for patch, expected in (
            ({"modeId": "plan"}, ["--mode=build"]),
            ({"provider": "codex"}, ["--provider=opencode"]),
            ({"cwd": "/tmp"}, [f"--cwd={cfg.cwd}"]),
            ({"archiveOnFinish": False}, ["--archive-on-finish"]),
        ):
            changes.append(({"target": dict(target, config=dict(agent, **patch))}, expected))
        for change, expected in changes:
            with self.subTest(change=change):
                self.assertEqual(reconcile([summary], dict(current, **change), current), ("updated", [
                    listing, inspect, [binary, "schedule", "update", "s1", *expected],
                ]))

        pinned = replace(cfg, model="deepseek/deepseek-flash", thinking="high")
        named = dict(summary, target="new-agent:opencode/deepseek/deepseek-flash")
        self.assertEqual(reconcile([], named, desired=pinned), ("added", [
            listing, [binary, "schedule", "create", prompt, *timing,
                      "--provider=opencode/deepseek/deepseek-flash", *options[1:], "--thinking=high"],
        ]))
        selected = dict(agent, thinkingOptionId="high", model=pinned.model)
        paused = dict(current, status="paused", target=dict(target, config=selected))
        self.assertEqual(reconcile([named], paused, desired=pinned), ("unchanged", [listing, inspect]))
        for previous in (dict(agent, thinkingOptionId="high"), dict(selected, model="other")):
            with self.subTest(previous=previous):
                old = dict(paused, target=dict(target, config=previous))
                self.assertEqual(reconcile([summary], old, paused, desired=pinned), ("updated", [
                    listing, inspect,
                    [binary, "schedule", "update", "s1", "--model=deepseek/deepseek-flash"],
                ]))

    def test_reflection_schedule_failures(self):
        cfg = config.HostReflection(provider="codex", mode="full-access", cwd=self.owner_home)
        sock, _ = self._reflection_socket()
        summary = {"id": "s1", "name": "reflection", "target": "new-agent:codex"}

        def output(data):
            return subprocess.CompletedProcess([], 0, json.dumps(data), "")

        invalid = subprocess.CompletedProcess([], 0, "private output", "")
        failed = subprocess.CompletedProcess([], 2, "", "private error")
        for responses, message in (
            ([invalid], "JSON"), ([output({})], "schedules"), ([output([{}])], "name"),
            ([output([summary, summary])], "multiple"), ([output([{"name": "reflection"}])], "ID"),
            ([output([dict(summary, id="--help")])], "ID"),
            ([output([summary]), invalid], "inspect"), ([output([summary]), output(summary)], "invalid"),
            ([output([summary]), output(dict(summary, id="other"))], "ID"),
            ([output([summary]), output(dict(summary, name="other"))], "changed"),
            ([output([]), invalid], "create"), ([failed], "exit code 2"), ([output([]), failed], "create"),
            ([subprocess.TimeoutExpired("paseo", 30)], "timed out"),
        ):
            with self.subTest(message=message), mock.patch.object(subprocess, "run", side_effect=responses) as run, \
                    self.assertRaisesRegex(box.BoxError, message) as caught:
                paseo.ensure_reflection_schedule(self.layout, sock, cfg, paseo_bin="/bin/custom-paseo")
            self.assertNotIn("private", str(caught.exception))
            self.assertEqual(run.call_args.args[0][0], "/bin/custom-paseo")
            self.assertEqual(run.call_count, len(responses))
            with self.assertRaises(OSError):
                os.fstat(run.call_args.kwargs["pass_fds"][0])

    def test_reflection_requires_socket_without_following_symlinks(self):
        cfg = config.HostReflection(provider="codex", mode="full-access", cwd=self.owner_home)
        sock, _ = self._reflection_socket()
        link = self.tmp / "link"
        link.symlink_to(sock)
        regular = self.tmp / "regular"
        regular.touch()
        with mock.patch.object(subprocess, "run") as run:
            for path in (link, regular, self.tmp / "missing"):
                with self.subTest(path=path), self.assertRaisesRegex(box.BoxError, "socket"):
                    paseo.ensure_reflection_schedule(self.layout, path, cfg, paseo_bin="paseo")
            with mock.patch.object(os, "open", side_effect=OSError(errno.ELOOP, "symlink loop")), \
                    self.assertRaisesRegex(box.BoxError, "socket"):
                paseo.ensure_reflection_schedule(self.layout, sock, cfg, paseo_bin="paseo")
            run.assert_not_called()

    def test_reflection_socket_replacement_cannot_redirect_create(self):
        cfg = config.HostReflection(provider="codex", mode="full-access", cwd=self.owner_home)
        path, original = self._reflection_socket()
        other = self.enterContext(socket.socket(socket.AF_UNIX))
        other.bind(str(self.tmp / "other.sock"))
        other.listen()
        binary = self.tmp / "paseo"
        binary.write_text(textwrap.dedent(f"""\
            #!{sys.executable}
            from pathlib import Path
            import socket, sys

            target = sys.argv[sys.argv.index("--host") + 1].removeprefix("unix://")
            with socket.socket(socket.AF_UNIX) as conn:
                conn.connect(target)
                conn.sendall(sys.argv[2].encode())
            if sys.argv[2] == "ls":
                path = Path(__file__).with_name("paseo.sock")
                path.unlink()
                path.symlink_to("other.sock")
                print("[]")
            else:
                print('{{"id":"s1"}}')
        """))
        binary.chmod(0o755)
        self.assertEqual(paseo.ensure_reflection_schedule(self.layout, path, cfg, paseo_bin=binary), "added")
        self.assertTrue(path.is_symlink())
        original.settimeout(1)
        for action in (b"ls", b"create"):
            with original.accept()[0] as conn:
                self.assertEqual(conn.recv(16), action)
        other.setblocking(False)
        with self.assertRaises(BlockingIOError):
            other.accept()

    def test_reflection_schedule_conflicts(self):
        cfg = config.HostReflection(provider="codex", mode="full-access", cwd=self.owner_home)
        sock, _ = self._reflection_socket()
        summary = {"id": "s1", "name": "reflection", "target": "new-agent:codex"}
        current = dict(summary, status="active", prompt="old", cadence={"type": "every", "everyMs": 60000},
                       target={"type": "new-agent", "config": {"provider": "codex", "cwd": "/tmp"}})

        def conflict(message, *responses, desired=cfg):
            outputs = [subprocess.CompletedProcess([], 0, json.dumps(data), "") for data in responses]
            with mock.patch.object(subprocess, "run", side_effect=outputs) as run, \
                    self.assertRaisesRegex(box.BoxError, message):
                paseo.ensure_reflection_schedule(self.layout, sock, desired, paseo_bin="paseo")
            self.assertEqual([call.args[0][2] for call in run.call_args_list], ["ls", "inspect"][:len(outputs)])

        for target in ("agent:abc", "self:abc", {"type": "agent"}, {"type": "self"}):
            with self.subTest(target=target):
                conflict("conflict", [dict(summary, target=target)])
        conflict("conflict", [summary], dict(current, target={"type": "agent"}))
        conflict("completed.*delete", [current], dict(current, status="completed"))
        conflict("status", [summary], dict(current, status="unknown"))
        conflict("maxRuns", [summary], dict(current, maxRuns=1))
        conflict("expiresAt", [summary], dict(current, expiresAt="2027-01-01T00:00:00Z"))
        target = current["target"]
        pinned = dict(target, config=dict(target["config"], model="gpt-6-luna"))
        conflict("model.*delete", [summary], dict(current, target=pinned))
        thinking = dict(target, config=dict(target["config"], thinkingOptionId="high"))
        conflict("thinking.*delete", [summary], dict(current, target=thinking))
        for existing in (target, thinking):
            conflict("thinking.*delete", [summary], dict(current, target=existing),
                     desired=replace(cfg, thinking="medium", model="gpt-6-luna"))
        for key in ("isolation", "providerOptions", "featureValues",
                    "systemPrompt", "mcpServers", "title", "futureOption"):
            with self.subTest(key=key):
                agent = {**current["target"]["config"], key: None}
                conflict("unmanaged.*delete", [summary], dict(current, target={"type": "new-agent", "config": agent}))

    def test_reflection_schedule_sanitizes_cli_errors(self):
        cfg = config.HostReflection(provider="codex", mode="full-access", cwd=self.owner_home)
        sock, _ = self._reflection_socket()
        message = "Invalid cron time zone:\nBad/Zone\x1b\x7f" + "!" * 500
        for stdout, stderr in (
            ("private", json.dumps({"error": {"message": message, "details": "private"}})),
            (json.dumps({"error": message}), "private"),
            ("", json.dumps({"message": message, "trace": "private"})),
        ):
            failed = subprocess.CompletedProcess([], 2, stdout, stderr)
            with mock.patch.object(subprocess, "run", return_value=failed), \
                    self.assertRaisesRegex(box.BoxError, "Invalid cron time zone: Bad/Zone") as caught:
                paseo.ensure_reflection_schedule(self.layout, sock, cfg, paseo_bin="paseo")
            detail = str(caught.exception)
            self.assertTrue(detail.isprintable())
            self.assertLess(len(detail), 300)
            self.assertNotIn("private", detail)

    def test_register_paseo_host_idempotent(self):
        paseo_cfg = config.HostPaseo(host="unix:///tmp/host-paseo.sock")
        sock = self.tmp / "run/paseo.sock"
        sock.parent.mkdir(parents=True)
        sock.touch()
        target = f"unix://{sock.resolve()}"
        fake_paseo = self.tmp / "fake-paseo"
        fake_paseo.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        fake_paseo.chmod(0o755)

        # Case 1: absent -> added
        with mock.patch.object(
            paseo.subprocess,
            "run",
            side_effect=[
                subprocess.CompletedProcess([], 0, "[]", ""),
                subprocess.CompletedProcess([], 0, '{"registrationId": "hst_1"}', ""),
            ],
        ) as mrun:
            res = paseo.register_paseo_host(
                self.layout, "dev-box", paseo_cfg, sock, paseo_bin=fake_paseo
            )
        self.assertEqual(res, "added")
        self.assertIn("add", mrun.call_args_list[1].args[0])
        self.assertIn("--label", mrun.call_args_list[1].args[0])

        # Case 2: existing with matching targetDescription -> unchanged
        existing = [{
            "registrationId": "hst_1",
            "metadata": {"sourceKey": "dev-box"},
            "targetDescription": target,
        }]
        with mock.patch.object(
            paseo.subprocess,
            "run",
            return_value=subprocess.CompletedProcess([], 0, json.dumps(existing), ""),
        ) as mrun:
            res = paseo.register_paseo_host(
                self.layout, "dev-box", paseo_cfg, sock, paseo_bin=fake_paseo
            )
        self.assertEqual(res, "unchanged")
        self.assertEqual(mrun.call_count, 1)

        # Case 3: existing with different targetDescription -> updated
        stale = [{
            "registrationId": "hst_1",
            "metadata": {"sourceKey": "dev-box"},
            "targetDescription": "unix:///tmp/old.sock",
        }]
        with mock.patch.object(
            paseo.subprocess,
            "run",
            side_effect=[
                subprocess.CompletedProcess([], 0, json.dumps(stale), ""),
                subprocess.CompletedProcess([], 0, '{"registrationId": "hst_1"}', ""),
            ],
        ) as mrun:
            res = paseo.register_paseo_host(
                self.layout, "dev-box", paseo_cfg, sock, paseo_bin=fake_paseo
            )
        self.assertEqual(res, "updated")
        self.assertIn("update", mrun.call_args_list[1].args[0])

    def test_paseo_label_suffix_keeps_box_identity_and_live_connection(self):
        sock = self.layout.box_run_dir("dev") / "paseo.sock"
        target = f"unix://{sock}"
        existing = {
            "registrationId": "hst_1", "metadata": {"sourceKey": "dev"},
            "targetDescription": target, "label": "dev-old",
        }

        def register(suffix, rows):
            cfg = config.HostPaseo(host="localhost:6768", label_suffix=suffix)
            with mock.patch.object(paseo.subprocess, "run", return_value=subprocess.CompletedProcess(
                [], 0, json.dumps(rows), "",
            )) as run:
                result = paseo.register_paseo_host(self.layout, "dev", cfg, sock, paseo_bin="paseo")
            return result, [call.args[0][2:] for call in run.call_args_list[1:]]

        base = ["--json", "--host", "localhost:6768"]
        self.assertEqual(register("-lab", []), ("added", [
            ["add", target, "--label", "dev-lab", "--meta", "sourceKey=dev", *base],
        ]))
        self.assertEqual(register("-lab", [existing]), ("updated", [
            ["update", "hst_1", "--label", "dev-lab", *base],
        ]))
        self.assertEqual(register("-old", [existing]), ("unchanged", []))
        self.assertEqual(register(None, [existing]), ("unchanged", []))
        self.assertEqual(register("", [existing]), ("updated", [
            ["update", "hst_1", "--label", "dev", *base],
        ]))
        stale = dict(existing, targetDescription="unix:///old.sock")
        self.assertEqual(register("-lab", [stale]), ("updated", [
            ["update", "hst_1", "--connection", target, "--meta", "sourceKey=dev", "--label", "dev-lab", *base],
        ]))

    def test_publish_true_lifecycle_isolation_rollback_and_stale_recovery(self):
        class Handler(http.server.BaseHTTPRequestHandler):
            def do_GET(self):
                self.send_response(200)
                self.end_headers()
                self.wfile.write(b"OK-LIFE")

            def log_message(self, *args):
                pass

        class ReusableServer(socketserver.ThreadingTCPServer):
            allow_reuse_address = True
            daemon_threads = True

        http_srv = ReusableServer(("127.0.0.1", 0), Handler)
        http_port = http_srv.server_address[1]
        threading.Thread(target=http_srv.serve_forever, daemon=True).start()

        stale_proc = None
        try:
            box.create_box(self.layout, "box-one", codex_auth_mode="login", host_home=self.owner_home)
            box.create_box(self.layout, "box-two", codex_auth_mode="login", host_home=self.owner_home)

            # Per-box Podman roots live under podman/boxes/<name>, isolated from legacy podman/<dir>.
            self.assertEqual(
                self.layout.box_podman_root("box-one"),
                self.layout.podman_root / "boxes" / "box-one",
            )
            self.assertNotEqual(
                self.layout.box_podman_root("box-one"),
                self.layout.box_podman_root("box-two"),
            )

            # Verify publish server starts BEFORE .network-ready is written.
            ready_seen_at_publish_start = []
            real_start_pub = box_lifecycle._start_publish_server

            def wrapped_start_pub(layout, name, *args, **kwargs):
                ready_seen_at_publish_start.append(
                    (layout.box_run_dir(name) / config.NETWORK_READY_NAME).exists()
                )
                return real_start_pub(layout, name, *args, **kwargs)

            with mock.patch.object(box_lifecycle, "_start_publish_server", side_effect=wrapped_start_pub):
                started_one = box.start_box(
                    self.layout,
                    "box-one",
                    network=True,
                    publish=True,
                    github_credentials=False,
                    paseo=False,
                    nested_podman=False,
                    gpu=False,
                    podman_bin=self.fake_podman,
                    nft_bin=self.fake_nft,
                    nsenter_bin=self.fake_nsenter,
                )
            self.assertEqual(ready_seen_at_publish_start, [False])
            self.assertTrue(started_one["publish"])
            self.assertTrue((self.layout.box_run_dir("box-one") / config.NETWORK_READY_NAME).is_file())
            self.assertTrue(
                (self.layout.box_runtime("box-one") / "rootfs" / str(config.PUBLISH_MOUNT).lstrip("/")).is_dir()
            )

            calls = [json.loads(line) for line in self.podman_log.read_text().splitlines()]
            run_call = next(c for c in calls if "run" in c and config.container_name("box-one") in c)
            self.assertIn(
                f"type=bind,source={(self.layout.box_runtime('box-one') / 'publish').resolve()},"
                f"destination={config.PUBLISH_MOUNT},readonly=true",
                run_call,
            )

            # Publish, relay, inspect status, and unpublish through lifecycle helpers.
            pub = box.publish_box_port(self.layout, "box-one", http_port, scope="localhost", path="/hi")
            self.assertEqual(pub["guest_port"], http_port)
            with socket.create_connection(("127.0.0.1", pub["host_port"]), timeout=3.0) as conn:
                conn.settimeout(3.0)
                conn.sendall(b"GET /hi HTTP/1.0\r\nHost: localhost\r\n\r\n")
                self.assertIn(b"OK-LIFE", conn.makefile("rb").read())

            listed = box.list_box_ports(self.layout, "box-one")
            self.assertEqual(len(listed), 1)
            st = box.box_status(
                self.layout, "box-one", podman_bin=self.fake_podman,
                nft_bin=self.fake_nft, nsenter_bin=self.fake_nsenter,
            )
            self.assertTrue(st["publish_running"])
            self.assertEqual(len(st["published_ports"]), 1)

            box.unpublish_box_port(self.layout, "box-one", http_port)
            self.assertEqual(box.list_box_ports(self.layout, "box-one"), [])

            # Start box-two and verify stop_box("box-one") cleans only box-one's root and publish server.
            box.start_box(
                self.layout,
                "box-two",
                network=True,
                publish=True,
                github_credentials=False,
                paseo=False,
                nested_podman=False,
                gpu=False,
                podman_bin=self.fake_podman,
                nft_bin=self.fake_nft,
                nsenter_bin=self.fake_nsenter,
            )
            self.assertTrue(self.layout.box_podman_root("box-one").is_dir())
            self.assertTrue(self.layout.box_podman_root("box-two").is_dir())

            box.stop_box(self.layout, "box-one", podman_bin=self.fake_podman)
            self.assertFalse(self.layout.box_podman_root("box-one").exists())
            self.assertFalse((self.layout.box_runtime("box-one") / "publish.pid").exists())
            self.assertFalse((self.layout.box_runtime("box-one") / "publish" / config.PUBLISH_SOCKET_NAME).exists())
            # box-two remains completely unaffected.
            self.assertTrue(self.layout.box_podman_root("box-two").is_dir())
            self.assertTrue((self.layout.box_runtime("box-two") / "publish" / config.PUBLISH_SOCKET_NAME).exists())
            box.stop_box(self.layout, "box-two", podman_bin=self.fake_podman)

            # Rollback test: failing publish server cleans up container and network-ready marker.
            failing_pylon = self.tmp / "failing-pylon"
            failing_pylon.write_text("#!/bin/sh\necho boom >&2\nexit 1\n", encoding="utf-8")
            failing_pylon.chmod(0o755)
            with self.assertRaises(box.BoxError):
                box.start_box(
                    self.layout,
                    "box-one",
                    network=True,
                    publish=True,
                    github_credentials=False,
                    paseo=False,
                    nested_podman=False,
                    gpu=False,
                    podman_bin=self.fake_podman,
                    pylon_bin=failing_pylon,
                    nft_bin=self.fake_nft,
                    nsenter_bin=self.fake_nsenter,
                )
            self.assertEqual(
                config.container_state(self.layout, "box-one", podman_bin=self.fake_podman),
                "absent",
            )
            self.assertFalse((self.layout.box_run_dir("box-one") / config.NETWORK_READY_NAME).exists())
            self.assertFalse((self.layout.box_runtime("box-one") / "publish.pid").exists())

            # Stale publish.pid with stopped container: start_box cleans it and succeeds on first try.
            state = json.loads(self.podman_state.read_text(encoding="utf-8"))
            state[config.container_name("box-one")] = {"status": "exited", "pid": os.getpid(), "network": "pasta"}
            self.podman_state.write_text(json.dumps(state), encoding="utf-8")
            stale_proc = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(30)"])
            rt = self.layout.box_runtime("box-one")
            rt.mkdir(parents=True, exist_ok=True)
            box_lifecycle.record_helper(rt / "publish.pid", stale_proc.pid)

            recovered = box.start_box(
                self.layout,
                "box-one",
                network=True,
                publish=True,
                github_credentials=False,
                paseo=False,
                nested_podman=False,
                gpu=False,
                podman_bin=self.fake_podman,
                nft_bin=self.fake_nft,
                nsenter_bin=self.fake_nsenter,
            )
            self.assertTrue(recovered["publish"])
            stale_proc.wait(timeout=3.0)
            self.assertIsNotNone(stale_proc.poll())
            box.stop_box(self.layout, "box-one", podman_bin=self.fake_podman)
        finally:
            if stale_proc is not None and stale_proc.poll() is None:
                stale_proc.kill()
                stale_proc.wait(timeout=2.0)
            box_lifecycle._stop_publish_server(self.layout, "box-one")
            box_lifecycle._stop_publish_server(self.layout, "box-two")
            http_srv.shutdown()
            http_srv.server_close()


if __name__ == "__main__":
    unittest.main()
