"""Box deletion, guest-only checks, trash and restore with isolated host tools."""

from contextlib import redirect_stderr, redirect_stdout
from datetime import datetime, timedelta, timezone
import io
import json
import os
from pathlib import Path
import runpy
import shutil
import stat
import subprocess
import sys
import tempfile
import textwrap
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, gc_roots, paseo, trash
from pylon.policy import skills
from .test_box import (
    _assert_waits_for_policy_update, _make_fake_guest_profile, _make_fake_podman, _make_git_repo, _run_git,
)


def _script(path, body):
    path.write_text("#!/usr/bin/env python3\n" + textwrap.dedent(body))
    path.chmod(0o755)
    return path


class TrashTest(unittest.TestCase):
    state_root = "state"

    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="pylon-trash-")
        self.addCleanup(temp.cleanup)
        self.tmp = Path(temp.name)
        self.layout = config.Layout(
            state_root=self.tmp / self.state_root,
            runtime_root=self.tmp / "runtime",
            host_config=self.tmp / "host.toml",
            sources_root=self.tmp / "sources",
            session_notes_dir=self.tmp / "notes",
            owner_home=self.tmp / "alice",
            owner_name="alice",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        self.home = self.layout.box_home("dev")
        self.guest = _make_fake_guest_profile(self.layout.guest_profile)
        self.host = self.layout.host_profile / "bin"
        self.host.mkdir(parents=True)
        self.state = self.tmp / "containers"
        self.log = self.tmp / "podman.log"
        self.podman = _make_fake_podman(self.host / "podman", self.state, self.log)
        self.create()

    def create(self, name="dev"):
        return box.create_box(
            self.layout, name, host_home=self.layout.owner_home, codex_auth_mode="login",
            claude_auth_mode="login", opencode_auth_mode="login", antigravity_auth_mode="login",
        )

    def cli(self, *args, tty=False, answer="", stderr=None):
        entry = Path(__file__).resolve().parents[4] / "bin/pylon"
        stdin = io.StringIO(answer)
        stdin.isatty = lambda: tty
        output = io.StringIO()
        with (
            mock.patch.object(config.Layout, "default", return_value=self.layout),
            mock.patch.object(sys, "argv", [str(entry), "box", *args]),
            mock.patch.object(sys, "stdin", stdin),
            redirect_stdout(output), redirect_stderr(output if stderr is None else stderr),
        ):
            code = runpy.run_path(str(entry))["main"]()
        return code, output.getvalue()


class InspectionTest(TrashTest):
    state_root = "alice/.local/state/pylon"

    def setUp(self):
        super().setUp()
        self.sock = self.layout.box_run_dir("dev") / config.PASEO_SOCKET_NAME
        self.sock.parent.mkdir(parents=True)
        self.sock.touch()
        self.agents = self.tmp / "agents"
        self.agents.write_text("[]")
        self.paseo = _script(self.guest / "bin/paseo", f"""
            import sys
            from pathlib import Path
            assert sys.argv[1:] == ["ls", "--global", "--all", "--host", "unix://{self.sock}", "--json"]
            print(Path({str(self.agents)!r}).read_text())
        """)
        self.bin = self.tmp / "guest-bin"
        self.bin.mkdir()
        (self.bin / "git").symlink_to(shutil.which("git"))
        (self.bin / "python3").symlink_to(sys.executable)
        python = self.guest / "bin/python3"
        python.unlink()
        python.symlink_to(sys.executable)
        self.volumes = self.tmp / "volumes"
        self.volumes.write_text("[]")
        self.nested = _script(self.bin / "podman", f"""
            import sys
            from pathlib import Path
            assert sys.argv[1:] == ["volume", "ls", "--format", "json"]
            print(Path({str(self.volumes)!r}).read_text())
        """)
        # Only this exec shim can see the simulated guest HOME and nested Podman.
        _script(self.podman, f"""
            import os, sys
            from pathlib import Path
            args = sys.argv[5:]
            if args[:2] == ["container", "inspect"]:
                print("running")
            elif args[0] == "exec":
                assert args[1:5] == ["--user={self.layout.uid}:{self.layout.gid}",
                                     "pylon-box-dev", {str(python.resolve())!r}, "-c"]
                os.chdir({str(self.home)!r})
                os.execve(args[3], args[3:], dict(HOME=os.getcwd(), PATH={str(self.bin)!r},
                          PYTHONPATH={str(self.bin)!r}, GIT_CONFIG_NOSYSTEM="1"))
            elif args[0] != "rm":
                sys.exit(1)
        """)

    def inspect(self):
        with mock.patch.object(subprocess, "run", wraps=subprocess.run) as run:
            report = box.inspect_box_for_delete(self.layout, "dev")
        for call in run.call_args_list:
            self.assertIn(Path(call.args[0][0]), (self.podman, self.paseo))
        self.assertTrue(report["container_running"])
        self.assertEqual(report["complete"], not report["warnings"])
        self.assertEqual(report["clean"], not any(
            report[key] for key in ("repo_findings", "volumes", "running_agents", "warnings")
        ))
        return report

    def test_clean_local_tracking_and_skipped_paths(self):
        repo = self.home / "src/project"
        _make_git_repo(repo, remote="https://example.invalid/repo")
        _run_git(repo, "update-ref", "refs/remotes/origin/main", "HEAD")
        _run_git(repo, "branch", "-u", "origin/main")
        _run_git(repo, "branch", "already-pushed")
        for skip in (".local/share/containers/storage", ".local/state/agents",
                     ".local/state/pylon/boxes/dev/guix-profiles"):
            (self.home / skip / "ignored/.git").mkdir(parents=True)
        (self.home / "link").symlink_to(self.home / ".cache")
        report = self.inspect()
        self.assertTrue(report["clean"], report)
        self.assertIn("no fetch", report["coverage"])
        self.assertIn(".local/state/agents", report["coverage"])
        self.assertIn(".local/state/pylon/boxes/dev/guix-profiles", report["coverage"])

    def test_scan_skips_only_the_box_profile_mount_under_pylon_state(self):
        state = self.home / ".local/state/pylon"
        adjacent = state / "other-repo"
        for repo in (adjacent, state / "boxes/dev/guix-profiles/ignored"):
            _make_git_repo(repo)
            (repo / "untracked").touch()
        report = self.inspect()
        self.assertTrue(report["complete"], report)
        self.assertEqual({row["path"] for row in report["repo_findings"]}, {str(adjacent)})
        self.assertIn("untracked", [row["kind"] for row in report["repo_findings"]])

    def test_linked_worktrees_and_common_repo_findings(self):
        repo = self.home / "main"
        _make_git_repo(repo, remote="https://example.invalid/repo")
        _run_git(repo, "update-ref", "refs/remotes/origin/main", "HEAD")
        _run_git(repo, "branch", "-u", "origin/main")
        _run_git(repo, "commit", "--allow-empty", "-m", "ahead")
        _run_git(repo, "branch", "gone")
        _run_git(repo, "config", "branch.gone.remote", "origin")
        _run_git(repo, "config", "branch.gone.merge", "refs/heads/gone")
        _run_git(repo, "branch", "local")
        (repo / "README.md").write_text("stash\n")
        _run_git(repo, "stash", "push", "-m", "unfinished")
        linked = self.home / ".paseo/worktrees/active"
        _run_git(repo, "worktree", "add", "--detach", str(linked))
        _run_git(linked, "commit", "--allow-empty", "-m", "detached")
        # Only worktree list can find the third tree, hidden from the walk.
        extra = self.tmp / "other tree"
        _run_git(repo, "worktree", "add", str(extra), "local")
        for tree in (repo, linked, extra):
            (tree / "README.md").write_text("editing\n")
            (tree / "new file").touch()
        report = self.inspect()
        self.assertTrue(report["complete"], report)
        rows = report["repo_findings"]
        for kind in ("untracked", "uncommitted"):
            changes = [row for row in rows if row["kind"] == kind]
            self.assertCountEqual([row["path"] for row in changes], list(map(str, (repo, linked, extra))))
            for change in changes:
                self.assertEqual(change["count"], 1)
                self.assertEqual(change["samples"], ["new file" if kind == "untracked" else "README.md"])
        rest = [row for row in rows if row["kind"] not in ("untracked", "uncommitted")]
        self.assertCountEqual([row["kind"] for row in rest],
                              ["stash", "ahead", "no_upstream", "upstream_gone", "detached"])
        items = {row["kind"]: row for row in rest}
        self.assertEqual(items["ahead"]["count"], 1)
        self.assertEqual(items["upstream_gone"]["branch"], "gone")
        self.assertEqual(items["no_upstream"]["branch"], "local")
        self.assertEqual(items["detached"]["count"], 2)
        self.assertIn("unfinished", items["stash"]["samples"][0])

    def test_registered_only_and_unregistered_no_remote(self):
        repo = self.tmp / "registered"
        _make_git_repo(repo)
        _run_git(repo, "update-ref", "refs/remotes/stale/main", "HEAD")
        meta = config.load_meta(self.layout, "dev")
        meta["repositories"] = [{"source": str(repo), "target": str(repo), "kind": "local"}] * 2
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        _make_git_repo(self.home / ".cache/unregistered")
        rows = self.inspect()["repo_findings"]
        self.assertCountEqual([(r["kind"], r["count"]) for r in rows],
                              [("no_upstream", 0), ("no_upstream", 1)])

    def test_tracking_branch_is_checked_against_its_own_remote(self):
        repo = self.home / "project"
        _make_git_repo(repo, remote="https://example.invalid/repo")
        _run_git(repo, "update-ref", "refs/remotes/origin/main", "HEAD")
        _run_git(repo, "branch", "-u", "origin/main")
        _run_git(repo, "commit", "--allow-empty", "-m", "only on backup")
        _run_git(repo, "remote", "add", "backup", "https://example.invalid/backup")
        _run_git(repo, "update-ref", "refs/remotes/backup/main", "HEAD")
        _run_git(repo, "tag", "main")
        report = self.inspect()
        self.assertTrue(report["complete"], report)
        self.assertEqual([r["kind"] for r in report["repo_findings"]], ["ahead"])

    def test_bare_repository_requires_manual_check(self):
        subprocess.run(["git", "init", "--bare", "-q", self.home / "archive"], check=True)
        report = self.inspect()
        self.assertFalse(report["complete"])
        self.assertIn("bare Git", str(report["warnings"]))

    def test_git_failure_and_walk_error(self):
        (self.home / "bad/.git").mkdir(parents=True)
        (self.bin / "sitecustomize.py").write_text(textwrap.dedent("""
            import os
            original = os.scandir
            def scan(path):
                if str(path).endswith("/blocked"):
                    raise PermissionError(13, "denied", path)
                return original(path)
            os.scandir = scan
        """))
        (self.home / "blocked").mkdir()
        report = self.inspect()
        self.assertFalse(report["complete"])
        self.assertIn("git status", str(report["warnings"]))
        self.assertIn("blocked", str(report["warnings"]))

    def test_volume_inspect_and_agents(self):
        vol = self.tmp / "data"
        vol.mkdir()
        (vol / "one").touch()
        (vol / "two").touch()
        empty = self.tmp / "empty"
        empty.mkdir()
        _script(self.nested, f"""
            import sys, json
            if sys.argv[2] == "ls":
                print(json.dumps([dict(Name="data"), dict(Name="empty", Mountpoint="{empty}")]))
            else:
                assert sys.argv[1:] == ["volume", "inspect", "data"]
                print(json.dumps([dict(Mountpoint="{vol}")]))
        """)
        self.agents.write_text(json.dumps({"agents": [
            {"id": status, "status": status, "prompt": "omit"} for status in ("running", "initializing", "idle")
        ]}))
        report = self.inspect()
        self.assertTrue(report["complete"], report)
        self.assertEqual(report["volumes"], [{"name": "data", "mountpoint": str(vol), "entry_count": 2}])
        self.assertEqual(report["running_agents"], [
            {"id": status, "status": status} for status in ("running", "initializing")
        ])

    def test_unshare_fallback_and_unreadable_volumes(self):
        (self.bin / "sitecustomize.py").write_text(textwrap.dedent("""
            import os
            original = os.scandir
            def scan(path):
                if str(path).startswith("/subuid/"):
                    raise PermissionError
                return original(path)
            os.scandir = scan
        """))
        _script(self.nested, """
            import json, sys
            if sys.argv[1] == "volume":
                print(json.dumps([dict(Name=x, Mountpoint="/subuid/" + x) for x in ("ok", "bad")]))
            else:
                assert sys.argv[1:4] == ["unshare", "python3", "-c"]
                if sys.argv[-1] == "/subuid/bad":
                    sys.exit(1)
                print(3)
        """)
        report = self.inspect()
        self.assertFalse(report["complete"])
        self.assertEqual(report["volumes"], [{"name": "ok", "mountpoint": "/subuid/ok", "entry_count": 3}])
        self.assertIn("/subuid/bad", str(report["warnings"]))

    def test_missing_and_failed_tools(self):
        self.nested.unlink()
        self.sock.unlink()
        report = self.inspect()
        self.assertFalse(report["clean"])
        self.assertIn("socket", str(report["warnings"]))
        self.assertIn("Podman", str(report["warnings"]))
        self.sock.touch()
        _script(self.nested, "raise SystemExit(1)")
        _script(self.paseo, "raise SystemExit(1)")
        report = self.inspect()
        self.assertIn("podman volume", str(report["warnings"]))
        self.assertIn("Paseo agents", str(report["warnings"]))
        _script(self.nested, "print('{}')")
        _script(self.paseo, "print('{}')")
        self.assertEqual(len(self.inspect()["warnings"]), 2)

    def test_failed_exec_and_timeout(self):
        _script(self.podman, 'print("running")')
        self.assertFalse(self.inspect()["complete"])
        with mock.patch.object(trash, "container_state", return_value="running"), \
             mock.patch.object(subprocess, "run", side_effect=subprocess.TimeoutExpired([], 300)):
            self.sock.unlink()
            report = box.inspect_box_for_delete(self.layout, "dev")
        self.assertIn("timed out", str(report["warnings"]))
        self.assertFalse(report["clean"])

    def test_interactive_cli_findings_and_cancel(self):
        repo = self.home / "中文仓库"
        _make_git_repo(repo)
        code, output = self.cli("delete", "dev", tty=True, answer="no\n")
        self.assertEqual(code, 1)
        self.assertIn("[y/N]", output)
        self.assertIn("no_upstream", output)
        self.assertIn("中文仓库", output)
        self.assertIn("findings", output)
        self.assertTrue(self.home.exists())
        code, output = self.cli("delete", "dev", tty=True, answer="YES\n")
        self.assertEqual(code, 0, output)
        self.assertFalse(self.home.exists())

    def test_rename_and_embedded_newline(self):
        repo = self.home / "src"
        _make_git_repo(repo)
        _run_git(repo, "mv", "README.md", "renamed")
        (repo / "two\nlines").touch()
        rows = self.inspect()["repo_findings"]
        self.assertEqual([row["samples"] for row in rows if "samples" in row],
                         [["renamed"], ["two\nlines"]])


class UnregisterTest(TrashTest):
    def unregister(self, hosts, *, ls_code=0, rm_code=0):
        cfg = config.HostPaseo(home=self.tmp / "paseo")
        result = subprocess.CompletedProcess
        with mock.patch.object(subprocess, "run", side_effect=[
            result([], ls_code, json.dumps(hosts), ""),
            result([], rm_code, "", ""), result([], rm_code, "", ""),
        ]) as run:
            status = paseo.unregister_paseo_host(self.layout, "dev", cfg, paseo_bin="paseo")
        args = [call.args[0] for call in run.call_args_list]
        for argv in args:
            self.assertEqual(argv[-3:], ["--json", "--home", str(cfg.home)])
        return status, [argv[:-3] for argv in args]

    def test_all_matches_and_idempotent_absence(self):
        other = {"id": "other", "meta": {"sourceKey": "other"}}
        first = {"registrationId": "one", "meta": {"sourceKey": "dev"}}
        second = {"id": "two", "metadata": {"sourceKey": "dev"}}
        listed = ["paseo", "host", "ls"]
        self.assertEqual(self.unregister({"hosts": [other, first, second]}), ("removed", [
            listed, ["paseo", "host", "rm", "one"], ["paseo", "host", "rm", "two"],
        ]))
        self.assertEqual(self.unregister([other]), ("absent", [listed]))

    def test_invalid_registration_and_failed_commands(self):
        with self.assertRaisesRegex(box.BoxError, "registration ID"):
            self.unregister([{"meta": {"sourceKey": "dev"}}])
        with self.assertRaises(box.BoxError):
            self.unregister({})
        with self.assertRaisesRegex(box.BoxError, "list"):
            self.unregister([], ls_code=1)
        with self.assertRaisesRegex(box.BoxError, "unregister"):
            self.unregister([{"id": "abc", "meta": {"sourceKey": "dev"}}], rm_code=1)
        cfg = config.HostPaseo(home=self.tmp / "paseo")
        with mock.patch.object(subprocess, "run", side_effect=subprocess.TimeoutExpired([], 30)), \
             self.assertRaisesRegex(box.BoxError, "timed out listing"):
            paseo.unregister_paseo_host(self.layout, "dev", cfg, paseo_bin="paseo")
        result = subprocess.CompletedProcess([], 0, json.dumps([{"id": "abc", "meta": {"sourceKey": "dev"}}]), "")
        with mock.patch.object(subprocess, "run", side_effect=[result, subprocess.TimeoutExpired([], 30)]), \
             self.assertRaisesRegex(box.BoxError, "timed out unregistering"):
            paseo.unregister_paseo_host(self.layout, "dev", cfg, paseo_bin="paseo")


class LifecycleTest(TrashTest):
    def delete(self):
        return box.delete_box(self.layout, "dev")

    def configure_paseo(self, fail=False):
        self.layout.host_config.write_text('[paseo]\nhost = "unix:///tmp/test"\n')
        _script(self.host / "paseo", f"""
            import json, sys
            from pathlib import Path
            assert Path({str(self.layout.box_meta("dev"))!r}).exists()
            assert not Path({str(self.layout.box_podman_root("dev"))!r}).exists()
            assert sys.argv[-3:] == ["--json", "--host", "unix:///tmp/test"]
            if sys.argv[1:3] == ["host", "ls"]:
                print(json.dumps([dict(id="one", meta=dict(sourceKey="dev"))]))
            else:
                assert sys.argv[1:4] == ["host", "rm", "one"]
                sys.exit({int(fail)})
        """)

    def test_stopped_box_never_uses_git_or_exec(self):
        for state in ("absent", "exited"):
            if state == "exited":
                self.state.write_text(json.dumps({"pylon-box-dev": state}))
            with mock.patch.object(subprocess, "run", wraps=subprocess.run) as run:
                report = box.inspect_box_for_delete(self.layout, "dev")
            self.assertEqual(run.call_count, 1)
            self.assertIn("inspect", run.call_args.args[0])
            self.assertFalse(report["container_running"])
            self.assertFalse(report["complete"])
            self.assertFalse(report["clean"])
            self.assertIn("not running", str(report["warnings"]))

    def test_delete_and_restore_preserve_data_and_isolation(self):
        self.configure_paseo()
        self.create("other")
        layout = self.layout
        outside = (layout.session_notes_dir, layout.policy_snapshot_dir, layout.box_home("other"),
                   layout.box_podman_root("other"), layout.box_runtime("other"),
                   layout.box_run_dir("other"), layout.owner_home)
        for path in outside:
            path.mkdir(parents=True, exist_ok=True)
            (path / "keep").write_text("untouched")
        (self.home / "shared").symlink_to(layout.session_notes_dir)
        files = ("home/src/repo", "home/.paseo/server-id", "home/.paseo/sessions/one",
                 "home/.paseo/worktrees/one", "home/.local/state/agents/sessions/one/todo.md",
                 "podman/volumes/data")
        for rel in files:
            path = layout.box_dir("dev") / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(rel)
        pid = self.home / ".paseo/paseo.pid"
        pid.touch()
        self.state.write_text(json.dumps({"pylon-box-dev": "running", "pylon-box-other": "running"}))
        runtime = layout.box_runtime("dev")
        (runtime / "rootfs").mkdir(parents=True)
        (runtime / "other.log").touch()
        layout.box_run_dir("dev").mkdir(parents=True)
        (layout.box_run_dir("dev") / config.PASEO_SOCKET_NAME).touch()
        report = {"clean": False, "complete": True}
        with mock.patch.object(trash, "inspect_box_for_delete", side_effect=AssertionError):
            result = box.delete_box(layout, "dev", preflight=report)
        self.assertTrue(result["stopped"])
        self.assertEqual(json.loads(self.state.read_text()), {"pylon-box-other": "running"})
        self.assertFalse(runtime.exists())
        self.assertFalse(layout.box_run_dir("dev").exists())
        self.assertFalse(layout.box_podman_root("dev").exists())
        self.assertFalse(layout.box_dir("dev").exists())
        self.assertEqual(result["paseo_unregistered"], "removed")
        trash_id = result["trash_id"]
        entry = layout.trash_entry_dir(trash_id)
        self.assertEqual(result["trash_path"], str(entry))
        self.assertRegex(trash_id, r"^\d{8}T\d{6}Z-dev$")
        record = json.loads(layout.trash_meta(trash_id).read_text())
        self.assertEqual(record["preflight"], report)
        self.assertEqual(record["retention_days"], 30)
        self.assertEqual(datetime.fromisoformat(record["expires_at"]) - datetime.fromisoformat(record["deleted_at"]),
                         timedelta(days=30))
        for path, mode in ((layout.trash_lock, 0o600), (layout.trash_dir, 0o700), (entry, 0o700),
                           (layout.trash_meta(trash_id), 0o600)):
            self.assertEqual(stat.S_IMODE(path.stat().st_mode), mode)
        for rel in files:
            self.assertEqual((entry / "box" / rel).read_text(), rel)
        (entry / "box/box.lock").unlink()
        restored = box.restore_box(layout, trash_id)
        self.assertFalse(restored["started"])
        self.assertIsNone(restored["start_result"])
        self.assertEqual(stat.S_IMODE(layout.box_lock("dev").stat().st_mode), 0o600)
        self.assertFalse(pid.exists())
        self.assertFalse(entry.exists())
        for rel in files:
            self.assertEqual((layout.box_dir("dev") / rel).read_text(), rel)
        for path in outside:
            self.assertEqual((path / "keep").read_text(), "untouched")

    def test_restore_keeps_guix_generations_and_remounts_original_path_offline(self):
        profile = self.layout.box_guix_profile("dev")
        code, output = self.cli("status", "dev")
        self.assertEqual(code, 0, output)
        self.assertIn(f"box_guix_profile: {profile} -> empty", output)
        generation = profile.with_name("user-1-link")
        generation.symlink_to(self.guest)
        profile.symlink_to(generation.name)
        key = self.delete()["trash_id"]
        self.assertFalse(os.path.lexists(profile))
        trashed = self.layout.trash_entry_dir(key) / "box/guix-profiles/user"
        self.assertEqual(trashed.readlink(), Path("user-1-link"))
        self.assertEqual(trashed.resolve(strict=True), self.guest)

        restored = box.restore_box(self.layout, key, start=True, network=False, paseo=False,
                                   nested_podman=False, gpu=False, github_credentials=False)
        self.assertEqual(restored["guix_profile_roots"], {"reregistered": [], "missing": [], "warnings": []})
        started = restored["start_result"]
        self.assertTrue(started["fhs"])
        self.assertFalse(started["guix_daemon"])
        self.assertEqual(started["box_guix_profile"], str(profile))
        run = next(json.loads(line) for line in self.log.read_text().splitlines() if '"run"' in line)
        self.assertIn(f"type=bind,source={profile.parent},destination={profile.parent}", run)
        self.assertEqual(profile.resolve(strict=True), self.guest)
        box.stop_box(self.layout, "dev")
        code, output = self.cli("status", "dev")
        self.assertEqual(code, 0, output)
        self.assertIn(f"box_guix_profile: {profile} -> {self.guest}", output)
        generation.unlink()
        self.assertIsNone(box.box_status(self.layout, "dev")["box_guix_profile_target"])

    def test_restore_reregisters_direct_store_links_at_their_permanent_paths(self):
        profiles = self.layout.box_guix_profiles_dir("dev")
        store = self.tmp / "store"
        target = store / "profile"
        target.mkdir(parents=True)
        for name in ("user-2-link", "user-1-link"):
            (profiles / name).symlink_to(target)
        (profiles / "user").symlink_to("user-2-link")
        (profiles / "other").symlink_to(self.guest)
        (profiles / "nested").mkdir()
        (profiles / "nested/ignored").symlink_to(target)
        key = self.delete()["trash_id"]
        log = self.tmp / "registrations"
        guix = _script(self.tmp / "guix", f"""
            import sys
            from pathlib import Path
            assert sys.argv[1:4] == ["repl", "--", {str(gc_roots.REGISTER_ROOT)!r}]
            target, link = map(Path, sys.argv[4:])
            assert target == Path({str(target)!r})
            assert link.parent == Path({str(profiles)!r})
            assert (link.parent / "user").readlink() == Path("user-2-link")
            link.symlink_to(target)
            with open({str(log)!r}, "a") as out:
                print(link.name, file=out)
        """)
        with mock.patch.object(gc_roots, "STORE_PREFIX", f"{store}/"):
            restored = box.restore_box(self.layout, key, guix_bin=guix)
        self.assertEqual(restored["guix_profile_roots"], {
            "reregistered": ["user-1-link", "user-2-link"], "missing": [], "warnings": [],
        })
        self.assertEqual(log.read_text().splitlines(), [
            f".user-1-link.{os.getpid()}", "user-1-link", f".user-2-link.{os.getpid()}", "user-2-link",
        ])
        self.assertEqual((profiles / "user").readlink(), Path("user-2-link"))
        self.assertEqual((profiles / "user").resolve(strict=True), target)
        self.assertEqual(list(profiles.glob(".*")), [])

    def test_restore_reports_collected_generations_and_warns_on_stderr(self):
        profiles = self.layout.box_guix_profiles_dir("dev")
        for name in ("user-2-link", "user-1-link"):
            (profiles / name).symlink_to("/gnu/store/missing-pylon-test-generation")
        (profiles / "user").symlink_to("user-2-link")
        self.delete()
        restored = box.restore_box(self.layout, "dev")
        self.assertEqual(restored["guix_profile_roots"], {
            "reregistered": [], "missing": ["user-1-link", "user-2-link"], "warnings": [],
        })
        self.delete()
        stderr = io.StringIO()
        code, output = self.cli("restore", "dev", stderr=stderr)
        self.assertEqual(code, 0, output)
        self.assertIn("collected while in trash: user-1-link, user-2-link", stderr.getvalue())
        self.assertEqual((profiles / "user").readlink(), Path("user-2-link"))

    def test_failed_gc_registration_preserves_restored_box_alias_and_generation(self):
        profile = self.layout.box_guix_profile("dev")
        generation = profile.with_name("user-1-link")
        target = self.tmp / "store/profile"
        target.mkdir(parents=True)
        generation.symlink_to(target)
        profile.with_name("user-2-link").symlink_to(target)
        profile.symlink_to(generation.name)
        (self.home / "keep").write_text("local work")
        guix = _script(self.tmp / "guix", """
            from pathlib import Path
            import sys
            target, link = map(Path, sys.argv[-2:])
            if link.name == "user-1-link":
                sys.exit("registration failed")
            link.symlink_to(target)
        """)
        with mock.patch.object(gc_roots, "STORE_PREFIX", f"{target.parent}/"):
            self.delete()
            report = box.restore_box(self.layout, "dev", guix_bin=guix)["guix_profile_roots"]
            self.assertEqual(report["reregistered"], ["user-2-link"])
            self.assertEqual(report["missing"], [])
            self.assertEqual(len(report["warnings"]), 1)
            self.assertRegex(report["warnings"][0], "^user-1-link: .*registration failed")
            self.assertEqual(box.list_trashed_boxes(self.layout), [])
            self.delete()
            stderr = io.StringIO()
            with mock.patch.object(gc_roots, "SYSTEM_GUIX", guix):
                code, output = self.cli("restore", "dev", stderr=stderr)
            self.assertEqual(code, 0, output)
            self.assertIn("could not re-register Guix profile GC root user-1-link:", stderr.getvalue())
        self.assertEqual((self.home / "keep").read_text(), "local work")
        self.assertEqual(profile.readlink(), Path("user-1-link"))
        self.assertEqual(generation.readlink(), target)
        self.assertEqual(list(profile.parent.glob(".*")), [])

    def test_restore_holds_box_lock_and_does_not_clobber_a_staging_path(self):
        profiles = self.layout.box_guix_profiles_dir("dev")
        target = self.tmp / "store/profile"
        target.mkdir(parents=True)
        (profiles / "user").symlink_to(target)
        staging = profiles / f".user.{os.getpid()}"
        staging.write_text("existing data")
        self.delete()
        register = gc_roots.register_runtime_gc_root

        def check_lock(*args, **kwargs):
            with self.assertRaisesRegex(box.BoxError, "busy"), config.box_lock(self.layout, "dev"):
                self.fail("restore released the box lock before registration")
            return register(*args, **kwargs)

        with mock.patch.object(gc_roots, "STORE_PREFIX", f"{target.parent}/"), \
             mock.patch.object(gc_roots, "register_runtime_gc_root", side_effect=check_lock):
            report = box.restore_box(self.layout, "dev", guix_bin=self.tmp / "absent")["guix_profile_roots"]
        self.assertIn("staging path already exists", report["warnings"][0])
        self.assertEqual(staging.read_text(), "existing data")
        self.assertEqual((profiles / "user").readlink(), target)

    def test_reregister_skips_missing_file_and_symlink_profile_directories(self):
        directory = self.tmp / "outside"
        directory.mkdir()
        (directory / "user").symlink_to("/gnu/store/missing-pylon-test-generation")
        alias = self.tmp / "alias"
        alias.symlink_to(directory)
        for path in (self.tmp / "absent", self.podman, alias):
            with self.subTest(path=path):
                self.assertEqual(gc_roots.reregister_profile_gc_roots(path),
                                 {"reregistered": [], "missing": [], "warnings": []})

    def test_unregister_failure_leaves_stopped_box_for_retry(self):
        self.state.write_text(json.dumps({"pylon-box-dev": "running"}))
        self.configure_paseo(fail=True)
        with self.assertRaisesRegex(box.BoxError, "unregister"):
            self.delete()
        self.assertEqual(json.loads(self.state.read_text()), {})
        self.assertTrue(self.home.exists())
        self.assertEqual(box.list_trashed_boxes(self.layout), [])
        self.configure_paseo()
        self.assertEqual(self.delete()["paseo_unregistered"], "removed")

    def test_confirmed_box_was_replaced(self):
        report = box.inspect_box_for_delete(self.layout, "dev")
        self.delete()
        self.create()
        with self.assertRaisesRegex(box.BoxError, "changed since inspection"):
            box.delete_box(self.layout, "dev", preflight=report)
        self.assertTrue(self.home.is_dir())

    def test_failed_inspect_or_rm_cannot_discard_runtime(self):
        runtime = self.layout.box_runtime("dev")
        runtime.mkdir(parents=True)
        (runtime / "marker").touch()
        self.state.write_text(json.dumps({"pylon-box-dev": {"status": "running", "pid": os.getpid()}}))
        db = self.layout.box_podman_root("dev")
        db.mkdir(parents=True)
        for command in ("inspect", "rm"):
            with self.subTest(command=command):
                failure = db / f"{command}-error"
                failure.write_text("database locked")
                with self.assertRaisesRegex(box.BoxError, f"podman {command} failed"):
                    self.delete()
                self.assertTrue((runtime / "marker").is_file())
                self.assertTrue(self.home.is_dir())
                self.assertEqual(box.list_trashed_boxes(self.layout), [])
                failure.unlink()

    def test_rollback_and_busy_lock(self):
        with config.box_lock(self.layout, "dev"), self.assertRaisesRegex(box.BoxError, "busy"):
            self.delete()
        with mock.patch.object(trash, "atomic_write_json", side_effect=OSError("disk full")), \
             self.assertRaisesRegex(OSError, "disk full"):
            self.delete()
        self.assertTrue(self.home.exists())
        self.assertTrue(self.layout.box_lock("dev").is_file())
        self.assertEqual(list(self.layout.trash_dir.iterdir()), [])

    def test_collision_sort_expiry_and_ambiguous_name(self):
        now = datetime(2026, 1, 1, tzinfo=timezone.utc)
        with mock.patch.object(trash, "datetime", wraps=datetime) as clock:
            clock.now.return_value = now
            first = self.delete()["trash_id"]
            self.create()
            clock.now.return_value = now + timedelta(microseconds=1)
            second = self.delete()["trash_id"]
        self.assertEqual(second, first + "-2")
        rows = box.list_trashed_boxes(self.layout, now=now + timedelta(days=30))
        self.assertEqual([r["trash_id"] for r in rows], [second, first])
        self.assertEqual([r["remaining_days"] for r in rows], [1, 0])
        self.assertEqual([r["expired"] for r in rows], [False, True])
        self.assertFalse(rows[0]["preflight_complete"])
        self.assertFalse(rows[0]["preflight_clean"])
        with self.assertRaisesRegex(box.BoxError, "ambiguous") as exc:
            box.restore_box(self.layout, "dev")
        for key in (first, second):
            self.assertIn(key, str(exc.exception))
        box.restore_box(self.layout, second)
        with self.assertRaisesRegex(box.BoxError, "already exists"):
            box.restore_box(self.layout, first)
        self.assertTrue(self.layout.trash_meta(first).exists())

    def test_interrupted_move_does_not_hide_other_entries(self):
        key = self.delete()["trash_id"]
        entry = self.layout.trash_entry_dir("interrupted")
        entry.mkdir()
        self.assertEqual([r["trash_id"] for r in box.list_trashed_boxes(self.layout)], [key])
        shutil.copy(self.layout.trash_meta(key), entry / "trash.json")
        self.assertEqual(box.restore_box(self.layout, "dev")["trash_id"], key)

    def test_invalid_targets_and_metadata(self):
        key = self.delete()["trash_id"]
        for target in ("", "..", "a..b", ".", "/tmp", "../dev", "a/b", "a b", None, "a\n"):
            with self.subTest(target=target), self.assertRaises(box.BoxError):
                box.restore_box(self.layout, target)
        with self.assertRaisesRegex(box.BoxError, "no trashed"):
            box.restore_box(self.layout, "unknown")
        entry = self.layout.trash_entry_dir(key)
        for path in (entry / "trash.json", entry / "box/box.json"):
            original = json.loads(path.read_text())
            for fields in ({"name": "wrong"}, {"name": "../escape"}, {"format": 2}):
                path.write_text(json.dumps({**original, **fields}))
                with self.assertRaises(box.BoxError):
                    box.restore_box(self.layout, key)
                self.assertFalse(self.home.exists())
            path.write_text(json.dumps(original))

    def test_symlinked_paseo_does_not_remove_external_pid(self):
        outside = self.layout.session_notes_dir
        outside.mkdir()
        (outside / "paseo.pid").touch()
        (self.home / ".paseo").rename(self.home / "saved")
        (self.home / ".paseo").symlink_to(outside)
        key = self.delete()["trash_id"]
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            box.restore_box(self.layout, key)
        self.assertTrue((outside / "paseo.pid").exists())
        self.assertTrue(self.layout.trash_meta(key).exists())

    def test_non_directory_paseo_and_directory_pid_raise_box_error(self):
        shutil.rmtree(self.home / ".paseo")
        (self.home / ".paseo").write_text("file")
        key = self.delete()["trash_id"]
        with self.assertRaisesRegex(box.BoxError, "unsafe"):
            box.restore_box(self.layout, key)
        entry_home = self.layout.trash_entry_dir(key) / "box/home"
        (entry_home / ".paseo").unlink()
        (entry_home / ".paseo/paseo.pid").mkdir(parents=True)
        with self.assertRaisesRegex(box.BoxError, "unsafe paseo.pid"):
            box.restore_box(self.layout, key)
        self.assertTrue(self.layout.trash_meta(key).exists())

    def test_unique_name_current_policy_and_profile(self):
        key = self.delete()["trash_id"]
        policy = self.layout.sources_root / "agent-policy"
        _make_git_repo(policy, remote=skills.SOURCES[skills.POLICY])
        (policy / "preferences.md").write_text("new policy")
        _run_git(policy, "add", ".")
        _run_git(policy, "commit", "-m", "update")
        profile = self.tmp / "override"
        (profile / "bin").mkdir(parents=True)
        (profile / "bin/git").symlink_to(shutil.which("git"))
        with mock.patch.dict(os.environ, PATH=str(self.tmp)):
            restored = box.restore_box(self.layout, "dev", box_profile="~/new", host_profile=profile)
        self.assertEqual(restored["trash_id"], key)
        self.assertEqual(restored["box_profile"], str(self.layout.owner_home / "new"))
        meta = config.load_meta(self.layout, "dev")
        self.assertEqual(meta["box_profile"], restored["box_profile"])
        self.assertIn(".codex/AGENTS.md", meta["managed_policy_links"])
        self.assertEqual(os.readlink(self.home / ".codex/AGENTS.md"), "/run/box-agent-policy/current/preferences.md")
        self.assertEqual((self.layout.policy_snapshot_dir / "current/preferences.md").read_text(), "new policy")

    def test_policy_failure_keeps_entry_but_start_failure_leaves_box_restored(self):
        generation = self.layout.box_guix_profiles_dir("dev") / "user-1-link"
        generation.symlink_to("/gnu/store/missing-pylon-test-generation")
        key = self.delete()["trash_id"]
        with mock.patch.object(trash.box_snapshot, "sync_agent_policy_snapshot",
                               side_effect=box.BoxError("policy error")), \
             self.assertRaisesRegex(box.BoxError, "policy error"):
            box.restore_box(self.layout, key)
        self.assertTrue(self.layout.trash_meta(key).exists())
        self.assertFalse(self.home.exists())
        with self.assertRaisesRegex(box.BoxError, "restored box 'dev', but start failed") as failed:
            box.restore_box(self.layout, key, start=True, box_profile=self.tmp / "missing")
        self.assertIn("collected while in trash: user-1-link", str(failed.exception))
        self.assertTrue(self.home.exists())
        self.assertFalse(self.layout.trash_meta(key).exists())

    def test_restore_waits_for_source_update_before_reading_policy(self):
        key = self.delete()["trash_id"]
        (self.host / "git").symlink_to(shutil.which("git"))
        _assert_waits_for_policy_update(self, lambda: box.restore_box(self.layout, key))
        self.assertFalse(self.layout.trash_meta(key).exists())

    def test_restore_failed_metadata_write_rolls_back_policy_links(self):
        key = self.delete()["trash_id"]
        (self.host / "git").symlink_to(shutil.which("git"))
        policy = self.layout.sources_root / "agent-policy"
        _make_git_repo(policy, remote=skills.SOURCES[skills.POLICY])
        (policy / "preferences.md").touch()
        _run_git(policy, "add", ".")
        _run_git(policy, "commit", "-m", "preferences")
        with mock.patch.object(trash, "atomic_write_json", side_effect=OSError("disk full")), \
                self.assertRaisesRegex(OSError, "disk full"):
            box.restore_box(self.layout, key)
        entry_home = self.layout.trash_entry_dir(key) / "box/home"
        self.assertTrue(self.layout.trash_meta(key).exists())
        self.assertFalse(self.layout.box_dir("dev").exists())
        self.assertFalse((entry_home / ".codex/AGENTS.md").is_symlink())
        box.restore_box(self.layout, key)
        self.assertTrue((self.home / ".codex/AGENTS.md").is_symlink())

    def test_restore_retires_legacy_guest_links_preserves_lark_and_local_override(self):
        (self.host / "git").symlink_to(shutil.which("git"))
        # Populate legacy share/pylon/skills, share/browser-profile/skills, and current share/lark-cli/skills.
        pylon_target = self.guest / "share/pylon/skills/pylon-box"
        browser_target = self.guest / "share/browser-profile/skills/agent-browser"
        lark_target = self.guest / "share/lark-cli/skills/lark-doc"
        for target, name in (
            (pylon_target, "pylon-box"),
            (browser_target, "agent-browser"),
            (lark_target, "lark-doc"),
        ):
            target.mkdir(parents=True, exist_ok=True)
            (target / "SKILL.md").write_text(f"---\nname: {name}\n---\n", encoding="utf-8")

        legacy_guest_links = {}
        for name, target in (
            ("pylon-box", pylon_target),
            ("agent-browser", browser_target),
            ("lark-doc", lark_target),
        ):
            for root in (".agents", ".claude", ".qoder"):
                rel = f"{root}/skills/{name}"
                link = self.home / rel
                link.parent.mkdir(parents=True, exist_ok=True)
                if link.is_symlink() or link.exists():
                    link.unlink()
                link.symlink_to(target)
                legacy_guest_links[rel] = str(target)
        meta_path = self.layout.box_meta("dev")
        meta = json.loads(meta_path.read_text(encoding="utf-8"))
        meta["managed_guest_skill_links"] = legacy_guest_links
        meta_path.write_text(json.dumps(meta), encoding="utf-8")

        # Move the legacy box to trash, then configure a policy snapshot that now provides
        # pylon-box and agent-browser from the global skills source.
        key = self.delete()["trash_id"]
        policy = self.layout.sources_root / "agent-policy"
        _make_git_repo(policy, remote=skills.SOURCES[skills.POLICY])
        for name in ("pylon-box", "agent-browser"):
            skill_dir = policy / "skills" / name
            skill_dir.mkdir(parents=True)
            (skill_dir / "SKILL.md").write_text(f"---\nname: {name}\n---\n", encoding="utf-8")
        _run_git(policy, "add", ".")
        _run_git(policy, "commit", "-m", "add migrated skills")

        # One locally replaced slot stays outside both sets of managed links.
        entry_home = self.layout.trash_entry_dir(key) / "box/home"
        override = ".agents/skills/agent-browser"
        conflict_path = entry_home / override
        conflict_path.unlink()
        conflict_path.write_text("local file", encoding="utf-8")
        box.restore_box(self.layout, key)
        self.assertFalse(self.layout.trash_meta(key).exists())
        restored_meta = json.loads(self.layout.box_meta("dev").read_text(encoding="utf-8"))
        for name in ("pylon-box", "agent-browser"):
            for root in (".agents", ".claude", ".qoder"):
                rel = f"{root}/skills/{name}"
                if rel == override:
                    self.assertEqual((self.home / rel).read_text(), "local file")
                    self.assertNotIn(rel, restored_meta["managed_policy_links"])
                    self.assertNotIn(rel, restored_meta["managed_guest_skill_links"])
                    continue
                self.assertEqual((self.home / rel).readlink(), config.POLICY_MOUNT / "current/skills" / name)
                self.assertIn(rel, restored_meta["managed_policy_links"])
                self.assertNotIn(rel, restored_meta["managed_guest_skill_links"])
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/lark-doc"
            self.assertEqual((self.home / rel).readlink(), lark_target.resolve())
            self.assertEqual(restored_meta["managed_guest_skill_links"][rel], str(lark_target.resolve()))

        # Deleting again and restoring with a new box_profile updates lark-doc to the new profile.
        new_guest = self.tmp / "new-guest-profile"
        new_lark = new_guest / "share/lark-cli/skills/lark-doc"
        new_lark.mkdir(parents=True)
        (new_lark / "SKILL.md").write_text("---\nname: lark-doc\n---\n", encoding="utf-8")
        key2 = self.delete()["trash_id"]
        box.restore_box(self.layout, key2, box_profile=new_guest)
        restored_meta2 = json.loads(self.layout.box_meta("dev").read_text(encoding="utf-8"))
        for root in (".agents", ".claude", ".qoder"):
            rel = f"{root}/skills/lark-doc"
            self.assertEqual((self.home / rel).readlink(), new_lark.resolve())
            self.assertEqual(restored_meta2["managed_guest_skill_links"][rel], str(new_lark.resolve()))

    def test_restore_uses_current_hot_profile_and_preserves_box_local_skill(self):
        skill = "share/lark-cli/skills/lark-doc"
        (self.guest / skill).mkdir(parents=True)
        (self.guest / skill / "SKILL.md").touch()
        meta = config.load_meta(self.layout, "dev")
        del meta["hook_links_format"]
        del meta["profiles_mount"]
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        box.restore_box(self.layout, self.delete()["trash_id"])
        restored = config.load_meta(self.layout, "dev")
        self.assertEqual(restored["hook_links_format"], 2)
        self.assertIs(restored["profiles_mount"], True)
        local = self.home / ".claude/skills/lark-doc"
        self.assertEqual(local.readlink(), self.guest / skill)
        local.unlink()
        local.symlink_to("local-copy")
        key = self.delete()["trash_id"]
        hot = self.layout.hot_profile("lark-cli")
        (hot / skill).mkdir(parents=True)
        (hot / skill / "SKILL.md").touch()
        box.restore_box(self.layout, key)
        target = config.PROFILES_MOUNT / "lark-cli" / skill
        self.assertEqual(local.readlink(), Path("local-copy"))
        links = config.load_meta(self.layout, "dev")["managed_guest_skill_links"]
        self.assertEqual(links, {f"{root}/skills/lark-doc": str(target) for root in (".agents", ".qoder")})
        for rel in links:
            self.assertEqual((self.home / rel).readlink(), target)

    def test_restore_migrates_hooks_only_once_and_reports_local_overrides_on_start(self):
        (self.host / "git").symlink_to(shutil.which("git"))
        policy = self.layout.sources_root / skills.POLICY
        _make_git_repo(policy, remote=skills.SOURCES[skills.POLICY])
        skill = policy / "skills/demo"
        (skill / "scripts").mkdir(parents=True)
        (skill / "SKILL.md").touch()
        (skill / "scripts/pylon-opencode.js").touch()
        _run_git(policy, "add", ".")
        _run_git(policy, "commit", "-m", "demo plugin")
        rel = ".config/opencode/plugins/pylon-demo.js"
        old = config.POLICY_MOUNT / "current/skills/demo/scripts/pylon-opencode.js"
        plugin = self.home / rel
        plugin.parent.mkdir()
        plugin.symlink_to(old)
        meta = config.load_meta(self.layout, "dev")
        del meta["hook_links_format"]
        meta["managed_hook_links"] = [rel]
        config.atomic_write_json(self.layout.box_meta("dev"), meta)
        box.restore_box(self.layout, self.delete()["trash_id"])
        self.assertEqual(os.readlink(plugin), "../../../.agents/skills/demo/scripts/pylon-opencode.js")
        self.assertEqual(config.load_meta(self.layout, "dev")["hook_links_format"], 2)

        plugin.unlink()
        plugin.symlink_to(old)
        key = self.delete()["trash_id"]
        code, output = self.cli("restore", key, "--start", "--no-network", "--no-github-credentials",
                                "--no-paseo", "--no-nested-podman", "--no-gpu")
        self.assertEqual(code, 0, output)
        self.assertIn(f"box-local overrides: {rel}", output)
        self.assertEqual(plugin.readlink(), old)
        self.assertEqual(config.load_meta(self.layout, "dev")["managed_hook_links"], [])

    def test_start_forwards_flags_after_restore(self):
        self.delete()
        options = dict(network=False, fhs=False, guix_daemon=False, publish=False,
                       github_credentials=False, paseo=False,
                       nested_podman=False, gpu=False, host_profile="host", podman_bin="podman",
                       pylon_bin="pylon", paseo_bin="paseo", nft_bin="nft", nsenter_bin="nsenter")
        with mock.patch.object(trash, "start_box", return_value={"name": "dev"}) as start:
            restored = box.restore_box(self.layout, "dev", start=True, **options)
        start.assert_called_once_with(self.layout, "dev", **options)
        self.assertTrue(restored["started"])
        self.assertEqual(restored["start_result"], {"name": "dev"})

    def test_cli_round_trip(self):
        self.configure_paseo()
        self.assertEqual(self.cli("trash"), (0, "no trashed boxes\n"))
        code, output = self.cli("delete", "dev", answer="y\n")
        self.assertEqual(code, 1)
        self.assertIn("--yes", output)
        self.assertIn("incomplete", output)
        self.assertIn("not running", output)
        self.assertTrue(self.home.exists())
        code, output = self.cli("delete", "dev", "--yes")
        self.assertEqual(code, 0, output)
        self.assertIn("30 days", output)
        self.assertIn("Shared paths", output)
        self.assertIn("Paseo app", output)
        code, table = self.cli("trash")
        self.assertEqual(code, 0, table)
        key, name, deleted, expires, status = table.strip().split("\t")
        self.assertEqual(name, "dev")
        self.assertIn(expires, output)
        self.assertIn(f"pylon box restore {key}", output)
        for flag in ("--no-network", "--no-fhs", "--no-guix-daemon"):
            code, output = self.cli("restore", key, flag)
            self.assertEqual(code, 1)
            self.assertIn("--start", output)
        code, output = self.cli("restore", key)
        self.assertEqual(code, 0, output)
        self.assertIn("pylon box start dev", output)
        self.delete()
        with mock.patch.object(trash, "start_box", wraps=box.start_box) as start:
            code, output = self.cli("restore", "dev", "--start", "--box-profile", str(self.guest),
                                    "--no-network", "--no-github-credentials", "--no-paseo",
                                    "--no-nested-podman", "--no-gpu", "--no-fhs", "--no-guix-daemon")
        self.assertFalse(start.call_args.kwargs["guix_daemon"])
        self.assertFalse(start.call_args.kwargs["fhs"])
        self.assertEqual(code, 0, output)
        self.assertIn("started box dev (network=none)", output)
        self.assertEqual(json.loads(self.state.read_text())["pylon-box-dev"]["status"], "running")


if __name__ == "__main__":
    unittest.main()
