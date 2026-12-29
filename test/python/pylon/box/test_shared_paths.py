"""Unit tests for per-box shared path policy resolution, mounting and delete exclusion."""

import errno
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from pylon import box
from pylon.box import config, lifecycle, rootfs, shared_paths as box_shared_paths, snapshot, trash
from pylon.policy import box_policy, skills

from .test_box import _make_fake_guest_profile, _make_fake_podman, _make_git_repo, _run_git


class SharedPathsTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name).resolve()
        self.owner_home = self.root / "home"
        self.owner_home.mkdir()
        self.layout = config.Layout(
            state_root=self.root / "state",
            runtime_root=self.root / "runtime",
            host_config=self.root / "config" / "host.toml",
            sources_root=self.root / "sources",
            session_notes_dir=self.root / "session-notes",
            owner_home=self.owner_home,
            owner_name="testuser",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        self.profile = _make_fake_guest_profile(self.root / "guest-profile")
        self.podman_state = self.root / "podman-state.json"
        self.podman_log = self.root / "podman-log.jsonl"
        self.podman = _make_fake_podman(self.root / "podman", self.podman_state, self.podman_log)
        self.policy_repo = self.layout.sources_root / skills.POLICY
        _make_git_repo(self.policy_repo, remote=skills.SOURCES[skills.POLICY])

    def _create(self, name="dev"):
        return box.create_box(
            self.layout, name,
            box_profile=self.profile,
            codex_auth_mode="login", claude_auth_mode="login",
            opencode_auth_mode="login", antigravity_auth_mode="login",
        )

    def _start(self):
        return box.start_box(
            self.layout, "dev",
            network=False, paseo=False, nested_podman=False, gpu=False, github_credentials=False,
            podman_bin=self.podman,
        )

    def _write_box_policy(self, box_name, content):
        boxes_dir = self.policy_repo / "boxes"
        boxes_dir.mkdir(exist_ok=True)
        (boxes_dir / f"{box_name}.toml").write_text(content, encoding="utf-8")
        _run_git(self.policy_repo, "add", "-A")
        _run_git(self.policy_repo, "commit", "-m", f"update {box_name} policy")

    def _read_podman_runs(self):
        lines = self.podman_log.read_text(encoding="utf-8").splitlines()
        return [json.loads(line) for line in lines if "run" in json.loads(line)]

    def _grant_data(self):
        directory = self.owner_home / "data"
        directory.mkdir()
        self._write_box_policy("dev", 'version = 1\n[[shared_paths]]\npath = "~/data"\nmode = "rw"\n')
        self._create()
        return directory

    def test_missing_policy_checkout_blocks_local_grants_only(self):
        self.policy_repo.rename(self.root / "unavailable")
        self.assertEqual(snapshot.accepted_revisions(self.layout), (None, {}))
        boxes = self.layout.host_config.parent / "boxes"
        boxes.mkdir(parents=True)
        (boxes / "other.toml").write_text("version = 1\n")
        self.assertEqual(box_shared_paths.load_box_policy(self.layout, "dev"), (box_policy.Policy(), {}))
        for name in ("dev", "_default"):
            path = boxes / f"{name}.toml"
            path.write_text('version = 1\n[github]\nrepositories = ["example/base"]\n')
            with self.subTest(name=name), self.assertRaisesRegex(box.BoxError, "pylon skills update"):
                box_shared_paths.load_box_policy(self.layout, "dev")
            path.unlink()

    def test_local_policy_merges_with_git_default_and_ignores_skills_grants(self):
        self._write_box_policy("_default", 'version = 1\n[github]\nrepositories = ["example/base"]\n')
        host = self.layout.host_config
        boxes = host.parent / "boxes"
        boxes.mkdir(parents=True)
        (boxes / "other.toml").write_text("invalid")
        (boxes / "dev.toml").write_text(
            'version = 1\n[[shared_paths]]\npath = "~/data"\nmode = "ro"\n'
            '[network]\nallow_egress = ["192.168.10.8:80"]\n[agent_connect]\nweixin = true\n')
        policy, revisions = box_shared_paths.load_box_policy(self.layout, "dev")
        self.assertEqual(set(revisions), {skills.POLICY})
        self.assertEqual(policy.repositories, ("example/base",))
        self.assertEqual(policy.shared_paths[0].path, "~/data")
        self.assertEqual(policy.allow_egress[0].port, 80)
        self.assertTrue(policy.weixin)
        (boxes / "_default.toml").write_text("version = 1\n")
        with self.assertRaisesRegex(box.BoxError, "default policy also declared"):
            box_shared_paths.load_box_policy(self.layout, "dev")
        host.write_text(f'[policy.sources.agent-policy]\nrole = "skills"\n'
                        f'remote = "{skills.SOURCES[skills.POLICY]}"\n')
        policy, _ = box_shared_paths.load_box_policy(self.layout, "dev")
        self.assertEqual(policy.repositories, ())
        self.assertTrue(policy.weixin)
        host.write_text("[policy]\nsources = {}\n")
        self.assertEqual(box_shared_paths.load_box_policy(self.layout, "dev"), (policy, {}))
        (boxes / "dev.toml").unlink()
        (boxes / "dev.toml").symlink_to("_default.toml")
        with self.assertRaises(box.BoxError):
            box_shared_paths.load_box_policy(self.layout, "dev")

    def test_invalid_origin_never_replaces_snapshot_on_create_start_or_restore(self):
        self._create()
        self._create("other")
        deleted = box.delete_box(self.layout, "other", podman_bin=self.podman)
        current = self.layout.policy_snapshot_dir / "current"
        original = current.readlink()
        (self.policy_repo / "preferences.md").write_text("not accepted")
        self._write_box_policy("dev", "version = 1\n")
        _run_git(self.policy_repo, "remote", "remove", "origin")
        with self.assertRaisesRegex(config.BoxError, "invalid agent-policy source"):
            self._create("empty")
        with self.assertRaisesRegex(config.BoxError, "invalid agent-policy source"):
            self._start()
        with self.assertRaisesRegex(config.BoxError, "invalid agent-policy source"):
            box.restore_box(self.layout, deleted["trash_id"], podman_bin=self.podman)
        self.assertEqual(current.readlink(), original)
        self.assertFalse((current / "preferences.md").exists())

    def test_revocation_before_snapshot_or_run_aborts_start(self):
        self._grant_data()
        for module, method in ((snapshot, "sync_agent_policy_snapshot"), (rootfs, "build_rootfs")):
            original = getattr(module, method)

            def revoke(*args, **kwargs):
                self._write_box_policy("dev", "version = 1\n")
                return original(*args, **kwargs)

            with self.subTest(method=method), mock.patch.object(module, method, revoke):
                with self.assertRaisesRegex(config.BoxError, "agent-policy changed"):
                    self._start()
                self.assertEqual(self._read_podman_runs(), [])
                self.assertFalse(config.load_meta(self.layout, "dev").get("shared_paths"))
            self._write_box_policy(
                "dev", 'version = 1\n[[shared_paths]]\npath = "~/data"\nmode = "rw"\n'
            )

    def test_pinned_source_survives_rename_until_run_returns(self):
        data = self._grant_data()
        policy, _ = box_shared_paths.load_box_policy(self.layout, "dev")
        resolved = box_shared_paths.resolve_shared_paths(self.layout, policy)
        with box_shared_paths.pinned_mounts(resolved) as flags:
            self.assertEqual(flags[0], "--mount")
            source = Path(flags[1].split(",")[1].removeprefix("source="))
            original = data.rename(data.with_name("original"))
            data.mkdir()
            self.assertTrue(source.samefile(original))
            self.assertFalse(source.samefile(data))
        self.assertFalse(source.exists())

    def test_list_boxes_and_status_succeed_while_another_box_is_locked(self):
        self._create("dev")
        self._create("other")
        with config.box_lock(self.layout, "dev"):
            listed = box.list_boxes(self.layout, podman_bin=self.podman)
            self.assertEqual([item["name"] for item in listed], ["dev", "other"])
            self.assertEqual(box.box_status(self.layout, "dev", podman_bin=self.podman)["name"], "dev")

    def test_add_repo_avoids_podman_unless_overlapping_mounts_may_still_be_active(self):
        self._grant_data()
        local = self.owner_home / "local"
        _make_git_repo(local)
        with mock.patch.object(lifecycle, "container_state", side_effect=AssertionError):
            box.add_repo(self.layout, "dev", str(local))
            with self.assertRaisesRegex(config.BoxError, "overlaps shared path"):
                box.add_repo(self.layout, "dev", str(local), target="~/data/repo")
        self._start()
        self._write_box_policy("dev", "version = 1\n")
        # Adding an unrelated repo does not query Podman even with active shared_paths metadata.
        with mock.patch.object(lifecycle, "container_state", side_effect=AssertionError):
            box.add_repo(self.layout, "dev", str(local), target="~/other/repo")
        with mock.patch.object(lifecycle, "container_state", return_value="running"):
            with self.assertRaisesRegex(config.BoxError, "overlaps shared path"):
                box.add_repo(self.layout, "dev", str(local), target="~/data/repo")
        box.stop_box(self.layout, "dev", podman_bin=self.podman)
        self.assertEqual(config.load_meta(self.layout, "dev").get("shared_paths"), [])
        with mock.patch.object(lifecycle, "container_state", side_effect=AssertionError):
            box.add_repo(self.layout, "dev", str(local), target="~/data/repo")

    def test_add_repo_rejects_symlink_target_components(self):
        local = self.owner_home / "local"
        _make_git_repo(local)
        self._write_box_policy("dev", "version = 1\n")
        self._create()
        home = self.layout.box_home("dev")
        outside = self.root / "outside"
        outside.mkdir()
        (home / "linked").symlink_to(outside)
        with self.assertRaisesRegex(config.BoxError, "symlink"):
            box.add_repo(self.layout, "dev", str(local), target="~/linked/repo")
        (home / "target-link").symlink_to(outside)
        with self.assertRaisesRegex(config.BoxError, "symlink"):
            box.add_repo(self.layout, "dev", str(local), target="~/target-link")
        self.assertEqual(list(outside.iterdir()), [])
        self.assertEqual(config.load_meta(self.layout, "dev").get("repositories"), [])

    def test_add_repo_does_not_delete_target_created_during_clone(self):
        local = self.owner_home / "local"
        _make_git_repo(local)
        self._write_box_policy("dev", "version = 1\n")
        self._create()
        home = self.layout.box_home("dev")
        original_run = lifecycle.subprocess.run
        raced = []

        def racing_run(*args, **kwargs):
            argv = args[0] if args else kwargs.get("args", ())
            if "clone" in argv and not raced:
                raced.append(True)
                destination = home / "repo-dest"
                destination.mkdir()
                (destination / "keep").write_text("keep\n", encoding="utf-8")
            return original_run(*args, **kwargs)

        with mock.patch.object(lifecycle.subprocess, "run", side_effect=racing_run):
            with self.assertRaisesRegex(config.BoxError, "already exists"):
                box.add_repo(self.layout, "dev", str(local), target="~/repo-dest")
        self.assertEqual((home / "repo-dest/keep").read_text(encoding="utf-8"), "keep\n")
        self.assertEqual(list(home.parent.glob(".repo-staging-*")), [])
        self.assertEqual(config.load_meta(self.layout, "dev").get("repositories"), [])

    def test_add_repo_rejects_parent_replaced_by_symlink_during_clone(self):
        local = self.owner_home / "local"
        _make_git_repo(local)
        self._write_box_policy("dev", "version = 1\n")
        self._create()
        home = self.layout.box_home("dev")
        parent = home / "parent"
        parent.mkdir()
        outside = self.root / "outside"
        outside.mkdir()
        original_run = lifecycle.subprocess.run
        raced = []

        def racing_run(*args, **kwargs):
            argv = args[0] if args else kwargs.get("args", ())
            if "clone" in argv and not raced:
                raced.append(True)
                parent.rename(home / "old-parent")
                parent.symlink_to(outside)
            return original_run(*args, **kwargs)

        with mock.patch.object(lifecycle.subprocess, "run", side_effect=racing_run):
            with self.assertRaisesRegex(config.BoxError, "symlink"):
                box.add_repo(self.layout, "dev", str(local), target="~/parent/repo")
        self.assertEqual(list(outside.iterdir()), [])
        self.assertTrue(parent.is_symlink())
        self.assertEqual(list(home.parent.glob(".repo-staging-*")), [])
        self.assertEqual(config.load_meta(self.layout, "dev").get("repositories"), [])

    def test_add_repo_preserves_data_written_after_publish_on_verification_failure(self):
        local = self.owner_home / "local"
        _make_git_repo(local)
        self._write_box_policy("dev", "version = 1\n")
        self._create()
        home = self.layout.box_home("dev")
        parent = home / "parent"
        parent.mkdir()
        original_chain = lifecycle.box_snapshot._open_dir_chain
        raced = []

        def racing_chain(home_fd, dir_parts, *, create):
            if dir_parts == ("parent", "repo") and not create and not raced:
                raced.append(True)
                (home / "parent/repo/user.txt").write_text("user data\n", encoding="utf-8")
                parent.rename(home / "moved-parent")
                parent.mkdir()
            return original_chain(home_fd, dir_parts, create=create)

        with mock.patch.object(lifecycle.box_snapshot, "_open_dir_chain",
                               side_effect=racing_chain):
            with self.assertRaisesRegex(config.BoxError, "changed during clone") as caught:
                box.add_repo(self.layout, "dev", str(local), target="~/parent/repo")
        self.assertTrue(any("preserved" in note for note in caught.exception.__notes__))
        self.assertEqual((home / "moved-parent/repo/user.txt").read_text(encoding="utf-8"),
                         "user data\n")
        self.assertTrue((home / "moved-parent/repo/README.md").is_file())
        self.assertEqual(list(home.parent.glob(".repo-staging-*")), [])
        self.assertEqual(config.load_meta(self.layout, "dev").get("repositories"), [])

    def test_add_repo_staging_failure_reports_original_error(self):
        local = self.owner_home / "local"
        _make_git_repo(local)
        self._write_box_policy("dev", "version = 1\n")
        self._create()
        with mock.patch.object(lifecycle.tempfile, "mkdtemp",
                               side_effect=OSError(errno.ENOSPC, "no space")):
            with self.assertRaisesRegex(OSError, "no space"):
                box.add_repo(self.layout, "dev", str(local), target="~/repo-dest")

    def test_start_mounts_ro_and_rw_shared_paths_and_status_tracks_running_state(self):
        public_dir = self.owner_home / "src" / "public"
        _make_git_repo(public_dir / "demo-repo")
        external_dir = self.root / "shared-data"
        external_dir.mkdir()
        (external_dir / "note.txt").write_text("hello\n", encoding="utf-8")

        self._write_box_policy(
            "dev",
            f'version = 1\n'
            f'[[shared_paths]]\n'
            f'path = "~/src/public"\n'
            f'mode = "rw"\n'
            f'allow_git = true\n'
            f'[[shared_paths]]\n'
            f'path = "{external_dir}"\n'
            f'mode = "ro"\n',
        )

        self._create()
        result = self._start()

        self.assertEqual(
            result["shared_paths"],
            [
                {
                    "path": "~/src/public",
                    "destination": str(public_dir),
                    "mode": "rw",
                    "allow_git": True,
                },
                {
                    "path": str(external_dir),
                    "destination": str(external_dir),
                    "mode": "ro",
                    "allow_git": False,
                },
            ],
        )

        run_argv = self._read_podman_runs()[-1]
        mounts = [run_argv[i + 1] for i, token in enumerate(run_argv) if token == "--mount"]
        shared = [spec for spec in mounts if "bind-nonrecursive" in spec]
        self.assertEqual(len(shared), 2)
        for spec, path, suffix in zip(shared, (public_dir, external_dir), ("", ",readonly=true")):
            self.assertRegex(spec, r"^type=bind,source=/proc/\d+/fd/\d+,")
            self.assertTrue(spec.endswith(f",destination={path},bind-nonrecursive=true{suffix}"))
        self.assertTrue((self.layout.box_home("dev") / "src" / "public").is_dir())
        rootfs = self.layout.box_runtime("dev") / "rootfs"
        self.assertTrue((rootfs / str(external_dir).lstrip("/")).is_dir())

        status = box.box_status(self.layout, "dev", podman_bin=self.podman)
        self.assertEqual(status["shared_paths"], result["shared_paths"])

        # Stopped box does not report active shared mounts.
        box.stop_box(self.layout, "dev", podman_bin=self.podman)
        stopped_status = box.box_status(self.layout, "dev", podman_bin=self.podman)
        self.assertEqual(stopped_status["state"], "absent")
        self.assertEqual(stopped_status["shared_paths"], [])

        # Removing shared_paths from policy and restarting clears active mounts.
        self._write_box_policy("dev", "version = 1\n")
        restarted = self._start()
        self.assertEqual(restarted["shared_paths"], [])
        self.assertEqual(box.box_status(self.layout, "dev", podman_bin=self.podman)["shared_paths"], [])

    def test_default_policy_shared_path_applies_to_box_without_own_file(self):
        data = self.owner_home / "data"
        data.mkdir()
        self._write_box_policy(
            "_default",
            'version = 1\n[[shared_paths]]\npath = "~/data"\nmode = "ro"\n',
        )
        self._create()
        result = self._start()
        self.assertEqual(result["shared_paths"], [{
            "path": "~/data",
            "destination": str(data),
            "mode": "ro",
            "allow_git": False,
        }])
        with self.assertRaisesRegex(config.BoxError, "duplicates or overlaps .*_default"):
            self._write_box_policy(
                "dev",
                'version = 1\n[[shared_paths]]\npath = "~/data/sub"\nmode = "rw"\n',
            )
            box_shared_paths.load_box_policy(self.layout, "dev")

    def test_origin_mismatch_or_missing_origin_is_rejected(self):
        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "ro"\n',
        )
        _run_git(self.policy_repo, "remote", "set-url", "origin", "https://example.invalid/other.git")
        with self.assertRaisesRegex(config.BoxError, "origin does not match"):
            box_shared_paths.load_box_policy(self.layout, "dev")

        _run_git(self.policy_repo, "remote", "remove", "origin")
        with self.assertRaisesRegex(config.BoxError, "invalid agent-policy source"):
            box_shared_paths.load_box_policy(self.layout, "dev")

    def test_allow_git_false_rejects_nested_and_direct_git_paths(self):
        repo = self.owner_home / "workspace-a"
        _make_git_repo(repo)
        for rel in ("~/workspace-a", "~/workspace-a/.git", "~/workspace-a/.git/objects"):
            with self.subTest(rel=rel):
                policy = box_policy.Policy(
                    shared_paths=(box_policy.SharedPath(path=rel, mode="ro", allow_git=False),)
                )
                with self.assertRaisesRegex(config.BoxError, r"\.git"):
                    box_shared_paths.resolve_shared_paths(self.layout, policy)

        with_git_file = self.owner_home / "workspace-b"
        with_git_file.mkdir()
        (with_git_file / ".git").write_text("gitdir: /somewhere\n", encoding="utf-8")
        policy_file = box_policy.Policy(
            shared_paths=(box_policy.SharedPath(path="~/workspace-b", mode="ro", allow_git=False),)
        )
        with self.assertRaisesRegex(config.BoxError, r"\.git"):
            box_shared_paths.resolve_shared_paths(self.layout, policy_file)

    def test_shared_paths_cannot_expose_host_or_other_box_notes(self):
        for directory in (self.layout.session_notes_dir,
                          self.owner_home / ".local/state/agents",
                          self.layout.box_home("other") / ".local/state/agents"):
            directory.mkdir(parents=True)
            for mode in ("ro", "rw"):
                with self.subTest(directory=directory, mode=mode), self.assertRaisesRegex(
                    config.BoxError, "reserved or sensitive"
                ):
                    box_shared_paths.resolve_shared_paths(
                        self.layout,
                        box_policy.Policy(shared_paths=(box_policy.SharedPath(str(directory), mode),)),
                    )

    def test_missing_symlinks_and_reserved_host_paths_rejected(self):
        with self.assertRaisesRegex(config.BoxError, "does not exist"):
            box_shared_paths.resolve_shared_paths(
                self.layout,
                box_policy.Policy(shared_paths=(box_policy.SharedPath("~/missing", "ro"),)),
            )

        regular = self.owner_home / "not-a-dir"
        regular.write_text("hi\n", encoding="utf-8")
        with self.assertRaisesRegex(config.BoxError, "must be a directory"):
            box_shared_paths.resolve_shared_paths(
                self.layout,
                box_policy.Policy(shared_paths=(box_policy.SharedPath("~/not-a-dir", "ro"),)),
            )

        # Direct symlink and parent symlink are both rejected.
        real_dir = self.owner_home / "real"
        (real_dir / "child").mkdir(parents=True)
        link_dir = self.owner_home / "link"
        link_dir.symlink_to(real_dir)
        for bad in ("~/link", "~/link/child"):
            with self.subTest(bad=bad), self.assertRaisesRegex(config.BoxError, "symlink"):
                box_shared_paths.resolve_shared_paths(
                    self.layout,
                    box_policy.Policy(shared_paths=(box_policy.SharedPath(bad, "ro"),)),
                )

        # Agent auth directories and host_cfg secret/paseo directories are rejected.
        cache_dir = self.owner_home / ".cache"
        cache_dir.mkdir()
        with self.assertRaisesRegex(config.BoxError, "entire host cache"):
            box_shared_paths.resolve_shared_paths(
                self.layout,
                box_policy.Policy(shared_paths=(box_policy.SharedPath(str(cache_dir), "ro"),)),
            )
        codex_dir = self.owner_home / ".codex"
        codex_dir.mkdir()
        with self.assertRaisesRegex(config.BoxError, "reserved or sensitive"):
            box_shared_paths.resolve_shared_paths(
                self.layout,
                box_policy.Policy(shared_paths=(box_policy.SharedPath(str(codex_dir), "ro"),)),
            )

        key_dir = self.root / "secrets"
        key_dir.mkdir()
        key_file = key_dir / "app.pem"
        key_file.write_text("dummy\n", encoding="utf-8")
        paseo_home = self.root / "paseo-host"
        paseo_home.mkdir()
        host_cfg = config.HostConfig(
            github_app=config.HostGitHubApp(app_id=1, private_key=key_file),
            paseo=config.HostPaseo(home=paseo_home),
        )
        for secret_target in (str(key_dir), str(paseo_home)):
            with self.subTest(secret_target=secret_target), self.assertRaisesRegex(
                config.BoxError, "reserved or sensitive"
            ):
                box_shared_paths.resolve_shared_paths(
                    self.layout,
                    box_policy.Policy(shared_paths=(box_policy.SharedPath(secret_target, "ro"),)),
                    host_cfg=host_cfg,
                )

        # Absolute paths to host HOME sensitive dirs are rejected at runtime too.
        for home_rel in (
            ".ssh",
            ".lark-cli",
            ".local/share/lark-cli",
            ".local/state/agent-browser",
            ".local/state/agent-browser/published",
            ".local/state/agent-connect",
        ):
            with self.subTest(home_rel=home_rel), self.assertRaisesRegex(
                config.BoxError, "reserved or sensitive"
            ):
                box_shared_paths.resolve_shared_paths(
                    self.layout,
                    box_policy.Policy(shared_paths=(
                        box_policy.SharedPath(str(self.owner_home / home_rel), "ro"),
                    )),
                )

        # Lark CLI custom config and data directories are protected like the defaults.
        lark_config = self.owner_home / "lark-config"
        lark_data = self.owner_home / "lark-data"
        browser_root = self.owner_home / "custom-browser"
        browser_published = self.owner_home / "custom-published"
        lark_config.mkdir()
        lark_data.mkdir()
        browser_root.mkdir()
        browser_published.mkdir()
        with mock.patch.dict(os.environ, {
            "LARKSUITE_CLI_CONFIG_DIR": str(lark_config),
            "LARKSUITE_CLI_DATA_DIR": str(lark_data),
            "BROWSER_PROFILE_ROOT": str(browser_root),
            "BROWSER_PROFILE_PUBLISHED": str(browser_published),
        }):
            for raw in (
                "~/lark-config",
                "~/lark-data",
                "~/lark-data/lark-cli",
                "~/custom-browser",
                "~/custom-published",
            ):
                with self.subTest(raw=raw), self.assertRaisesRegex(
                    config.BoxError, "reserved or sensitive"
                ):
                    box_shared_paths.resolve_shared_paths(
                        self.layout,
                        box_policy.Policy(shared_paths=(box_policy.SharedPath(raw, "ro"),)),
                    )

        # Duplicate/overlapping after expanding ~/ vs absolute path
        pub = self.owner_home / "src" / "public"
        (pub / "sub").mkdir(parents=True)
        with self.assertRaisesRegex(config.BoxError, "duplicates or overlaps"):
            box_shared_paths.resolve_shared_paths(
                self.layout,
                box_policy.Policy(shared_paths=(
                    box_policy.SharedPath("~/src/public", "rw"),
                    box_policy.SharedPath(str(pub / "sub"), "ro"),
                )),
            )

        # A directory replaced between validation and container start is rejected.
        swap_dir = self.owner_home / "swap-me"
        swap_dir.mkdir()
        resolved = box_shared_paths.resolve_shared_paths(
            self.layout,
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/swap-me", "ro"),)),
        )
        swap_dir.rename(self.owner_home / "swap-me-old")
        swap_dir.mkdir()
        with self.assertRaisesRegex(config.BoxError, "changed before container start"):
            with box_shared_paths.pinned_mounts(resolved):
                self.fail("replacement accepted")

    def test_symlinked_host_browser_subdirectories_cannot_be_shared(self):
        browser_dir = self.owner_home / ".local/state/agent-browser"
        browser_dir.mkdir(parents=True)
        ext_parent = self.owner_home / "ext-browser"
        ext_pub = ext_parent / "published"
        ext_id = ext_parent / "identity"
        ext_tasks = ext_parent / "tasks"
        ext_snap = ext_parent / "snap-current"
        ext_nested_id = ext_parent / "nested-id-default"
        ext_nested_task = ext_parent / "nested-task-profile"
        ext_nested_snap = ext_parent / "nested-snap-default"
        for directory in (
            ext_pub,
            ext_id,
            ext_tasks,
            ext_snap,
            ext_nested_id,
            ext_nested_task,
            ext_nested_snap,
        ):
            directory.mkdir(parents=True)
        (browser_dir / "published").symlink_to(ext_pub)
        (browser_dir / "identity").symlink_to(ext_id)
        (browser_dir / "tasks").symlink_to(ext_tasks)
        (ext_pub / "current").symlink_to(ext_snap)
        # Nested symlinks inside identity/, tasks/<id>/profile, and published/current/.
        (ext_id / "Default").symlink_to(ext_nested_id)
        (ext_tasks / "example").mkdir()
        (ext_tasks / "example" / "profile").symlink_to(ext_nested_task)
        (ext_snap / "Default").symlink_to(ext_nested_snap)
        # Normal Chromium dangling SingletonLock must not block unrelated shared paths.
        (ext_id / "SingletonLock").symlink_to("host-12345")

        for raw in (
            "~/ext-browser",
            "~/ext-browser/published",
            "~/ext-browser/identity",
            "~/ext-browser/tasks",
            "~/ext-browser/snap-current",
            "~/ext-browser/nested-id-default",
            "~/ext-browser/nested-task-profile",
            "~/ext-browser/nested-snap-default",
        ):
            for mode in ("ro", "rw"):
                with self.subTest(raw=raw, mode=mode), self.assertRaisesRegex(
                    config.BoxError, "reserved or sensitive"
                ):
                    box_shared_paths.resolve_shared_paths(
                        self.layout,
                        box_policy.Policy(shared_paths=(box_policy.SharedPath(raw, mode),)),
                    )

        # Unrelated shared path succeeds even with normal internal published/current and SingletonLock.
        unrelated = self.owner_home / "public-docs"
        unrelated.mkdir()
        resolved = box_shared_paths.resolve_shared_paths(
            self.layout,
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/public-docs", "ro"),)),
        )
        self.assertEqual([item.destination for item in resolved], [str(unrelated)])

        custom_root = self.owner_home / "custom-browser-root"
        custom_root.mkdir()
        custom_pub_target = self.owner_home / "custom-pub-target"
        custom_pub_target.mkdir()
        (custom_root / "published").symlink_to(custom_pub_target)

        custom_pub_env = self.owner_home / "custom-pub-env"
        custom_pub_env.mkdir()
        custom_curr_target = self.owner_home / "custom-curr-target"
        custom_curr_target.mkdir()
        (custom_pub_env / "current").symlink_to(custom_curr_target)

        with mock.patch.dict(os.environ, {
            "BROWSER_PROFILE_ROOT": str(custom_root),
            "BROWSER_PROFILE_PUBLISHED": str(custom_pub_env),
        }):
            for raw in ("~/custom-pub-target", "~/custom-curr-target"):
                with self.subTest(raw=raw), self.assertRaisesRegex(
                    config.BoxError, "reserved or sensitive"
                ):
                    box_shared_paths.resolve_shared_paths(
                        self.layout,
                        box_policy.Policy(shared_paths=(box_policy.SharedPath(raw, "ro"),)),
                    )

    def test_host_browser_relative_env_and_symlink_loop_fail_closed(self):
        data = self.owner_home / "data"
        data.mkdir()
        policy = box_policy.Policy(shared_paths=(box_policy.SharedPath("~/data", "ro"),))

        # Relative BROWSER_PROFILE_ROOT / BROWSER_PROFILE_PUBLISHED are rejected regardless of CWD.
        other_cwd = self.root / "elsewhere"
        other_cwd.mkdir()
        old_cwd = os.getcwd()
        self.addCleanup(os.chdir, old_cwd)
        os.chdir(other_cwd)
        for env_name in ("BROWSER_PROFILE_ROOT", "BROWSER_PROFILE_PUBLISHED"):
            for bad_val in ("data/state", "~/data/state"):
                with self.subTest(env_name=env_name, bad_val=bad_val):
                    with mock.patch.dict(os.environ, {env_name: bad_val}):
                        with self.assertRaisesRegex(config.BoxError, "must be an absolute path"):
                            box_shared_paths.resolve_shared_paths(self.layout, policy)

        # Normal internal relative published/current symlink and ancestor back-reference succeed.
        browser_dir = self.owner_home / ".local/state/agent-browser"
        snap_dir = browser_dir / "published/snapshots/v1"
        snap_dir.mkdir(parents=True)
        (browser_dir / "published/current").symlink_to(Path("snapshots") / "v1")
        (snap_dir / "back").symlink_to("..")
        resolved = box_shared_paths.resolve_shared_paths(self.layout, policy)
        self.assertEqual([item.destination for item in resolved], [str(data)])

        # Switching published/current between resolve() and stat() must not mark v2 visited
        # while only queuing v1 (would otherwise skip scanning v2 for external symlinks).
        snap_v2 = browser_dir / "published/snapshots/v2"
        snap_v2.mkdir(parents=True)
        (snap_v2 / "Default").symlink_to(data)
        current_link = browser_dir / "published/current"
        orig_stat = box_shared_paths.os.stat
        switched = False

        def switching_stat(path, *args, **kwargs):
            nonlocal switched
            if not switched and Path(path) in (snap_dir, current_link):
                switched = True
                pending = browser_dir / "published/current.new"
                pending.symlink_to(Path("snapshots") / "v2")
                pending.replace(current_link)
            return orig_stat(path, *args, **kwargs)

        with mock.patch.object(box_shared_paths.os, "stat", side_effect=switching_stat):
            with self.assertRaisesRegex(config.BoxError, "reserved or sensitive"):
                box_shared_paths.resolve_shared_paths(self.layout, policy)
        (snap_v2 / "Default").unlink()
        (snap_dir / "back").unlink()

        # Symlink loop inside host browser state fails closed rather than silently allowing shares.
        loop_a = browser_dir / "loop-a"
        loop_b = browser_dir / "loop-b"
        loop_a.symlink_to(loop_b)
        loop_b.symlink_to(loop_a)
        with self.assertRaisesRegex(config.BoxError, "cannot resolve symlink in host browser state"):
            box_shared_paths.resolve_shared_paths(self.layout, policy)
        loop_a.unlink()
        loop_b.unlink()

        # Unreadable subdirectory inside host browser state fails closed.
        locked = browser_dir / "locked"
        locked.mkdir()
        locked.chmod(0o000)
        self.addCleanup(locked.chmod, 0o700)
        if os.geteuid() != 0:
            with self.assertRaisesRegex(
                config.BoxError, "cannot inspect host browser state directory"
            ):
                box_shared_paths.resolve_shared_paths(self.layout, policy)

    def test_mount_point_conflicts_non_empty_dir_and_repo_overlap_rejected(self):
        pub = self.owner_home / "src" / "public"
        pub.mkdir(parents=True)
        resolved = box_shared_paths.resolve_shared_paths(
            self.layout,
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/src/public", "rw"),)),
        )

        # Non-empty mount point directory in box HOME must not be shadowed.
        box_home_nonempty = self.root / "box-home-nonempty"
        (box_home_nonempty / "src" / "public").mkdir(parents=True)
        (box_home_nonempty / "src" / "public" / "existing.txt").write_text("keep\n", encoding="utf-8")
        with self.assertRaisesRegex(config.BoxError, "non-empty"):
            box_shared_paths.prepare_box_mount_points(self.layout, box_home_nonempty, resolved)

        # File or symlink in box HOME mount point is rejected.
        box_home_file = self.root / "box-home-file"
        (box_home_file / "src").mkdir(parents=True)
        (box_home_file / "src" / "public").write_text("file\n", encoding="utf-8")
        with self.assertRaisesRegex(config.BoxError, "occupied by a non-directory or symlink"):
            box_shared_paths.prepare_box_mount_points(self.layout, box_home_file, resolved)

        box_home_link = self.root / "box-home-link"
        box_home_link.mkdir()
        (box_home_link / "src").symlink_to(self.root)
        with self.assertRaisesRegex(config.BoxError, "occupied by a non-directory or symlink"):
            box_shared_paths.prepare_box_mount_points(self.layout, box_home_link, resolved)

        # create_box and add_repo reject targets overlapping declared shared paths.
        source_repo = self.root / "origin-repo"
        _make_git_repo(source_repo)
        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nallow_git = true\n',
        )
        with self.assertRaisesRegex(config.BoxError, "overlaps shared path"):
            box.create_box(
                self.layout, "dev",
                box_profile=self.profile,
                repos=[f"{source_repo}=~/src/public/demo"],
                codex_auth_mode="login", claude_auth_mode="login",
                opencode_auth_mode="login", antigravity_auth_mode="login",
            )

        self._create()
        with self.assertRaisesRegex(config.BoxError, "overlaps shared path"):
            box.add_repo(self.layout, "dev", str(source_repo), target="~/src/public/demo")

    def test_delete_inspection_skips_shared_paths_worktrees_and_nested_mounts(self):
        # Build an isolated bin dir with git only (never invoking host podman).
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        sim_home = self.root / "sim-home"
        # 1) Dirty repo inside HOME shared path ~/src/public
        shared_public = sim_home / "src" / "public"
        _make_git_repo(shared_public / "shared-repo")
        (shared_public / "shared-repo" / "dirty.txt").write_text("untracked\n", encoding="utf-8")
        local_wt = sim_home / "local-wt"
        _run_git(shared_public / "shared-repo", "worktree", "add", "-b", "local", str(local_wt))
        (local_wt / "local-only.txt").write_text("box data\n", encoding="utf-8")

        # 2) Clean repo inside HOME with linked worktrees inside an outside-HOME shared path
        box_repo = sim_home / "src" / "box-repo"
        _make_git_repo(box_repo)
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        ext_wt = ext_shared / "wt-dirty"
        _run_git(box_repo, "worktree", "add", "-b", "wt-branch", str(ext_wt))
        (ext_wt / "untracked.txt").write_text("external\n", encoding="utf-8")
        ext_detached = ext_shared / "wt-detached"
        _run_git(box_repo, "worktree", "add", "--detach", str(ext_detached))
        (ext_detached / "commit.txt").write_text("detached\n", encoding="utf-8")
        _run_git(ext_detached, "add", "commit.txt")
        _run_git(ext_detached, "commit", "-m", "detached commit")

        # 3) Shared path with wildcard character mounted inside a normal repo must not hide sibling untracked file
        nested_mount = box_repo / "data*"
        nested_mount.mkdir()
        (nested_mount / "host-file.txt").write_text("from host\n", encoding="utf-8")
        (box_repo / "data-local").write_text("box-owned untracked\n", encoding="utf-8")

        shared_roots = [str(shared_public), str(ext_shared), str(nested_mount)]
        skips = [*trash._SKIP, "src/public", "src/box-repo/data*"]
        # Even if a shared repo path is passed in targets, _INSPECT skips it.
        targets = [str(shared_public / "shared-repo"), str(box_repo)]
        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT, json.dumps([targets, skips, shared_roots])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        untracked_samples = []
        for item in data["repo_findings"]:
            self.assertFalse(item["path"].startswith(str(shared_public)))
            self.assertFalse(item["path"].startswith(str(ext_shared)))
            if item["kind"] == "untracked":
                untracked_samples.extend(item["samples"])
        self.assertIn("data-local", untracked_samples)
        self.assertIn("local-only.txt", untracked_samples)
        self.assertFalse(any(row["kind"] == "no_upstream" and row["path"] == str(local_wt)
                             for row in data["repo_findings"]))
        self.assertTrue(any(row["kind"] == "detached" and row["path"] == str(box_repo)
                            for row in data["repo_findings"]))
        self.assertNotIn("data*/host-file.txt", untracked_samples)

    def test_delete_inspection_reports_shared_worktree_staged_index_without_worktree_files(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        sim_home = self.root / "sim-home"
        repo = sim_home / "repo"
        _make_git_repo(repo)
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        wt = ext_shared / "wt-staged"
        _run_git(repo, "worktree", "add", "--detach", str(wt))
        (wt / "staged.txt").write_text("box staged\n", encoding="utf-8")
        _run_git(wt, "add", "staged.txt")
        shutil.rmtree(wt)

        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(repo)], list(trash._SKIP), [str(ext_shared)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        self.assertTrue(any(
            row["kind"] == "uncommitted" and row["path"] == str(repo)
            and row["samples"] == ["staged.txt"]
            for row in data["repo_findings"]
        ), data)

    def test_delete_inspection_reports_shared_subdir_and_unborn_and_moved_indexes(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        # A box-owned repo with a shared subdirectory still owns its Git index.
        sim_home = self.root / "sim-home"
        repo = sim_home / "repo"
        _make_git_repo(repo)
        shared = repo / "shared"
        shared.mkdir()
        (shared / "unique").write_text("staged in shared subdir\n", encoding="utf-8")
        _run_git(repo, "add", "shared/unique")
        (shared / "unique").unlink()
        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(repo)], list(trash._SKIP), [str(shared)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        self.assertTrue(any(
            row["kind"] == "uncommitted" and row["path"] == str(repo)
            and row["samples"] == ["shared/unique"]
            for row in data["repo_findings"]
        ), data)

        # An orphan linked worktree has no HEAD yet; its staged index is still box data.
        repo2 = sim_home / "repo2"
        _make_git_repo(repo2)
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        orphan = ext_shared / "wt-unborn"
        _run_git(repo2, "worktree", "add", "--orphan", "-b", "orphan", str(orphan))
        (orphan / "first.txt").write_text("unborn\n", encoding="utf-8")
        _run_git(orphan, "add", "first.txt")
        shutil.rmtree(orphan)

        # A worktree moved into a shared directory without `git worktree repair`
        # keeps a stale local gitdir; its index is still inside the box.
        moved = sim_home / "moved"
        _run_git(repo2, "worktree", "add", "--detach", str(moved))
        (moved / "moved.txt").write_text("moved\n", encoding="utf-8")
        _run_git(moved, "add", "moved.txt")
        shutil.move(str(moved), str(ext_shared / "moved"))

        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(repo2)], list(trash._SKIP), [str(ext_shared)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        samples = [tuple(row["samples"]) for row in data["repo_findings"]
                   if row["kind"] == "uncommitted" and row["path"] == str(repo2)]
        self.assertCountEqual(samples, [("first.txt",), ("moved.txt",)])

    def test_delete_inspection_reports_moved_worktree_when_old_path_is_reused(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        sim_home = self.root / "sim-home"
        repo = sim_home / "main"
        _make_git_repo(repo)
        old = sim_home / "old-wt"
        _run_git(repo, "worktree", "add", "--detach", str(old))
        (old / "commit.txt").write_text("detached\n", encoding="utf-8")
        _run_git(old, "add", "commit.txt")
        _run_git(old, "commit", "-m", "detached commit")
        (old / "staged.txt").write_text("staged\n", encoding="utf-8")
        _run_git(old, "add", "staged.txt")
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        shutil.move(str(old), str(ext_shared / "moved"))
        _make_git_repo(old)  # Another clean repository now occupies the old path.

        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(old), str(repo)], list(trash._SKIP), [str(ext_shared)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        self.assertTrue(any(
            row["kind"] == "uncommitted" and row["path"] == str(repo)
            and row["samples"] == ["staged.txt"]
            for row in data["repo_findings"]
        ), data)
        self.assertTrue(any(
            row["kind"] == "detached" and row["path"] == str(repo) and row["count"] > 0
            for row in data["repo_findings"]
        ), data)

    def test_delete_inspection_handles_non_utf8_worktree_path(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        sim_home = self.root / "sim-home"
        repo = sim_home / "repo"
        _make_git_repo(repo)
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        wt = ext_shared / os.fsdecode(b"wt-\xff")
        _run_git(repo, "worktree", "add", "-b", "nonutf8", str(wt))
        (wt / "staged.txt").write_text("staged\n", encoding="utf-8")
        _run_git(wt, "add", "staged.txt")
        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(repo)], list(trash._SKIP), [str(ext_shared)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        self.assertTrue(any(
            row["kind"] == "uncommitted" and row["path"] == str(repo)
            and row["samples"] == ["staged.txt"]
            for row in data["repo_findings"]
        ), data)

    def test_delete_inspection_reports_detached_main_worktree_once(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}
        sim_home = self.root / "sim-home"
        repo = sim_home / "repo"
        _make_git_repo(repo)
        _run_git(repo, "checkout", "--detach")
        _run_git(repo, "commit", "--allow-empty", "-m", "detached")
        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(repo)], list(trash._SKIP), []])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        rows = [row for row in data["repo_findings"]
                if row["kind"] == "detached" and row["path"] == str(repo)]
        self.assertEqual(len(rows), 1, data)

    def test_delete_inspection_does_not_report_detached_shared_common_repo(self):
        isolated_bin = self.root / "isolated-bin"
        isolated_bin.mkdir()
        (isolated_bin / "git").symlink_to(shutil.which("git"))
        clean_env = {"PATH": str(isolated_bin), "LC_ALL": "C"}

        sim_home = self.root / "sim-home"
        sim_home.mkdir()
        shared_main = self.root / "shared-main"
        _make_git_repo(shared_main)
        local_wt = sim_home / "local-wt"
        _run_git(shared_main, "worktree", "add", "--detach", str(local_wt))
        _run_git(local_wt, "commit", "--allow-empty", "-m", "shared detached commit")
        (local_wt / "box-file.txt").write_text("box data\n", encoding="utf-8")
        proc = subprocess.run(
            [sys.executable, "-c", trash._INSPECT,
             json.dumps([[str(local_wt)], list(trash._SKIP), [str(shared_main)]])],
            env={**clean_env, "HOME": str(sim_home)},
            capture_output=True, text=True, check=True,
        )
        data = json.loads(proc.stdout)
        self.assertFalse(any(row["kind"] == "detached" for row in data["repo_findings"]), data)
        self.assertTrue(any(
            row["kind"] == "untracked" and row["path"] == str(local_wt)
            and row["samples"] == ["box-file.txt"]
            for row in data["repo_findings"]
        ), data)

    def test_delete_and_restore_preserve_host_shared_dir_and_reapply_policy(self):
        public_dir = self.owner_home / "src" / "public"
        public_dir.mkdir(parents=True)
        host_file = public_dir / "keep.txt"
        host_file.write_text("host-owned\n", encoding="utf-8")

        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\n',
        )
        self._create()
        self._start()

        deleted = box.delete_box(self.layout, "dev", podman_bin=self.podman)
        self.assertTrue(host_file.is_file())
        self.assertEqual(host_file.read_text(encoding="utf-8"), "host-owned\n")

        # Restore without starting keeps status shared_paths empty.
        box.restore_box(self.layout, deleted["trash_id"], start=False, podman_bin=self.podman)
        self.assertEqual(box.box_status(self.layout, "dev", podman_bin=self.podman)["shared_paths"], [])

        # Policy update before restarting is picked up cleanly.
        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "ro"\n',
        )
        started = self._start()
        self.assertEqual(started["shared_paths"][0]["mode"], "ro")
        self.assertTrue(host_file.is_file())
