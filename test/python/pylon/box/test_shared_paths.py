"""Unit tests for per-box shared path policy resolution, mounting and delete exclusion."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

from pylon import box
from pylon.box import config, shared_paths as box_shared_paths, trash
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

    def _write_box_policy(self, box_name, content):
        boxes_dir = self.policy_repo / "boxes"
        boxes_dir.mkdir(exist_ok=True)
        (boxes_dir / f"{box_name}.toml").write_text(content, encoding="utf-8")
        _run_git(self.policy_repo, "add", "-A")
        _run_git(self.policy_repo, "commit", "-m", f"update {box_name} policy")

    def _read_podman_runs(self):
        lines = self.podman_log.read_text(encoding="utf-8").splitlines()
        return [json.loads(line) for line in lines if "run" in json.loads(line)]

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

        box.create_box(
            self.layout, "dev",
            box_profile=self.profile,
            codex_auth_mode="login", claude_auth_mode="login",
            opencode_auth_mode="login", antigravity_auth_mode="login",
        )
        result = box.start_box(
            self.layout, "dev",
            network=False, paseo=False, nested_podman=False, gpu=False, github_credentials=False,
            podman_bin=self.podman,
        )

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
        self.assertIn(
            f"type=bind,source={public_dir},destination={public_dir},bind-nonrecursive=true",
            mounts,
        )
        self.assertIn(
            f"type=bind,source={external_dir},destination={external_dir},bind-nonrecursive=true,readonly=true",
            mounts,
        )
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
        restarted = box.start_box(
            self.layout, "dev",
            network=False, paseo=False, nested_podman=False, gpu=False, github_credentials=False,
            podman_bin=self.podman,
        )
        self.assertEqual(restarted["shared_paths"], [])
        self.assertEqual(box.box_status(self.layout, "dev", podman_bin=self.podman)["shared_paths"], [])

    def test_origin_mismatch_or_missing_origin_is_rejected(self):
        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "ro"\n',
        )
        _run_git(self.policy_repo, "remote", "set-url", "origin", "https://example.invalid/other.git")
        with self.assertRaisesRegex(config.BoxError, "origin does not match"):
            box_shared_paths.load_box_policy(self.layout, "dev")

        _run_git(self.policy_repo, "remote", "remove", "origin")
        with self.assertRaisesRegex(config.BoxError, "invalid box policy"):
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

    def test_missing_symlinks_reserved_host_paths_and_replaced_dir_rejected(self):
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

        # Directory replaced between validation and container start is rejected
        # (keep the old dir via rename so the filesystem cannot reuse its inode).
        swap_dir = self.owner_home / "swap-me"
        swap_dir.mkdir()
        resolved = box_shared_paths.resolve_shared_paths(
            self.layout,
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/swap-me", "ro"),)),
        )
        swap_dir.rename(self.owner_home / "swap-me-old")
        swap_dir.mkdir()
        with self.assertRaisesRegex(config.BoxError, "changed before container start"):
            box_shared_paths.verify_shared_paths_unchanged(resolved)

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

        box.create_box(
            self.layout, "dev",
            box_profile=self.profile,
            codex_auth_mode="login", claude_auth_mode="login",
            opencode_auth_mode="login", antigravity_auth_mode="login",
        )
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

        # 2) Clean repo inside HOME with a linked worktree inside an outside-HOME shared path
        box_repo = sim_home / "src" / "box-repo"
        _make_git_repo(box_repo)
        ext_shared = self.root / "ext-shared"
        ext_shared.mkdir()
        ext_wt = ext_shared / "wt-dirty"
        _run_git(box_repo, "worktree", "add", "-b", "wt-branch", str(ext_wt))
        (ext_wt / "untracked.txt").write_text("external\n", encoding="utf-8")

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
        self.assertNotIn("data*/host-file.txt", untracked_samples)

    def test_delete_and_restore_preserve_host_shared_dir_and_reapply_policy(self):
        public_dir = self.owner_home / "src" / "public"
        public_dir.mkdir(parents=True)
        host_file = public_dir / "keep.txt"
        host_file.write_text("host-owned\n", encoding="utf-8")

        self._write_box_policy(
            "dev",
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\n',
        )
        box.create_box(
            self.layout, "dev",
            box_profile=self.profile,
            codex_auth_mode="login", claude_auth_mode="login",
            opencode_auth_mode="login", antigravity_auth_mode="login",
        )
        box.start_box(
            self.layout, "dev",
            network=False, paseo=False, nested_podman=False, gpu=False, github_credentials=False,
            podman_bin=self.podman,
        )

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
        started = box.start_box(
            self.layout, "dev",
            network=False, paseo=False, nested_podman=False, gpu=False, github_credentials=False,
            podman_bin=self.podman,
        )
        self.assertEqual(started["shared_paths"][0]["mode"], "ro")
        self.assertTrue(host_file.is_file())
