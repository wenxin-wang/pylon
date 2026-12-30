import contextlib
from datetime import datetime, timezone
import fcntl
import io
import json
import os
from pathlib import Path
import runpy
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

from pylon import process as pylon_process, update
from pylon.policy import skills


def run_git(cwd, *args):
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
    subprocess.run(["git", "-C", str(cwd), *args], env=env, check=True, capture_output=True)


def make_script(path, body):
    path.write_text("#!/bin/sh\n" + body, encoding="utf-8")
    path.chmod(0o755)
    return path


class PylonCheckoutTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.remote = self.tmp / "remote"
        self.remote.mkdir()
        run_git(self.remote, "init", "-q", "-b", "main")
        (self.remote / "file.txt").write_text("first\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "first")
        self.checkout = self.tmp / "checkout"
        run_git(self.tmp, "clone", "-q", "-b", "main", str(self.remote), str(self.checkout))
        self.first = self.head(self.checkout)

    def head(self, repo):
        result = subprocess.run(
            ["git", "-C", str(repo), "rev-parse", "HEAD"], check=True,
            capture_output=True, text=True,
        )
        return result.stdout.strip()

    def status(self, repo):
        result = subprocess.run(
            ["git", "-C", str(repo), "status", "--porcelain", "--untracked-files=all"],
            check=True, capture_output=True, text=True,
        )
        return result.stdout

    def advance(self, text="second\n"):
        (self.remote / "file.txt").write_text(text, encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "second")
        return self.head(self.remote)

    def test_fast_forwards_clean_main(self):
        second = self.advance()
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(result, {"before": self.first, "after": second, "changed": True})
        self.assertEqual(self.head(self.checkout), second)
        self.assertEqual((self.checkout / "file.txt").read_text(), "second\n")
        unchanged = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(unchanged, {"before": second, "after": second, "changed": False})

    def test_does_not_overwrite_ignored_local_file(self):
        (self.checkout / ".git/info/exclude").write_text("local.conf\n", encoding="utf-8")
        (self.checkout / "local.conf").write_text("local\n", encoding="utf-8")
        (self.remote / "local.conf").write_text("upstream\n", encoding="utf-8")
        run_git(self.remote, "add", "-f", "local.conf")
        run_git(self.remote, "commit", "-qm", "add tracked ignored path")
        with self.assertRaisesRegex(update.Error, "would be overwritten"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "local.conf").read_text(), "local\n")
        self.assertEqual(self.status(self.checkout), "")

    def test_isolates_repo_environment_from_caller(self):
        human = self.tmp / "human"
        human.mkdir()
        run_git(human, "init", "-q", "-b", "main")
        (human / "file.txt").write_text("base\n", encoding="utf-8")
        run_git(human, "add", "file.txt")
        run_git(human, "commit", "-qm", "base")
        (human / "file.txt").write_text("staged\n", encoding="utf-8")
        run_git(human, "add", "file.txt")
        (human / "file.txt").write_text("modified\n", encoding="utf-8")
        status_before = self.git_output(human, "status", "--porcelain")
        managed = self.tmp / "managed/main"
        with mock.patch.dict(os.environ, {
            "GIT_DIR": str(human / ".git"),
            "GIT_WORK_TREE": str(human),
            "GIT_INDEX_FILE": str(human / ".git/index"),
        }):
            result = update.update_pylon_checkout(managed, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual((managed / "file.txt").read_text(), "first\n")
        self.assertEqual(self.git_output(human, "status", "--porcelain"), status_before)

    def git_output(self, repo, *args):
        return subprocess.run(
            ["git", "-C", str(repo), *args], check=True,
            capture_output=True, text=True,
        ).stdout

    def test_rejects_symlink_checkout_and_git_alias(self):
        self.advance()
        link = self.tmp / "link"
        link.symlink_to(self.checkout)
        with self.assertRaisesRegex(update.Error, "symbolic link"):
            update.update_pylon_checkout(link, str(self.remote))
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        alias = self.tmp / "alias"
        alias.mkdir()
        (alias / ".git").symlink_to(self.checkout / ".git")
        with self.assertRaisesRegex(update.Error, "standalone|checkout root|not a Git"):
            update.update_pylon_checkout(alias, str(self.remote))
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        self.assertEqual(
            self.git_output(self.checkout, "rev-parse", "refs/heads/main").strip(),
            self.first,
        )

    def test_ignores_submodule_diff_config(self):
        before = self.first
        run_git(self.remote, "update-index", "--add", "--cacheinfo",
                f"160000,{before},mod")
        (self.remote / "file.txt").write_text("second\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "add gitlink")
        after = self.head(self.remote)
        run_git(self.checkout, "fetch", "-q", "origin")
        run_git(self.checkout, "config", "diff.submodule", "log")
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual(self.head(self.checkout), after)
        self.assertEqual((self.checkout / "file.txt").read_text(), "second\n")
        self.assertEqual(self.status(self.checkout), "")

    def test_ignores_diff_context_config(self):
        (self.remote / "file.txt").write_text("a\nb\nc\nd\ne\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "five lines")
        update.update_pylon_checkout(self.checkout, str(self.remote))
        run_git(self.checkout, "config", "diff.context", "0")
        (self.remote / "file.txt").write_text("a\nb\nC\nd\ne\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "change middle")
        after = self.head(self.remote)
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual(self.head(self.checkout), after)
        self.assertEqual((self.checkout / "file.txt").read_text(), "a\nb\nC\nd\ne\n")

    def test_first_clone_enforces_origin_and_rewrite_checks(self):
        config = self.tmp / "gitconfig"
        config.write_text("[clone]\n\tdefaultRemoteName = upstream\n", encoding="utf-8")
        managed = self.tmp / "clone-config/main"
        with mock.patch.dict(os.environ, {
            "GIT_CONFIG_GLOBAL": str(config), "GIT_CONFIG_NOSYSTEM": "1",
        }):
            result = update.update_pylon_checkout(managed, str(self.remote))
        self.assertEqual(result["before"], None)
        self.assertTrue((managed / "file.txt").is_file())
        self.assertEqual(self.git_output(managed, "remote", "get-url", "origin").strip(),
                         str(self.remote))
        fake = self.tmp / "fake"
        run_git(self.tmp, "init", "-q", "-b", "main", str(fake))
        (fake / "other.txt").write_text("other\n", encoding="utf-8")
        run_git(fake, "add", "other.txt")
        run_git(fake, "commit", "-qm", "other")
        rewrite = self.tmp / "rewrite-config"
        rewrite.write_text(f"[url \"{fake}\"]\n\tinsteadOf = {self.remote}\n",
                           encoding="utf-8")
        blocked = self.tmp / "rewritten/main"
        with mock.patch.dict(os.environ, {
            "GIT_CONFIG_GLOBAL": str(rewrite), "GIT_CONFIG_NOSYSTEM": "1",
        }):
            with self.assertRaisesRegex(update.Error, "URL rewrite"):
                update.update_pylon_checkout(blocked, str(self.remote))
        self.assertFalse(blocked.exists())

    def test_rejects_dangling_symbolic_remote_ref(self):
        run_git(self.checkout, "update-ref", "-d", "refs/remotes/origin/main")
        run_git(self.checkout, "symbolic-ref", "refs/remotes/origin/main",
                "refs/heads/dangling")
        self.advance()
        with self.assertRaisesRegex(update.Error, "symbolic ref"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        result = subprocess.run(
            ["git", "-C", str(self.checkout), "show-ref", "--verify", "refs/heads/dangling"],
            capture_output=True, text=True,
        )
        self.assertNotEqual(result.returncode, 0)

    def test_ignores_configured_squash_and_verifies_head(self):
        run_git(self.checkout, "config", "branch.main.mergeOptions", "--squash")
        run_git(self.checkout, "config", "merge.autoStash", "true")
        second = self.advance()
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual(self.head(self.checkout), second)
        self.assertEqual((self.checkout / "file.txt").read_text(), "second\n")

    def test_ignores_git_config_affecting_diff_and_apply(self):
        run_git(self.checkout, "config", "diff.noprefix", "true")
        run_git(self.checkout, "config", "color.ui", "always")
        run_git(self.checkout, "config", "apply.whitespace", "fix")
        second = self.advance("second   \n")
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual(self.head(self.checkout), second)
        self.assertEqual((self.checkout / "file.txt").read_text(), "second   \n")

    def test_rejects_symbolic_remote_tracking_ref(self):
        run_git(self.checkout, "branch", "topic")
        run_git(self.checkout, "symbolic-ref", "refs/remotes/origin/main", "refs/heads/topic")
        self.advance()
        with self.assertRaisesRegex(update.Error, "symbolic ref"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        topic = subprocess.run(
            ["git", "-C", str(self.checkout), "rev-parse", "refs/heads/topic"],
            check=True, capture_output=True, text=True,
        ).stdout.strip()
        self.assertEqual(topic, self.first)

    def test_fetch_does_not_apply_extra_remote_mappings(self):
        run_git(self.checkout, "config", "--add", "remote.origin.fetch",
                "+refs/heads/main:refs/heads/topic")
        run_git(self.checkout, "branch", "topic")
        self.advance()
        update.update_pylon_checkout(self.checkout, str(self.remote))
        topic = subprocess.run(
            ["git", "-C", str(self.checkout), "rev-parse", "refs/heads/topic"],
            check=True, capture_output=True, text=True,
        ).stdout.strip()
        self.assertEqual(topic, self.first)

    def test_refuses_in_progress_merge(self):
        run_git(self.checkout, "switch", "-q", "-c", "topic")
        (self.checkout / "topic.txt").write_text("topic\n", encoding="utf-8")
        run_git(self.checkout, "add", "topic.txt")
        run_git(self.checkout, "commit", "-qm", "topic")
        run_git(self.checkout, "switch", "-q", "main")
        (self.checkout / "main.txt").write_text("main\n", encoding="utf-8")
        run_git(self.checkout, "add", "main.txt")
        run_git(self.checkout, "commit", "-qm", "main")
        run_git(self.checkout, "merge", "--no-ff", "--no-commit", "topic")
        with self.assertRaisesRegex(update.Error, "in-progress Git operation"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue((self.checkout / ".git/MERGE_HEAD").exists())

    def test_ref_lock_failure_keeps_checkout_clean(self):
        second = self.advance()
        lock = self.checkout / ".git/refs/heads/main.lock"
        lock.write_text("locked", encoding="utf-8")
        with self.assertRaisesRegex(update.Error, "kept the current checkout"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        self.assertEqual(self.status(self.checkout), "")
        lock.unlink()
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(result, {"before": self.first, "after": second, "changed": True})

    def test_rejects_skip_worktree_checkout(self):
        self.advance()
        run_git(self.checkout, "update-index", "--skip-worktree", "file.txt")
        with self.assertRaisesRegex(update.Error, "skip-worktree|sparse"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)

    def test_rejects_sparse_checkout_before_ref_update(self):
        run_git(self.checkout, "sparse-checkout", "init", "--no-cone")
        run_git(self.checkout, "sparse-checkout", "set", "/file.txt")
        second = self.advance()
        with self.assertRaisesRegex(update.Error, "sparse checkout"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        self.assertEqual(second, self.head(self.remote))

    def test_refuses_dirty_or_untracked_checkout(self):
        self.advance()
        (self.checkout / "file.txt").write_text("local change\n", encoding="utf-8")
        with self.assertRaisesRegex(update.Error, "local changes"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "file.txt").read_text(), "local change\n")
        (self.checkout / "file.txt").unlink()
        run_git(self.checkout, "checkout", "--", "file.txt")
        (self.checkout / "untracked").write_text("keep\n", encoding="utf-8")
        with self.assertRaisesRegex(update.Error, "local changes"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "untracked").read_text(), "keep\n")

    def test_refuses_subdirectory_of_checkout(self):
        self.advance()
        subdir = self.checkout / "subdir"
        subdir.mkdir()
        with self.assertRaisesRegex(update.Error, "standalone|checkout root"):
            update.update_pylon_checkout(subdir, str(self.remote))
        self.assertEqual(self.head(self.checkout), self.first)
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")

    def test_rejects_agent_policy_symlink_checkout_and_git_alias(self):
        link = self.tmp / "policy-link"
        link.symlink_to(self.checkout)
        with self.assertRaisesRegex(skills.Error, "symbolic link"):
            skills.update_checkout(link, str(self.remote), approve=lambda *args: None)
        alias = self.tmp / "policy-alias"
        alias.mkdir()
        (alias / ".git").symlink_to(self.checkout / ".git")
        with self.assertRaisesRegex(skills.Error, "standalone"):
            skills.update_checkout(alias, str(self.remote), approve=lambda *args: None)
        dangling = self.tmp / "dangling-link"
        dangling.symlink_to(self.tmp / "missing")
        with self.assertRaisesRegex(skills.Error, "symbolic link"):
            skills.update_checkout(dangling, str(self.remote), approve=lambda *args: None)
        self.assertFalse((self.tmp / "missing").exists())
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        self.assertEqual(self.head(self.checkout), self.first)

    def test_ignores_git_replace_objects(self):
        (self.remote / "file.txt").write_text("second\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "second")
        second = self.head(self.remote)
        (self.remote / "file.txt").write_text("third\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "third")
        third = self.head(self.remote)
        run_git(self.checkout, "fetch", "-q", "origin")
        run_git(self.checkout, "replace", third, second)
        result = update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertEqual(self.head(self.checkout), third)
        self.assertEqual((self.checkout / "file.txt").read_text(), "third\n")

    def test_ignores_grafts_when_checking_fast_forward(self):
        first = self.head(self.remote)
        run_git(self.remote, "checkout", "-q", "--orphan", "rewrite")
        run_git(self.remote, "rm", "-q", "-rf", ".")
        (self.remote / "file.txt").write_text("rewritten\n", encoding="utf-8")
        run_git(self.remote, "add", "file.txt")
        run_git(self.remote, "commit", "-qm", "rewritten")
        rewritten = self.head(self.remote)
        run_git(self.remote, "branch", "-f", "main", rewritten)
        run_git(self.checkout, "fetch", "-q", "origin")
        (self.checkout / ".git/info/grafts").write_text(
            f"{rewritten} {first}\n", encoding="utf-8",
        )
        with self.assertRaisesRegex(update.Error, "not a fast-forward"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), first)
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")
        with self.assertRaisesRegex(skills.Error, "not a fast-forward"):
            skills.update_checkout(self.checkout, str(self.remote),
                                   approve=lambda *args: None)
        self.assertEqual(self.head(self.checkout), first)

    def test_push_instead_of_does_not_block_clone(self):
        config = self.tmp / "push-config"
        config.write_text(
            f'[url "ssh://example.invalid/"]\n\tpushInsteadOf = {self.remote}\n',
            encoding="utf-8",
        )
        managed = self.tmp / "push-config-main"
        with mock.patch.dict(os.environ, {
            "GIT_CONFIG_GLOBAL": str(config), "GIT_CONFIG_NOSYSTEM": "1",
        }):
            result = update.update_pylon_checkout(managed, str(self.remote))
        self.assertTrue(result["changed"])
        self.assertTrue((managed / "file.txt").is_file())

    def test_agent_policy_first_clone_uses_origin(self):
        config = self.tmp / "policy-config"
        config.write_text("[clone]\n\tdefaultRemoteName = upstream\n", encoding="utf-8")
        managed = self.tmp / "policy-clone"
        with mock.patch.dict(os.environ, {
            "GIT_CONFIG_GLOBAL": str(config), "GIT_CONFIG_NOSYSTEM": "1",
        }):
            after = skills.update_checkout(managed, str(self.remote),
                                           approve=lambda *args: None)
        self.assertEqual(after, self.head(managed))
        self.assertEqual(
            subprocess.run(["git", "-C", str(managed), "remote", "get-url", "origin"],
                           check=True, capture_output=True, text=True).stdout.strip(),
            str(self.remote),
        )

    def test_refuses_other_branch(self):
        self.advance()
        run_git(self.checkout, "switch", "-q", "-c", "topic")
        with self.assertRaisesRegex(update.Error, "not on main"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual((self.checkout / "file.txt").read_text(), "first\n")

    def test_refuses_non_fast_forward(self):
        (self.checkout / "local.txt").write_text("local\n", encoding="utf-8")
        run_git(self.checkout, "add", "local.txt")
        run_git(self.checkout, "commit", "-qm", "local")
        local = self.head(self.checkout)
        self.advance()
        with self.assertRaisesRegex(update.Error, "not a fast-forward"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        self.assertEqual(self.head(self.checkout), local)
        self.assertEqual((self.checkout / "local.txt").read_text(), "local\n")

    def test_refuses_foreign_origin_and_clones_missing_checkout(self):
        run_git(self.checkout, "remote", "set-url", "origin", str(self.tmp / "other"))
        with self.assertRaisesRegex(update.Error, "origin differs"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        managed = self.tmp / "managed/main"
        second = self.advance()
        result = update.update_pylon_checkout(managed, str(self.remote))
        self.assertEqual(result, {"before": None, "after": second, "changed": True})
        self.assertEqual(self.head(managed), second)
        self.assertEqual((managed / "file.txt").read_text(), "second\n")
        self.assertEqual(
            update.update_pylon_checkout(managed, str(self.remote)),
            {"before": second, "after": second, "changed": False},
        )

    def test_default_checkout_is_managed_copy_not_src(self):
        self.assertEqual(
            update.default_pylon_checkout(Path("/home/example")),
            Path("/home/example/.local/share/pylon/main"),
        )

    def test_verify_checkout_identity_rejects_wrong_head_or_origin(self):
        with self.assertRaisesRegex(skills.Error, "HEAD changed"):
            skills.verify_checkout_identity(self.checkout, "b" * 40, str(self.remote))
        with self.assertRaisesRegex(skills.Error, "origin differs"):
            skills.verify_checkout_identity(self.checkout, self.first, str(self.tmp / "other"))

    def test_git_timeout_is_a_retryable_error(self):
        slow = make_script(self.tmp / "slow-git", "exec sleep 5\n")
        start = time.monotonic()
        with mock.patch.object(update, "GIT_TIMEOUT", 0.05):
            with self.assertRaisesRegex(update.Error, "timed out"):
                update.update_pylon_checkout(self.checkout, str(self.remote), git_bin=str(slow))
        self.assertLess(time.monotonic() - start, 2)

    def test_merge_base_timeout_and_missing_git_are_controlled(self):
        slow = make_script(self.tmp / "slow-git", "exec sleep 5\n")
        with self.assertRaisesRegex(skills.Error, "merge-base: timed out"):
            skills.is_ancestor(self.checkout, self.first, self.first,
                               git_bin=str(slow), timeout=0.05)
        with self.assertRaisesRegex(skills.Error, "merge-base:"):
            skills.is_ancestor(self.checkout, self.first, self.first,
                               git_bin=str(self.tmp / "missing-git"))

    def test_empty_instead_of_rewrite_is_rejected(self):
        config = self.tmp / "empty-rewrite-config"
        config.write_text(
            '[url "ssh://example.invalid/"]\n\tinsteadOf =\n', encoding="utf-8",
        )
        managed = self.tmp / "empty-rewrite-main"
        with mock.patch.dict(os.environ, {
            "GIT_CONFIG_GLOBAL": str(config), "GIT_CONFIG_NOSYSTEM": "1",
        }):
            with self.assertRaisesRegex(update.Error, "URL rewrite"):
                update.update_pylon_checkout(managed, str(self.remote))
        self.assertFalse(managed.exists())

    def test_process_creation_interrupt_kills_child(self):
        for sig in (signal.SIGTERM, signal.SIGINT):
            with self.subTest(signal=sig):
                marker = self.tmp / f"creation-marker-{sig}"
                script = make_script(
                    self.tmp / f"write-later-{sig}",
                    f"(sleep 0.3; echo child > '{marker}') &\nsleep 5\n",
                )
                real_popen = pylon_process.subprocess.Popen
                previous = signal.getsignal(sig)

                def handler(signum, frame):
                    raise KeyboardInterrupt

                def spawn_and_signal(*args, **options):
                    proc = real_popen(*args, **options)
                    os.kill(os.getpid(), sig)
                    return proc

                signal.signal(sig, handler)
                try:
                    with mock.patch.object(pylon_process.subprocess, "Popen",
                                           side_effect=spawn_and_signal):
                        with pylon_process.single_threaded_signals():
                            with self.assertRaises(KeyboardInterrupt):
                                pylon_process.run_process([str(script)], timeout=5)
                    time.sleep(0.5)
                    self.assertFalse(marker.exists())
                finally:
                    signal.signal(sig, previous)

    def test_run_process_avoids_preexec_outside_update_entry(self):
        real_popen = pylon_process.subprocess.Popen
        captured = {}

        def record(*args, **options):
            captured["preexec_fn"] = options.get("preexec_fn")
            return real_popen(*args, **options)

        with mock.patch.object(pylon_process.subprocess, "Popen", side_effect=record):
            pylon_process.run_process(["true"])
        self.assertIsNone(captured["preexec_fn"])

    def test_deferred_sigterm_preserves_active_error(self):
        checkout = self.checkout
        before = self.first
        after = self.advance()
        run_git(checkout, "fetch", "-q", "origin")
        previous = signal.getsignal(signal.SIGTERM)

        def handler(signum, frame):
            raise KeyboardInterrupt

        def interrupt_then_fail(*args, **options):
            os.kill(os.getpid(), signal.SIGTERM)
            raise skills.Error("apply failed")

        signal.signal(signal.SIGTERM, handler)
        try:
            with mock.patch.object(skills, "_apply_patch", side_effect=interrupt_then_fail):
                with self.assertRaises(KeyboardInterrupt) as interrupted:
                    skills.fast_forward(checkout, before, after)
            self.assertTrue(any("apply failed" in note
                                for note in getattr(interrupted.exception, "__notes__", ())))
        finally:
            signal.signal(signal.SIGTERM, previous)

    def test_git_timeout_kills_child_process_group(self):
        marker = self.tmp / "child-marker"
        script = make_script(
            self.tmp / "spawn-git",
            f"(sleep 0.4; echo child > '{marker}') &\nsleep 5\n",
        )
        with self.assertRaisesRegex(skills.Error, "timed out"):
            skills.git(self.checkout, "fetch", git_bin=str(script), timeout=0.1)
        time.sleep(0.6)
        self.assertFalse(marker.exists())

    def test_git_noninteractive_env_and_decode_errors(self):
        env_git = make_script(
            self.tmp / "env-git",
            'printf "%s:%s" "$GIT_TERMINAL_PROMPT" "${GIT_ASKPASS-unset}"\n',
        )
        self.assertEqual(
            skills.git(self.tmp, "show", git_bin=str(env_git),
                       env=skills.GIT_NONINTERACTIVE_ENV),
            "0:",
        )
        bad = make_script(self.tmp / "bad-git", "printf '\\377'\n")
        with self.assertRaisesRegex(skills.Error, "not valid text"):
            skills.git(self.tmp, "show", git_bin=str(bad))


def _head(repo):
    result = subprocess.run(
        ["git", "-C", str(repo), "rev-parse", "HEAD"], check=True,
        capture_output=True, text=True,
    )
    return result.stdout.strip()


class FastForwardSafetyTest(unittest.TestCase):
    def make_case(self, name="old.txt"):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        remote = base / "remote"
        remote.mkdir()
        run_git(remote, "init", "-q", "-b", "main")
        (remote / name).write_text("original\n", encoding="utf-8")
        run_git(remote, "add", name)
        run_git(remote, "commit", "-qm", "initial")
        before = _head(remote)
        checkout = base / "checkout"
        run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
        run_git(remote, "rm", "-q", name)
        run_git(remote, "commit", "-qm", "remove")
        after = _head(remote)
        run_git(checkout, "fetch", "-q", "origin")
        return checkout, before, after, base

    def status(self, repo):
        result = subprocess.run(
            ["git", "-C", str(repo), "status", "--porcelain", "--untracked-files=all"],
            check=True, capture_output=True, text=True,
        )
        return result.stdout

    def test_leading_space_ignored_residue_is_detected(self):
        checkout, before, after, _ = self.make_case(" leading.txt")
        (checkout / ".git/info/exclude").write_text("\\ leading.txt\n", encoding="utf-8")
        self.assertIn(" leading.txt", skills._tree_paths(
            checkout, before, git_bin="git", timeout=None, env=None,
        ))
        real_apply = skills._apply_patch

        def leftover_apply(*args, **options):
            real_apply(*args, **options)
            if not options.get("check"):
                (checkout / " leading.txt").write_text("leftover\n", encoding="utf-8")

        with mock.patch.object(skills, "_apply_patch", side_effect=leftover_apply):
            with self.assertRaisesRegex(skills.Error, "incomplete"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual((checkout / " leading.txt").read_text(), "leftover\n")
        self.assertEqual(_head(checkout), after)
        self.assertEqual(self.status(checkout), "")

    def test_path_type_changes_are_complete(self):
        for target_kind in ("directory", "symlink"):
            with self.subTest(target_kind=target_kind):
                tmp = tempfile.TemporaryDirectory()
                self.addCleanup(tmp.cleanup)
                base = Path(tmp.name)
                remote = base / "remote"
                remote.mkdir()
                run_git(remote, "init", "-q", "-b", "main")
                (remote / "a").mkdir()
                (remote / "a/child").write_text("child\n", encoding="utf-8")
                run_git(remote, "add", "-A")
                run_git(remote, "commit", "-qm", "directory")
                before = _head(remote)
                checkout = base / "checkout"
                run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
                if target_kind == "directory":
                    (remote / "a/child").unlink()
                    (remote / "a").rmdir()
                    (remote / "a").write_text("file\n", encoding="utf-8")
                else:
                    (remote / "a/child").unlink()
                    (remote / "a").rmdir()
                    (remote / "target").write_text("file\n", encoding="utf-8")
                    (remote / "a").symlink_to("target")
                run_git(remote, "add", "-A")
                run_git(remote, "commit", "-qm", target_kind)
                after = _head(remote)
                run_git(checkout, "fetch", "-q", "origin")
                skills.fast_forward(checkout, before, after)
                self.assertEqual(_head(checkout), after)
                self.assertEqual(self.status(checkout), "")
                if target_kind == "directory":
                    self.assertEqual((checkout / "a").read_text(), "file\n")
                else:
                    self.assertTrue((checkout / "a").is_symlink())

    def test_file_to_directory_change_is_complete(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        remote = base / "remote"
        remote.mkdir()
        run_git(remote, "init", "-q", "-b", "main")
        (remote / "a").write_text("file\n", encoding="utf-8")
        run_git(remote, "add", "a")
        run_git(remote, "commit", "-qm", "file")
        before = _head(remote)
        checkout = base / "checkout"
        run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
        (remote / "a").unlink()
        (remote / "a").mkdir()
        (remote / "a/child").write_text("child\n", encoding="utf-8")
        run_git(remote, "add", "-A")
        run_git(remote, "commit", "-qm", "directory")
        after = _head(remote)
        run_git(checkout, "fetch", "-q", "origin")
        skills.fast_forward(checkout, before, after)
        self.assertEqual(_head(checkout), after)
        self.assertEqual((checkout / "a/child").read_text(), "child\n")
        self.assertEqual(self.status(checkout), "")

    def test_branch_switch_during_ref_update_does_not_touch_other_branch(self):
        checkout, before, after, _ = self.make_case()
        real_git = skills.git

        def switch_git(target, *args, **options):
            if (Path(target) == checkout and args[:1] == ("update-ref",)
                    and "refs/heads/main" in args):
                subprocess.run(["git", "-C", str(checkout), "switch", "-q", "-c", "topic"],
                               check=True, capture_output=True)
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=switch_git):
            with self.assertRaisesRegex(skills.Error, "repair by hand"):
                skills.fast_forward(checkout, before, after)
        refs = subprocess.run(
            ["git", "-C", str(checkout), "show-ref", "--heads"],
            check=True, capture_output=True, text=True,
        ).stdout
        ref_commits = dict(line.split(" ", 1)[::-1] for line in refs.splitlines())
        self.assertEqual(ref_commits["refs/heads/topic"], before)
        self.assertEqual(ref_commits["refs/heads/main"], after)
        self.assertEqual(self.status(checkout), "")
        self.assertEqual((checkout / "old.txt").read_text(), "original\n")

    def test_locks_block_switch_during_apply(self):
        checkout, before, after, _ = self.make_case()
        real_apply = skills._apply_patch

        def switch_attempt(*args, **options):
            if not options.get("check"):
                result = subprocess.run(
                    ["git", "-C", str(checkout), "switch", "-q", "-c", "topic"],
                    capture_output=True, text=True,
                )
                self.assertNotEqual(result.returncode, 0)
            real_apply(*args, **options)

        with mock.patch.object(skills, "_apply_patch", side_effect=switch_attempt):
            skills.fast_forward(checkout, before, after)
        self.assertEqual(_head(checkout), after)
        self.assertEqual(self.status(checkout), "")

    def test_existing_index_lock_aborts_before_ref_update(self):
        checkout, before, after, _ = self.make_case()
        (checkout / ".git/index.lock").write_text("locked", encoding="utf-8")
        with self.assertRaisesRegex(skills.Error, "another Git operation is running"):
            skills.fast_forward(checkout, before, after)
        main = subprocess.run(
            ["git", "-C", str(checkout), "rev-parse", "refs/heads/main"],
            check=True, capture_output=True, text=True,
        ).stdout.strip()
        self.assertEqual(main, before)
        self.assertEqual((checkout / "old.txt").read_text(), "original\n")

    def test_ignored_nested_repository_conflict_is_refused(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        remote = base / "remote"
        remote.mkdir()
        run_git(remote, "init", "-q", "-b", "main")
        (remote / "f").write_text("first\n", encoding="utf-8")
        run_git(remote, "add", "f")
        run_git(remote, "commit", "-qm", "initial")
        checkout = base / "checkout"
        run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
        nested = checkout / "newdir"
        nested.mkdir()
        run_git(nested, "init", "-q", "-b", "main")
        (nested / "file").write_text("local\n", encoding="utf-8")
        (checkout / ".git/info/exclude").write_text("newdir/\n", encoding="utf-8")
        (remote / "newdir").mkdir()
        (remote / "newdir/file").write_text("upstream\n", encoding="utf-8")
        run_git(remote, "add", "newdir/file")
        run_git(remote, "commit", "-qm", "add nested path")
        with self.assertRaisesRegex(update.Error, "would be overwritten"):
            update.update_pylon_checkout(checkout, str(remote))
        self.assertEqual((nested / "file").read_text(), "local\n")
        self.assertEqual(
            subprocess.run(["git", "-C", str(checkout), "rev-parse", "refs/heads/main"],
                           check=True, capture_output=True, text=True).stdout.strip(),
            subprocess.run(["git", "-C", str(remote), "rev-parse", "HEAD~1"],
                           check=True, capture_output=True, text=True).stdout.strip(),
        )

    def test_local_file_conflicts_refuse_before_ref_update(self):
        for ignored in (False, True):
            with self.subTest(ignored=ignored):
                tmp = tempfile.TemporaryDirectory()
                self.addCleanup(tmp.cleanup)
                base = Path(tmp.name)
                remote = base / "remote"
                remote.mkdir()
                run_git(remote, "init", "-q", "-b", "main")
                (remote / "f").write_text("first\n", encoding="utf-8")
                run_git(remote, "add", "f")
                run_git(remote, "commit", "-qm", "initial")
                before = _head(remote)
                checkout = base / "checkout"
                run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
                if ignored:
                    (checkout / ".git/info/exclude").write_text("new.txt\n", encoding="utf-8")
                (checkout / "new.txt").write_text("local\n", encoding="utf-8")
                (remote / "new.txt").write_text("upstream\n", encoding="utf-8")
                run_git(remote, "add", "-f", "new.txt")
                run_git(remote, "commit", "-qm", "add")
                after = _head(remote)
                run_git(checkout, "fetch", "-q", "origin")
                with self.assertRaisesRegex(skills.Error, "would be overwritten"):
                    skills.fast_forward(checkout, before, after)
                main = subprocess.run(
                    ["git", "-C", str(checkout), "rev-parse", "refs/heads/main"],
                    check=True, capture_output=True, text=True,
                ).stdout.strip()
                self.assertEqual(main, before)
                self.assertEqual((checkout / "new.txt").read_text(), "local\n")

    def test_concurrent_ignored_file_is_not_overwritten_by_apply(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        remote = base / "remote"
        remote.mkdir()
        run_git(remote, "init", "-q", "-b", "main")
        (remote / "f").write_text("first\n", encoding="utf-8")
        run_git(remote, "add", "f")
        run_git(remote, "commit", "-qm", "initial")
        checkout = base / "checkout"
        run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
        (checkout / ".git/info/exclude").write_text("new.txt\n", encoding="utf-8")
        (remote / "new.txt").write_text("upstream\n", encoding="utf-8")
        run_git(remote, "add", "new.txt")
        run_git(remote, "commit", "-qm", "add")
        before = _head(checkout)
        after = _head(remote)
        run_git(checkout, "fetch", "-q", "origin")
        real_apply = skills._apply_patch

        def racing_apply(*args, **options):
            (checkout / "new.txt").write_text("local\n", encoding="utf-8")
            real_apply(*args, **options)

        with mock.patch.object(skills, "_apply_patch", side_effect=racing_apply):
            with self.assertRaisesRegex(skills.Error, "kept the current checkout"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual((checkout / "new.txt").read_text(), "local\n")
        self.assertEqual(_head(checkout), before)

    def test_symlink_ancestor_replacement_is_complete(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        remote = base / "remote"
        remote.mkdir()
        run_git(remote, "init", "-q", "-b", "main")
        (remote / "a").mkdir()
        (remote / "a/x").write_text("x\n", encoding="utf-8")
        run_git(remote, "add", "-A")
        run_git(remote, "commit", "-qm", "nested")
        before = _head(remote)
        checkout = base / "checkout"
        run_git(base, "clone", "-q", "-b", "main", str(remote), str(checkout))
        (remote / "b").mkdir()
        (remote / "a/x").rename(remote / "b/x")
        (remote / "a").rmdir()
        (remote / "a").symlink_to("b")
        run_git(remote, "add", "-A")
        run_git(remote, "commit", "-qm", "move and link")
        after = _head(remote)
        run_git(checkout, "fetch", "-q", "origin")
        skills.fast_forward(checkout, before, after)
        self.assertEqual(_head(checkout), after)
        self.assertEqual((checkout / "b/x").read_text(), "x\n")
        self.assertTrue((checkout / "a").is_symlink())
        self.assertEqual(self.status(checkout), "")

    def test_sigterm_is_deferred_during_apply(self):
        checkout, before, after, _ = self.make_case()
        real_apply = skills._apply_patch
        seen = []

        def check_mask(*args, **options):
            old = signal.pthread_sigmask(signal.SIG_BLOCK, set())
            seen.append(signal.SIGTERM in old and signal.SIGINT in old)
            real_apply(*args, **options)

        with mock.patch.object(skills, "_apply_patch", side_effect=check_mask):
            skills.fast_forward(checkout, before, after)
        self.assertEqual(seen, [True, True])

    def test_failed_index_replace_cleans_temp_index_and_locks(self):
        checkout, before, after, _ = self.make_case()
        with mock.patch.object(skills.os, "replace",
                               side_effect=OSError("simulated replace failure")):
            with self.assertRaisesRegex(skills.Error, "replace failure"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual(list((checkout / ".git").glob(".pylon-index-*")), [])
        self.assertFalse((checkout / ".git/index.lock").exists())
        self.assertFalse((checkout / ".git/HEAD.lock").exists())

    def test_cleanup_errors_included_with_non_error_failure(self):
        def leave_lock(entry):
            return f"{entry[0]}: simulated cleanup failure"

        checkout, before, after, _ = self.make_case()
        with mock.patch.object(skills, "_apply_patch",
                               side_effect=RuntimeError("boom")), \
                mock.patch.object(skills, "_cleanup_lock_file", side_effect=leave_lock):
            with self.assertRaisesRegex(skills.Error,
                                        "boom.*cleanup failed.*simulated cleanup failure"):
                skills.fast_forward(checkout, before, after)
        checkout, before, after, _ = self.make_case()
        with mock.patch.object(skills, "_apply_patch",
                               side_effect=KeyboardInterrupt), \
                mock.patch.object(skills, "_cleanup_lock_file", side_effect=leave_lock):
            with self.assertRaises(KeyboardInterrupt) as interrupted:
                skills.fast_forward(checkout, before, after)
        self.assertTrue(any("simulated cleanup failure" in note
                            for note in getattr(interrupted.exception, "__notes__", ())))

    def test_temp_ref_cleanup_and_failure_reporting(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        with skills.fetched_main(checkout, str(remote)) as fetched:
            self.assertEqual(fetched, after)
        refs = subprocess.run(
            ["git", "-C", str(checkout), "for-each-ref", "refs/pylon-update"],
            check=True, capture_output=True, text=True,
        ).stdout
        self.assertEqual(refs, "")
        with self.assertRaisesRegex(RuntimeError, "inner failure"):
            with skills.fetched_main(checkout, str(remote)):
                raise RuntimeError("inner failure")
        refs = subprocess.run(
            ["git", "-C", str(checkout), "for-each-ref", "refs/pylon-update"],
            check=True, capture_output=True, text=True,
        ).stdout
        self.assertEqual(refs, "")
        real_git = skills.git

        def fail_delete(target, *args, **options):
            if args[:1] == ("update-ref",) and "-d" in args:
                raise skills.Error("delete refused")
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=fail_delete):
            with self.assertRaisesRegex(skills.Error,
                                        "failed to delete temporary fetch ref.*delete refused"):
                with skills.fetched_main(checkout, str(remote)):
                    pass
            with self.assertRaisesRegex(
                skills.Error, "inner failure.*cleanup failed.*delete refused",
            ) as caught:
                with skills.fetched_main(checkout, str(remote)):
                    raise RuntimeError("inner failure")
            self.assertIsInstance(caught.exception.__cause__, RuntimeError)
            with self.assertRaises(KeyboardInterrupt) as interrupted:
                with skills.fetched_main(checkout, str(remote)):
                    raise KeyboardInterrupt
            self.assertTrue(any("delete refused" in note
                                for note in getattr(interrupted.exception, "__notes__", ())))

    def test_interrupted_fetch_reports_temporary_ref(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        real_git = skills.git

        def fail_after_fetch(target, *args, **options):
            result = real_git(target, *args, **options)
            if args[:1] == ("fetch",):
                raise skills.Error("fetch interrupted")
            return result

        with mock.patch.object(skills, "git", side_effect=fail_after_fetch):
            with self.assertRaisesRegex(skills.Error,
                                        "fetch interrupted.*refs/pylon-update") as caught:
                with skills.fetched_main(checkout, str(remote)):
                    pass
        self.assertIn("may remain", str(caught.exception))
        refs = subprocess.run(
            ["git", "-C", str(checkout), "for-each-ref", "--format=%(refname)",
             "refs/pylon-update"],
            check=True, capture_output=True, text=True,
        ).stdout.splitlines()
        self.assertEqual(len(refs), 1)

    def test_fetch_error_without_ref_does_not_report_residue(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        with mock.patch.object(skills, "git",
                               side_effect=skills.Error("authentication failed")):
            with self.assertRaisesRegex(skills.Error, "authentication failed") as caught:
                with skills.fetched_main(checkout, str(remote)):
                    pass
        self.assertNotIn("refs/pylon-update", str(caught.exception))

    def test_cleanup_interrupt_reports_temporary_ref(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        real_git = skills.git

        def interrupt_delete(target, *args, **options):
            if args[:1] == ("update-ref",) and "-d" in args:
                raise KeyboardInterrupt
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=interrupt_delete):
            with self.assertRaises(KeyboardInterrupt) as interrupted:
                with skills.fetched_main(checkout, str(remote)):
                    pass
        self.assertTrue(any("refs/pylon-update" in note
                            for note in getattr(interrupted.exception, "__notes__", ())))

    def test_unverified_temp_ref_is_left_for_inspection(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        real_git = skills.git

        def fail_rev_parse(target, *args, **options):
            if args[:1] == ("rev-parse",) and args[1].startswith("refs/pylon-update/"):
                raise skills.Error("rev-parse failed")
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=fail_rev_parse):
            with self.assertRaisesRegex(skills.Error,
                                        "rev-parse failed.*left for inspection"):
                with skills.fetched_main(checkout, str(remote)):
                    pass
        refs = subprocess.run(
            ["git", "-C", str(checkout), "for-each-ref", "--format=%(refname)",
             "refs/pylon-update"],
            check=True, capture_output=True, text=True,
        ).stdout.splitlines()
        self.assertEqual(len(refs), 1)

    def test_symbolic_temp_ref_is_not_deleted_through(self):
        checkout, before, after, base = self.make_case()
        remote = base / "remote"
        with self.assertRaisesRegex(skills.Error, "became a symbolic ref"):
            with skills.fetched_main(checkout, str(remote)):
                refs = subprocess.run(
                    ["git", "-C", str(checkout), "for-each-ref", "--format=%(refname)",
                     "refs/pylon-update"],
                    check=True, capture_output=True, text=True,
                ).stdout.splitlines()
                self.assertEqual(len(refs), 1)
                run_git(checkout, "symbolic-ref", refs[0], "refs/heads/main")
        self.assertEqual(
            subprocess.run(["git", "-C", str(checkout), "rev-parse", "--verify",
                            "refs/heads/main"], check=True, capture_output=True, text=True,
            ).stdout.strip(),
            before,
        )

    def test_index_tree_mismatch_cleans_temp_index_and_locks(self):
        checkout, before, after, _ = self.make_case()
        real_git = skills.git

        def bad_tree(target, *args, **options):
            if args[:2] == ("rev-parse", f"{after}^{{tree}}"):
                return "0" * 40
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=bad_tree):
            with self.assertRaisesRegex(skills.Error, "index tree does not match"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual(list((checkout / ".git").glob(".pylon-index-*")), [])
        self.assertFalse((checkout / ".git/index.lock").exists())
        self.assertFalse((checkout / ".git/HEAD.lock").exists())

    def test_failed_index_verification_cleans_temp_index_and_locks(self):
        checkout, before, after, _ = self.make_case()
        real_git = skills.git

        def fail_write_tree(target, *args, **options):
            if args[:1] == ("write-tree",):
                raise skills.Error("simulated write-tree failure")
            return real_git(target, *args, **options)

        with mock.patch.object(skills, "git", side_effect=fail_write_tree):
            with self.assertRaisesRegex(skills.Error, "write-tree failure"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual(list((checkout / ".git").glob(".pylon-index-*")), [])
        self.assertFalse((checkout / ".git/index.lock").exists())
        self.assertFalse((checkout / ".git/HEAD.lock").exists())

    def test_failed_delete_reports_incomplete_update(self):
        checkout, before, after, _ = self.make_case()
        real_apply = skills._apply_patch

        def leftover_apply(*args, **options):
            real_apply(*args, **options)
            if not options.get("check"):
                (checkout / "old.txt").write_text("leftover\n", encoding="utf-8")

        with mock.patch.object(skills, "_apply_patch", side_effect=leftover_apply):
            with self.assertRaisesRegex(skills.Error, "incomplete"):
                skills.fast_forward(checkout, before, after)
        self.assertEqual(_head(checkout), after)
        self.assertEqual((checkout / "old.txt").read_text(), "leftover\n")


class AppPolicyUpdateTest(unittest.TestCase):
    remote = "https://github.com/human/policies.git"

    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.enterContext(mock.patch.dict(os.environ, {
            "PATH": f"{self.root}:{os.environ['PATH']}", "HOME": str(self.root),
            "XDG_CONFIG_HOME": str(self.root / "config"), "GH_TOKEN": "personal",
            "GITHUB_TOKEN": "personal", "DBUS_SESSION_BUS_ADDRESS": "desktop",
            "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull,
        }, clear=True))
        self.config = self.root / "config/pylon/host.toml"
        self.config.parent.mkdir(parents=True)
        self.config.write_text('[github_app]\napp_id = 42\nprivate_key = "~/app.pem"\n')
        self.origin = self.root / "origin"
        self.origin.mkdir()
        run_git(self.origin, "init", "-q", "-b", "main")
        self.skill = self.origin / "skills/example/SKILL.md"
        self.skill.parent.mkdir(parents=True)
        self.link = self.root / "tools/example/SKILL.md"
        self.checkout = self.root / "policies/agent-policy"
        self.enterContext(mock.patch.multiple(
            skills, CHECKOUTS=self.checkout.parent, SOURCES={"agent-policy": self.remote},
            TOOL_DIRS=[self.root / "tools"], GLOBAL_FILES=[], HOOK_DIR=self.root / "tools",
            CLAUDE_SETTINGS=self.root / "settings.json", BACKUPS=self.root / "backup",
        ))
        self.api = self.enterContext(mock.patch.object(update, "GitHubAPI")).return_value
        self.api.side_effect = self.github
        self.enterContext(mock.patch.object(update.AppSigner, "jwt", return_value="app"))
        self.enterContext(mock.patch.object(skills, "run_process", self.git))
        self.issued = []
        self.downloads = []
        self.homes = []
        self.commit("first")

    def github(self, method, path, jwt, body=None):
        self.assertEqual(jwt, "app")
        if method == "GET":
            self.assertEqual(path, "/repos/human/policies/installation")
            return {"id": 7, "app_id": 42, "account": {"login": "human"}}
        self.assertEqual((method, path), ("POST", "/app/installations/7/access_tokens"))
        self.assertEqual(body, {"repositories": ["policies"], "permissions": {"contents": "read"}})
        self.issued.append(f"synthetic-{len(self.issued)}")
        return {"token": self.issued[-1], "repository_selection": "selected",
                "permissions": body["permissions"], "repositories": [{"full_name": "human/policies"}],
                "expires_at": datetime.fromtimestamp(time.time() + 3600, timezone.utc).isoformat()}

    def commit(self, text, actor="User"):
        before = _head(self.origin) if self.skill.exists() else "0" * 40
        self.skill.write_text(text)
        run_git(self.origin, "add", ".")
        run_git(self.origin, "commit", "-qm", text)
        self.activity(before, _head(self.origin), actor)

    def activity(self, before, after, actor):
        event = {"id": 1, "ref": "refs/heads/main", "before": before, "after": after,
                 "activity_type": "push", "actor": {"type": actor, "login": "human"}}
        make_script(self.root / "gh", f"""
case "$GH_TOKEN" in synthetic-*) ;; *) exit 1 ;; esac
test -z "$GITHUB_TOKEN$DBUS_SESSION_BUS_ADDRESS" && test "$GH_CONFIG_DIR" = "$HOME" || exit 1
case "$1" in
    auth) printf 'username=fixture\\npassword=%s\\n' "$GH_TOKEN" ;;
    api) echo '{json.dumps([[event]])}' ;;
esac
""")

    def git(self, argv, **kwargs):
        env = kwargs["env"]
        if argv[3] in ("clone", "fetch"):
            self.assertEqual(env["GH_TOKEN"], self.issued[-1])
            self.assertNotIn(env["GH_TOKEN"], " ".join(argv))
            self.assertNotIn("GITHUB_TOKEN", env)
            self.assertNotIn("DBUS_SESSION_BUS_ADDRESS", env)
            self.homes.append(Path(env["HOME"]))
            self.assertNotEqual(self.homes[-1], self.root)
            self.downloads.append(argv[3])
            # Exercise Git's actual helper selection, then use local Git objects.
            result = pylon_process.run_process(
                ["git", "credential", "fill"], env=env, text=True,
                input="protocol=https\nhost=github.com\n\n", timeout=5)
            self.assertIn("password=" + self.issued[-1], result.stdout)
            argv = [*argv[:3], "-c", f"url.{self.origin}.insteadOf={self.remote}", *argv[3:]]
        else:
            self.assertNotIn(env.get("GH_TOKEN"), self.issued)
        return pylon_process.run_process(argv, **kwargs)

    def test_public_then_zero_sources_without_app_retire_only_managed_links(self):
        self.config.write_text(f'[policy.sources.public]\nrole = "skills"\nremote = "{self.remote}"\n')
        self.enterContext(mock.patch.object(
            update, "update_pylon_checkout", return_value={"changed": False, "after": "a" * 40},
        ))
        pref = self.root / "prefs"
        pref.symlink_to(self.checkout / "preferences.md")
        foreign = self.root / "foreign"
        foreign.symlink_to(self.root / ".agents/preferences.md")
        self.enterContext(mock.patch.object(skills, "GLOBAL_FILES", [pref, foreign]))
        self.link.parent.parent.mkdir()
        old = self.link.parent.parent / "old"
        old.symlink_to(self.checkout / "skills/old")
        own = self.link.parent.parent / "mine"
        own.mkdir()
        other = self.link.parent.parent / "other"
        other.symlink_to(self.root / "custom/skills/other")
        downloads = []

        def public_git(argv, **kwargs):
            if argv[3] in ("clone", "fetch"):
                env = kwargs["env"]
                downloads.append(argv[3])
                self.assertNotEqual(env["HOME"], str(self.root))
                self.assertFalse(set(env) & {"GH_TOKEN", "GITHUB_TOKEN", "DBUS_SESSION_BUS_ADDRESS"})
                self.assertEqual(env["GIT_CONFIG_NOSYSTEM"], "1")
                self.assertEqual(env["GIT_CONFIG_GLOBAL"], os.devnull)
                self.assertEqual(env["GIT_TERMINAL_PROMPT"], "0")
                self.assertEqual(env["HTTPS_PROXY"], "http://proxy.invalid")
                self.assertEqual(env["SSL_CERT_FILE"], "/test/cert")
                config = {env[f"GIT_CONFIG_KEY_{i}"]: env[f"GIT_CONFIG_VALUE_{i}"]
                          for i in range(int(env["GIT_CONFIG_COUNT"]))}
                self.assertEqual(config["credential.helper"], "")
                self.assertEqual(config["core.hooksPath"], os.devnull)
                self.assertEqual(config[f"http.{self.remote}.extraHeader"], "")
                argv = [*argv[:3], "-c", f"url.{self.origin}.insteadOf={self.remote}", *argv[3:]]
            return pylon_process.run_process(argv, **kwargs)

        os.environ.update(HTTPS_PROXY="http://proxy.invalid", SSL_CERT_FILE="/test/cert")
        self.enterContext(mock.patch.object(skills, "run_process", public_git))
        approval = self.enterContext(mock.patch.object(update.source_approval, "check"))
        report = update.update_once()
        self.assertEqual(report["problems"], [])
        approval.assert_called_once_with(self.remote, "0" * 40, _head(self.origin), anonymous=True)
        self.assertIn("public: updated", update.report_lines(report)[0][0])
        self.assertEqual(report["agent_policy"]["after"], _head(self.origin))
        self.assertFalse(old.is_symlink())
        self.assertFalse(pref.is_symlink())
        self.assertEqual(self.link.read_text(), "first")
        self.assertFalse(update.update_once()["agent_policy"]["changed"])
        self.config.write_text("[policy]\nsources = {}\n")
        report = update.update_once()
        self.assertEqual(report["problems"], [])
        self.assertTrue(report["agent_policy"]["sources_ok"])
        self.assertEqual(report["agent_policy"]["sources"], {})
        self.assertIn("agent-policy: no Git sources configured",
                      update.report_lines(report, include_unchanged=True)[0])
        self.assertFalse(self.link.parent.is_symlink())
        self.assertTrue(own.is_dir())
        self.assertTrue(other.is_symlink())
        self.assertTrue(foreign.is_symlink())
        self.assertEqual(downloads, ["clone", "fetch"])
        self.api.assert_not_called()

    def test_mixed_auth_and_reports_cover_each_source(self):
        tools = "https://github.com/example/tools.git"
        self.config.write_text(self.config.read_text() +
                               f'[policy.sources.base]\nrole = "policy"\nremote = "{self.remote}"\n'
                               f'[policy.sources.extra]\nrole = "skills"\nremote = "{tools}"\n')
        self.enterContext(mock.patch.object(
            update, "update_pylon_checkout", return_value={"changed": False, "after": "a" * 40},
        ))
        self.enterContext(mock.patch.object(update, "_head", side_effect=["a" * 40, "b" * 40, "a" * 40, "c" * 40]))
        self.enterContext(mock.patch.object(skills, "verify_checkout_identity"))
        self.enterContext(mock.patch.object(skills, "require_clean_main"))
        self.enterContext(mock.patch.object(skills, "require_full_checkout"))
        with mock.patch.object(skills, "update_checkout", side_effect=["a" * 40, "c" * 40]) as checkout:
            report = update.update_once()
        self.assertEqual(report["problems"], [])
        self.assertEqual(len(self.issued), 1)
        self.assertIn("network_env", checkout.call_args_list[0].kwargs)
        self.assertNotIn("network_env", checkout.call_args_list[1].kwargs)
        self.assertTrue(report["agent_policy"]["changed"])
        self.assertEqual(update.report_lines(report)[0], ["extra: updated bbbbbbb..ccccccc"])

    def test_invalid_local_policy_stops_updates_even_without_git_sources(self):
        self.config.write_text("[policy]\nsources = {}\n")
        local = self.config.parent / "boxes"
        local.mkdir()
        (local / "dev.toml").write_text("version = false")
        for automatic in (True, False):
            _, problems, ok = update.update_agent_policy(require_app=automatic)
            self.assertFalse(ok)
            self.assertIn("host-local", problems[0])
            self.assertIn("version", problems[0])
        self.config.write_text('[policy.sources.bad]\nrole = "skills"\nremote = "invalid-url"\n')
        _, problems, ok = update.update_agent_policy(require_app=True)
        self.assertFalse(ok)
        self.assertIn("[policy]", problems[0])
        self.assertNotIn("invalid-url", problems[0])

    def test_clone_fetch_approval_and_renewal(self):
        self.assertEqual(update.update_agent_policy(), ([], [], True))
        self.assertEqual(self.link.read_text(), "first")
        self.commit("second")
        with mock.patch.object(update, "update_pylon_checkout", return_value={"changed": False}):
            report = update.update_once()
        self.assertEqual(report["problems"], [])
        self.assertTrue(report["agent_policy"]["changed"])
        self.assertEqual(self.link.read_text(), "second")
        self.assertEqual(self.downloads, ["clone", "fetch"])
        self.assertEqual(len(self.issued), 2)
        self.assertEqual(self.api.revoke.call_args_list, [mock.call(t) for t in self.issued])
        self.assertTrue(all(not path.exists() for path in self.homes))
        self.assertEqual(os.environ["GH_TOKEN"], "personal")
        self.assertNotIn("synthetic-", (self.checkout / ".git/config").read_text())

    def test_global_rewrite_cannot_disguise_a_stale_mirror(self):
        self.assertEqual(update.update_agent_policy(), ([], [], True))
        mirror = (self.root / "mirror").as_uri()
        run_git(self.checkout, "remote", "set-url", "origin", mirror)
        config = self.root / "gitconfig"
        run_git(self.root, "config", "--file", str(config), f"url.{self.remote}.insteadOf", mirror)
        os.environ["GIT_CONFIG_GLOBAL"] = str(config)
        self.assertEqual(skills.git(self.checkout, "remote", "get-url", "origin"), self.remote)
        self.commit("revocation")
        _, errors, accepted = update.update_agent_policy(require_app=True)
        self.assertFalse(accepted)
        self.assertIn("origin differs", errors[0])
        self.assertEqual(self.downloads, ["clone"])
        self.assertEqual(self.link.read_text(), "first")
        self.api.revoke.assert_called_with(self.issued[-1])

    def test_preserves_network_settings_but_resets_local_http_authorization(self):
        run_git(self.origin, "config", "http.https://github.com/.extraHeader", "X-Test: stale")
        run_git(self.origin, "config", f"http.{self.remote}.extraHeader", "X-Test: specific")
        query = ["git", "config", "--get-urlmatch", "http.extraHeader", self.remote]
        self.assertTrue(subprocess.check_output(query, cwd=self.origin).strip())
        settings = {"HTTPS_PROXY": "http://proxy.invalid", "no_proxy": "example.invalid",
                    "ALL_PROXY": "http://proxy.invalid", "SSL_CERT_FILE": "/test/cert"}
        os.environ.update(settings)
        app = update.read_host_config(self.config, self.root).github_app
        with update._policy_auth(app, [], self.remote) as env:
            self.assertEqual({key: env[key] for key in settings}, settings)
            self.assertEqual(subprocess.check_output(query, cwd=self.origin, env=env).strip(), b"")

    def test_unexpected_write_grant_is_revoked_and_never_used(self):
        def overbroad(*args):
            result = self.github(*args)
            if args[0] == "POST":
                result["permissions"] = {"contents": "write"}
            return result
        self.api.side_effect = overbroad
        _, errors, accepted = update.update_agent_policy(require_app=True)
        self.assertFalse(accepted)
        self.assertIn("invalid_installation_token", errors[0])
        self.assertNotIn(self.issued[0], str(errors))
        self.api.revoke.assert_called_once_with(self.issued[0])
        self.api.revoke.side_effect = update.CredentialError("github_api_503")
        _, errors, accepted = update.update_agent_policy(require_app=True)
        self.assertFalse(accepted)
        self.assertIn("revocation_unconfirmed", errors[0])
        self.assertNotIn(self.issued[-1], str(errors))
        self.assertEqual(self.downloads, [])

    def test_invalid_config_reports_schema_without_echoing_values(self):
        self.config.write_text('[github_app]\napp_id = "sensitive"\n')
        _, errors, accepted = update.update_agent_policy(require_app=True)
        self.assertFalse(accepted)
        self.assertIn("app_id", errors[0])
        self.assertNotIn("sensitive", errors[0])
        self.api.assert_not_called()

    def test_rejection_keeps_baseline_and_revokes(self):
        self.assertEqual(update.update_agent_policy(), ([], [], True))
        before = _head(self.checkout)
        self.commit("other", actor="Bot")
        _, errors, accepted = update.update_agent_policy(require_app=True)
        self.assertFalse(accepted)
        self.assertIn("other than the source owner", errors[0])
        self.assertEqual(_head(self.checkout), before)
        self.assertEqual(self.link.read_text(), "first")
        self.api.revoke.assert_called_with(self.issued[-1])

    def test_service_retries_with_a_fresh_token_without_desktop_login(self):
        for key in ("DBUS_SESSION_BUS_ADDRESS", "GH_TOKEN", "GITHUB_TOKEN"):
            del os.environ[key]
        self.api.side_effect = update.CredentialError("github_api_403")
        with mock.patch.object(update, "update_pylon_checkout", return_value={"changed": False}):
            report = update.run_cycle()
            self.assertFalse(report["agent_policy"]["sources_ok"])
            self.assertFalse(self.checkout.exists())
            self.api.side_effect = self.github
            self.assertEqual(update.run_cycle()["problems"], [])
            make_script(self.root / "gh", 'test "$1" = auth || exit 1\n'
                        "printf 'username=fixture\\npassword=%s\\n' \"$GH_TOKEN\"\n")
            report = update.run_cycle()
        self.assertEqual(report["problems"], [])
        self.assertFalse(report["agent_policy"]["changed"])
        self.assertEqual(len(self.issued), 2)
        self.assertEqual(self.api.revoke.call_args_list, [mock.call(t) for t in self.issued])

    def test_no_personal_fallback_on_failure_or_missing_service_config(self):
        with mock.patch.object(skills, "update_checkout") as checkout:
            self.api.side_effect = update.CredentialError("github_api_403")
            for automatic in [False, True]:
                _, errors, accepted = update.update_agent_policy(require_app=automatic)
                self.assertFalse(accepted)
                self.assertIn("github_api_403", errors[0])
            self.config.unlink()
            _, errors, accepted = update.update_agent_policy(require_app=True)
            self.assertFalse(accepted)
            self.assertIn("[github_app]", errors[0])
            checkout.assert_not_called()
            checkout.side_effect = skills.Error("manual")
            self.assertEqual(update.update_agent_policy(), ([], ["manual"], False))
            self.assertNotIn("network_env", checkout.call_args.kwargs)

    def test_network_error_redacted_and_revocation_failure_reported(self):
        with mock.patch.object(skills, "run_process", return_value=subprocess.CompletedProcess(
                [], 1, "", "synthetic-sensitive-error")):
            _, errors, accepted = update.update_agent_policy()
        self.assertFalse(accepted)
        self.assertIn("clone failed", errors[0])
        self.assertNotIn("synthetic", str(errors))
        self.api.revoke.assert_called_once_with(self.issued[0])
        self.api.revoke.side_effect = update.CredentialError("github_api_503")
        _, errors, accepted = update.update_agent_policy()
        self.assertTrue(accepted)
        self.assertIn("revocation unconfirmed", errors[0])
        self.assertNotIn("synthetic", str(errors))
        self.assertEqual(self.link.read_text(), "first")


class UpdateCycleTest(unittest.TestCase):
    def test_box_local_overrides_are_reported_as_success(self):
        paths = [f"{root}/skills/demo" for root in (".qoder", ".agents", ".claude")]
        paths.extend([".gemini/config/hooks.json", ".qoder/skills/partial", ".agents/skills/partial"])
        results = [
            {"name": "dev", "status": "synced", "overrides": paths},
            {"name": "other", "status": "synced", "overrides": []},
            {"name": "busy", "status": "failed", "error": "locked"},
        ]
        with mock.patch.object(update.box, "sync_policy", return_value=results):
            messages, problems = update.sync_box_policy_links(mock.sentinel.layout)
        self.assertEqual(messages, [
            "dev: policy links synced (box-local overrides: demo, partial (.agents, .qoder), "
            ".gemini/config/hooks.json)",
            "other: policy links synced",
        ])
        self.assertEqual(problems, ["busy: policy link sync failed: locked"])

    def report(self, *, pylon=None, policy=None, messages=None, problems=None):
        return {
            "pylon": pylon,
            "agent_policy": policy or {
                "before": "a" * 40, "after": "a" * 40, "changed": False, "sources_ok": True,
            },
            "messages": messages or [],
            "problems": problems or [],
        }

    def test_once_attempts_both_updates_after_pylon_failure(self):
        policy_report = (
            ["dev: policy links synced"],
            ["box sync-policy failed: busy"],
            True,
        )
        with mock.patch.object(update, "update_pylon_checkout",
                               side_effect=update.Error("not on main")), \
                mock.patch.object(update, "update_agent_policy",
                                  return_value=policy_report) as policy, \
                mock.patch.object(update, "_head", side_effect=["a" * 40, "b" * 40]):
            report = update.update_once(pylon_checkout=Path("/missing"))
        policy.assert_called_once_with(sanitize=True, require_app=True)
        self.assertEqual(report["pylon"], {"error": "not on main"})
        self.assertEqual(report["agent_policy"]["changed"], True)
        self.assertEqual(report["messages"], ["dev: policy links synced"])
        self.assertEqual(report["problems"], [
            "pylon: not on main",
            "agent-policy: box sync-policy failed: busy",
        ])

    def test_report_lines(self):
        pylon_changed = self.report(
            pylon={"before": "a" * 40, "after": "b" * 40, "changed": True},
            policy={"before": "c" * 40, "after": "d" * 40, "changed": True, "sources_ok": True},
            messages=["dev: policy links synced"],
        )
        lines, problems = update.report_lines(pylon_changed, include_unchanged=False)
        self.assertEqual(lines, [
            "pylon: updated aaaaaaa..bbbbbbb",
            "agent-policy: updated ccccccc..ddddddd",
            "dev: policy links synced",
        ])
        self.assertEqual(problems, [])

        unchanged = self.report(
            pylon={"before": "a" * 40, "after": "a" * 40, "changed": False},
        )
        self.assertEqual(update.report_lines(unchanged), ([], []))
        self.assertEqual(update.report_lines(unchanged, include_unchanged=True), ([
            "pylon: up to date (aaaaaaa)",
            "agent-policy: up to date (aaaaaaa)",
        ], []))

        failed = self.report(
            pylon={"error": "dirty"},
            policy={"before": None, "after": None, "changed": False, "sources_ok": False},
            problems=["pylon: dirty", "agent-policy: API unavailable"],
        )
        lines, problems = update.report_lines(failed, include_unchanged=True)
        self.assertEqual(lines, [])
        self.assertEqual(problems, ["pylon: dirty", "agent-policy: API unavailable"])
        partial = self.report(
            policy={"before": "a" * 40, "after": "b" * 40, "changed": True,
                    "sources_ok": False},
        )
        self.assertEqual(update.report_lines(partial, include_unchanged=False), ([], []))

    def test_daemon_uses_fixed_start_schedule_and_logs(self):
        class Stop(Exception):
            pass

        clock = [0.0]
        sleeps = []
        calls = []
        reports = [self.report(), self.report(
            pylon={"before": "a" * 40, "after": "b" * 40, "changed": True},
        )]

        def cycle(**kwargs):
            calls.append(kwargs)
            clock[0] += 45
            return reports[len(calls) - 1]

        def sleep(seconds):
            sleeps.append(seconds)
            clock[0] += seconds
            if len(sleeps) == 2:
                raise Stop

        with mock.patch.object(update, "_log") as log:
            with self.assertRaises(Stop):
                update.run_daemon(300, pylon_checkout=Path("/checkout"), sleep=sleep,
                                  monotonic=lambda: clock[0], cycle=cycle)
        self.assertEqual(calls, [
            {"pylon_checkout": Path("/checkout"), "pylon_remote": update.PYLON_REMOTE},
        ] * 2)
        self.assertEqual(sleeps, [255, 255])
        self.assertEqual(log.call_args_list[0], mock.call([], []))
        self.assertEqual(log.call_args_list[1], mock.call(
            ["pylon: updated aaaaaaa..bbbbbbb"], [],
        ))

    def test_daemon_skips_missed_cycles_and_releases_lock_while_sleeping(self):
        class Stop(Exception):
            pass

        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        lock_path = Path(tmp.name) / "state/pylon/auto-update.lock"
        clock = [0.0]
        sleeps = []
        reports = [self.report()]

        def cycle(**kwargs):
            clock[0] += 700
            return reports[0]

        with mock.patch.object(update, "update_once", return_value=reports[0]):
            def sleep(seconds):
                sleeps.append(seconds)
                # The cycle lock must not be held during sleep.
                with update.update_lock(lock_path):
                    pass
                clock[0] += seconds
                raise Stop
            with mock.patch.object(update, "_log"):
                with self.assertRaises(Stop):
                    update.run_daemon(300, sleep=sleep, monotonic=lambda: clock[0],
                                      cycle=cycle, cycle_lock_path=lock_path)
        self.assertEqual(sleeps, [200])

    def test_daemon_releases_cycle_lock_with_default_cycle(self):
        class Stop(Exception):
            pass

        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        lock_path = Path(tmp.name) / "state/pylon/auto-update.lock"
        report = self.report()
        released = []

        def sleep(seconds):
            with update.update_lock(lock_path):
                released.append(True)
            raise Stop

        with mock.patch.object(update, "update_once", return_value=report), \
                mock.patch.object(update, "_log"):
            with self.assertRaises(Stop):
                update.run_daemon(300, sleep=sleep, cycle_lock_path=lock_path)
        self.assertEqual(released, [True])

    def test_daemon_logs_cycle_error_and_continues(self):
        class Stop(Exception):
            pass

        for error in (update.Error("another auto-update is already running"),
                      ValueError("unexpected")):
            with self.subTest(error=type(error).__name__):
                clock = [0.0]
                sleeps = []
                calls = []

                def cycle(**kwargs):
                    calls.append(1)
                    if len(calls) == 1:
                        raise error
                    return self.report()

                def sleep(seconds):
                    sleeps.append(seconds)
                    clock[0] += seconds
                    if len(sleeps) == 2:
                        raise Stop

                with mock.patch.object(update, "_log") as log:
                    with self.assertRaises(Stop):
                        update.run_daemon(300, sleep=sleep, monotonic=lambda: clock[0],
                                          cycle=cycle)
                self.assertEqual(len(calls), 2)
                self.assertEqual(sleeps, [300, 300])
                first = log.call_args_list[0].args
                self.assertEqual(first[0], [])
                self.assertIn("auto-update cycle failed", first[1][0])
                self.assertIn(str(error), first[1][0])

    def test_daemon_rejects_bad_interval(self):
        for interval in (0, -1, float("nan"), float("inf"), True, "300"):
            with self.subTest(interval=interval), self.assertRaisesRegex(update.Error, "interval"):
                update.run_daemon(interval, sleep=lambda _: self.fail("slept"))


class SanitizedLogTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.enterContext(mock.patch.dict(os.environ, {
            "HOME": str(self.tmp / "home"),
            "XDG_CONFIG_HOME": str(self.tmp / "config"),
            "XDG_STATE_HOME": str(self.tmp / "state"),
        }))
        self.enterContext(mock.patch.multiple(
            skills,
            CHECKOUTS=self.tmp / "policies",
            SOURCES={"agent-policy": "https://example.invalid/agent-policy.git"},
            POLICY="agent-policy",
            TOOL_DIRS=[self.tmp / "agents/skills"],
            GLOBAL_FILES=[],
            HOOK_DIR=self.tmp / "agents/skills",
            CLAUDE_SETTINGS=self.tmp / "settings.json",
            BACKUPS=self.tmp / "state/settings-backup",
        ))
        (self.tmp / "policies/agent-policy").mkdir(parents=True)
        (self.tmp / "agents/skills").mkdir(parents=True)
        (self.tmp / "settings.json").write_text(json.dumps({"hooks": {
            "SessionStart": [{"hooks": [
                {"type": "command", "command": "echo SECRET-LOCAL-HOOK"},
                {"type": "command", "command": "~/.agents/skills/gone/hook.py"},
            ]}],
        }}), encoding="utf-8")
        self.enterContext(mock.patch.object(
            skills, "update_sources", return_value={"agent-policy": "a" * 40},
        ))
        self.enterContext(mock.patch.object(skills, "require_standalone_checkout"))
        self.enterContext(mock.patch.object(skills, "require_clean_main"))
        self.enterContext(mock.patch.object(skills, "require_full_checkout"))

        def fake_git(checkout, *args, **kwargs):
            if args == ("rev-parse", "--show-toplevel"):
                return str(checkout)
            if args[:1] == ("remote",):
                return skills.SOURCES[skills.POLICY]
            if args == ("branch", "--show-current"):
                return "main"
            if args == ("rev-parse", "HEAD"):
                return "a" * 40
            raise AssertionError(args)

        self.enterContext(mock.patch.object(skills, "git", side_effect=fake_git))
        self.enterContext(mock.patch.object(skills, "link_skills", return_value=[]))
        self.enterContext(mock.patch.object(skills, "link_preferences", return_value=[]))
        self.enterContext(mock.patch.object(skills, "skill_hooks", return_value=({}, [])))
        self.enterContext(mock.patch.object(skills, "write_settings",
                                            side_effect=PermissionError("read-only")))

    def test_daemon_sanitizes_hook_configuration_from_errors(self):
        messages, problems, sources_ok = update.update_agent_policy(sanitize=True)
        self.assertTrue(sources_ok)
        self.assertEqual(messages, [])
        self.assertEqual(len(problems), 1)
        self.assertIn("cannot write", problems[0])
        self.assertNotIn("SECRET-LOCAL-HOOK", "\n".join(problems))

        messages, problems, sources_ok = update.update_agent_policy(sanitize=False)
        self.assertTrue(sources_ok)
        self.assertIn("SECRET-LOCAL-HOOK", "\n".join(problems))

    def test_host_changes_hold_the_shared_install_lock(self):
        lock = skills.BACKUPS.parent / "skills-install.lock"
        entered = []

        def link_skills(*args):
            with lock.open("a") as other:
                with self.assertRaises(BlockingIOError):
                    fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
            source_lock = skills.CHECKOUTS / ".update.lock"
            with source_lock.open("a") as other:
                with self.assertRaises(BlockingIOError):
                    fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
            entered.append(True)
            return []

        with mock.patch.object(skills, "link_skills", side_effect=link_skills):
            update.update_agent_policy(sanitize=True)
        self.assertEqual(entered, [True])

    def test_host_install_skips_links_when_checkout_is_not_clean(self):
        lock = skills.BACKUPS.parent / "skills-install.lock"

        def not_clean(*args, **kwargs):
            with lock.open("a") as other:
                with self.assertRaises(BlockingIOError):
                    fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
            raise skills.Error("checkout has local changes; fix it by hand")

        self.enterContext(mock.patch.object(skills, "require_clean_main", side_effect=not_clean))
        with mock.patch.object(skills, "link_skills") as links:
            messages, problems, sources_ok = update.update_agent_policy(sanitize=True)
        self.assertTrue(sources_ok)
        links.assert_not_called()
        self.assertIn("host skills installation failed", "\n".join(problems))

    def test_host_install_rejects_missing_checkout(self):
        (self.tmp / "policies/agent-policy").rmdir()
        with mock.patch.object(skills, "link_skills") as links:
            messages, problems, sources_ok = update.update_agent_policy(sanitize=True)
        self.assertTrue(sources_ok)
        links.assert_not_called()
        self.assertIn("missing checkout", "\n".join(problems))


class LockContextTest(unittest.TestCase):
    def test_lock_released_after_context(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        path = Path(tmp.name) / "state/pylon/auto-update.lock"
        with update.update_lock(path):
            self.assertEqual((path.parent.stat().st_mode & 0o777), 0o700)
            self.assertEqual((path.stat().st_mode & 0o777), 0o600)
            with self.assertRaisesRegex(update.Error, "already running"):
                with update.update_lock(path):
                    pass
        with update.update_lock(path):
            pass


class AutoUpdateCliTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.enterContext(mock.patch.dict(os.environ, {
            "XDG_STATE_HOME": str(self.tmp / "state"),
            "HOME": str(self.tmp / "home"),
        }))
        self.cli = runpy.run_path(str(Path(__file__).resolve().parents[3] / "bin/pylon"))
        self.enterContext(mock.patch.object(sys, "argv", [
            "pylon", "auto-update", "--pylon-checkout", str(self.tmp / "checkout"), "once",
        ]))

    def run_cli(self):
        stdout = io.StringIO()
        stderr = io.StringIO()
        with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
            code = self.cli["main"]()
        return code, stdout.getvalue(), stderr.getvalue()

    def test_once_prints_status_and_returns_failure_on_problems(self):
        report = {
            "pylon": {"before": "a" * 40, "after": "b" * 40, "changed": True},
            "agent_policy": {
                "before": "c" * 40, "after": "c" * 40, "changed": False, "sources_ok": True,
            },
            "messages": [],
            "problems": ["agent-policy: API unavailable"],
        }
        with mock.patch.object(update, "update_once", return_value=report) as once:
            code, stdout, stderr = self.run_cli()
        self.assertEqual(code, 1)
        self.assertEqual(stdout, "pylon: updated aaaaaaa..bbbbbbb\n")
        self.assertIn("agent-policy: API unavailable", stderr)
        once.assert_called_once_with(
            pylon_checkout=self.tmp / "checkout", pylon_remote=update.PYLON_REMOTE,
        )

    def test_once_fails_when_cycle_lock_is_held(self):
        lock = update.default_lock_path()
        with update.update_lock(lock):
            code, stdout, stderr = self.run_cli()
        self.assertEqual(code, 1)
        self.assertEqual(stdout, "")
        self.assertIn("already running", stderr)

    def test_interrupt_prints_cleanup_notes(self):
        error = KeyboardInterrupt()
        error.add_note("cleanup failed to delete refs/pylon-update/test")
        with mock.patch.object(update, "run_cycle", side_effect=error):
            code, stdout, stderr = self.run_cli()
        self.assertEqual(code, 130)
        self.assertEqual(stdout, "")
        self.assertIn("auto-update interrupted", stderr)
        self.assertIn("refs/pylon-update/test", stderr)

    def test_run_fails_when_daemon_lock_is_held(self):
        self.enterContext(mock.patch.object(sys, "argv", [
            "pylon", "auto-update", "run", "--interval", "300",
        ]))
        lock = update.default_daemon_lock_path()
        with update.update_lock(lock):
            code, stdout, stderr = self.run_cli()
        self.assertEqual(code, 1)
        self.assertEqual(stdout, "")
        self.assertIn("already running", stderr)


if __name__ == "__main__":
    unittest.main()
