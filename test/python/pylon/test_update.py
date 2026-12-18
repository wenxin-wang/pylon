import contextlib
import io
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from pylon import update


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

    def test_refuses_foreign_origin_and_missing_checkout(self):
        run_git(self.checkout, "remote", "set-url", "origin", str(self.tmp / "other"))
        with self.assertRaisesRegex(update.Error, "origin differs"):
            update.update_pylon_checkout(self.checkout, str(self.remote))
        with self.assertRaisesRegex(update.Error, "checkout not found"):
            update.update_pylon_checkout(self.tmp / "missing", str(self.remote))


class UpdateCycleTest(unittest.TestCase):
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
                mock.patch.object(update, "update_agent_policy", return_value=policy_report), \
                mock.patch.object(update, "_head", side_effect=["a" * 40, "b" * 40]):
            report = update.update_once(pylon_checkout=Path("/missing"))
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

    def test_daemon_runs_cycles_and_sleeps(self):
        class Stop(Exception):
            pass

        reports = [self.report(), self.report(
            pylon={"before": "a" * 40, "after": "b" * 40, "changed": True},
        )]
        sleeps = []

        def sleep(seconds):
            sleeps.append(seconds)
            if len(sleeps) == 2:
                raise Stop

        with mock.patch.object(update, "update_once", side_effect=reports) as once, \
                mock.patch.object(update, "_log") as log:
            with self.assertRaises(Stop):
                update.run_daemon(300, pylon_checkout=Path("/checkout"), sleep=sleep)
        self.assertEqual([call.kwargs["pylon_checkout"] for call in once.call_args_list],
                         [Path("/checkout"), Path("/checkout")])
        self.assertEqual(sleeps, [300, 300])
        self.assertEqual(log.call_args_list[0], mock.call([], []))
        self.assertEqual(log.call_args_list[1], mock.call(
            ["pylon: updated aaaaaaa..bbbbbbb"], [],
        ))

    def test_daemon_rejects_bad_interval(self):
        for interval in (0, -1, float("nan"), float("inf"), True, "300"):
            with self.subTest(interval=interval), self.assertRaisesRegex(update.Error, "interval"):
                update.run_daemon(interval, sleep=lambda _: self.fail("slept"))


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
        once.assert_called_once_with(pylon_checkout=self.tmp / "checkout")

    def test_once_fails_when_lock_is_held(self):
        lock = update.default_lock_path()
        with update.update_lock(lock):
            code, stdout, stderr = self.run_cli()
        self.assertEqual(code, 1)
        self.assertEqual(stdout, "")
        self.assertIn("already running", stderr)


if __name__ == "__main__":
    unittest.main()
