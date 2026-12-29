import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

SCRIPT = Path(__file__).parents[3] / "skills/session-notes/scripts/session_notes.py"
spec = importlib.util.spec_from_file_location("session_notes", SCRIPT)
notes = importlib.util.module_from_spec(spec)
spec.loader.exec_module(notes)

SID = "0b6c2a4e-1f3d-4c5b-9a8e-7d6f5e4c3b2a"
DAY = 24 * 3600


class NotesTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.home = Path(self.tmp.name)
        self.base = self.home / ".local/state/agents/sessions"

    def tearDown(self):
        self.tmp.cleanup()

    def run_hook(self, hook, **env):
        """The script as a hook runs it: a separate process, JSON on stdin."""
        stdin = hook if isinstance(hook, str) else json.dumps(hook)
        p = subprocess.run([sys.executable, str(SCRIPT)], input=stdin.encode(), capture_output=True,
                           env={"HOME": str(self.home), **env}, timeout=10)
        return p.returncode, p.stdout.decode("utf-8")

    def run_start(self, harness, **env):
        p = subprocess.run([sys.executable, str(SCRIPT), "--start", harness],
                           stdin=subprocess.DEVNULL, capture_output=True, text=True,
                           env={"HOME": str(self.home), **env}, timeout=10)
        return p.returncode, p.stdout

    def test_codex_event_and_shell_recover_the_same_list(self):
        code, out = self.run_hook({"session_id": SID, "hook_event_name": "SessionStart"},
                                  PYLON_HOOK_HARNESS="codex", CODEX_THREAD_ID="inherited")
        todo = self.base / f"codex-{SID}" / "todo.md"
        self.assertEqual(code, 0)
        self.assertIn(str(todo), out)
        todo.write_text("- [ ] check the result")
        _, out = self.run_start("codex", CODEX_THREAD_ID=SID)
        self.assertIn("- [ ] check the result", out)

    def test_start_recovers_only_this_harness_and_session(self):
        ids = dict(CODEX_THREAD_ID=SID, OPENCODE_SESSION_ID=SID,
                   ANTIGRAVITY_CONVERSATION_ID=SID)
        for harness in ("codex", "opencode", "antigravity"):
            with self.subTest(harness=harness):
                todo = self.base / f"{harness}-{SID}" / "todo.md"
                code, out = self.run_start(harness, **ids)
                self.assertEqual(code, 0)
                self.assertIn(f"Session notes: {todo}", out)
                self.assertNotIn("to-dos so far", out)
                todo.write_text(f"- [ ] finish {harness} check")
                code, out = self.run_start(harness, **ids)
                self.assertEqual(code, 0)
                self.assertIn(f"- [ ] finish {harness} check", out)
        _, out = self.run_start("opencode", OPENCODE_SESSION_ID="ses_new")
        self.assertIn("opencode-ses_new/todo.md", out)
        self.assertNotIn("to-dos so far", out)

    def test_start_rejects_missing_or_invalid_id_even_with_inherited_ids(self):
        for harness, env in [
            ("codex", {"ANTIGRAVITY_CONVERSATION_ID": SID}),
            ("opencode", {"OPENCODE_SESSION_ID": "../../other", "CODEX_THREAD_ID": SID}),
            ("antigravity", {"ANTIGRAVITY_CONVERSATION_ID": "", "PASEO_AGENT_ID": SID}),
        ]:
            with self.subTest(harness=harness):
                code, out = self.run_start(harness, **env)
                self.assertNotEqual(code, 0)
                self.assertIn("no usable", out)
                self.assertIn("Read the session-notes skill for recovery.", out)
                self.assertFalse(self.base.exists())

    def test_symlinked_root_cannot_redirect_cleanup(self):
        elsewhere = self.home / "elsewhere"
        elsewhere.mkdir()
        self.base.parent.mkdir(parents=True)
        self.base.symlink_to(elsewhere)
        old = self.old_dir("old", 31)
        code, out = self.run_start("codex", CODEX_THREAD_ID=SID)
        self.assertNotEqual(code, 0)
        self.assertIn("cannot use", out)
        code, out = self.run_hook({"session_id": SID, "hook_event_name": "SessionStart"})
        self.assertEqual(code, 0)
        self.assertIn("cannot use", out)
        self.assertIn("session-notes skill for recovery", out)
        self.assertEqual(list(elsewhere.iterdir()), [elsewhere / old.name])

    def test_start_does_not_read_another_list_through_a_link(self):
        other = self.old_dir("other", 1)
        current = self.base / f"codex-{SID}"
        current.symlink_to(other)
        code, out = self.run_start("codex", CODEX_THREAD_ID=SID)
        self.assertNotEqual(code, 0)
        self.assertNotIn("- [ ] x", out)
        current.unlink()
        current.mkdir()
        (current / "todo.md").symlink_to(other / "todo.md")
        code, out = self.run_start("codex", CODEX_THREAD_ID=SID)
        self.assertNotEqual(code, 0)
        self.assertNotIn("- [ ] x", out)

    def old_dir(self, name, age_days):
        d = self.base / name
        d.mkdir(parents=True)
        (d / "todo.md").write_text("- [ ] x\n")
        t = time.time() - age_days * DAY
        for path in (d / "todo.md", d):
            os.utime(path, (t, t))
        return d

    def test_start_rejects_a_pipe_in_place_of_the_list(self):
        current = self.base / f"codex-{SID}"
        current.mkdir(parents=True)
        os.mkfifo(current / "todo.md")
        code, out = self.run_start("codex", CODEX_THREAD_ID=SID)
        self.assertNotEqual(code, 0)
        self.assertIn("expected a regular", out)

    def test_start_creates_the_directory_and_prints_the_path(self):
        code, out = self.run_hook({"session_id": SID, "hook_event_name": "SessionStart", "source": "startup"})
        self.assertEqual(code, 0)
        self.assertTrue((self.base / SID).is_dir())
        self.assertIn(f"Session notes: {self.base / SID / 'todo.md'}", out)
        self.assertIn("in this file as they arise", out)
        self.assertIn("read-only tasks", out)
        self.assertNotIn("to-dos so far", out)
        self.assertIn("- [ ]", out)
        self.assertIn("- [x]", out)
        self.assertIn("No secrets", out)
        self.assertIn("reread", out)
        self.assertIn("session-notes skill only if access fails", out)

    def test_start_prints_the_list_after_compaction(self):
        (self.base / SID).mkdir(parents=True)
        (self.base / SID / "todo.md").write_text("- [ ] ask about r8152\n")
        _, out = self.run_hook({"session_id": SID, "hook_event_name": "SessionStart", "source": "compact"})
        self.assertIn("The to-dos so far:", out)
        self.assertIn("- [ ] ask about r8152", out)

    def test_a_long_list_is_cut_with_a_pointer(self):
        (self.base / SID).mkdir(parents=True)
        (self.base / SID / "todo.md").write_text("- [ ] item\n" * 2000)
        out = notes.start(self.base, SID, time.time())
        self.assertLess(len(out), 10_000)
        self.assertIn("cut short", out)

    def test_truncation_notice_survives_leading_whitespace(self):
        (self.base / SID).mkdir(parents=True)
        (self.base / SID / "todo.md").write_text(" " * (notes.MAX_CHARS + 1) + "- [ ] item")
        self.assertIn("cut short", notes.start(self.base, SID, time.time()))

    def test_clean_deletes_only_directories_untouched_for_30_days(self):
        old = self.old_dir("old", 31)
        recent = self.old_dir("recent", 29)
        current = self.old_dir(SID, 40)
        touched = self.old_dir("touched", 40)
        (touched / "todo.md").write_text("- [ ] changed today\n")
        notes.start(self.base, SID, time.time())
        self.assertFalse(old.exists())
        self.assertTrue(recent.exists())
        self.assertTrue(current.exists())
        self.assertTrue(touched.exists())

    def test_per_request_hooks_only_sweep_on_first_use(self):
        old = self.old_dir("old", 31)
        self.run_start("opencode", OPENCODE_SESSION_ID=SID)
        self.assertFalse(old.exists())
        other = self.old_dir("other", 31)
        self.run_start("opencode", OPENCODE_SESSION_ID=SID)
        self.assertTrue(other.exists())

    def test_clean_leaves_symlinks_and_files_alone(self):
        target = self.home / "elsewhere"
        target.mkdir()
        t = time.time() - 40 * DAY
        os.utime(target, (t, t))
        self.base.mkdir(parents=True)
        (self.base / "link").symlink_to(target)
        (self.base / "stray").write_text("")
        os.utime(self.base / "stray", (t, t))
        notes.start(self.base, SID, time.time())
        self.assertTrue(target.exists())
        self.assertTrue((self.base / "link").is_symlink())
        self.assertTrue((self.base / "stray").exists())

    def test_precompact_names_the_file(self):
        code, out = self.run_hook({"session_id": SID, "hook_event_name": "PreCompact", "trigger": "auto"})
        self.assertEqual(code, 0)
        self.assertIn(str(self.base / SID / "todo.md"), out)
        self.assertFalse(self.base.exists())

    def test_bad_input_is_reported_and_exits_0(self):
        cases = {
            "not json": "! session-notes: hook input is not JSON",
            "[]": "no usable session_id",
            json.dumps({"hook_event_name": "SessionStart"}): "no usable session_id",
            json.dumps({"session_id": "../../x", "hook_event_name": "SessionStart"}): "no usable session_id",
            json.dumps({"session_id": SID, "hook_event_name": "Stop"}): "not a SessionStart or PreCompact",
        }
        for stdin, expected in cases.items():
            with self.subTest(stdin=stdin):
                code, out = self.run_hook(stdin)
                self.assertEqual(code, 0)
                self.assertIn(expected, out)
                self.assertIn("Read the session-notes skill for recovery.", out)
        self.assertFalse(self.base.exists())


if __name__ == "__main__":
    unittest.main()
