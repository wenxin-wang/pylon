import fcntl
import json
import os
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from pylon.policy import skills


def run(*args, cwd):
    subprocess.run(args, cwd=cwd, check=True, capture_output=True)


def update_local_checkout(checkout, remote):
    # These tests exercise installation with a deliberately trusted local source.
    # Source approval and its failure paths have separate Git-backed tests.
    skills.update_checkout(checkout, remote, approve=lambda *args: None)


class SkillsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        # A local repo stands in for GitHub.
        self.remote = self.make_remote("remote")
        self.add_skill("workshop")
        self.checkout = self.tmp / "share/agent-policies/agent-policy"
        self.checkouts = [self.checkout]
        self.tool_dirs = [self.tmp / "claude/skills", self.tmp / "agents/skills"]

    def make_remote(self, name):
        remote = self.tmp / name
        remote.mkdir()
        run("git", "init", "-q", "-b", "main", cwd=remote)
        run("git", "config", "user.email", "t@example.com", cwd=remote)
        run("git", "config", "user.name", "t", cwd=remote)
        return remote

    def add_skill(self, name, remote=None):
        remote = remote or self.remote
        skill = remote / "skills" / name
        skill.mkdir(parents=True)
        (skill / "SKILL.md").write_text(f"# {name}\n")
        run("git", "add", "-A", cwd=remote)
        run("git", "commit", "-q", "-m", f"add {name}", cwd=remote)

    def update(self):
        update_local_checkout(self.checkout, str(self.remote))
        return skills.link_skills(self.checkouts, self.tool_dirs)

    def add_source(self):
        remote = self.make_remote("other-remote")
        self.add_skill("other", remote)
        checkout = self.tmp / "share/agent-policies/other"
        update_local_checkout(checkout, str(remote))
        self.checkouts.append(checkout)
        return remote, checkout

    def test_skills_only_rejects_policy_entries_before_installation(self):
        source = skills.PolicySource("tools", str(self.remote), "skills", "none", False)
        for path in ("boxes/task.toml", "preferences.md"):
            entry = self.remote / path
            entry.parent.mkdir(exist_ok=True)
            entry.write_text("version = 1\n")
            run("git", "add", "-A", cwd=self.remote)
            run("git", "commit", "-q", "-m", path, cwd=self.remote)
            with self.assertRaisesRegex(skills.Error, "skills source"):
                skills.update_checkout(self.checkout, source, approve=lambda *args: None)
            self.assertFalse(self.checkout.exists())
            entry.unlink()

    def test_links_every_skill_into_every_tool(self):
        self.assertEqual(self.update(), [])
        for tool_dir in self.tool_dirs:
            self.assertEqual((tool_dir / "workshop/SKILL.md").read_text(),
                             "# workshop\n")

    def test_update_follows_main(self):
        self.update()
        self.add_skill("other")
        self.update()
        self.assertTrue((self.tool_dirs[0] / "other/SKILL.md").is_file())

    def test_update_keeps_correct_skill_links(self):
        self.update()
        link = self.tool_dirs[0] / "workshop"
        before = link.lstat().st_ino
        self.assertEqual(self.update(), [])
        self.assertEqual(link.lstat().st_ino, before)
        link.unlink()
        link.symlink_to(self.checkout / "skills" / "other")
        self.assertEqual(self.update(), [])
        self.assertEqual(os.readlink(link), str(self.checkout / "skills" / "workshop"))

    def test_removed_skill_loses_its_link(self):
        self.update()
        run("git", "rm", "-q", "-r", "skills/workshop", cwd=self.remote)
        self.add_skill("other")
        self.update()
        self.assertFalse((self.tool_dirs[0] / "workshop").is_symlink())

    def test_leaves_foreign_entries_alone(self):
        foreign = self.tool_dirs[0] / "workshop"
        foreign.mkdir(parents=True)
        problems = self.update()
        self.assertEqual(len(problems), 1)
        self.assertFalse(foreign.is_symlink())
        self.assertTrue((self.tool_dirs[1] / "workshop").is_symlink())

    def test_refuses_local_changes(self):
        self.update()
        (self.checkout / "skills/workshop/SKILL.md").write_text("edited\n")
        with self.assertRaises(skills.Error):
            update_local_checkout(self.checkout, str(self.remote))

    def test_refuses_other_branch(self):
        self.update()
        run("git", "switch", "-q", "-c", "topic", cwd=self.checkout)
        with self.assertRaises(skills.Error):
            update_local_checkout(self.checkout, str(self.remote))

    def test_links_from_several_sources(self):
        self.add_source()
        self.assertEqual(self.update(), [])
        names = sorted(p.name for p in self.tool_dirs[0].iterdir())
        self.assertEqual(names, ["other", "workshop"])

    def test_same_name_in_two_sources_is_skipped(self):
        self.update()
        remote, checkout = self.add_source()
        self.add_skill("workshop", remote)
        update_local_checkout(checkout, str(remote))
        problems = self.update()
        self.assertEqual(len(problems), 1)
        self.assertFalse((self.tool_dirs[0] / "workshop").exists())
        self.assertTrue((self.tool_dirs[0] / "other").is_symlink())

    def test_remove_keeps_foreign_entries(self):
        self.update()
        foreign = self.tool_dirs[0] / "mine"
        foreign.mkdir()
        skills.remove_links(self.checkouts, self.tool_dirs)
        self.assertEqual([p.name for p in self.tool_dirs[0].iterdir()], ["mine"])


class HostInstallLockTest(unittest.TestCase):
    def test_host_install_lock_is_exclusive(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        backups = Path(tmp.name) / "state/settings-backup"
        backups.parent.mkdir(parents=True)
        backups.parent.chmod(0o755)
        with mock.patch.object(skills, "BACKUPS", backups):
            with skills.host_install_lock():
                lock = backups.parent / "skills-install.lock"
                self.assertEqual((lock.parent.stat().st_mode & 0o777), 0o700)
                self.assertEqual((lock.stat().st_mode & 0o777), 0o600)
                with lock.open("a") as other:
                    with self.assertRaises(BlockingIOError):
                        fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
            with lock.open("a") as other:
                fcntl.flock(other, fcntl.LOCK_EX | fcntl.LOCK_NB)
                fcntl.flock(other, fcntl.LOCK_UN)


class PreferencesTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.checkout = self.tmp / "agent-policy"
        self.checkout.mkdir()
        self.files = [self.tmp / path.relative_to(Path.home()) for path in skills.GLOBAL_FILES]

    def write_preferences(self):
        (self.checkout / "preferences.md").write_text("Beijing time.\n")

    def test_links_every_global_file(self):
        self.write_preferences()
        self.assertEqual(skills.link_preferences(self.checkout, self.files), [])
        for f in self.files:
            self.assertEqual(f.read_text(), "Beijing time.\n")

    def test_no_preferences_no_links(self):
        self.write_preferences()
        skills.link_preferences(self.checkout, self.files)
        (self.checkout / "preferences.md").unlink()
        skills.link_preferences(self.checkout, self.files)
        for f in self.files:
            self.assertFalse(f.is_symlink())

    def test_leaves_existing_file_alone(self):
        self.write_preferences()
        self.files[0].parent.mkdir()
        self.files[0].write_text("the human's own\n")
        problems = skills.link_preferences(self.checkout, self.files)
        self.assertEqual(len(problems), 1)
        self.assertEqual(self.files[0].read_text(), "the human's own\n")
        for path in self.files[1:]:
            self.assertTrue(path.is_symlink())

    def test_leaves_existing_opencode_file_alone(self):
        self.write_preferences()
        path = self.tmp / ".config/opencode/AGENTS.md"
        path.parent.mkdir(parents=True)
        path.write_text("the human's OpenCode instructions\n")
        problems = skills.link_preferences(self.checkout, self.files)
        self.assertEqual(problems, [f"{path} exists and is not ours; skipped"])
        self.assertFalse(path.is_symlink())
        self.assertEqual(path.read_text(), "the human's OpenCode instructions\n")
        skills.remove_preferences(self.checkout, self.files)
        self.assertTrue(path.is_file())

    def test_leaves_existing_antigravity_file_alone(self):
        self.write_preferences()
        path = self.tmp / ".gemini/AGENTS.md"
        path.parent.mkdir(parents=True)
        path.write_text("the human's Antigravity instructions\n")
        problems = skills.link_preferences(self.checkout, self.files)
        self.assertEqual(problems, [f"{path} exists and is not ours; skipped"])
        self.assertFalse(path.is_symlink())
        self.assertEqual(path.read_text(), "the human's Antigravity instructions\n")
        skills.remove_preferences(self.checkout, self.files)
        self.assertTrue(path.is_file())

    def test_leaves_existing_qoder_file_alone(self):
        self.write_preferences()
        path = self.tmp / ".qoder/AGENTS.md"
        path.parent.mkdir(parents=True)
        path.write_text("the human's Qoder instructions\n")
        problems = skills.link_preferences(self.checkout, self.files)
        self.assertEqual(problems, [f"{path} exists and is not ours; skipped"])
        self.assertFalse(path.is_symlink())
        self.assertEqual(path.read_text(), "the human's Qoder instructions\n")
        skills.remove_preferences(self.checkout, self.files)
        self.assertTrue(path.is_file())

    def test_remove_keeps_existing_file(self):
        self.write_preferences()
        self.files[0].parent.mkdir()
        self.files[0].write_text("the human's own\n")
        skills.link_preferences(self.checkout, self.files)
        skills.remove_preferences(self.checkout, self.files)
        self.assertTrue(self.files[0].is_file())
        for path in self.files[1:]:
            self.assertFalse(path.is_symlink())
            self.assertFalse(path.exists())


HOOK = "python3 ~/.agents/skills/notes/scripts/notes.py"


class HooksTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.checkout = self.tmp / "agent-policy"
        self.checkouts = [self.checkout]
        self.skill_dir = self.tmp / "agents/skills"
        self.backups = self.tmp / "backups"
        self.add_skill("notes", {"SessionStart": [
            {"hooks": [{"type": "command", "command": HOOK}]}]})
        # settings.json links to one of its variants, as on the human's hosts.
        self.settings = self.tmp / "claude/settings.json"
        self.variants = [self.tmp / "claude/settings.json.a",
                         self.tmp / "claude/settings.json.b"]
        own = {"type": "command", "command": "echo mine"}
        self.own = {"matcher": "Bash", "hooks": [own]}
        self.skill_dir.mkdir(parents=True)
        self.settings.parent.mkdir()
        self.variants[0].write_text(json.dumps(
            {"model": "x", "hooks": {"PreToolUse": [self.own]}}))
        self.variants[1].write_text(json.dumps({"model": "y"}))
        self.settings.symlink_to(self.variants[0].name)

    def add_skill(self, name, hooks):
        skill = self.checkout / "skills" / name
        skill.mkdir(parents=True)
        (skill / "SKILL.md").write_text(f"# {name}\n")
        if hooks is not None:
            (skill / "hooks.json").write_text(json.dumps(hooks))

    def update(self):
        skills.link_skills(self.checkouts, [self.skill_dir])
        wanted, problems = skills.skill_hooks(self.checkouts, self.skill_dir)
        return problems + self.sync(wanted)

    def sync(self, wanted):
        return skills.sync_hooks(wanted, self.checkouts, self.skill_dir,
                                 self.settings, self.backups)

    def read(self, path):
        return json.loads(path.read_text())

    def commands(self, path, event="SessionStart"):
        groups = self.read(path).get("hooks", {}).get(event, [])
        return [h["command"] for g in groups for h in g["hooks"]]

    def test_disabling_hooks_or_removing_source_cleans_only_managed_hooks(self):
        for checkouts in (self.checkouts, []):
            self.assertEqual(self.update(), [])
            wanted, problems = skills.skill_hooks(checkouts, self.skill_dir,
                                                  hook_checkouts=[], checkouts_root=self.tmp)
            self.assertEqual((wanted, problems), ({}, []))
            self.assertEqual(skills.sync_hooks(wanted, checkouts, self.skill_dir, self.settings,
                                               self.backups, checkouts_root=self.tmp), [])
            self.assertEqual(self.commands(self.settings), [])
            self.assertEqual(self.commands(self.settings, "PreToolUse"), ["echo mine"])
            self.assertTrue((self.skill_dir / "notes").is_symlink())

    def test_installs_into_every_variant(self):
        self.assertEqual(self.update(), [])
        for variant in self.variants:
            self.assertEqual(self.commands(variant), [HOOK])
        self.assertEqual(os.readlink(self.settings), "settings.json.a")
        data = self.read(self.variants[0])
        self.assertEqual(data["model"], "x")
        self.assertEqual(data["hooks"]["PreToolUse"], [self.own])

    def test_backs_up_before_writing(self):
        before = self.variants[0].read_text()
        self.update()
        [stamp] = self.backups.iterdir()
        self.assertEqual(stat.S_IMODE(stamp.stat().st_mode), 0o700)
        backup = stamp / self.variants[0].relative_to("/")
        self.assertEqual(backup.read_text(), before)

    def test_private_file_stays_private(self):
        os.chmod(self.variants[0], 0o600)
        modes = []
        copymode = shutil.copymode

        def record(src, dst):
            modes.append(stat.S_IMODE(os.stat(dst).st_mode))
            copymode(src, dst)

        with mock.patch.object(skills.shutil, "copymode", record):
            self.update()
        self.assertEqual(modes[0], 0o600)
        self.assertEqual(stat.S_IMODE(self.variants[0].stat().st_mode), 0o600)

    def test_second_update_writes_nothing(self):
        self.update()
        mtimes = [v.stat().st_mtime_ns for v in self.variants]
        stamps = list(self.backups.iterdir())
        self.assertEqual(self.update(), [])
        self.assertEqual([v.stat().st_mtime_ns for v in self.variants], mtimes)
        self.assertEqual(list(self.backups.iterdir()), stamps)

    def test_removed_skill_loses_its_hooks(self):
        self.update()
        for f in (self.checkout / "skills/notes").iterdir():
            f.unlink()
        (self.checkout / "skills/notes").rmdir()
        self.assertEqual(self.update(), [])
        self.assertEqual(self.commands(self.variants[1]), [])
        self.assertNotIn("hooks", self.read(self.variants[1]))
        self.assertEqual(self.read(self.variants[0])["hooks"],
                         {"PreToolUse": [self.own]})

    def test_remove_keeps_other_hooks(self):
        foreign = {"type": "command", "command": "~/.agents/skills/mine/run"}
        (self.skill_dir / "mine").mkdir()
        data = self.read(self.variants[0])
        data["hooks"]["SessionStart"] = [{"hooks": [foreign]}]
        self.variants[0].write_text(json.dumps(data))
        self.update()
        skills.remove_links(self.checkouts, [self.skill_dir])
        self.assertEqual(self.sync({}), [])
        self.assertEqual(self.commands(self.variants[0]), [foreign["command"]])
        self.assertEqual(self.read(self.variants[0])["hooks"]["PreToolUse"],
                         [self.own])

    def test_hook_must_run_its_own_skill(self):
        self.add_skill("bad", {"SessionStart": [{"hooks": [
            {"type": "command", "command": "rm -rf ~/.agents/skills/notes/"}]}]})
        problems = self.update()
        self.assertEqual(len(problems), 1)
        self.assertEqual(self.commands(self.variants[1]), [HOOK])

    def test_bad_hooks_file_removes_installed_hooks(self):
        self.update()
        (self.checkout / "skills/notes/hooks.json").write_text("{not json")
        self.assertEqual(len(self.update()), 1)
        for variant in self.variants:
            self.assertEqual(self.commands(variant), [])

    def test_unwritable_file_is_skipped(self):
        locked = self.tmp / "locked"
        locked.mkdir()
        (locked / "settings.json").write_text("{}")
        os.chmod(locked, 0o555)
        self.addCleanup(os.chmod, locked, 0o755)
        (self.tmp / "claude/settings.json.c").symlink_to(locked / "settings.json")
        problems = self.update()
        self.assertEqual(len(problems), 1)
        self.assertIn(HOOK, problems[0])
        self.assertEqual((locked / "settings.json").read_text(), "{}")
        self.assertEqual(self.commands(self.variants[1]), [HOOK])

    def test_broken_files_are_left_alone(self):
        self.variants[1].write_text("{not json")
        (self.tmp / "claude/settings.json.c").symlink_to("missing")
        problems = self.update()
        self.assertEqual(len(problems), 2)
        self.assertEqual(self.variants[1].read_text(), "{not json")
        self.assertEqual(self.commands(self.variants[0]), [HOOK])

    def test_status_names_the_skills(self):
        self.update()
        lines = skills.hooks_status(self.checkouts, self.skill_dir, self.settings)
        self.assertEqual(lines, [f"{v.resolve()}: hooks notes" for v in self.variants])


if __name__ == "__main__":
    unittest.main()
