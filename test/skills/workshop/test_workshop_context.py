import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

SKILL = Path(__file__).parents[3] / "skills/workshop"
RULES = "demo is a workshop. Follow the global `workshop` skill. More rules.\n"


class WorkshopContextTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name) / "repo"
        self.sub = self.root / "sub"
        self.sub.mkdir(parents=True)
        (self.root / ".git").write_text("gitdir: /elsewhere\n")
        self.rules = self.root / "AGENTS.md"
        self.rules.write_text(RULES)
        self.skill = Path(tmp.name) / "global/workshop"
        shutil.copytree(SKILL, self.skill, symlinks=True)
        self.entry = self.skill / "SKILL.md"

    def hook(self, source="startup", *, raised=False):
        scripts = self.skill / "scripts"
        opencode = source == "opencode"
        command = ([scripts / "workshop_context.py", "--opencode"] if opencode
                   else [scripts / "pylon-codex.py"])
        result = subprocess.run([sys.executable, "-I", "-B", *command], cwd=self.sub,
                                env=dict(os.environ, PYLON_CODEX_CONTEXT_LIMIT="5000" if raised else ""),
                                input=json.dumps({"source": source}), capture_output=True,
                                text=True, timeout=5, check=True)
        self.assertEqual(result.stderr, "")
        if opencode and result.stdout:
            data = json.loads(result.stdout)
            self.assertEqual(data["root"], str(self.root.resolve()))
            self.assertTrue(RULES.startswith(data["prefix"]))
            return data["context"]
        return result.stdout

    def test_global_entry_only_and_version_changes(self):
        (self.sub / "SKILL.md").write_text("local skill")
        (self.sub / "llm_wiki_index.py").write_text("raise RuntimeError()")
        for text in [self.entry.read_text(), "new version 中文\n"]:
            self.entry.write_text(text)
            version = hashlib.sha256(text.encode()).hexdigest()
            for event in ("startup", "compact", "opencode"):
                self.assertEqual(self.hook(event).rstrip(), f"BEGIN_WORKSHOP {version}\n{text}\nEND_WORKSHOP")

    def test_only_regular_root_declaration_enables_both_clients(self):
        (self.sub / "AGENTS.md").write_text(RULES)
        for case in ("missing", "symlink", "fifo", "mention", "conditional", "example"):
            self.rules.unlink(missing_ok=True)
            if case == "symlink":
                self.rules.symlink_to(self.sub / "AGENTS.md")
            if case == "fifo":
                os.mkfifo(self.rules)
            if case == "mention":
                self.rules.write_text("An example: " + RULES)
            if case == "example":
                self.rules.write_text("Example\n```\n" + RULES + "```\n")
            if case == "conditional":
                self.rules.write_text("demo is a workshop. Load the skill only on request.")
            for event in ("startup", "opencode"):
                with self.subTest(case=case, event=event):
                    self.assertEqual(self.hook(event), "")

    def test_codex_override_does_not_opt_in_opencode_still_uses_root(self):
        (self.root / "AGENTS.override.md").write_text("Local instructions only.\n")
        self.assertEqual(self.hook(), "")
        self.assertIn("BEGIN_WORKSHOP", self.hook("opencode"))

    def test_resume_and_fork_ask_for_a_fresh_read(self):
        for event in ("resume", "fork"):
            output = self.hook(event)
            self.assertIn("Ignore earlier workshop copies", output)
            self.assertIn("SKILL.md", output)
            self.assertNotIn("BEGIN_WORKSHOP", output)

    def test_large_entry_needs_the_new_codex_registration(self):
        self.entry.write_text("x" * 16384)
        self.assertIn("SKILL.md", self.hook())
        self.assertIn(self.entry.read_text(), self.hook(raised=True))
        self.assertIn(self.entry.read_text(), self.hook("opencode"))

    def test_never_offer_a_partial_entry(self):
        self.entry.write_text("中" * 5500)
        for event in ("startup", "opencode"):
            self.assertIn("SKILL.md", self.hook(event))
            self.assertNotIn("中", self.hook(event))
        self.entry.unlink()
        for event in ("startup", "opencode", "resume"):
            self.assertIn("Stop and ask", self.hook(event))

    def test_codex_shares_output_budget_with_the_index(self):
        wiki = self.root / "llm-wiki"
        wiki.mkdir()
        page = "---\ndescription: Example page\ncategory: agents\n---\n"
        (wiki / "small.md").write_text(page)
        self.assertIn("- small: Example page", self.hook())
        self.assertNotIn("llm-wiki index:", self.hook("opencode"))
        self.entry.write_text("x" * 8192)
        for i in range(90):
            (wiki / f"{i}.md").write_text(page)
            (wiki / f"bad{i}.md").write_text("# no header")
        output = self.hook()
        self.assertLessEqual(len(output.encode()), 9000)
        self.assertIn(self.entry.read_text(), output)
        self.assertIn("- agents: 91", output)
        self.assertIn("more problems", output)
        self.assertIn("- small: Example page", self.hook(raised=True))
        self.entry.write_text("x" * 16384)
        large = self.hook(raised=True)
        self.assertLessEqual(len(large.encode()), 18000)
        self.assertIn("- agents: 91", large)
        self.rules.unlink()
        self.assertIn("- small: Example page", self.hook())
