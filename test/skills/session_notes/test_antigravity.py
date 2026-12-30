import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


SKILL = Path(__file__).parents[3] / "skills/session-notes"
SCRIPT = SKILL / "scripts/antigravity.py"


class AntigravityTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.home = Path(tmp.name)
        self.repo = self.home / "project"
        (self.repo / ".git").mkdir(parents=True)
        self.wiki = self.repo / "llm-wiki"
        self.wiki.mkdir()
        self.page = self.wiki / "a.md"
        self.page.write_text("---\ndescription: Test page\n---\n")
        self.path = self.home / ".gemini/antigravity-cli/brain/demo/.system_generated/logs/transcript_full.jsonl"
        self.path.parent.mkdir(parents=True)
        self.todo = self.home / ".local/state/agents/sessions/antigravity-demo/todo.md"

    def run_hook(self, **fields):
        event = {"hookEventName": "PreInvocation", "conversationId": "demo",
                 "rootConversationId": "parent", "transcriptPath": str(self.path),
                 "cwd": str(self.repo), **fields}
        result = subprocess.run([sys.executable, "-I", SCRIPT], input=json.dumps(event), cwd=self.home,
                                capture_output=True, text=True, check=True, timeout=12,
                                env={"HOME": str(self.home), "ANTIGRAVITY_CONVERSATION_ID": "parent"})
        self.assertEqual(result.stderr, "")
        data = json.loads(result.stdout)
        return [s["systemMessage"]["systemMessage"] for s in data.get("injectSteps", [])]

    def append(self, messages, source="SYSTEM_SDK"):
        with self.path.open("a") as stream:
            for message in messages:
                step = {"type": "SYSTEM_MESSAGE", "source": source, "content": "prefix\n" + message}
                print(json.dumps(step), file=stream)

    def test_registration_and_independent_changes(self):
        config = json.loads((SKILL / "antigravity-hooks.json").read_text())
        script = '"$HOME/.agents/skills/session-notes/scripts/antigravity.py"'
        self.assertEqual(config, {"pylon-session-notes": {"PreInvocation": [{
            "type": "command", "command": f"if [ -f {script} ]; then /usr/bin/python3 -I {script}; fi"}]}})
        start = self.run_hook()
        self.assertEqual(len(start), 2)
        self.assertIn(str(self.todo), start[0])
        self.assertIn("Test page", start[1])
        self.append(start)
        self.assertEqual(self.run_hook(), [])
        self.todo.write_text("- [ ] ask tomorrow")
        self.page.write_text("---\ndescription: Test page\n---\nChanged body")
        changed, = self.run_hook()
        self.assertIn("ask tomorrow", changed)
        self.append([changed])
        self.page.write_text("---\ndescription: Updated\n---\n")
        index, = self.run_hook()
        self.assertIn("Updated", index)
        self.append([index])
        self.assertEqual(self.run_hook(), [])
        with self.path.open("a") as stream:
            print(json.dumps({"type": "CHECKPOINT", "content": "private summary"}), file=stream)
        self.assertEqual(self.run_hook(), [changed, index])

    def test_box_local_scripts_override_independently(self):
        skills = self.home / ".agents/skills"
        wiki = skills / "workshop/scripts/llm_wiki_index.py"
        wiki.parent.mkdir(parents=True)
        wiki.write_text("print('box wiki')")
        notes, index = self.run_hook()
        self.assertIn(str(self.todo), notes)
        self.assertIn("box wiki", index)

        script = skills / "session-notes/scripts/session_notes.py"
        script.parent.mkdir(parents=True)
        script.write_text("print('box notes')")
        wiki.unlink()
        notes, index = self.run_hook()
        self.assertIn("box notes", notes)
        self.assertIn("Test page", index)

    def test_scope_and_fallback(self):
        start = self.run_hook()
        self.append(start, source="OTHER")
        self.assertEqual(self.run_hook(), start)
        self.append(start)
        elsewhere = self.home / "unrelated.jsonl"
        self.path.rename(elsewhere)
        self.assertEqual(self.run_hook(transcriptPath=str(elsewhere)), start)
        self.path.symlink_to(elsewhere)
        self.assertEqual(self.run_hook(), start)
        self.path.unlink()
        self.append(start)
        with self.path.open("a") as stream:
            print(json.dumps({"type": "USER_INPUT", "content": "do not echo" * 30000}), file=stream)
        self.assertEqual(self.run_hook(), start)
        self.assertEqual(self.run_hook(hookEventName="SessionStart"), [])
        self.assertEqual(self.run_hook(conversationId="../other"), [])
        self.assertEqual(self.run_hook(conversationId=None), [])

    def test_no_wiki_and_unreadable_records(self):
        self.wiki.rename(self.home / "elsewhere")
        notes, = self.run_hook()
        self.assertIn(str(self.todo), notes)
        self.append([notes])
        with self.path.open("a") as stream:
            stream.write("broken transcript line")
        self.assertEqual(self.run_hook(), [notes])
